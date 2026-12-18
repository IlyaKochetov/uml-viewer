(ns uml-viewer.php-language.read-php
  "Read PHP declarations and references without evaluating the source."
  (:require [clojure.string :as str]))

(def ^:private token
  ;; Keep offsets into the original text. Attributes (#[...]) are not comments.
  #"(?ims)<\?php\b|//[^\r\n]*|#(?!\[)[^\r\n]*|/\*.*?\*/|<<<[ \t]*['\"]?(\w+)['\"]?[^\n]*\n.*?^[ \t]*\1\b|'(?:\\.|[^'\\]++)*'|\"(?:\\.|[^\"\\]++)*\"|\x60[^\x60]*\x60|\$?[\p{L}_\\][\p{L}\p{N}_\\]*|::|[{};,(&]")

(defn- tokens [text]
  (let [m (re-matcher token text)]
    (loop [out []]
      (if (.find m)
        (let [s (.group m)]
          (recur (if (re-find #"^[/#<'\"\x60]" s) out
                   (conj out {:s s :k (str/lower-case s) :start (.start m)}))))
        out))))

(defn- end-block [ts open]
  (loop [i (inc open) n 1]
    (if (or (zero? n) (= i (count ts))) i
      (recur (inc i) (case (:k (ts i)) "{" (inc n) "}" (dec n) n)))))

(defn- declarations [ts]
  (loop [i 0 start 0 out []]
    (if (>= i (count ts)) out
      (case (:k (ts i))
        ";" (recur (inc i) (inc i) (conj out [(subvec ts start i) nil]))
        "{" (let [end (end-block ts i)]
              (recur end end (conj out [(subvec ts start i)
                                        (subvec ts (inc i) (max (inc i) (dec end)))])))
        (recur (inc i) start out)))))

(defn- qualify [prefix simple]
  (str/join "\\" (filter seq [prefix simple])))

(defn- imported [head body]
  (let [prefix (when body (:s (second head)))]
    (into {}
          (for [part (partition-by #(= "," (:k %)) (or body (rest head)))
                :let [name (:s (first part))]
                :when (not (#{"function" "const" ","} name))
                :let [full (str/replace (str prefix name) #"^\\" "")
                      alias (or (:s (nth part 2 nil)) (last (str/split full #"\\")))]]
            [(str/lower-case alias) full]))))

(defn- resolve-type [prefix aliases simple]
  (let [[base rest] (str/split simple #"\\" 2)]
    (cond
      (str/starts-with? simple "\\") (subs simple 1)
      (aliases (str/lower-case base)) (qualify (aliases (str/lower-case base)) rest)
      :else (qualify prefix simple))))

(defn- operation [head]
  (let [[f & tail] (drop-while #(not= "function" (:k %)) head)
        name (:s (first (drop-while #(= "&" (:k %)) tail)))]
    (when (and f name (not= "(" name))
      (cond-> {:name name :start (:start f)}
        (some #(= "private" (:k %)) head) (assoc :private true)))))

(defn- references [ts prefix aliases]
  (for [[prev t nxt] (partition 3 1 (concat [nil] ts [nil]))
        :let [k (:k t)]
        :when (and (or (aliases k) (= "new" (:k prev)) (= "::" (:k nxt)))
                   (not (#{"parent" "static" "self" "class"} k))
                   (re-matches #"[\p{L}_\\][\p{L}\p{N}_\\]*" (:s t)))]
    [(resolve-type prefix aliases (:s t)) :dependency]))

(defn- class-unit [[kind name & bases] body prefix aliases]
  (let [rels (loop [[t & more] bases rel nil out []]
               (case (:k t)
                 nil out
                 "extends" (recur more :inheritance out)
                 "implements" (recur more :implements out)
                 "," (recur more rel out)
                 (recur more rel (cond-> out rel
                                   (conj [(resolve-type prefix aliases (:s t)) rel])))))
        members (declarations body)
        traits (for [[head] members :when (= "use" (:k (first head)))
                     t (rest head) :when (not= "," (:s t))]
                 [(resolve-type prefix aliases (:s t)) :dependency])]
    (cond-> {:ns (qualify prefix (:s name))
             :ops (vec (keep (comp operation first) members))
             :refs (concat rels traits (references body prefix aliases))}
      (= "interface" (:k kind)) (assoc :stereotype :interface))))

(defn- type-declaration [head]
  ;; An attribute can contain Foo::class before the actual class keyword.
  (some (fn [i]
          (when (and (#{"class" "interface" "trait" "enum"} (:k (head i)))
                     (not= "::" (:k (get head (dec i)))))
            (subvec head i)))
        (range (count head))))

(defn- read-scope [ts initial fallback]
  (loop [items (seq (declarations ts)) prefix initial aliases {} out []]
    (if-let [[head body] (first items)]
      (let [next-items (next items)
            start (:k (first head))
            type-head (type-declaration head)
            op (operation head)]
        (cond
          (= start "namespace")
          (let [name (or (:s (second head)) "")]
            (if body
              (recur next-items prefix aliases (into out (read-scope body name fallback)))
              (recur next-items name {} out)))
          (= start "use")
          (recur next-items prefix (merge aliases (imported head body)) out)
          (and op body)
          (recur next-items prefix aliases
                 (conj out {:ns (or (not-empty prefix) fallback) :ops [op]
                            :refs (references (concat head body) prefix aliases)}))
          (and body (second type-head) (not (some #(= "new" (:k %)) head)))
          (recur next-items prefix aliases
                 (conj out (class-unit type-head body prefix aliases)))
          :else (recur next-items prefix aliases out)))
      out)))

(defn read-units [text fallback]
  (read-scope (tokens text) "" fallback))
