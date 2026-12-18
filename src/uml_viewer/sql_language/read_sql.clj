(ns uml-viewer.sql-language.read-sql
  "Static PostgreSQL declarations. No SQL or psql command is executed."
  (:require [clojure.string :as str]))

(def ^:private token
  ;; Dollar tags are case-sensitive. Quoted bodies stay intact across semicolons.
  #"(?ms)--[^\n]*|/\*|^\\[^\n]*|(\$(?:[\p{L}_][\p{L}\p{N}_]*)?\$).*?\1|[eE]'(?:''|\\.|[^'\\]++)*'|'(?:''|[^']++)*'|\"(?:\"\"|[^\"]++)*\"|[\p{L}_][\p{L}\p{N}_$]*|[.;(),]")

(defn- comment-end [text offset]
  (let [m (re-matcher #"/\*|\*/" text)]
    (loop [i offset depth 1]
      (if (.find m i)
        (let [d (if (= "/*" (.group m)) (inc depth) (dec depth))]
          (if (zero? d) (.end m) (recur (.end m) d)))
        (count text)))))

(defn- sql-token [m]
  (let [s (.group m)
        tag (.group m 1)]
    (cond
      tag {:body (subs s (count tag) (- (count s) (count tag)))}
      (str/starts-with? s "'") {:body (str/replace (subs s 1 (dec (count s))) "''" "'")}
      (str/starts-with? s "\"") {:id (str/replace (subs s 1 (dec (count s))) "\"\"" "\"")}
      :else {:k (str/lower-case s) :id (str/lower-case s)})))

(defn- tokens [text]
  (let [m (re-matcher token text)]
    (loop [i 0 out []]
      (if (.find m i)
        (let [s (.group m)]
          (cond
            (= "/*" s) (recur (comment-end text (.end m)) out)
            (re-find #"^(--|\\)" s) (recur (.end m) out)
            :else (recur (.end m) (conj out (assoc (sql-token m) :start (.start m))))))
        out))))

(defn- ref-pairs [ts]
  (for [[before schema dot object after] (partition 5 1 (concat [nil] ts [nil]))
        :when (and (= "." (:k dot)) (:id schema) (:id object)
                   (or (#{"from" "join" "into" "update" "references" "call" "using"} (:k before))
                       (= "(" (:k after))))]
    [(:id schema) :dependency]))

(defn- references [ts routine?]
  (concat (ref-pairs ts)
          (when routine?
            (for [[a b] (partition 2 1 ts)
                  :when (and (:body b) (#{"as" "do"} (:k a)))
                  ref (ref-pairs (tokens (:body b)))]
              ref))))

(defn- named-unit [ts]
  (let [header (drop-while #(contains? #{"or" "replace" "temp" "temporary" "recursive"
                                         "unlogged" "materialized"} (:k %)) (rest ts))
        kind (:k (first header))
        routine? (#{"function" "procedure"} kind)
        [a dot b] (drop-while #(contains? #{"if" "not" "exists"} (:k %)) (rest header))
        [schema name] (if (= "." (:k dot)) [(:id a) (:id b)] ["public" (:id a)])
        lang (some (fn [[x y]] (when (= "language" (:k x)) (or (:id y) (:body y))))
                   (partition 2 1 ts))]
    (when (and name schema (or (#{"view" "table"} kind)
                               (and routine? (or (nil? lang) (#{"sql" "plpgsql"} lang)))))
      {:ns schema :ops [{:name name :start (:start (first ts))}]
       :refs (references (rest header) routine?)})))

(def ^:private queries #{"select" "insert" "update" "delete" "merge"})

(defn- query-kind [ts]
  (loop [[t & more] ts depth 0]
    (when t
      (case (:k t)
        "(" (recur more (inc depth))
        ")" (recur more (dec depth))
        (cond
          (pos? depth) (recur more depth)
          (queries (:k t)) (:k t)
          (#{"table" "values"} (:k t)) "select"
          :else (recur more depth))))))

(defn- read-statement [index ts fallback]
  (let [kind (:k (first ts))]
    (if (= "create" kind)
      (named-unit ts)
      (when-let [label (cond
                         (= "do" kind) "do"
                         (queries kind) kind
                         (#{"with" "values" "table"} kind) (query-kind ts))]
        {:ns fallback
         :ops [{:name (str (str/upper-case label) "#" (inc index))
                :start (:start (first ts))}]
         :refs (references ts (= "do" kind))}))))

(defn read-units [text fallback]
  (->> (tokens text)
       (partition-by #(= ";" (:k %)))
       (remove #(= ";" (:k (first %))))
       (keep-indexed #(read-statement %1 %2 fallback))))
