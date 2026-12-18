(ns uml-viewer.graph.files
  "File-backed graphs where a metric namespace can span multiple files."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [uml-viewer.graph :as graph])
  (:import [java.nio.file Files]))

(def ^:private ignored
  #{".git" ".svn" ".hg" ".metrics" ".venv" "node_modules" "vendor" "build"
    ".uml-viewer" "out" "dist" "target" "coverage" "test" "tests" "testdata" "spec" "specs" "__tests__"})

(defn- sources [root accept?]
  (->> (tree-seq #(.isDirectory %)
                 #(remove (fn [f] (or (Files/isSymbolicLink (.toPath f))
                                     (ignored (str/lower-case (.getName f)))))
                          (.listFiles %))
                 root)
       (filter #(and (.isFile %) (accept? (.getName %))))
       (sort-by str)))

(defn- project-root [root]
  (let [base (if (.isFile root) (.getParentFile root) root)]
    (or (some #(when (.isDirectory (io/file % ".metrics")) %)
              (take-while some? (iterate #(.getParentFile %) base)))
        base)))

(defn- file-ns [root file path]
  ;; Crapper uses the path relative to the project, including the source root.
  (let [relative (if (.isAbsolute (io/file path))
                   (str (.relativize (.toPath root) (.toPath file)))
                   path)]
    (-> relative (str/replace #"\.[^.]+$" "") (str/replace #"[/\\]" "."))))

(defn- read-file [root read-units file]
  (let [path (graph/relative-path file)
        fallback (file-ns root file path)
        member (fn [op] (-> op (dissoc :start) (assoc :file path :text (:name op))))]
    (for [unit (read-units (slurp file :encoding "UTF-8") fallback)]
      (-> unit
          (assoc :file path)
          (update :ops #(mapv member %))))))

(defn- node [lang id units]
  (let [{:keys [ns file stereotype]} (first units)]
    (cond-> {:id id :ns ns :lang lang :name (graph/module-name id)
             :file file :ops (vec (mapcat :ops units))}
      stereotype (assoc :stereotype stereotype))))

(defn scan-tree [root opts lang accept? read-units]
  (let [root (.getCanonicalFile (io/file root))
        files (sources root accept?)
        units (mapcat (partial read-file (project-root root) read-units) files)
        groups (group-by :ns units)
        ;; Only ids use dots. Keep PHP backslashes and SQL schema names in :ns.
        id-for #(graph/id-of (-> % (str/replace "\\" ".")
                                  (str/replace #"[^\p{L}\p{N}_.-]" "-"))
                             (:prefix opts))
        names (sort (keys groups))
        classes (mapv #(node lang (id-for %) (groups %)) names)
        edges (for [{:keys [ns refs]} units
                    [target kind] refs
                    :when (and (seq target) (not= target ns))]
                {:from (id-for ns) :to (id-for target) :kind kind})
        local (set (map :id classes))
        foreign (->> edges (map :to) distinct (remove local) (map graph/foreign-class))]
    {:classes (into classes foreign) :edges (vec (distinct edges))}))
