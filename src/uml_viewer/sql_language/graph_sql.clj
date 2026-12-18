(ns uml-viewer.sql-language.graph-sql
  (:require [uml-viewer.graph :as graph]
            [uml-viewer.graph.files :as files]
            [uml-viewer.sql-language.read-sql :as sql]))

(def impl
  (reify graph/LanguageGraph
    (scan [_ root opts]
      (files/scan-tree root opts :sql #(re-find #"\.(sql|psql|pgsql)$" %) sql/read-units))))

(doseq [lang [:sql :psql :postgresql]] (graph/register! lang impl))
