(ns uml-viewer.sql-language.source-sql
  (:require [uml-viewer.sql-language.read-sql :as sql]
            [uml-viewer.source :as source]))

(def impl (source/indexed-source sql/read-units))
(doseq [lang [:sql :psql :postgresql]] (source/register! lang impl))
