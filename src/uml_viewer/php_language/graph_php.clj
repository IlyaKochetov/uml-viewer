(ns uml-viewer.php-language.graph-php
  (:require [uml-viewer.graph :as graph]
            [uml-viewer.graph.files :as files]
            [uml-viewer.php-language.read-php :as php]))

(defn- php-file? [name]
  (and (re-find #"\.(php|module|install|theme|inc|profile|engine)$" name)
       (not (re-find #"Tests?\.php$" name))))

(def impl
  (reify graph/LanguageGraph
    (scan [_ root opts]
      (files/scan-tree root opts :php php-file? php/read-units))))

(graph/register! :php impl)
