(ns uml-viewer.php-language.source-php
  (:require [uml-viewer.php-language.read-php :as php]
            [uml-viewer.source :as source]))

(def impl (source/indexed-source php/read-units))
(source/register! :php impl)
