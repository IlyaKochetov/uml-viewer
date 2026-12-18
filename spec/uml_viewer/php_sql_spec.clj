(ns uml-viewer.php-sql-spec
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [speclj.core :refer :all]
            [uml-viewer.application.detail :as detail]
            [uml-viewer.application.ir-generator :as gen]
            [uml-viewer.application.overlay :as overlay]
            [uml-viewer.graph :as graph]
            [uml-viewer.main.ir-generator]
            [uml-viewer.php-language.source-php]
            [uml-viewer.source :as source]
            [uml-viewer.sql-language.source-sql]))

(defn- project []
  (io/file (System/getProperty "java.io.tmpdir") (str "uml-php-sql-" (System/nanoTime))))

(defn- write-file [root path text]
  (let [file (io/file root path)]
    (io/make-parents file)
    (spit file text)
    (.getCanonicalPath file)))

(defn- indexed [g] (into {} (map (juxt :id identity) (:classes g))))

(defn- lookup-op [c name]
  (source/member-source (detail/member-ident (assoc c :class c) name)))

(describe "PHP and Drupal"
  (it "preserves fully qualified names, aliases, relationships and visibility"
    (let [root (project)
          path (write-file root "Demo.php"
                 (str "<?php namespace Drupal\\demo;\n"
                      "use App\\{Base as ParentClass, Logger};\n"
                      "interface Api { function run(); }\n"
                      "trait Tools { function run() {} }\n"
                      "#[Foo(Handler::class)] final class Demo extends ParentClass implements Api {\n"
                      " use Tools; // function fake() {}\n"
                      " private function &run(Logger $log) { return 'function nope() {}'; }\n"
                      "}\n"))
          g (graph/scan-project :php root {:prefix "Drupal"})
          c ((indexed g) :demo.Demo)]
      (should= "Drupal\\demo\\Demo" (:ns c))
      (should= :interface (:stereotype ((indexed g) :demo.Api)))
      (should= ["run"] (map :name (:ops c)))
      (should (:private (first (:ops c))))
      (should= #{[:App.Base :inheritance] [:demo.Api :implements]
                 [:demo.Tools :dependency] [:App.Logger :dependency]}
               (set (map (juxt :to :kind) (:edges g))))
      (should= {:line 7 :file path} (select-keys (lookup-op c "run") [:line :file]))
      (should-be-nil (lookup-op c "fake"))))

  (it "groups global Drupal hooks by relative path, retaining each source file"
    (let [root (project)]
      (doseq [ext ["module" "install" "theme" "profile" "engine" "inc" "php"]]
        (write-file root (str "custom/demo." ext)
                    (str "<?php\nfunction demo_" ext "() { return true; }")))
      (doseq [path ["vendor/Foo.php" "custom/tests/a.module" "custom/FooTest.php"]]
        (write-file root path "<?php function excluded() {}"))
      (let [classes (:classes (graph/scan-project :php root))
            c (first classes)]
        (should= ["custom.demo"] (map :ns classes))
        (should= 7 (count (:ops c)))
        (should= 2 (:line (lookup-op c "demo_install")))
        (should= (.getCanonicalPath (io/file root "custom/demo.module"))
                 (:file (lookup-op c "demo_module"))))))

  (it "keeps bracketed namespaces separate and ignores heredocs"
    (let [root (project)]
      (write-file root "x.php"
                  "<?php namespace A { function a() { return <<<TEXT\n} function bad() {}\nTEXT;\n} }\nnamespace B { enum Flag { function ok() {} } }")
      (let [g (graph/scan-project :php root)]
        (should= [:A :B.Flag] (map :id (:classes g)))
        (should= ["a" "ok"] (mapcat #(map :name (:ops %)) (:classes g)))))))

(describe "PostgreSQL"
  (it "groups by schema across files and resolves declarations inside the right file"
    (let [root (project)
          _ (write-file root "a.sql" "CREATE TABLE data.t(id int); CREATE VIEW app.v AS SELECT * FROM data.t;")
          path (write-file root "b.psql"
                 (str "-- CREATE VIEW bad.fake AS SELECT 1;\n"
                      "CREATE OR REPLACE FUNCTION app.test() RETURNS int AS $fn$\n"
                      "BEGIN RAISE NOTICE 'from fake.t;'; RETURN data.count_rows(); END;\n"
                      "$fn$ LANGUAGE plpgsql;\n"
                      "CREATE PROCEDURE app.reset() LANGUAGE sql AS $$ DELETE FROM data.t $$;"))
          _ (write-file root "c.pgsql" "CREATE MATERIALIZED VIEW \"Sales\".\"Daily\" AS SELECT * FROM app.v;")
          g (graph/scan-project :psql root)
          c ((indexed g) :app)]
      (should= #{:data :app :Sales} (set (keys (indexed g))))
      (should= ["v" "test" "reset"] (map :name (:ops c)))
      (should= ["Daily"] (map :name (:ops ((indexed g) :Sales))))
      (should= #{[:app :data] [:Sales :app]} (set (map (juxt :from :to) (:edges g))))
      (should= path (:file (lookup-op c "test")))
      (should= 5 (:line (lookup-op c "reset")))
      (should= 1 (:line (lookup-op c "v")))))

  (it "preserves statement numbers and skips comments, quoted text and psql commands"
    (let [root (project)]
      (write-file root "db/report.psql"
                  (str "\\set ON_ERROR_STOP on\nBEGIN;\n"
                       "/* comment /* ; */ */ DO $$ BEGIN PERFORM 1; END $$;\n"
                       "WITH q AS (SELECT ';') SELECT * FROM q; COMMIT;"))
      (let [c ((indexed (graph/scan-project :postgresql root)) :db.report)]
        (should= ["DO#2" "SELECT#3"] (map :name (:ops c)))
        (should= 4 (:line (lookup-op c "SELECT#3"))))))

  (it "round-trips mixed sources and joins metrics by exact namespace and operation"
    (let [root (project)
          _ (write-file root "Demo.php" "<?php namespace App; class Demo { function test() {} }")
          _ (write-file root "f.sql" "CREATE FUNCTION test() RETURNS int LANGUAGE sql AS $$SELECT 1$$;")
          policy {:prefix "App" :sources [{:lang :php :root (str root)}
                                          {:lang :sql :root (str root)}]}
          raw (edn/read-string (gen/emit (gen/document nil policy)))
          metrics {:crap {"App\\Demo" [{:name "test" :coverage 90 :complexity 2 :crap 2.1}]
                          "public" [{:name "test" :coverage nil :complexity 3 :crap nil}]}
                   :mutate {"public" {:forms [{:id "defn/test" :killed 2 :survived 1}]}}}
          by-id (indexed (overlay/apply-metrics raw metrics))]
      (should= 0.9 (:coverage (by-id :Demo)))
      (should= 3 (:cc (by-id :public)))
      (should-be-nil (:crap (by-id :public)))
      (should= 2 (:killed (by-id :public)))
      (should= 1 (:line (lookup-op (by-id :Demo) "test")))
      (should= 1 (:line (lookup-op (by-id :public) "test"))))))
