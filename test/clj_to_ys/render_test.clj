(ns clj-to-ys.render-test
  (:require [clojure.test :refer [deftest is testing]]
            [clj-to-ys.render :as r]))

(deftest scalars
  (is (= "println" (r/expr [:sym "println"])))
  (is (= "42" (r/expr [:num "42"])))
  (is (= "-7" (r/expr [:num "-7"])))
  (is (= "3.14" (r/expr [:num "3.14"])))
  (is (= "true" (r/expr [:bool "true"])))
  (is (= "nil" (r/expr [:nil "nil"])))
  (is (= ":foo" (r/expr [:kw ":foo"])))
  (is (= "(keyword 'foo/bar')" (r/expr [:kw ":foo/bar"])))
  (is (thrown-with-msg? Exception #"Can't translate" (r/expr [:kw "::foo"]))))

(deftest strings-prefer-single-quotes
  (is (= "'Hello, World!'" (r/expr [:str "Hello, World!"])))
  (is (= "+\"a\\nb\"" (r/expr [:str "a\\nb"])))
  (is (= "\"it's\"" (r/expr [:str "it's"]))))

(deftest plain-scalar-escaping
  ;; code mode forbids flow collections / YAML indicators as plain scalars
  (is (= "(f 1)" (r/expr [:list [:sym "f"] [:num "1"]]))) ; ( is safe in YAML
  (is (= "+[1 2]" (r/expr [:vec [:num "1"] [:num "2"]])))
  (is (= "+{:a 1}" (r/expr [:map [:kw ":a"] [:num "1"]])))
  (is (= "\\{1}" (r/expr [:set [:num "1"]])))
  (is (= "/a\\db/" (r/expr [:regex "a\\db"]))))

(deftest reader-shorthand-reconstruction
  (is (= "(quote [1])" (r/expr [:list [:sym "quote"] [:vec [:num "1"]]])))
  (is (= "(deref a)" (r/expr [:deref [:sym "a"]])))
  (doseq [tag [:syntax-quote :unquote :unquote-splicing]]
    (is (thrown-with-msg? Exception #"Can't translate" (r/expr [tag [:sym "x"]])))))

;; Each expectation is what ys 0.3.9 compiles back to the same Clojure.
(deftest strings-survive-yaml-and-ys
  (is (= "'a: b # c'" (r/expr [:str "a: b # c"])) "alone, quotes are enough")
  (is (= "\"a:\\ b \\# c\"" (r/raw [:str "a: b # c"])) "beside other arguments they aren't")
  (is (= "+\"it's \\$x\"" (r/expr [:str "it's $x"])))
  (is (= "'é'" (r/expr [:str "\\u00e9"])))
  (is (= "'a\\d'" (r/expr [:str "a\\\\d"])))
  (is (= "/a\\/b/" (r/expr [:regex "a/b"]))))

(deftest names-and-numbers-in-ys-spelling
  (is (= "clojure::string/join" (r/expr [:sym "clojure.string/join"])))
  (is (= "(char 58)" (r/expr [:char ":"])))
  (is (= "1.0e5" (r/expr [:num "1e5"])))
  (is (= "15" (r/expr [:num "017"])))
  (doseq [text ["*out*" "->" "x'" "a_b" ".foo" "Foo."]]
    (is (thrown-with-msg? Exception #"Can't translate" (r/expr [:sym text])) text))
  (is (= "mul" (r/expr [:sym "*"])) "a bare * would be read as an operator"))

(deftest a-string-ys-would-change-is-refused
  (doseq [text ["it's a \\\\ b" ": #" ": \\\\ "]]
    (is (thrown-with-msg? Exception #"Can't translate a string that ys would change"
                          (r/raw [:str text])) text))
  (is (= "'a\\ b'" (r/raw [:str "a\\\\ b"]))))
