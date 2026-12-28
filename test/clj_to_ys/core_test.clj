(ns clj-to-ys.core-test
  "Golden tests. Expected outputs follow the translations documented in the
  official YS 'From Clojure to YS' tutorial and cheat sheet."
  (:require [clojure.test :refer [deftest is testing]]
            [clj-to-ys.core :as c]))

(deftest hello-world
  (is (= "!ys-0\nsay: 'Hello, World!'\n"
         (c/translate "(println \"Hello, World!\")"))))

(deftest let-becomes-assignments
  (is (= "!ys-0\nx =: 1\ny =: x.inc()\nsay: y\n"
         (c/translate "(let [x 1 y (inc x)] (println y))"))))

(deftest defn-single-arity
  (is (= "!ys-0\ndefn greet(name):\n  say: \"Hello, $name!\"\n"
         (c/translate "(defn greet [name] (println (str \"Hello, \" name \"!\")))"))))

(deftest defn-default-arg
  (is (= "!ys-0\ndefn hello(name='World'):\n  say: \"Hello, $name!\"\n"
         (c/translate "(defn hello ([] (hello \"World\")) ([name] (println (str \"Hello, \" name \"!\"))))"))))

(deftest def-becomes-assignment
  (is (= "!ys-0\nanswer =: 42\n"
         (c/translate "(def answer 42)"))))

(deftest if-then-else
  (is (= "!ys-0\nif a > 10:\n  say: 'BIG'\n  say: 'small'\n"
         (c/translate "(if (> a 10) (println \"BIG\") (println \"small\"))"))))

(deftest when-no-else
  (is (= "!ys-0\nwhen (empty? a):\n  say: 'empty'\n"
         (c/translate "(when (empty? a) (println \"empty\"))"))))

(deftest cond-pairs
  (is (= "!ys-0\ncond:\n  a < 5: 'S'\n  a < 10: 'M'\n  else: 'L'\n"
         (c/translate "(cond (< a 5) \"S\" (< a 10) \"M\" :else \"L\")"))))

(deftest doseq-becomes-each
  (is (= "!ys-0\neach x (fizzbuzz 1 100):\n  say: x\n"
         (c/translate "(doseq [x (fizzbuzz 1 100)] (println x))"))))

(deftest call-pair-with-args
  (is (= "!ys-0\ngreet: 'Bob'\n"
         (c/translate "(greet \"Bob\")"))))

(deftest zero-arg-call-pair
  (is (= "!ys-0\nhello:\n"
         (c/translate "(hello)"))))

(deftest call-pair-for-unknown-fn
  ;; per the tutorial, any call with a symbolic head becomes a mapping pair
  (is (= "!ys-0\nweird: 1\n" (c/translate "(weird 1)"))))

(deftest non-symbolic-head-falls-back-to-arrow
  ;; parens are safe YAML plain scalars; only true indicators need `+`
  (is (= "!ys-0\n=>: ((f 1) 2)\n" (c/translate "((f 1) 2)"))))

(deftest fizzbuzz-golden
  (let [clj "(defn fizzbuzz [start finish]
  (map (fn [n]
         (cond
           (zero? (mod n 15)) \"FizzBuzz\"
           (zero? (mod n 3)) \"Fizz\"
           (zero? (mod n 5)) \"Buzz\"
           :else n))
       (range start finish)))

(doseq [x (fizzbuzz 1 101)]
  (println x))"
        ys "!ys-0
defn fizzbuzz(start finish):
  map _ (range start finish):
    fn(n):
      cond:
        (zero? (mod n 15)): 'FizzBuzz'
        (zero? (mod n 3)): 'Fizz'
        (zero? (mod n 5)): 'Buzz'
        else: n
each x (fizzbuzz 1 101):
  say: x
"]
    (is (= ys (c/translate clj)))))

(defn- line [clj] (subs (c/translate clj) 6))

(deftest every-argument-is-kept
  (is (= "say: +'a' b\n" (line "(println \"a\" b)")))
  (is (= "print: +'a' b\n" (line "(print \"a\" b)")))
  (is (= "print:\n" (line "(print)")))
  (testing "and the call is escaped once"
    (is (= "f: +[1 2] {:a 1}\n" (line "(f [1 2] {:a 1})")))))

(deftest characters-and-sets-are-written-as-ys-does
  (is (= "=>: \\\\a\n" (line "\\a")))
  (is (= "f: \\\\space \\{1 2}\n" (line "(f \\space #{1 2})"))))

(deftest an-if-without-an-else-is-a-when
  (is (= "when c:\n  f: x\n" (line "(if c (f x))"))))

(deftest a-lone-string-needs-no-escape
  (is (= "=>: 'a: b # c'\n" (line "\"a: b # c\""))))

(deftest what-has-no-translation-is-refused
  (doseq [clj ["(def x)" "(def x \"doc\" 1)"
               "(defn f)" "(defn f \"doc\" [x] x)" "(defn f [{:keys [a]}] a)"
               "(let [[a b] xs] a)" "(fn g [x] x)" "(fn [[a b]] a)"
               "(doseq [x xs y ys] (f x y))" "(doseq [x xs :when (odd? x)] (f x))"
               "(map (fn [n] n) xs ys)" "(map (fn [n] n))"
               "(cond a 1 b)" "(if c)" "(if a b c d)"]]
    (is (thrown-with-msg? Exception #"Can't translate" (c/translate clj)) clj)))

(deftest equality-and-nested-comparisons
  (is (= "f: a == b\n" (line "(f (= a b))")))
  (is (= "f: (a > b) c\n" (line "(f (> a b) c)")))
  (is (= "=>: a != b\n" (line "(not= a b)")))
  (is (= "=>: a > b\n" (line "(> a b)")) "> can't start a YAML key"))

(deftest an-operator-passed-as-a-function-goes-by-name
  (is (= "reduce: add xs\n" (line "(reduce + xs)")))
  (is (= "f: (quote (+ 1 2))\n" (line "(f '(+ 1 2))")))
  (is (thrown-with-msg? Exception #"Can't translate a quoted operator" (c/translate "(f '+)"))))

(deftest an-interpolated-name-ends-where-it-should
  (is (= "f: \"${x}abc\"\n" (line "(f (str x \"abc\"))")))
  (is (= "f: (str '' x)\n" (line "(f (str \"\" x))")) "\"$x\" is x, not a string")
  (is (= "f: +\"$x costs \\$5\"\n" (line "(f (str x \" costs $5\"))"))))

(deftest a-range-stops-before-its-end
  (is (= "f: (1 .. 4)\n" (line "(f (range 1 5))")))
  (testing ".. includes its end, so an end that isn't known here keeps range"
    (is (= "f: (range 1 n)\n" (line "(f (range 1 n))")))
    (is (= "f: (range 1 (count xs))\n" (line "(f (range 1 (count xs)))")))
    (is (= "f: (range a 5)\n" (line "(f (range a 5))")))
    (is (= "f: (range 0 2.5)\n" (line "(f (range 0 2.5))"))))
  (testing ".. counts down where range is empty"
    (is (= "f: (range 5 0)\n" (line "(f (range 5 0))")))
    (is (= "f: (range 1 1)\n" (line "(f (range 1 1))"))))
  (testing "ys makes an empty vec of (3 .. 3)"
    (is (= "f: (range 3 4)\n" (line "(f (range 3 4))")))))

(deftest an-if-with-a-longer-branch-names-both
  (is (= "if c:\n  then:\n    y =: 1\n    f: y\n  else:\n    g: x\n"
         (line "(if c (let [y 1] (f y)) (g x))")))
  (is (= "if c:\n  when d:\n    f: x\n  g: x\n" (line "(if c (when d (f x)) (g x))"))))

(deftest a-let-that-would-change-a-later-statement-is-refused
  (doseq [clj ["(defn f [x] (let [x 9] (g x)) (h x))"
               "(defn f [x] (let [y 1] (let [x 9] (g x))) (h x))"
               "(def x 1) (let [x 2] (g x)) (h x)"
               "(when a (let [x 2] (g x)) (h x))"
               "(def x 1) (defn f [] x) (let [x 2] (g (f)))"
               "(let [y 1] (defn f [] y)) (let [y 2] (g (f)))"
               "(let [x 1] (g x)) (let [y x] (h y))"]]
    (is (thrown-with-msg? Exception #"Can't translate a let whose" (c/translate clj)) clj))
  (doseq [clj ["(defn f [x] (let [y 9] (g y)) (h x))"
               "(defn f [x] (g x) (let [x 9] (h x)))"
               "(let [y 1] (g y)) (let [y 2] (h y))"
               "(let [x 1] (g x)) (defn f [x] (h x))"
               "(let [x 1 x (inc x)] (g x))"
               "(defn f [x] (if x (let [x 1] (g x)) (h x)) (k x))"]]
    (is (string? (c/translate clj)) clj)))
