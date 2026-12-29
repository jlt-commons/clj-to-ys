(ns clj-to-ys.core
  "Translate Clojure source to YS (YAMLScript).

  Follows the translation patterns documented in the official YS
  'From Clojure to YS' tutorial and cheat sheet: top level forms become
  mapping pairs, defn uses paren args, let becomes assignments, doseq
  becomes each, a range up from one whole number to another becomes the
  inclusive .. operator.

  statement-lines returns lines whose own head is at relative column 0 and
  whose nested lines carry relative indentation; callers prefix every line
  with their own indent, so nesting composes.

  Known semantic divergences (documented, mechanical translation):
  * let becomes flat assignments, so its names stay set for the statements
    after it. A let where that would change a later statement is refused.
  * str with string parts is folded into an interpolated string."
  (:require [clj-to-ys.grammar :as g]
            [clj-to-ys.render :as r]
            [clojure.string :as str]))

(def ^:private comparisons #{">" "<" ">=" "<=" "=" "not="})

(declare expr* statement-lines body-lines)

;;; ---------------------------------------------------------------- helpers

(defn- list? [form] (= :list (first form)))
(defn- sym? [form] (= :sym (first form)))

(defn- args-of
  "Children of a list form after the head: [:list h a1 a2] -> (a1 a2)."
  [form] (drop 2 form))

(defn- head-of
  "Symbol text of a list form's head, else nil."
  [form]
  (when (list? form)
    (let [h (second form)]
      (when (sym? h) (second h)))))

(defn- name-text-of
  "Text of a symbol that names or binds something in form."
  [target form]
  (if (and target (sym? target))
    (if (= "&" (second target)) "&" (r/sym (second target)))
    (r/unsupported! "a binding that isn't a plain symbol" form)))

(defn- strip-vec [form]
  (when (= :vec (first form)) (vec (rest form))))

(defn- fn-args-text
  "Render a defn/fn args vector: [a b] -> (a b), [& xs] -> (*xs)."
  [args]
  (let [args (or args (r/unsupported! "a function without an argument vector" [:vec]))
        parts (reduce (fn [acc arg]
                        (let [text (name-text-of arg (into [:vec] args))]
                          (cond
                            (= "&" text)        (conj acc :var)
                            (= :var (peek acc)) (conj (pop acc) (str "*" text))
                            :else               (conj acc text))))
                      [] args)]
    (str "(" (str/join " " (remove #{:var} parts)) ")")))

;;; ------------------------------------------------------------ expressions

(defn- comparison? [form]
  (and (list? form)
       (= 4 (count form))
       (sym? (second form))
       (comparisons (second (second form)))))

(defn- str-parts->interpolation
  "(str \"a\" name \"!\") -> \"a$name!\" when parts are strings and plain
  symbols and at least one string is present.  Returns nil otherwise."
  [form]
  (let [parts (args-of form)
        inside (fn [[part following]]
                 (if (= :sym (first part))
                   (let [next-text (when (= :str (first following))
                                     (r/string-value (second following)))]
                     ;; ${x} where what follows would read as more of the name
                     (if (re-find #"^(-?[a-zA-Z0-9]|[(\[{.])" (or next-text ""))
                       (str "${" (second part) "}")
                       (str "$" (second part))))
                   (r/interpolable (r/string-value (second part)))))]
    (when (and (some #(= :str (first %)) parts)
               (some #(= :sym (first %)) parts)
               ;; ys reads "$x" as x itself, which need not be a string.
               (next (remove #(= "" (second %)) parts))
               (every? #(or (= :str (first %))
                            (and (= :sym (first %))
                                 (re-matches #"[a-zA-Z][a-zA-Z0-9]*(-[a-zA-Z0-9]+)*" (second %))))
                       parts))
      (str "\"" (str/join (map inside (partition 2 1 [nil] parts))) "\""))))

(defn- whole-number
  "The value of a plain decimal integer literal, else nil."
  [form]
  (when (and (= :num (first form)) (re-matches #"-?(0|[1-9][0-9]*)" (second form)))
    (parse-long (second form))))

(declare expr*-raw)

(defn- infix [form]
  (str/join " " [(expr*-raw (nth form 2))
                 (let [op (second (second form))] (if (= "not=" op) "!=" (r/head op)))
                 (expr*-raw (nth form 3))]))

(defn- expr*-raw
  "Unescaped expression text with YS operator idioms."
  [form]
  (if (not (list? form))
    (r/raw form)
    (let [head (head-of form)
          args (args-of form)
          one-name? (and (= 1 (count args)) (sym? (first args))
                         (re-matches #"[a-zA-Z0-9-]+" (second (first args))))]
      (cond
        (= "quote" head)
        (binding [r/*quoted?* true] (r/raw form))

        (comparison? form)
        (str "(" (infix form) ")")

        (and (= "inc" head) one-name?)
        (str (expr*-raw (first args)) ".inc()")

        (and (= "dec" head) one-name?)
        (str (expr*-raw (first args)) ".dec()")

        ;; .. includes its end and counts down when that is below the start, and
        ;; ys 0.3.9 makes an empty vec of (3 .. 3), so it only stands in for a
        ;; range known here to have two numbers or more.
        (and (= "range" head) (= 2 (count args)) (every? whole-number args)
             (< (inc (whole-number (first args))) (whole-number (second args))))
        (str "(" (whole-number (first args)) " .. " (dec (whole-number (second args))) ")")

        (and (= "str" head) (str-parts->interpolation form))
        (str-parts->interpolation form)

        :else
        (str "(" (str/join " " (concat (if head [(r/head head)] (map expr*-raw (take 1 (rest form))))
                                       (map expr*-raw args))) ")")))))

(defn expr*
  "Extended expression rendering: a YAML-safe scalar with YS operator
  idioms (infix comparisons, .inc()/.dec(), inclusive .. range, str
  interpolation)."
  [form]
  (cond
    (= :str (first form)) (r/expr form)
    (comparison? form) (r/escape-plain (infix form))
    :else (r/escape-plain (expr*-raw form))))

;;; ------------------------------------------------------------- statements

(defn- prefix2 [lines] (map #(str "  " %) lines))

(defn- pair-line
  "f args... -> \"f: arg1 arg2\" (bare key for zero args)."
  [head args]
  (cond
    (empty? args) (str head ":")
    (next args) ;; Escaped once as a whole, since YS strips one + from the front.
    (str head ": " (r/escape-plain (str/join " " (map expr*-raw args))))
    :else (str head ": " (expr* (first args)))))

(defn- parse-arity
  "arity form [:list [:vec ...] body...] -> [args-seq body-seq]."
  [form]
  [(strip-vec (second form)) (drop 2 form)])

(defn- default-arity?
  "True for an arity like ([] (f \"default\")) that calls its own fn with
  a single constant argument -- YS default-arg sugar source."
  [name-text form]
  (let [[args body] (parse-arity form)
        call (first body)]
    (and (vector? args)
         (empty? args)
         (= 1 (count body))
         (= name-text (head-of call))
         (= 1 (count (args-of call))))))

(defn- defn-lines [form]
  (let [name-text (name-text-of (first (args-of form)) form)
        tail (drop 3 form)   ; single arity: args vec + body; multi: arity lists
        first-args (when (seq tail) (strip-vec (first tail)))]
    (cond
      (not (or first-args
               (and (seq tail)
                    (every? #(and (list? %) (second %) (strip-vec (second %))) tail))))
      (r/unsupported! "a defn with anything but arguments and bodies" form)

      ;; single arity: args vector follows the name directly
      first-args
      (into [(str "defn " name-text (fn-args-text first-args) ":")]
            (prefix2 (body-lines (rest tail))))

      ;; zero-arg arity calling self with one constant + normal arity
      ;; -> default argument sugar (single-arg main arity)
      (and (= 2 (count tail))
           (default-arity? name-text (first tail))
           (= 1 (count (first (parse-arity (second tail))))))
      (let [[args body] (parse-arity (second tail))
            zero-call (first (second (parse-arity (first tail))))
            default-text (expr*-raw (first (args-of zero-call)))]
        (into [(str "defn " name-text "(" (second (first args)) "=" default-text "):")]
              (prefix2 (body-lines body))))

      ;; multi arity: one (args): body pair per arity
      :else
      (into [(str "defn " name-text ":")]
            (map (fn [arity]
                   (let [[args body] (parse-arity arity)]
                     (str "  " (fn-args-text args) ": "
                          (str/join " " (map expr* body)))))
                 tail)))))

(defn- let-lines [form]
  (let [bindings (partition 2 (strip-vec (nth form 2)))
        body (drop 3 form)]
    (into (mapv (fn [binding]
                  (str (name-text-of (first binding) form) " =: " (expr* (second binding))))
                bindings)
          (body-lines body))))

(defn- if-lines [form]
  (when-not (= 3 (count (args-of form)))
    (r/unsupported! "an if without two branches" form))
  (let [then (statement-lines (nth form 3))
        else (statement-lines (nth form 4))
        one? (fn [lines] (= 1 (count (remove #(str/starts-with? % " ") lines))))]
    (into [(str "if " (expr* (nth form 2)) ":")]
          (if (and (one? then) (one? else))
            (concat (prefix2 then) (prefix2 else))
            (prefix2 (concat ["then:"] (prefix2 then) ["else:"] (prefix2 else)))))))

(defn- when-lines [form]
  (into [(str "when " (expr* (nth form 2)) ":")]
        (prefix2 (body-lines (drop 3 form)))))

(defn- cond-lines [form]
  (when (odd? (count (args-of form)))
    (r/unsupported! "a cond with a test and no value" form))
  (into ["cond:"]
        (map (fn [clause]
               (let [test (first clause)
                     val (second clause)
                     test-text (if (and (= :kw (first test)) (= ":else" (second test)))
                                 "else"
                                 (expr* test))]
                 (str "  " test-text ": " (expr* val))))
             (partition 2 (drop 2 form)))))

(defn- doseq-lines [form]
  (let [binding-children (strip-vec (nth form 2))
        bound (first binding-children)
        coll (second binding-children)
        body (drop 3 form)]
    (when-not (= 2 (count binding-children))
      (r/unsupported! "a doseq with more than one binding" form))
    (into [(str "each " (name-text-of bound form) " " (expr* coll) ":")]
          (prefix2 (body-lines body)))))

(defn- fn-lines [form]
  (when-not (and (seq (args-of form)) (strip-vec (nth form 2)))
    (r/unsupported! "a fn with a name or several arities" form))
  (into [(str "fn" (fn-args-text (strip-vec (nth form 2))) ":")]
        (prefix2 (body-lines (drop 3 form)))))

(defn- map-lines [form]
  (when-not (= 2 (count (args-of form)))
    (r/unsupported! "a map of a fn over anything but one collection" form))
  (into [(str "map _ " (expr* (nth form 3)) ":")]
        (prefix2 (statement-lines (nth form 2)))))

(defn statement-lines
  "Translate one top level (or body) form into YS statement lines."
  [form]
  (if (not (list? form))
    [(str "=>: " (expr* form))]
    (let [head (head-of form)]
      (cond
        (= "def" head)     (if (= 2 (count (args-of form)))
                             [(str (name-text-of (nth form 2) form) " =: " (expr* (nth form 3)))]
                             (r/unsupported! "a def without a value or with a docstring" form))
        (= "defn" head)    (defn-lines form)
        (= "let" head)     (let-lines form)
        ;; Without an else, an if is a when.
        (and (= "if" head) (= 2 (count (args-of form)))) (when-lines form)
        (= "if" head)      (if-lines form)
        (= "when" head)    (when-lines form)
        (= "cond" head)    (cond-lines form)
        (= "doseq" head)   (doseq-lines form)
        (= "fn" head)      (fn-lines form)
        (and (= "map" head) (seq (args-of form)) (= "fn" (head-of (nth form 2))))
        (map-lines form)
        (= "println" head) [(pair-line "say" (args-of form))]
        ;; YS has no pair for these.
        (or (comparisons head) (#{"/" "quote"} head)) [(str "=>: " (expr* form))]
        head               [(pair-line (r/head head) (args-of form))]
        :else              [(str "=>: " (expr* form))]))))

;;; ---------------------------------------------------------------- let scope

(defn- uses?
  "True when form refers to the name from outside form."
  [form target]
  (let [in-bindings? (fn [bindings body]
                       ;; Each value sees the names before it, the body sees all.
                       (loop [[bound value & more :as left] bindings]
                         (cond
                           (empty? left)                  (boolean (some #(uses? % target) body))
                           (and value (uses? value target)) true
                           (= [:sym target] bound)        false
                           (and bound (not (sym? bound)) (uses? bound target)) true
                           :else                          (recur more))))
        in-arity? (fn [args body]
                    (and (not-any? #(uses? % target) args)
                         (boolean (some #(uses? % target) body))))
        head (when (vector? form) (head-of form))]
    (cond
      (not (vector? form)) false
      (sym? form)          (= target (second form))

      (and (#{"let" "loop" "for" "doseq"} head) (strip-vec (nth form 2 nil)))
      (in-bindings? (strip-vec (nth form 2)) (drop 3 form))

      (and (= "fn" head) (strip-vec (nth form 2 nil)))
      (in-arity? (strip-vec (nth form 2)) (drop 3 form))

      (and (= "defn" head) (strip-vec (nth form 3 nil)))
      (or (uses? (nth form 2) target)
          (in-arity? (strip-vec (nth form 3)) (drop 4 form)))

      :else (boolean (some #(uses? % target) (rest form))))))

(defn- leaked-names
  "The names a statement leaves set for the ones after it, in order."
  [form]
  (when (and (= "let" (head-of form)) (strip-vec (nth form 2 nil)))
    (concat (keep #(when (sym? (first %)) (second (first %)))
                  (partition 2 (strip-vec (nth form 2))))
            (mapcat leaked-names (drop 3 form)))))

(defn- refuse-leak! [target form]
  (r/unsupported! (str "a let whose " target " is also used outside it") form))

(defn- body-lines
  "Statement lines of forms that run one after another in the same scope."
  [forms]
  (doseq [[form & later] (take-while seq (iterate rest forms))
          target (leaked-names form)]
    (when (some #(uses? % target) later)
      (refuse-leak! target form)))
  (mapcat statement-lines forms))

(defn- makes-fn? [form]
  (and (vector? form)
       (or (contains? #{"fn" "defn"} (head-of form))
           (boolean (some makes-fn? (rest form))))))

(defn- check-top-level!
  "A top level assignment is a def, so it also reaches functions made before it
  and is seen by functions that kept an earlier value of the same name."
  [forms]
  (doseq [[i form] (map-indexed vector forms)
          target (leaked-names form)]
    (when (some #(uses? % target) (take i forms))
      (refuse-leak! target form)))
  (let [repeated (into #{} (keep (fn [[n c]] (when (< 1 c) n)))
                       (frequencies (mapcat leaked-names forms)))]
    (doseq [form forms]
      (when-let [target (and (makes-fn? form) (some repeated (leaked-names form)))]
        (refuse-leak! target form)))))

(defn translate
  "Translate Clojure source text to a YS program string."
  [source]
  (let [forms (g/parse-forms source)
        _ (check-top-level! forms)
        lines (body-lines forms)]
    (str (str/join "\n" (into ["!ys-0"] lines)) "\n")))
