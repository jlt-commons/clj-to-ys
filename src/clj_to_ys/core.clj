(ns clj-to-ys.core
  "Translate Clojure source to YS (YAMLScript).

  Follows the translation patterns documented in the official YS
  'From Clojure to YS' tutorial and cheat sheet: top level forms become
  mapping pairs, defn uses paren args, let becomes assignments, doseq
  becomes each, range becomes the inclusive .. operator.

  statement-lines returns lines whose own head is at relative column 0 and
  whose nested lines carry relative indentation; callers prefix every line
  with their own indent, so nesting composes.

  Known semantic divergences (documented, mechanical translation):
  * (range a b) -> (a .. b); .. is inclusive so a numeric literal end is
    decremented to compensate; symbol ends are left as-is.
  * str with string parts is folded into an interpolated string."
  (:require [clj-to-ys.grammar :as g]
            [clj-to-ys.render :as r]
            [clojure.string :as str]))

(def ^:private comparisons #{">" "<" ">=" "<=" "=" "not="})

(declare expr* statement-lines)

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
               (every? #(or (= :str (first %))
                            (and (= :sym (first %))
                                 (re-matches #"[a-zA-Z][a-zA-Z0-9]*(-[a-zA-Z0-9]+)*" (second %))))
                       parts))
      (str "\"" (str/join (map inside (partition 2 1 [nil] parts))) "\""))))

(defn- num-dec [text]
  (try (str (dec (Long/parseLong text)))
       (catch Exception _ text)))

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

        (and (= "range" head) (= 2 (count args)))
        (let [end (second args)
              hi (if (= :num (first end)) (num-dec (second end)) (expr*-raw end))]
          (str "(" (expr*-raw (first args)) " .. " hi ")"))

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
            (mapcat #(prefix2 (statement-lines %)) (rest tail)))

      ;; zero-arg arity calling self with one constant + normal arity
      ;; -> default argument sugar (single-arg main arity)
      (and (= 2 (count tail))
           (default-arity? name-text (first tail))
           (= 1 (count (first (parse-arity (second tail))))))
      (let [[args body] (parse-arity (second tail))
            zero-call (first (second (parse-arity (first tail))))
            default-text (expr*-raw (first (args-of zero-call)))]
        (into [(str "defn " name-text "(" (second (first args)) "=" default-text "):")]
              (mapcat #(prefix2 (statement-lines %)) body)))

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
          (mapcat statement-lines body))))

(defn- if-lines [form]
  (when-not (= 3 (count (args-of form)))
    (r/unsupported! "an if without two branches" form))
  (into [(str "if " (expr* (nth form 2)) ":")]
        (concat (prefix2 (statement-lines (nth form 3)))
                (prefix2 (statement-lines (nth form 4))))))

(defn- when-lines [form]
  (into [(str "when " (expr* (nth form 2)) ":")]
        (mapcat #(prefix2 (statement-lines %)) (drop 3 form))))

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
          (mapcat #(prefix2 (statement-lines %)) body))))

(defn- fn-lines [form]
  (when-not (and (seq (args-of form)) (strip-vec (nth form 2)))
    (r/unsupported! "a fn with a name or several arities" form))
  (into [(str "fn" (fn-args-text (strip-vec (nth form 2))) ":")]
        (mapcat #(prefix2 (statement-lines %)) (drop 3 form))))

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

(defn translate
  "Translate Clojure source text to a YS program string."
  [source]
  (let [forms (g/parse-forms source)
        lines (mapcat statement-lines forms)]
    (str (str/join "\n" (into ["!ys-0"] lines)) "\n")))
