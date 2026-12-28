(ns clj-to-ys.render
  "Render grammar HIR to YS expression text.

  Forms are flat vectors: [:list c1 c2 ...].  `raw` builds expression text
  without YAML escaping (children stay raw so composites escape once);
  `expr` is the escaped scalar form.  YS code mode allows only YAML plain,
  quoted, and literal scalars, so text that would not re-read as the same
  plain scalar gets a leading `+`, which YS strips on read."
  (:require [clojure.string :as str]))

(declare raw clj)

(defn unsupported!
  "Refuses a form there is no translation for, so that none of it gets lost."
  [what form]
  (throw (ex-info (str "Can't translate " what ": " (clj form)) {:form form})))

;;; ---------------------------------------------------------------- strings

(def ^:private escapes
  {"n" "\n" "t" "\t" "r" "\r" "b" "\b" "f" "\f" "\\" "\\" "\"" "\""})

(defn string-value
  "What a string literal's source text stands for: a\\nb is three characters."
  [text]
  (str/replace text #"\\(u[0-9a-fA-F]{4}|[0-7]{1,3}|[\s\S])"
               (fn [[_ esc]]
                 (cond
                   (re-matches #"u.{4}" esc)  (str (char (Integer/parseInt (subs esc 1) 16)))
                   (re-matches #"[0-7]+" esc) (str (char (Integer/parseInt esc 8)))
                   :else (or (escapes esc)
                             (unsupported! "a string escape" [:str text]))))))

(defn- yaml-safe
  "Keeps YAML from reading a key or a comment inside a quoted token."
  [text]
  (-> text (str/replace ": " ":\\ ") (str/replace " #" " \\#")))

(defn interpolable
  "A string's value as the inside of a double-quoted YS string."
  [value]
  (when (re-find #"[\x00-\x07\x0b\x0e-\x1f\x7f]" value)
    (unsupported! "a control character" [:str (pr-str value)]))
  (-> value
      (str/replace "\\" "\\\\")
      (str/replace "\"" "\\\"")
      (str/replace "$" "\\$")
      (str/replace "\n" "\\n")
      (str/replace "\t" "\\t")
      (str/replace "\r" "\\r")
      (str/replace "\b" "\\b")
      (str/replace "\f" "\\f")
      yaml-safe))

(defn- quoted
  "A string in single quotes where they can hold it, else in double quotes.
  Alone in its scalar it can hold \": \" and \" #\" too."
  [text alone?]
  (let [value (string-value text)]
    (if (or (re-find #"['\x00-\x1f\x7f]" value)
            (and (not alone?) (re-find #": | #" value)))
      ;; ys 0.3.9 drops a \\ before a space or #, and adds one in ":\ \#".
      (if (re-find #"\\[ #]|: #" value)
        (unsupported! "a string that ys would change" [:str text])
        (str "\"" (interpolable value) "\""))
      (str "'" value "'"))))

(defn- regex [text]
  (when (or (= "" text) (re-find #"^\s|\n" text))
    (unsupported! "a regex that is empty, starts with a space or spans lines" [:regex text]))
  (str "/" (yaml-safe (str/replace text #"\\[\s\S]|/" #(case % "/" "\\/" "\\\"" "\"" %))) "/"))

;;; --------------------------------------------------- symbols and the like

(def ^:private word "[a-zA-Z][a-zA-Z0-9]*(?:-[a-zA-Z0-9]+)*")
(def ^:private operators
  "How YS spells an operator at the head of a call."
  {"=" "==" "+" "+" "-" "-" "*" "*" "/" "/" "<" "<" ">" ">" "<=" "<=" ">=" ">="})
(def ^:private operator-names
  "The function to pass, since YS reads (reduce + xs) as an addition."
  {"=" "eq" "not=" "ne" "+" "add" "-" "sub" "*" "mul" "/" "div"
   "<" "lt" ">" "gt" "<=" "le" ">=" "ge"})
(def ^:private symbol-pattern
  (re-pattern (str "(?:" word "(?:\\." word ")*/)?" word "[+?!]?|" word "(?:\\." word ")+")))
(def ^:private keyword-pattern (re-pattern (str ":" word)))

(def ^:dynamic *quoted?*
  "True under a quote, where the name of a function isn't the function."
  false)

(defn sym
  "A symbol's text in YS, which has :: between the parts of a namespace."
  [text]
  (or (when-let [named (operator-names text)]
        (if *quoted?* (unsupported! "a quoted operator" [:sym text]) named))
      (when (= "_" text) text)
      (if (re-matches symbol-pattern text)
        (str/replace text "." "::")
        (unsupported! "a symbol YS can't read" [:sym text]))))

(defn head
  "The text of a symbol being called."
  [text]
  (or (operators text) (sym text)))

(defn- kw [text]
  (cond
    (re-matches keyword-pattern text) text
    (str/starts-with? text "::") (unsupported! "a keyword of the current namespace" [:kw text])
    :else (str "(keyword " (quoted (str/replace (subs text 1) "\\" "\\\\") false) ")")))

(defn- number [text]
  (cond
    (re-matches #"[-+]?\d+[eE].*" text) (str/replace text #"[eE]" ".0e")
    (re-matches #"[-+]?0[0-7]+" text) (str (Long/parseLong text 8)) ; ys 0.3.9 reads 0o17 as 17
    (re-matches #"[-+]?0X.*" text) (str/replace text "X" "x")
    (re-matches #"[-+]?\d+R.*" text) (str/replace-first text "R" "r")
    (re-matches #"[-+]?\d+\.([eE].*)?" text) (str/replace text "." ".0")
    :else text))

(defn- character
  "YS doubles the backslash, and has no \\u0041 or \\o101. A colon would be
  read as a YAML key."
  [text]
  (cond
    (re-matches #"u.{4}" text) (str "(char " (Integer/parseInt (subs text 1) 16) ")")
    (re-matches #"o[0-7]+" text) (str "(char " (Integer/parseInt (subs text 1) 8) ")")
    (or (re-matches #"[a-zA-Z]+" text) (re-matches #"[!-9;-~]" text)) (str "\\\\" text)
    (= 1 (count text)) (str "(char " (int (first text)) ")")
    :else (unsupported! "a character" [:char text])))

(defn- needs-escape?
  "True when text is not safe as a YAML plain scalar.  YAML allows plain
  scalars to start with - ? : when not followed by whitespace.  A leading +
  is a number or the function here, which YS leaves alone."
  [text]
  (boolean
   (when-not (re-matches #"'[^']*'|\"[^\"\\\\]*\"" text)
     (or (re-matches #"[!&*#%@`\|>,\[\]{}'\"][\s\S]*" text)
         (re-matches #"[-?:](\s[\s\S]*|)" text)))))

(defn escape-plain
  "Prefix `+` when the text cannot stand as a YAML plain scalar."
  [text]
  (if (needs-escape? text) (str "+" text) text))

(defn- join-args
  "Render a form's children (after the tag) space-separated, raw."
  [form]
  (str/join " " (map raw (rest form))))

(defn clj
  "A HIR form as Clojure again, for messages."
  [form]
  (let [inner #(str/join " " (map clj (rest form)))]
    (case (first form)
      :str (str "\"" (second form) "\"")
      :regex (str "#\"" (second form) "\"")
      :char (str "\\" (second form))
      :list (str "(" (inner) ")")
      :vec (str "[" (inner) "]")
      :map (str "{" (inner) "}")
      :set (str "#{" (inner) "}")
      :deref (str "@" (inner))
      :syntax-quote (str "`" (inner))
      :unquote (str "~" (inner))
      :unquote-splicing (str "~@" (inner))
      (str (second form)))))

(defn raw
  "Render a HIR form to unescaped YS expression text."
  [form]
  (let [tag (first form)]
    (case tag
      :sym (sym (second form))
      :num (number (second form))
      :bool (second form)
      :nil (second form)
      :kw (kw (second form))
      :char (character (second form))
      :str (quoted (second form) false)
      :regex (regex (second form))
      :list (str "(" (str/join " " (map-indexed #(if (and (zero? %1) (= :sym (first %2)))
                                                   (head (second %2))
                                                   (raw %2))
                                                (rest form))) ")")
      :vec (str "[" (join-args form) "]")
      :map (str "{" (join-args form) "}")
      :set (str "\\{" (join-args form) "}")
      :deref (str "(deref " (raw (second form)) ")")
      (:syntax-quote :unquote :unquote-splicing) (unsupported! "a syntax quote" form)
      (throw (ex-info (str "Unknown HIR tag: " tag) {:form form})))))

(defn expr
  "Render a HIR form to YS expression text (a YAML-safe scalar)."
  [form]
  (escape-plain (if (= :str (first form)) (quoted (second form) true) (raw form))))
