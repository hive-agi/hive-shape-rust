(ns hive-shape-rust.calc.rustsig
  "A Rust function declaration's own bytes -> its signature and its body, as
   pure calculations.

   The signature is read from the declaration's `:src` rather than from the
   syn tree, and that is a MEASURED fact about this tier rather than a
   shortcut: the AST helper's `Decl` record carries `id`, `tag`, `name`,
   `container`, `module`, `file`, `line`, `end_line`, `exported`, `test` and
   `src`, and nothing else. It reads `x.sig.ident` and discards the rest of
   `x.sig`; it never records a body. So the only place a Rust signature
   exists on this side of the port is the declaration's own text, and reading
   it here is the structural answer, not a text-search substitute for one."
  (:require [clojure.string :as str]
            [hive-shape.lang.evidence.infix :as infix]))

;; =============================================================================
;; Character scanning: total, index-preserving, never throwing
;; =============================================================================

(defn- ident-char? [c]
  (or (Character/isLetterOrDigit ^char c) (= \_ c)))

(defn identifier?
  "True iff `s` is a bare Rust identifier, which is also a legal Clojure
   symbol. A pattern parameter, `(x, y)`, is not one."
  [s]
  (boolean (re-matches #"[A-Za-z_][A-Za-z0-9_]*" (str s))))

(defn- string-end
  "Index just past the `\"` literal opening at `i`."
  [^String s n i]
  (loop [j (inc i)]
    (cond
      (>= j n) n
      (= \\ (.charAt s j)) (recur (+ j 2))
      (= \" (.charAt s j)) (inc j)
      :else (recur (inc j)))))

(defn- block-end
  "Index just past the NESTING `/* */` comment opening at `i`."
  [^String s n i]
  (loop [j (+ i 2) d 1]
    (cond
      (>= j n) n
      (and (< (inc j) n) (= \/ (.charAt s j)) (= \* (.charAt s (inc j)))) (recur (+ j 2) (inc d))
      (and (< (inc j) n) (= \* (.charAt s j)) (= \/ (.charAt s (inc j))))
      (if (= 1 d) (+ j 2) (recur (+ j 2) (dec d)))
      :else (recur (inc j) d))))

(defn blank-comments
  "`s` with every `//` and `/* */` comment replaced by spaces, newlines kept.

   Blanked rather than removed, so every index into the answer addresses the
   same character of `s` and every line still starts where it did. String
   literals are preserved. Only `\"` opens a literal here, because `'` in
   Rust is far more often a LIFETIME (`&'a str`) than a character literal,
   and mistaking one for the other would swallow the rest of a signature."
  [s]
  (let [^String s (str s)
        n (count s)
        sb (StringBuilder. (max 1 n))
        blank! (fn [from to]
                 (loop [j from]
                   (when (< j to)
                     (.append sb (if (= \newline (.charAt s j)) \newline \space))
                     (recur (inc j)))))]
    (loop [i 0]
      (if (>= i n)
        (.toString sb)
        (let [c (.charAt s i)
              c2 (when (< (inc i) n) (.charAt s (inc i)))]
          (cond
            (and (= \/ c) (= \/ c2))
            (let [e (loop [j i] (if (or (>= j n) (= \newline (.charAt s j))) j (recur (inc j))))]
              (blank! i e)
              (recur e))

            (and (= \/ c) (= \* c2))
            (let [e (block-end s n i)]
              (blank! i e)
              (recur e))

            (= \" c)
            (let [e (string-end s n i)]
              (.append sb (subs s i e))
              (recur e))

            :else (do (.append sb c) (recur (inc i)))))))))

(defn- matching
  "Index just past the bracket group opening at `i`, or nil when unclosed.
   `(`, `[` and `{` nest together; a parsed declaration cannot interleave
   them wrongly, so one depth counter is enough."
  [^String s i]
  (let [n (count s)]
    (loop [j i d 0]
      (if (>= j n)
        nil
        (let [c (.charAt s j)]
          (cond
            (= \" c) (recur (string-end s n j) d)
            (or (= \( c) (= \[ c) (= \{ c)) (recur (inc j) (inc d))
            (or (= \) c) (= \] c) (= \} c)) (if (= 1 d) (inc j) (recur (inc j) (dec d)))
            :else (recur (inc j) d)))))))

(defn- angle-end
  "Index just past the `<...>` group opening at `i`, or nil.
   `->` is skipped whole, so a closure type inside generics does not close
   the group early."
  [^String s i]
  (let [n (count s)]
    (loop [j i d 0]
      (if (>= j n)
        nil
        (let [c (.charAt s j)]
          (cond
            (and (= \- c) (< (inc j) n) (= \> (.charAt s (inc j)))) (recur (+ j 2) d)
            (= \< c) (recur (inc j) (inc d))
            (= \> c) (if (= 1 d) (inc j) (recur (inc j) (dec d)))
            :else (recur (inc j) d)))))))

(defn- skip-ws [^String s i]
  (let [n (count s)]
    (loop [j i] (if (and (< j n) (Character/isWhitespace (.charAt s j))) (recur (inc j)) j))))

(defn- ident-end [^String s i]
  (let [n (count s)]
    (loop [j i] (if (and (< j n) (ident-char? (.charAt s j))) (recur (inc j)) j))))

(defn- fn-index
  "Index of the `fn` KEYWORD that opens the declaration in `s`, or nil.
   A keyword, not a substring: `transform` contains `fn` and is not one."
  [^String s]
  (let [n (count s)]
    (loop [i 0]
      (when-let [k (str/index-of s "fn" i)]
        (if (and (or (zero? k) (not (ident-char? (.charAt s (dec k)))))
                 (or (>= (+ k 2) n) (not (ident-char? (.charAt s (+ k 2))))))
          k
          (recur (+ k 2)))))))

(defn- split-top
  "Split `s` at top-level `,`, tracking `()`, `[]`, `{}` and `<>` together.
   `->` is skipped whole so an `Fn(u32) -> u32` parameter does not split."
  [^String s]
  (let [n (count s)]
    (loop [j 0 start 0 d 0 out []]
      (if (>= j n)
        (conj out (subs s start))
        (let [c (.charAt s j)]
          (cond
            (= \" c) (recur (string-end s n j) start d out)
            (and (= \- c) (< (inc j) n) (= \> (.charAt s (inc j)))) (recur (+ j 2) start d out)
            (or (= \( c) (= \[ c) (= \{ c) (= \< c)) (recur (inc j) start (inc d) out)
            (or (= \) c) (= \] c) (= \} c) (= \> c)) (recur (inc j) start (dec d) out)
            (and (= \, c) (zero? d)) (recur (inc j) (inc j) d (conj out (subs s start j)))
            :else (recur (inc j) start d out)))))))

(defn- top-colon
  "Index of the first top-level `:` that is not part of `::`, or nil."
  [^String s]
  (let [n (count s)]
    (loop [j 0 d 0]
      (when (< j n)
        (let [c (.charAt s j)]
          (cond
            (and (= \- c) (< (inc j) n) (= \> (.charAt s (inc j)))) (recur (+ j 2) d)
            (or (= \( c) (= \[ c) (= \{ c) (= \< c)) (recur (inc j) (inc d))
            (or (= \) c) (= \] c) (= \} c) (= \> c)) (recur (inc j) (dec d))
            (and (= \: c) (< (inc j) n) (= \: (.charAt s (inc j)))) (recur (+ j 2) d)
            (and (= \: c) (zero? d)) j
            :else (recur (inc j) d)))))))

(defn- top-semis
  "Every index of a `;` at bracket depth zero in `s`."
  [^String s]
  (let [n (count s)]
    (loop [j 0 d 0 out []]
      (if (>= j n)
        out
        (let [c (.charAt s j)]
          (cond
            (= \" c) (recur (string-end s n j) d out)
            (or (= \( c) (= \[ c) (= \{ c)) (recur (inc j) (inc d) out)
            (or (= \) c) (= \] c) (= \} c)) (recur (inc j) (dec d) out)
            (and (= \; c) (zero? d)) (recur (inc j) d (conj out j))
            :else (recur (inc j) d out)))))))

;; =============================================================================
;; The signature
;; =============================================================================

(defn- param-of
  "One parameter's text -> `[name type-spelling]`.

   A receiver (`self`, `&self`, `&mut self`) has no `name: type` split; it is
   answered as `[\"self\" <its own text>]`, so a method's arity is the same
   number a lowering would bind and the receiver's type is a spelling a
   contract can name as unmapped."
  [p]
  (let [p (str/trim p)]
    (if-let [k (top-colon p)]
      [(str/trim (subs p 0 k)) (str/trim (subs p (inc k)))]
      [(if (str/ends-with? p "self") "self" p) p])))

(defn- ret-text
  "The return spelling between `from` and `to`, with a `where` clause and a
   trailing `;` dropped."
  [^String s from to]
  (let [t (subs s from (or to (count s)))
        w (re-find #"(?s)^(.*?)\bwhere\b" t)]
    (-> (if w (second w) t)
        (str/replace #"(?s);\s*$" "")
        str/trim)))

(defn dissect
  "A Rust function declaration's source -> `{:name :params :ret :body}`, or
   nil when `src` does not spell a function. Pure and total.

   `:name` is the identifier after `fn`. `:params` is `[[name spelling] ...]`
   in source order. `:ret` is the spelling after `->`, or `\"()\"` when the
   declaration states none, because a Rust function without an arrow returns
   unit and a consumer must be able to tell that from an unread signature.
   `:body` is the text between the outermost braces, comments blanked, or nil
   for a declaration that has none (a trait method's bare signature)."
  [src]
  (let [^String s (blank-comments src)
        n (count s)]
    (when-let [k (fn-index s)]
      (let [i (skip-ws s (+ k 2))
            e (ident-end s i)]
        (when (> e i)
          (let [nm (subs s i e)
                a (skip-ws s e)
                a (if (and (< a n) (= \< (.charAt s a))) (or (angle-end s a) a) a)
                a (skip-ws s a)]
            (when (and (< a n) (= \( (.charAt s a)))
              (when-let [pe (matching s a)]
                (let [params (->> (split-top (subs s (inc a) (dec pe)))
                                  (remove str/blank?)
                                  (mapv param-of))
                      j (skip-ws s pe)
                      arrow? (and (< (inc j) n) (= \- (.charAt s j)) (= \> (.charAt s (inc j))))
                      after (if arrow? (+ j 2) j)
                      brace (str/index-of s "{" after)
                      ret (if arrow? (ret-text s after brace) "()")
                      body (when brace
                             (when-let [be (matching s brace)]
                               (subs s (inc brace) (dec be))))]
                  {:name nm
                   :params params
                   :ret (if (str/blank? ret) "()" ret)
                   :body body})))))))))

;; =============================================================================
;; Rust type spellings -> malli, as data
;; =============================================================================

(def signed-ints
  "Rust's signed integers. All of them are `:int`: the kernel reads a bound,
   not a width, and inventing `[:int {:min -128 :max 127}]` for `i8` would
   state a refinement this tier has not checked."
  #{"i8" "i16" "i32" "i64" "i128" "isize"})

(def unsigned-ints
  "Rust's unsigned integers -> `[:int {:min 0}]`. malli has no `:nat-int`
   keyword, and a lower bound of zero is what ansatz reads as Nat."
  #{"u8" "u16" "u32" "u64" "u128" "usize"})

(def floats #{"f32" "f64"})

(def string-types #{"String" "str"})

(defn- shed
  "`t` with leading references, lifetimes and `mut` removed, so `&'a mut str`
   and `str` are the same type to the table below. A reference to something
   the table does not carry stays unmapped either way, so shedding uniformly
   loses nothing and lets `&str` and `&[T]` map without a special case."
  [t]
  (let [t (str/trim (str t))]
    (cond
      (str/starts-with? t "&") (recur (subs t 1))
      (re-find #"^'[A-Za-z_][A-Za-z0-9_]*" t) (recur (str/replace-first t #"^'[A-Za-z_][A-Za-z0-9_]*" ""))
      (re-find #"^mut\b" t) (recur (subs t 3))
      :else t)))

(defn- generic-arg
  "`Vec<u32>` under head `Vec` -> `\"u32\"`, or nil."
  [head ^String t]
  (when (and (str/starts-with? t (str head "<")) (str/ends-with? t ">"))
    (let [inner (str/trim (subs t (inc (count head)) (dec (count t))))]
      (when-not (str/blank? inner) inner))))

(defn- slice-arg
  "`[u32]` or `[u32; 4]` -> `\"u32\"`, or nil."
  [^String t]
  (when (and (str/starts-with? t "[") (str/ends-with? t "]"))
    (let [inner (str/trim (first (str/split (subs t 1 (dec (count t))) #";" 2)))]
      (when-not (str/blank? inner) inner))))

(defn type->schema
  "A Rust type SPELLING -> `{:schema malli-form :unmapped [spelling ...]}`.
   Pure and total; never throws and never answers nil.

   The table, as data:

       i8 i16 i32 i64 i128 isize  ->  :int
       u8 u16 u32 u64 u128 usize  ->  [:int {:min 0}]
       bool                       ->  :boolean
       f32 f64                    ->  :double
       String  str                ->  :string
       Vec<T>  [T]  [T; N]        ->  [:vector T]
       Option<T>                  ->  [:maybe T]

   Leading `&`, lifetimes and `mut` are shed first, so `&str` is `str` and
   `&[T]` is `[T]`. Every other spelling, `Result<..>`, a struct, a generic
   parameter, a trait object, the unit `()`, becomes `:any` AND is named in
   `:unmapped`, with the spelling as WRITTEN so a reader sees the source
   word. A container whose element is unmapped keeps its container schema and
   carries the element's loss up, because `[:vector :any]` still says more
   than `:any` does."
  [spelling]
  (let [raw (str/trim (str spelling))
        t (shed raw)
        wrap (fn [head inner]
               (let [i (type->schema inner)]
                 {:schema [head (:schema i)] :unmapped (:unmapped i)}))]
    (cond
      (contains? signed-ints t)   {:schema :int :unmapped []}
      (contains? unsigned-ints t) {:schema [:int {:min 0}] :unmapped []}
      (= "bool" t)                {:schema :boolean :unmapped []}
      (contains? floats t)        {:schema :double :unmapped []}
      (contains? string-types t)  {:schema :string :unmapped []}
      (generic-arg "Vec" t)       (wrap :vector (generic-arg "Vec" t))
      (generic-arg "Option" t)    (wrap :maybe (generic-arg "Option" t))
      (slice-arg t)               (wrap :vector (slice-arg t))
      :else                       {:schema :any :unmapped [raw]})))

;; =============================================================================
;; The body -> the kernel surface
;; =============================================================================

(def surface-heads
  "Every head the shared infix reader can produce.

   `!=`, `>` and `>=` are here on purpose. The reader is FAITHFUL and the
   kernel decides: it normalises the last two by swapping operands and
   refuses the first with its own named reason. A tier that dropped them here
   would refuse in the wrong place, with the wrong word, for a body the
   kernel is perfectly able to explain."
  '#{+ - * quot rem < <= > >= == !=})

(def unsupported-openers
  "The first word of a body the v1 fragment does not carry -> the construct
   a refusal names."
  {"let" :let
   "loop" :loop, "while" :loop, "for" :loop
   "break" :loop-control, "continue" :loop-control
   "match" :match
   "unsafe" :unsafe-block
   "async" :async-block
   "move" :closure
   "fn" :nested-item, "struct" :nested-item, "enum" :nested-item
   "impl" :nested-item, "use" :nested-item, "mod" :nested-item
   "static" :nested-item, "const" :nested-item, "type" :nested-item})

(defn- refuse
  ([construct] {:error :unsupported-construct :construct construct})
  ([construct extra] (merge (refuse construct) extra)))

(defn- read-infix
  "One expression's text -> `{:form f}`, or a refusal naming the reader's
   own error and where it stopped."
  [t]
  (let [r (infix/read-expr t)]
    (if (:error r)
      (refuse :unreadable-expression {:cause (:error r) :at (:at r)})
      r)))

(defn- first-word [^String t]
  (or (re-find #"^[A-Za-z_][A-Za-z0-9_]*" t) ""))

(declare lower-text)

(defn- lower-if
  "`if c { .. } else { .. }`, possibly an `else if` chain -> `{:form (if ..)}`.

   An `if` with no `else` is refused: in Rust it is a unit-typed STATEMENT,
   and lowering it to a two-armed `if` would invent a branch the source does
   not have."
  [^String t]
  (if-let [brace (str/index-of t "{")]
    (let [c (read-infix (str/trim (subs t 2 brace)))]
      (if (:error c)
        c
        (if-let [te (matching t brace)]
          (let [then (lower-text (subs t (inc brace) (dec te)))
                tail (str/trim (subs t te))]
            (cond
              (:error then) then
              (not (re-find #"^else\b" tail)) (refuse :if-without-else)
              :else
              (let [after (str/trim (subs tail 4))
                    else (cond
                           (re-find #"^if\b" after) (lower-if after)
                           (str/starts-with? after "{")
                           (if-let [ee (matching after 0)]
                             (if (str/blank? (subs after ee))
                               (lower-text (subs after 1 (dec ee)))
                               (refuse :trailing-input))
                             (refuse :malformed-if))
                           :else (refuse :malformed-else))]
                (if (:error else)
                  else
                  {:form (list 'if (:form c) (:form then) (:form else))}))))
          (refuse :malformed-if))))
    (refuse :malformed-if)))

(defn- lower-text
  "One body or branch text -> `{:form f}` or a refusal. Pure."
  [text]
  (let [t (str/trim (str text))]
    (cond
      (str/blank? t) (refuse :empty-body)

      (and (str/starts-with? t "{") (= (count t) (matching t 0)))
      (recur (subs t 1 (dec (count t))))

      :else
      (let [semis (top-semis t)
            ;; one trailing `;` is the statement spelling of a tail expression
            t (if (and (= 1 (count semis)) (= (first semis) (dec (count t))))
                (str/trim (subs t 0 (dec (count t))))
                t)]
        (cond
          (seq (top-semis t)) (refuse :statement-sequence)
          (contains? unsupported-openers (first-word t))
          (refuse (unsupported-openers (first-word t)))
          (re-find #"^return\b" t) (recur (subs t 6))
          (re-find #"^if\b" t) (lower-if t)
          :else (read-infix t))))))

(defn- call-heads
  "Every head symbol appearing in call position anywhere in `form`."
  [form]
  (if (seq? form)
    (into #{(first form)} (mapcat call-heads) (rest form))
    #{}))

(defn lower-body
  "The text between a function's braces -> `{:form f}` in the kernel surface,
   or `{:error :unsupported-construct :construct kw ...}`. Pure and total.

   Fragment v1 carries one expression (`{ a + b }`), `return expr;`, and
   `if c { .. } else { .. }` chains whose branches are themselves in it.
   `/` reads as `quot` and `%` as `rem`, which is what the two spell on Rust
   integers.

   A call is carried only when it calls `name`, which is how recursion
   reaches the kernel. Every other call, a method call, a macro, another
   function, is a refusal naming `:foreign-call`, never a partial form: a
   form with the call dropped would prove a DIFFERENT function."
  [text name]
  (let [r (lower-text text)]
    (if (:error r)
      r
      (let [allowed (conj surface-heads 'if (symbol (str name)))
            foreign (remove allowed (call-heads (:form r)))]
        (if (seq foreign)
          (refuse :foreign-call {:head (first foreign)})
          r)))))
