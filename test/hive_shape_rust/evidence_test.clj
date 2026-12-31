(ns hive-shape-rust.evidence-test
  "The Rust tier's evidence entries, held to hive-shape's judgement.

   Golden + property + mutation over the type-spelling CALCULATION, then the
   two entries over declaration VALUES built by hand, so nothing here needs
   the syn helper: the entries read `:src` text, and a hand-built declaration
   carries the same `:src` the parser would."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-shape-rust.calc.rustsig :as rustsig]
            [hive-shape-rust.descriptor :as d]
            [hive-shape-rust.evidence :as ev]
            [hive-shape.lang.evidence :as evidence]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private gen-spelling
  (gen/one-of [(gen/elements ["i8" "i32" "i64" "isize" "u8" "u32" "usize" "bool" "f32" "f64" "String" "str"])
               (gen/fmap #(str "&" %) (gen/elements ["str" "u32" "[u8]" "mut String" "'a str"]))
               (gen/fmap #(str "Vec<" % ">") (gen/elements ["u32" "String" "Order"]))
               (gen/fmap #(str "Option<" % ">") (gen/elements ["i64" "bool" "Foo"]))
               (gen/elements ["()" "Result<u32, E>" "Order" "T" "Box<dyn Fn()>" "[u8; 4]"])]))

(deftrifecta type->schema-trifecta hive-shape-rust.calc.rustsig/type->schema
  {:golden-path "test/golden/edn/rustsig-type-schema.edn"
   :cases {:signed "i32"
           :unsigned "u32"
           :usize "usize"
           :bool "bool"
           :float "f64"
           :string "String"
           :str-ref "&str"
           :lifetime-ref "&'a str"
           :mut-ref "&mut String"
           :vec "Vec<u32>"
           :slice "&[u8]"
           :array "[u8; 4]"
           :option "Option<i64>"
           :vec-of-unmapped "Vec<Order>"
           :unit "()"
           :result "Result<u32, E>"
           :struct "Order"}
   :gen gen-spelling
   :num-tests 150
   :mutations [["always-int" (fn [_] {:schema :int :unmapped []})]
               ["unsigned-as-int" (fn [s] (let [t (str/trim (str s))] (if (contains? rustsig/unsigned-ints t) {:schema :int :unmapped []} (rustsig/type->schema (str "!" t)))))]
               ["no-shedding" (fn [s] (let [t (str/trim (str s))] (if (str/starts-with? t "&") {:schema :any :unmapped [t]} (rustsig/type->schema t))))]
               ["container-loses-element" (fn [s] (let [r (rustsig/type->schema s)] (if (vector? (:schema r)) (assoc r :unmapped []) r)))]]})

(defn- decl [src] {:id "m/x" :kind :rust/fn :tag "Item::Fn" :src src})

(def ^:private add
  (decl "pub fn add(a: u32, b: u32) -> u32 {\n    a + b\n}"))

(deftest dissect-reads-the-signature-and-the-body
  (is (= {:name "add" :params [["a" "u32"] ["b" "u32"]] :ret "u32" :body "\n    a + b\n"}
         (rustsig/dissect (:src add))))
  (is (= "()" (:ret (rustsig/dissect "fn f() {}"))))
  (is (= [["self" "&self"] ["n" "u32"]] (:params (rustsig/dissect "fn m(&self, n: u32) -> u32 { n }"))))
  (is (nil? (rustsig/dissect "struct S { a: u32 }")))
  (testing "a bare signature dissects with no body, which is a trait method's honest shape"
    (is (= {:name "transform_fn_name" :params [] :ret "()" :body nil}
           (rustsig/dissect "pub fn transform_fn_name() -> ()"))))
  (testing "comments cannot hide a brace: they are BLANKED, index-preserving"
    (is (= "\n    a                 \n" (:body (rustsig/dissect "fn f(a: u8) -> u8 {\n    a // { not a brace\n}"))))))

(deftest contract-and-lower-over-add
  (let [nat [:int {:min 0}]]
    (is (= {:schema [:=> [:cat nat nat] nat] :unmapped [] :arity 2} (ev/contract add)))
    (is (= {:name 'add :params '[a b] :body '(+ a b)} (ev/lower add)))
    (is (= [(list 'malli.core/=> 'add [:=> [:cat nat nat] nat])
            '(ansatz.core/defn add [a b] (+ a b))]
           (:forms (evidence/lift d/descriptor add))))))

(deftest the-fragment
  (is (= '(+ a b) (:body (ev/lower (decl "fn add(a: i32, b: i32) -> i32 {\n    return a + b;\n}")))))
  (is (= '(if (< a b) a b)
         (:body (ev/lower (decl "fn min(a: i32, b: i32) -> i32 {\n    if a < b { a } else { b }\n}")))))
  (is (= '(if (== n 0) 1 (* n (fact (- n 1))))
         (:body (ev/lower (decl "fn fact(n: u64) -> u64 {\n    if n == 0 { 1 } else { n * fact(n - 1) }\n}")))))
  (is (= '(if (< a b) 0 (if (== a b) 1 2))
         (:body (ev/lower (decl "fn cmp(a: i32, b: i32) -> i32 {\n    if a < b { 0 } else if a == b { 1 } else { 2 }\n}"))))
      "an else-if chain nests"))

(deftest refusals-are-named
  (testing "a let is outside the fragment, whether alone or in a sequence"
    (is (= :let (:construct (ev/lower (decl "fn f(a: i32) -> i32 {\n    let x = a\n}")))))
    (is (= :statement-sequence (:construct (ev/lower (decl "fn f(a: i32) -> i32 {\n    let x = a;\n    x\n}"))))))
  (testing "a call of another function"
    (is (= :foreign-call (:construct (ev/lower (decl "fn f(a: i32) -> i32 {\n    helper(a)\n}"))))))
  (testing "an if without else is a unit statement, not an expression"
    (is (= :if-without-else (:construct (ev/lower (decl "fn f(a: i32) -> i32 {\n    if a > 0 { return a; }\n    0\n}"))))))
  (testing "a method receiver is a named hole, never a hidden argument"
    (let [m (decl "fn get(&self, n: u32) -> u32 {\n    n\n}")]
      (is (= ["&self"] (:unmapped (ev/contract m))))
      (is (= 2 (:arity (ev/contract m))))
      (is (= [:unmapped-type :non-kernel-type] (:reasons (evidence/provable d/descriptor m))))))
  (testing "a struct has no contract"
    (is (nil? (ev/contract (decl "struct S { a: u32 }"))))
    (is (= {:error :no-signature} (ev/lower (decl "struct S { a: u32 }")))))
  (testing "inequality lowers faithfully and the kernel refuses it"
    (let [f (decl "pub fn differs(a: i32, b: i32) -> bool {\n    a != b\n}")]
      (is (= '(!= a b) (:body (ev/lower f))))
      (is (= [:inequality] (:reasons (evidence/provable d/descriptor f))))))
  (testing "a unit return is unmapped"
    (is (= ["()"] (:unmapped (ev/contract (decl "fn f(a: i32) {\n    a;\n}")))))))
