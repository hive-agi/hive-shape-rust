(ns hive-shape-rust.extent-test
  "`:extent` answers an extent only where the declaration BEGINS. A line syn
   does not attach to the next item (an inner doc `//!` / `/*!`, an inner
   attribute `#![..]`, a plain `//` or `/* */` comment, a blank line) is not
   a declaration start: the tier refuses it and names where the declaration
   really begins, rather than an extent that would swallow the comment."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape-rust.edit :as edit]))

(defn- refusal [source line]
  (select-keys (edit/decl-extent source line) [:error :declaration-line]))

(deftest an-inner-doc-line-is-not-a-declaration-start
  (testing "`//!` module doc above a `use`"
    (is (= {:error :extent/not-a-declaration :declaration-line 3}
           (refusal "//! module doc\n\nuse std::fmt;\n\nfn f() {}\n" 1))))
  (testing "`//!` directly above an item still belongs to the module"
    (is (= {:error :extent/not-a-declaration :declaration-line 2}
           (refusal "//! module doc\nuse std::fmt;\n" 1))))
  (testing "a `/*! .. */` block spanning lines"
    (is (= {:error :extent/not-a-declaration :declaration-line 4}
           (refusal "/*! crate\n   doc\n*/\nfn f() {}\n" 1))))
  (testing "an inner attribute, also across lines"
    (is (= {:error :extent/not-a-declaration :declaration-line 2}
           (refusal "#![allow(dead_code)]\nfn f() {}\n" 1)))
    (is (= {:error :extent/not-a-declaration :declaration-line 4}
           (refusal "#![allow(\n    dead_code\n)]\nfn f() {}\n" 1)))))

(deftest a-detached-comment-or-blank-is-not-a-declaration-start
  (testing "plain `//` comment separated by a blank line"
    (is (= {:error :extent/not-a-declaration :declaration-line 3}
           (refusal "// note\n\nfn f() {}\n" 1))))
  (testing "`////` and `/**/` are plain comments, not docs"
    (is (= {:error :extent/not-a-declaration :declaration-line 2}
           (refusal "//// banner\nfn f() {}\n" 1)))
    (is (= {:error :extent/not-a-declaration :declaration-line 2}
           (refusal "/**/\nfn f() {}\n" 1))))
  (testing "a blank line"
    (is (= {:error :extent/not-a-declaration :declaration-line 2}
           (refusal "\nfn f() {}\n" 1))))
  (testing "a comment run with nothing after it names no declaration"
    (is (= {:error :extent/not-a-declaration}
           (refusal "fn f() {}\n// trailing\n" 2)))))

(deftest attached-outer-docs-and-attributes-still-start-their-item
  (is (= {:start-line 1 :end-line 3}
         (edit/decl-extent "/// doc\n#[derive(Debug)]\nstruct S;\n" 1)))
  (is (= {:start-line 1 :end-line 2}
         (edit/decl-extent "#[inline]\nfn f() {}\n" 1)))
  (is (= {:start-line 1 :end-line 3}
         (edit/decl-extent "/** doc */\n// aside\nfn f() {}\n" 1)))
  (is (= {:start-line 3 :end-line 5}
         (edit/decl-extent "//! m\n\nfn f() {\n    1;\n}\n" 3))))
