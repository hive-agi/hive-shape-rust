(ns hive-shape-rust.index-label-test
  "`IndexNode :label` carries the declaration's KIND, not its name.

  A consumer maps `:label` through its own kind vocabulary and drops what it
  does not recognise. Emitting the name there means every row maps to nothing:
  measured on clojurust, 17915 indexed nodes reaching the consumer as 0 forms,
  reported as a degraded scan rather than as an error."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape-rust.policy.kind :as kind]
            [hive-shape-rust.vocab :as vocab]))

(deftest a-label-is-a-kind-not-a-name
  (testing "the label vocabulary is closed and title-cased"
    (is (every? string? (vals kind/index-label)))
    (is (every? #(re-matches #"[A-Z][A-Za-z]*" %) (vals kind/index-label)))))

(deftest each-tag-lands-on-its-label
  (doseq [[tag expected] {"Item::Fn"     "Function"
                          "Item::Struct" "Struct"
                          "Item::Enum"   "Type"
                          "Item::Type"   "Type"
                          "Item::Trait"  "Interface"
                          "Item::Const"  "Constant"
                          "Item::Static" "Constant"
                          "Item::Mod"    "Module"
                          "Item::Impl"   "Class"}]
    (is (= expected (kind/index-label-for tag false)) tag)))

(deftest a-fn-inside-a-container-is-a-method
  (testing "the same tag labels differently by position"
    (is (= "Function" (kind/index-label-for "Item::Fn" false)))
    (is (= "Method" (kind/index-label-for "ImplItem::Fn" true)))
    (is (= "Method" (kind/index-label-for "TraitItem::Fn" true)))))

(deftest imports-are-labelled-out-of-the-index
  (testing "a use is not a declaration a caller navigates to"
    (is (= "Other" (kind/index-label-for "Item::Use" false)))
    (is (= "Other" (kind/index-label-for "Item::ExternCrate" false)))))

(deftest the-label-is-total
  (testing "every declaration tag syn declares gets a label, never nil"
    (doseq [tag vocab/declaration-tags]
      (is (string? (kind/index-label-for tag false)) tag)
      (is (string? (kind/index-label-for tag true)) tag)))
  (testing "an unknown tag still answers"
    (is (= "Other" (kind/index-label-for "Item::SomethingSynAddedLater" false)))))
