(ns parse-probe
  "Measure the tier against real Rust and report four numbers SEPARATELY.

   The separation is the point. A tier can be byte-faithful and structurally
   empty at the same time, and reporting only the first three would be a lie
   by omission:

     SRC FIDELITY   files whose parse carries their own bytes back
     ROUND TRIP     files that survive render . parse unchanged
     KIND KNOWN     declarations whose tag maps to a kind
     STRUCTURED     declarations promoted to form data above the bytes

     clojure -Sdeps \"$(cat local.deps.edn)\" -M:test:no-runner \\
       -e \"(load-file \\\"dev/parse_probe.clj\\\") (parse-probe/-main \\\"<root>\\\")\""
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-rust.parse :as parse]
            [hive-shape-rust.render :as render]
            [hive-shape-rust.vocab :as vocab]))

(defn rust-files
  "Every .rs file under `root`, skipping build artifacts by path SEGMENT.

   By segment, never substring: a crate named `target-spec` contains
   \"target\" and must not be skipped."
  [root]
  (let [artifact? (fn [f]
                    (some #{"target" ".git" "node_modules" ".cargo"}
                          (str/split (str f) #"/")))]
    (->> (file-seq (io/file root))
         (filter #(.isFile ^java.io.File %))
         (filter #(str/ends-with? (str %) ".rs"))
         (remove artifact?))))

(defn probe-file
  "One file -> its four counts, or `{:failed reason}`."
  [f]
  (let [src (slurp f)
        p (parse/parse src)]
    (if (:error p)
      {:failed (str (:error p))}
      {:src-ok (= src (:src p))
       :round-trip (= src (render/render-file p))
       :decls (count (:decls p))
       :known (count (remove #(= :rust/unknown (:kind %)) (:decls p)))
       :structured (count (filter :structured? (:decls p)))
       :tags (into #{} (map :tag) (:decls p))})))

(defn- pct [a b] (if (zero? b) 0.0 (* 100.0 (/ (double a) b))))

(defn -main
  [& roots]
  (let [roots (or (seq roots) ["."])
        files (mapcat rust-files roots)
        _ (println (format "probing %d .rs files under %s" (count files) (pr-str (vec roots))))
        rs (mapv probe-file files)
        ok (remove :failed rs)
        failed (filter :failed rs)
        n (count ok)
        decls (reduce + 0 (map :decls ok))
        seen (reduce into #{} (map :tags ok))]
    (println)
    (println (format "  files parsed        %d   (%d did not parse)" n (count failed)))
    (println (format "  declarations        %d" decls))
    (println)
    (println (format "  SRC FIDELITY        %.2f%%   %d/%d files carry their own bytes"
                     (pct (count (filter :src-ok ok)) n) (count (filter :src-ok ok)) n))
    (println (format "  ROUND TRIP          %.2f%%   %d/%d files survive render . parse"
                     (pct (count (filter :round-trip ok)) n) (count (filter :round-trip ok)) n))
    (println (format "  KIND KNOWN          %.2f%%   %d/%d declarations map to a kind"
                     (pct (reduce + 0 (map :known ok)) decls)
                     (reduce + 0 (map :known ok)) decls))
    (println (format "  STRUCTURED          %.2f%%   %d/%d declarations are form data"
                     (pct (reduce + 0 (map :structured ok)) decls)
                     (reduce + 0 (map :structured ok)) decls))
    (println)
    (println (format "  vocabulary          %d tags declared by syn, %d declaration-level, %d seen here"
                     (:tags vocab/derived) (count vocab/declaration-tags) (count seen)))
    (when (seq failed)
      (println)
      (println "  files that did not parse:")
      (doseq [f (take 10 failed)] (println "   " (:failed f))))
    (println)
    (println "  STRUCTURED is the number to raise. The other three being high")
    (println "  means an edit never loses bytes; it does not mean a rewrite can")
    (println "  address a declaration's parts.")
    (flush)))
