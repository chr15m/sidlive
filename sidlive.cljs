#!/usr/bin/env -S npx nbb
(ns sidlive
  {:clj-kondo/config '{:lint-as {promesa.core/let clojure.core/let}}}
  (:require
    [clojure.string :as str]
    [clojure.tools.cli :as cli]
    [promesa.core :as p]
    ["fs" :as fs]
    [nbb.core :refer [*file*]]))

(def cli-options
  [["-p" "--port PORT" "Serial port for SIDBlaster"
    :default "/dev/ttyUSB0"]
   ["-h" "--help" "Show this help"]])

(defn print-usage [summary]
  (println "Usage:")
  (println "  sidlive [options] song.cljs")
  (println)
  (println "Options:")
  (println summary))

(defn write-sid-register
  "Write a value to a SID register."
  [port register value]
  (let [write-command (bit-or 0xC0 (bit-shift-left 1 5) register)]
    (.write port (js/Buffer.from #js [write-command value]))
    (p/delay 1)))

(defn main [& args]
  (let [{:keys [options arguments errors summary]} (cli/parse-opts args cli-options)]
    (cond
      errors
      (do
        (doseq [error errors]
          (println error))
        (print-usage summary)
        (js/process.exit 1))

      (:help options)
      (do
        (print-usage summary)
        (js/process.exit 0))

      :else
      (let [song-file (last arguments)]
        (when (and song-file (str/ends-with? song-file ".cljs"))
          (println "helloworld" song-file))))))

(defn get-args [argv]
  (if *file*
    (let [argv-vec (mapv
                     #(try (fs/realpathSync %)
                           (catch :default _e %))
                     (js->clj argv))
          script-idx (.indexOf argv-vec *file*)]
      (when (>= script-idx 0)
        (not-empty (subvec argv-vec (inc script-idx)))))
    (not-empty (js->clj (.slice argv
                                (if
                                  (or
                                    (.endsWith
                                      (or (aget argv 1) "")
                                      "node_modules/nbb/cli.js")
                                    (.endsWith
                                      (or (aget argv 1) "")
                                      "/bin/nbb"))
                                  3 2))))))

(defonce started
  (apply main (not-empty (get-args js/process.argv))))
