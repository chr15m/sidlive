#!/usr/bin/env -S npx nbb
(ns sidlive
  {:clj-kondo/config '{:lint-as {promesa.core/let clojure.core/let}}}
  (:require
    [clojure.tools.cli :as cli]
    [promesa.core :as p]
    ["fs" :as fs]
    ["path" :refer [basename]]
    ["serialport" :as serial]
    ["node-watch$default" :as watch]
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
  (p/create
    (fn [resolve reject]
      (let [write-command (bit-or 0xC0 (bit-shift-left 1 5) register)
            buffer (js/Buffer.from #js [write-command value])]
        (js/console.log "Writing register" register "=" value
                        "command:" write-command
                        "buffer:" (.toString buffer "hex"))
        (try
          (.write port buffer
                  (fn [err]
                    (if err
                      (do
                        (js/console.error "Write error:" err)
                        (reject err))
                      (do
                        (js/console.log "Write completed for register" register)
                        (resolve true)))))
          (catch :default e
            (js/console.error "Write exception:" e)
            (reject e)))))))

(defn open [port-path]
  (js/Promise.
    (fn [res err]
      (print "Opening SIDBlaster on" port-path)
      (let [port (serial/SerialPort.
                   #js {:path port-path
                        :baudRate 500000
                        :dataBits 8
                        :parity "none"
                        :stopBits 1}
                   err)]
        (.on port "open" #(res port))))))

(defn start-watcher [song-file]
  (watch #js [song-file]
         (fn [_event-type filename]
           (print "Reloading" (basename filename)))))

(defn main [& args]
  (let [{:keys [options arguments errors summary]} (cli/parse-opts args cli-options)]
    (cond
      errors
      (do
        (doseq [error errors]
          (print error))
        (print-usage summary)
        (js/process.exit 1))
      
      (:help options)
      (do
        (print-usage summary)
        (js/process.exit 0))
      
      :else
      (do
        (let [song-file (last arguments)]
          (when-not (fs/existsSync song-file)
            (println "Error: File does not exist:" song-file)
            (js/process.exit 1))
          (print "watching:" song-file)
          (start-watcher song-file))
        (p/let [port-path (:port options)
                port (p/catch (open port-path) (fn [err] {:error err}))]
          (if (:error port)
            (do
              (js/console.error (.toString (:error port)))
              (print "Couldn't connect to the SIDBlaster.")
              (js/process.exit 1))
            (p/do!
              (print "Playing middle C...")

              (p/let [middle-c-freq 261.63
                      freq-value (js/Math.floor (* (/ middle-c-freq 1000000) 16777216))
                      freq-low (bit-and freq-value 0xFF)
                      freq-high (bit-and (bit-shift-right freq-value 8) 0xFF)]

                (print "one")
                (write-sid-register port 0x00 freq-low)
                (write-sid-register port 0x01 freq-high)
                (write-sid-register port 0x05 0x09)
                (write-sid-register port 0x06 0x00)
                (write-sid-register port 0x18 0x0F)
                (write-sid-register port 0x04 0x21)

                (p/delay 250)

                (print "two")
                (write-sid-register port 0x04 0x20)
                (write-sid-register port 0x18 0x00)

                (println "Done!")
                (.close port)))))))))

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
