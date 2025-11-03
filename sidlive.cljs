#!/usr/bin/env -S npx nbb
(ns sidlive
  {:clj-kondo/config '{:lint-as {promesa.core/let clojure.core/let}}}
  (:require
    [clojure.set :as set]
    [clojure.tools.cli :as cli]
    [promesa.core :as p]
    ["fs" :as fs]
    ["path" :refer [basename]]
    ["serialport" :as serial]
    ["node-watch$default" :as watch]
    ["nanotimer$default" :as NanoTimer]
    [nbb.core :refer [load-file *file*]]))

(def cli-options
  [["-p" "--port PORT" "Serial port for SIDBlaster"
    :default "/dev/ttyUSB0"]
   ["-h" "--help" "Show this help"]])

(def state (atom {:loop-data nil
                  :port nil
                  :start-time-ns nil
                  :scheduled {}
                  :active-gates #{}
                  :reconcile-timer nil}))

(def reconciliation-interval-ms 100)
(def look-ahead-ms 120)

(def base-frequencies
  {"C" 16.35
   "C#" 17.32
   "D" 18.35
   "D#" 19.45
   "E" 20.60
   "F" 21.83
   "F#" 23.12
   "G" 24.50
   "G#" 25.96
   "A" 27.50
   "A#" 29.14
   "B" 30.87})

(defn parse-note
  "Parse a note keyword like :A#5 into {:note 'A#' :octave 5}"
  [note-kw]
  (let [note-str (name note-kw)
        matches (re-matches #"([A-G][#-]?)(\d+)" note-str)]
    (when matches
      {:note (.replace (nth matches 1) "-" "")
       :octave (js/Number (nth matches 2))})))

(defn note->frequency
  "Convert a note keyword like :A#5 or :D-5 to frequency in Hz"
  [note-kw]
  (when-let [{:keys [note octave]} (parse-note note-kw)]
    (when-let [base-freq (get base-frequencies note)]
      (* base-freq (js/Math.pow 2 octave)))))

(defn freq->sid-value
  "Convert frequency in Hz to 16-bit SID register value"
  [freq-hz]
  (let [fclk 1000000
        sid-value (js/Math.round (* freq-hz (/ 16777216 fclk)))]
    sid-value))

(defn get-osc-registers
  "Get the base register offset for an oscillator (1, 2, or 3)"
  [osc-num]
  (case osc-num
    1 0x00
    2 0x07
    3 0x0E
    nil))

(declare reconcile)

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
        (js/console.log "Reg write:" write-command value)
        (try
          (.write port buffer
                  (fn [err]
                    (if err
                      (do
                        (js/console.error "Write error:" err)
                        (reject err))
                      (resolve true))))
          (catch :default e
            (js/console.error "Write exception:" e)
            (reject e)))))))

(defn initialize-sid
  "Initialize SID with basic settings for sound output"
  [port]
  (p/do!
    (write-sid-register port 0x18 0x0F)
    (write-sid-register port 0x05 0x09)
    (write-sid-register port 0x06 0x00)))

(defn write-frequency
  "Write frequency to SID oscillator registers"
  [port osc-num freq-hz]
  (when-let [base-reg (get-osc-registers osc-num)]
    (let [sid-value (freq->sid-value freq-hz)
          freq-lo (bit-and sid-value 0xFF)
          freq-hi (bit-and (bit-shift-right sid-value 8) 0xFF)]
      (p/do!
        (write-sid-register port base-reg freq-lo)
        (write-sid-register port (inc base-reg) freq-hi)))))

(defn write-gate
  "Write gate bit to SID control register with sawtooth waveform"
  [port osc-num gate-value]
  (when-let [base-reg (get-osc-registers osc-num)]
    (let [ctrl-reg (+ base-reg 0x04)
          ctrl-value (if (= gate-value 1) 0x21 0x20)]
      (write-sid-register port ctrl-reg ctrl-value))))

(defn open [port-path]
  (js/Promise.
    (fn [res err]
      (println "Opening SIDBlaster on" port-path)
      (let [port (serial/SerialPort.
                   #js {:path port-path
                        :baudRate 500000
                        :dataBits 8
                        :parity "none"
                        :stopBits 1}
                   err)]
        (.on port "open" #(res port))))))

(defn reload-loop-file [filename]
  (p/let [result (load-file filename)]
    (swap! state assoc :loop-data result)
    (js/console.log "Loop data loaded.")))

(defn start-watcher [song-file]
  (watch #js [song-file]
         (fn [_event-type filename]
           (js/console.log "Reloading" (basename filename))
           (reload-loop-file filename))))

(defn group-events-by-time [events]
  (reduce (fn [acc [time event]]
            (update acc time (fnil conj []) event))
          {}
          (partition 2 events)))

(defn compute-events-in-window [loop-data start-time-ns now-ms window-ms]
  (when (:events loop-data)
    (let [bpm (or (:bpm loop-data) 120)
          quarter-note-ms (/ 60000 bpm)
          bar-duration-ms (* quarter-note-ms 16)
          window-end-ms (+ now-ms window-ms)
          start-time-ms (/ (js/Number start-time-ns) 1000000)
          elapsed-ms (- now-ms start-time-ms)
          grouped-events (group-events-by-time (:events loop-data))]
      (->> (for [[beat-idx event-list] grouped-events
                 :let [event-offset-ms (* beat-idx quarter-note-ms)
                       merged-event (apply merge event-list)
                       start-bar (js/Math.floor (/ elapsed-ms bar-duration-ms))
                       end-bar (js/Math.ceil (/ (+ elapsed-ms window-ms) bar-duration-ms))]]
             (for [bar-num (range start-bar (inc end-bar))
                   :let [absolute-time-ms (+ start-time-ms
                                            (* bar-num bar-duration-ms)
                                            event-offset-ms)]
                   :when (and (>= absolute-time-ms now-ms)
                              (< absolute-time-ms window-end-ms))]
               {:time absolute-time-ms :event merged-event}))
           (apply concat)
           (filter identity)
           (distinct)))))

(defn compute-all-loop-events [loop-data start-time-ns now-ms]
  (when (:events loop-data)
    (let [bpm (or (:bpm loop-data) 120)
          quarter-note-ms (/ 60000 bpm)
          bar-duration-ms (* quarter-note-ms 16)
          start-time-ms (/ (js/Number start-time-ns) 1000000)
          elapsed-ms (- now-ms start-time-ms)
          grouped-events (group-events-by-time (:events loop-data))
          current-bar (js/Math.floor (/ elapsed-ms bar-duration-ms))
          bars-to-compute 2]
      (->> (for [[beat-idx event-list] grouped-events
                 :let [event-offset-ms (* beat-idx quarter-note-ms)
                       merged-event (apply merge event-list)]]
             (for [bar-num (range current-bar (+ current-bar bars-to-compute))
                   :let [absolute-time-ms (+ start-time-ms
                                            (* bar-num bar-duration-ms)
                                            event-offset-ms)]]
               {:time absolute-time-ms :event merged-event}))
           (apply concat)
           (filter identity)
           (distinct)))))

(defn- get-osc-num [event]
  (some->> (keys event)
           (filter #(re-matches #"osc\.\d+\..*" (name %)))
           first
           name
           (re-find #"osc\.(\d+)\..*")
           second
           js/Number))

(defn- expand-events [events-from-loop loop-data]
  (let [bpm (or (:bpm loop-data) 120)
        quarter-note-ms (/ 60000 bpm)]
    (->> events-from-loop
         (mapcat (fn [{:keys [time event]}]
                   (when (seq event)
                     (let [osc-num (get-osc-num event)
                           has-freq? (some #(re-matches #"osc\.\d+\.freq" (name %)) (keys event))
                           has-explicit-gate? (some #(re-matches #"osc\.\d+\.gate" (name %)) (keys event))
                           duration (or (:duration event) (when has-freq? 1))
                           event-without-duration (dissoc event :duration)]
                       (cond
                         duration
                         (let [gate-on-event (assoc event-without-duration
                                                    (keyword (str "osc." osc-num ".gate")) 1)
                               gate-off-time (Math/round (+ time (* duration quarter-note-ms)))
                               gate-off-event {(keyword (str "osc." osc-num ".gate")) 0}]
                           [{:time time :event gate-on-event :type :gate-on :osc osc-num}
                            {:time gate-off-time :event gate-off-event :type :gate-off :osc osc-num}])

                         (and has-freq? (not has-explicit-gate?))
                         [{:time time :event (assoc event (keyword (str "osc." osc-num ".gate")) 1)
                           :type :gate-on :osc osc-num}]

                         :else
                         [{:time time :event event :type :reg-write :osc osc-num}])))))
         (filter identity))))

(defn now []
  (Math/round (/ (js/Number (js/process.hrtime.bigint)) 1000000)))

(defn execute-event [port event-info]
  (let [{:keys [event osc type]} event-info]
    (js/console.log (str "EVENT at " (now) "ms:") (pr-str event-info))
    (p/do!
      (doseq [[k v] event]
        (let [key-name (name k)]
          (cond
            (re-matches #"osc\.\d+\.freq" key-name)
            (when-let [freq-hz (note->frequency v)]
              (js/console.log "Writing frequency" freq-hz "Hz to osc" osc)
              (write-frequency port osc freq-hz))
            
            (re-matches #"osc\.\d+\.gate" key-name)
            (do
              (js/console.log "Writing gate" v "to osc" osc)
              (write-gate port osc v)))))
      (cond
        (= type :gate-on) (swap! state update :active-gates conj osc)
        (= type :gate-off) (swap! state update :active-gates disj osc)))))

(defn schedule-event [port time-ms event-info]
  (let [now-ms (now)
        delay-ms (- time-ms now-ms)]
    (when (>= delay-ms 0)
      (let [timer (NanoTimer.)]
        (.setTimeout timer
                     (fn []
                       (execute-event port event-info))
                     ""
                     (str delay-ms "m"))
        (assoc event-info :timer timer)))))

(defn fire-immediate-gate-off [port osc]
  (js/console.log (now) "Firing immediate gate-off for osc" osc)
  (write-gate port osc 0))

(defn reconcile []
  (let [now-ms (now)
        state-val @state
        {:keys [loop-data start-time-ns scheduled active-gates port]} state-val]
    (when (and loop-data start-time-ns)
      (let [events-in-window (compute-events-in-window loop-data start-time-ns now-ms look-ahead-ms)
            expanded-window-events (expand-events events-in-window loop-data)
            window-map (reduce (fn [acc {:keys [time type osc] :as event}]
                                 (assoc acc [time type osc] event))
                               {} expanded-window-events)
            current-keys (set (keys scheduled))
            window-keys (set (keys window-map))
            to-add (set/difference window-keys current-keys)]
        
        (doseq [key to-add]
          (let [event-info (get window-map key)
                scheduled-event (schedule-event port (:time event-info) event-info)]
            (when scheduled-event
              (swap! state assoc-in [:scheduled key] scheduled-event))))
        
        (let [all-loop-events (compute-all-loop-events loop-data start-time-ns now-ms)
              expanded-all-events (expand-events all-loop-events loop-data)
              all-loop-map (reduce (fn [acc {:keys [time type osc] :as event}]
                                     (assoc acc [time type osc] event))
                                   {} expanded-all-events)
              all-loop-keys (set (keys all-loop-map))
              to-remove (set/difference current-keys all-loop-keys)]
          
          (doseq [key to-remove]
            (let [[_time type osc] key
                  event-info (get scheduled key)]
              (when-let [timer (:timer event-info)]
                (.clearTimeout timer))
              (swap! state update :scheduled dissoc key)
              (when (and (= type :gate-off)
                         (contains? active-gates osc))
                (fire-immediate-gate-off port osc)
                (swap! state update :active-gates disj osc)))))
        
        (doseq [[key {:keys [time]}] scheduled]
          (when (< time now-ms)
            (swap! state update :scheduled dissoc key)))))))

(defn audio-data-watcher [_key _atom old-state new-state]
  (when (and (not= (:loop-data old-state) (:loop-data new-state))
             (:port new-state))
    (js/console.log "Loop data changed, re-scheduling.")
    (reconcile)))

(defn start-reconciler []
  (reconcile)
  (let [timer (NanoTimer.)]
    (swap! state assoc :reconcile-timer timer)
    (.setInterval timer
                  reconcile
                  ""
                  (str reconciliation-interval-ms "m"))))

(defn start-audio-engine [port]
  (js/console.log "Audio engine starting.")
  (p/do!
    (initialize-sid port)
    (swap! state assoc
           :port port
           :start-time-ns (js/process.hrtime.bigint))
    (add-watch state :watcher audio-data-watcher)
    (start-reconciler)))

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

      (empty? arguments)
      (do
        (print-usage summary)
        (js/process.exit 1))

      :else
      (let [song-file (last arguments)]
        (when-not (fs/existsSync song-file)
          (println "Error: File does not exist:" song-file)
          (js/process.exit 1))
        (js/console.log "Watching:" song-file)
        (start-watcher song-file)
        (p/let [port-path (:port options)
                port (p/catch (open port-path) (fn [err] {:error err}))]
          (if (:error port)
            (do
              (js/console.error (.toString (:error port)))
              (println "Couldn't connect to the SIDBlaster.")
              (js/process.exit 1))
            (do
              (start-audio-engine port)
              (reload-loop-file song-file))))))))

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
