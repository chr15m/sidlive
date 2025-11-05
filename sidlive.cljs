#!/usr/bin/env -S npx nbb
(ns sidlive
  {:clj-kondo/config '{:lint-as {promesa.core/let clojure.core/let
                                 promesa.core/loop clojure.core/loop
                                 promesa.core/recur clojure.core/recur}}}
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

(def SID_GATE 0x01)
(def SID_SYNC 0x02)
(def SID_RING_MOD 0x04)
(def SID_TEST 0x08)
(def SID_TRIANGLE 0x10)
(def SID_SAWTOOTH 0x20)
(def SID_PULSE 0x40)
(def SID_NOISE 0x80)

(def SID_FILTER_LP 0x10)
(def SID_FILTER_BP 0x20)
(def SID_FILTER_HP 0x40)
(def SID_3_OFF 0x80)
(def SID_VOLUME_MASK 0x0F)

(def initial-registers
  {0x04 SID_SAWTOOTH
   0x0B SID_SAWTOOTH
   0x12 SID_SAWTOOTH
   0x18 0x01   ; Register 0x18 is MODE_VOL
   #_#_ 0x18 (bit-or SID_3_OFF 0x0F)}) ; Register 0x18 is MODE_VOL

(def state (atom {:loop-data nil
                  :port nil
                  :start-time-ms nil
                  :scheduled {}
                  :active-gates #{}
                  :reconcile-timer nil
                  :registers initial-registers
                  :last-error nil}))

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

(defn pulse-width->sid-value
  "Convert pulse width percentage (0-100) to 12-bit SID value.
   50% duty cycle = 2048, which produces a square wave."
  [pw-percent]
  (let [clamped-percent (js/Math.max 0 (js/Math.min 100 pw-percent))
        sid-value (js/Math.round (* clamped-percent 40.95))]
    sid-value))

(defn filter-freq->sid-value
  "Convert filter frequency in Hz to 11-bit SID value (30-12000Hz)"
  [freq-hz]
  (let [min-freq 30
        max-freq 12000
        clamped-freq (js/Math.max min-freq (js/Math.min max-freq freq-hz))]
    (js/Math.round (* (/ (- clamped-freq min-freq) (- max-freq min-freq)) 2047))))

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
        #_ (js/console.log "Reg write:" (str "0x" (.toString register 16))
                        "=" (str "0x" (.toString value 16)))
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

(defn silence-sid
  "Write zeros to all SID registers to silence it"
  [port]
  (js/console.log "Silencing SID...")
  (p/do!
    (p/loop [reg 0]
      (when (< reg 0x19)
        (p/let [_ (write-sid-register port reg 0x00)]
          (p/recur (inc reg)))))
    (js/console.log "SID silenced.")))

(defn update-register
  "Update a register by OR'ing new bits with current value, optionally clearing bits with mask"
  [port register new-bits clear-mask]
  (let [current-value (get-in @state [:registers register] 0x00)
        cleared-value (if clear-mask
                        (bit-and current-value (bit-not clear-mask))
                        current-value)
        updated-value (bit-or cleared-value new-bits)]
    (when (not= current-value updated-value)
      (swap! state assoc-in [:registers register] updated-value)
      (write-sid-register port register updated-value))))

(defn initialize-sid
  "Initialize SID with basic settings for sound output"
  [port]
  (p/do!
    (doseq [[register value] initial-registers]
      (write-sid-register port register value))
    ;; Voice 1 envelope: instant attack (0), full decay (F)
    (write-sid-register port 0x05 0x00)
    (write-sid-register port 0x06 0xF0)
    ;; Voice 2 envelope: instant attack (0), full decay (F)
    (write-sid-register port 0x0C 0x00)
    (write-sid-register port 0x0D 0xF0)
    ;; Voice 3 envelope: instant attack (0), full decay (F)
    (write-sid-register port 0x13 0x00)
    (write-sid-register port 0x14 0xF0)
    ;; Voice 1 pulse width: 50% duty cycle (0x0800)
    (write-sid-register port 0x02 0x00)
    (write-sid-register port 0x03 0x08)
    ;; Voice 2 pulse width: 50% duty cycle (0x0800)
    (write-sid-register port 0x09 0x00)
    (write-sid-register port 0x0A 0x08)
    ;; Voice 3 pulse width: 50% duty cycle (0x0800)
    (write-sid-register port 0x10 0x00)
    (write-sid-register port 0x11 0x08)))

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

(defn validate-event-pair
  "Validate that an event pair is [number map]"
  [pair idx]
  (cond
    (not (or (vector? pair) (seq? pair)))
    {:valid false
     :error (str "Event at index " idx " is not a vector: " (pr-str pair))
     :suggestion "Events should be pairs like [0 {:osc.1.freq :A4}]"}
    
    (not= (count pair) 2)
    {:valid false
     :error (str "Event at index " idx " has " (count pair) " elements, expected 2: " (pr-str pair))
     :suggestion "Events should be pairs like [0 {:osc.1.freq :A4}]"}
    
    (not (number? (first pair)))
    {:valid false
     :error (str "Event time at index " idx " is not a number: " (pr-str (first pair)))
     :suggestion "Event times should be numbers representing beats, like [0 {...}] or [1.5 {...}]"}
    
    (not (map? (second pair)))
    {:valid false
     :error (str "Event data at index " idx " is not a map: " (pr-str (second pair)))
     :suggestion "Event data should be a map like {:osc.1.freq :A4 :osc.1.gate 1}"}
    
    :else
    {:valid true}))

(defn validate-events-structure
  "Validate the structure of events array, returning detailed error info"
  [events]
  (cond
    (not (or (vector? events) (seq? events)))
    {:valid false
     :error (str "Events is not a vector or sequence: " (type events))
     :suggestion "Events should be a vector like [0 {...} 1 {...}]"}
    
    (not (even? (count events)))
    {:valid false
     :error (str "Events has odd number of elements (" (count events) "), expected even number")
     :suggestion "Events should be pairs: [time1 event1 time2 event2 ...]"
     :received (str "First few elements: " (pr-str (take 6 events)))}
    
    :else
    (let [pairs (partition 2 events)
          validations (map-indexed (fn [idx pair]
                                     (assoc (validate-event-pair pair idx)
                                            :index idx
                                            :pair pair))
                                   pairs)
          first-error (first (filter #(not (:valid %)) validations))]
      (if first-error
        (dissoc first-error :valid :index :pair)
        {:valid true}))))

(defn validate-loop-data [data]
  (cond
    (not (map? data))
    {:valid false
     :error (str "Loop data is not a map: " (type data))
     :suggestion "Loop data should be a map like {:bpm 120 :events [...]}"}
    
    (not (contains? data :events))
    {:valid false
     :error "Loop data missing :events key"
     :suggestion "Loop data should contain {:events [0 {...} 1 {...} ...]}"}
    
    :else
    (let [events-validation (validate-events-structure (:events data))]
      (if (:valid events-validation)
        {:valid true}
        events-validation))))

(defn reload-loop-file [filename initial?]
  (p/let [result (p/catch
                   (load-file filename)
                   (fn [err]
                     (js/console.error "Error loading file:" filename)
                     (js/console.error (.toString err))
                     (if initial?
                       (js/console.error "Cannot start without valid loop data.")
                       (js/console.error "Keeping previous loop data."))
                     ::error))]
    (cond
      (= result ::error)
      (if initial?
        (do
          (js/console.log "Initial file load failed.")
          ::error)
        (js/console.log "File reload failed, using previous data."))
      
      :else
      (let [validation (validate-loop-data result)]
        (if (:valid validation)
          (do
            (swap! state assoc :loop-data result :last-error nil)
            (js/console.log "Loop data loaded successfully.")
            result)
          (do
            (js/console.error "\n=== ERROR IN LOOP DATA ===")
            (js/console.error "File:" filename)
            (js/console.error "Error:" (:error validation))
            (when (:suggestion validation)
              (js/console.error "Suggestion:" (:suggestion validation)))
            (when (:received validation)
              (js/console.error (:received validation)))
            (js/console.error "==========================\n")
            (swap! state assoc :last-error validation)
            (if initial?
              (do
                (js/console.log "Cannot start without valid loop data.")
                ::error)
              (js/console.log "Keeping previous loop data and continuing to play."))))))))

(defn start-watcher [song-file]
  (watch #js [song-file]
         (fn [_event-type filename]
           (js/console.log "Reloading" (basename filename))
           (p/catch
             (reload-loop-file filename false)
             (fn [err]
               (js/console.error "Error in file watcher:" err))))))

(defn group-events-by-time [events]
  (reduce (fn [acc [time event]]
            (let [updated (update acc time (fnil conj []) event)]
              #_ (when (> (count (get updated time)) 1)
                   (js/console.log "MERGING" (count (get updated time))
                                   "events at beat" time ":"
                                   (pr-str (get updated time))))
              updated))
          {}
          (partition 2 events)))

(defn compute-events-in-window [loop-data start-time-ms now-ms window-ms]
  (when (:events loop-data)
    (let [bpm (or (:bpm loop-data) 120)
          quarter-note-ms (/ 60000 bpm)
          bar-duration-ms (* quarter-note-ms 16)
          window-end-ms (+ now-ms window-ms)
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

(defn compute-all-loop-events [loop-data start-time-ms now-ms]
  (when (:events loop-data)
    (let [bpm (or (:bpm loop-data) 120)
          quarter-note-ms (/ 60000 bpm)
          bar-duration-ms (* quarter-note-ms 16)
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

(defn- get-all-osc-nums [event]
  (->> (keys event)
       (keep (fn [k]
               (when-let [match (re-matches #"osc\.(\d+)\..*" (name k))]
                 (js/Number (second match)))))
       distinct))

(defn- get-waveform-bits [event osc-num]
  (let [prefix (str "osc." osc-num ".wave.")]
    (bit-or
      (if (get event (keyword (str prefix "tri"))) SID_TRIANGLE 0)
      (if (get event (keyword (str prefix "saw"))) SID_SAWTOOTH 0)
      (if (get event (keyword (str prefix "sqr"))) SID_PULSE 0)
      (if (get event (keyword (str prefix "noise"))) SID_NOISE 0))))

(defn- get-filter-keys [event]
  (->> (keys event)
       (filter #(re-matches #"filter\..*" (name %)))))

(defn- expand-events [events-from-loop loop-data]
  (let [bpm (or (:bpm loop-data) 120)
        quarter-note-ms (/ 60000 bpm)]
    (->> events-from-loop
         (mapcat (fn [{:keys [time event]}]
                   (when (seq event)
                     (let [osc-nums (get-all-osc-nums event)
                           filter-keys (get-filter-keys event)
                           osc-events (mapcat
                                        (fn [osc-num]
                                          (let [freq-key (keyword (str "osc." osc-num ".freq"))
                                                gate-key (keyword (str "osc." osc-num ".gate"))
                                                duration-key (keyword (str "osc." osc-num ".duration"))
                                                has-freq? (contains? event freq-key)
                                                #_#_ has-explicit-gate? (contains? event gate-key)
                                                duration (or (get event duration-key) (when has-freq? 1))
                                                wave-bits (get-waveform-bits event osc-num)
                                                event-for-osc (let [adsr-keys (for [param ["attack" "decay" "sustain" "release"]]
                                                                                (keyword (str "osc." osc-num "." param)))]
                                                                (select-keys event
                                                                             (concat
                                                                               [freq-key gate-key]
                                                                               (for [wave ["tri" "saw" "sqr" "noise"]]
                                                                                 (keyword (str "osc." osc-num ".wave." wave)))
                                                                               [(keyword (str "osc." osc-num ".pulse-width"))]
                                                                               adsr-keys)))]
                                            #_ (js/console.log "EXPAND for osc" osc-num
                                                            "at time" time ":" (pr-str event-for-osc)
                                                            "duration:" duration
                                                            "has-freq?" has-freq?
                                                            "has-explicit-gate?" has-explicit-gate?
                                                            "wave-bits:" wave-bits)
                                            (cond
                                              duration
                                              (let [gate-on-event (assoc event-for-osc gate-key 1)
                                                    gate-off-time (Math/round (+ time (* duration quarter-note-ms)))
                                                    gate-off-event {gate-key 0}]
                                                [{:time time :event gate-on-event :type :gate-on :osc osc-num :wave-bits wave-bits}
                                                 {:time gate-off-time :event gate-off-event :type :gate-off :osc osc-num :wave-bits wave-bits}])

                                              has-freq?
                                              [{:time time :event (assoc event-for-osc gate-key 1)
                                                :type :gate-on :osc osc-num :wave-bits wave-bits}]

                                              :else
                                              [{:time time :event event-for-osc :type :reg-write :osc osc-num :wave-bits wave-bits}])))
                                        osc-nums)
                           filter-event (when (seq filter-keys)
                                          [{:time time
                                            :event (select-keys event filter-keys)
                                            :type :reg-write
                                            :osc :filter}])]
                       (concat osc-events filter-event)))))
         (filter identity))))

(defn now []
  (Math/round (/ (js/Number (js/process.hrtime.bigint)) 1000000)))

(defn execute-event [port event-info]
  (let [{:keys [event osc type wave-bits]} event-info]
    #_ (js/console.log (str "EVENT at " (now) "ms:") (pr-str event-info))
    (cond
      (= osc :filter)
      (p/do!
        (when-let [freq-hz (get event :filter.freq)]
          (let [sid-value (filter-freq->sid-value freq-hz)
                fc-lo (bit-and sid-value 0x07)
                fc-hi (bit-shift-right sid-value 3)]
            ; (js/console.log "Filter freq:" freq-hz sid-value fc-lo fc-hi)
            (p/do!
              (write-sid-register port 0x15 fc-lo)
              (write-sid-register port 0x16 fc-hi))))

        (let [res-present? (contains? event :filter.resonance)
              res (get event :filter.resonance)
              r-bits (if res-present? (bit-shift-left (js/Math.min 15 (js/Math.max 0 res)) 4) 0)
              r-mask (if res-present? 0xF0 0)

              f1-present? (contains? event :filter.osc.1)
              f2-present? (contains? event :filter.osc.2)
              f3-present? (contains? event :filter.osc.3)
              f1 (get event :filter.osc.1)
              f2 (get event :filter.osc.2)
              f3 (get event :filter.osc.3)

              rt-bits (bit-or (if (= 1 f1) 0x01 0) (if (= 1 f2) 0x02 0) (if (= 1 f3) 0x04 0))
              rt-mask (bit-or (if f1-present? 0x01 0) (if f2-present? 0x02 0) (if f3-present? 0x04 0))]
          (when (or res-present? f1-present? f2-present? f3-present?)
            (update-register port 0x17 (bit-or r-bits rt-bits) (bit-or r-mask rt-mask))))

        (let [lp-present? (contains? event :filter.mode.lp)
              bp-present? (contains? event :filter.mode.bp)
              hp-present? (contains? event :filter.mode.hp)
              lp (get event :filter.mode.lp)
              bp (get event :filter.mode.bp)
              hp (get event :filter.mode.hp)

              m-bits (bit-or (if (= 1 lp) SID_FILTER_LP 0) (if (= 1 bp) SID_FILTER_BP 0) (if (= 1 hp) SID_FILTER_HP 0))
              m-mask (bit-or (if lp-present? SID_FILTER_LP 0) (if bp-present? SID_FILTER_BP 0) (if hp-present? SID_FILTER_HP 0))]
          (when (or lp-present? bp-present? hp-present?)
            (update-register port 0x18 m-bits m-mask))))

      :else ; Oscillator event
      (p/do!
        (let [sorted-keys (sort-by
                            (fn [k]
                              (let [key-name (name k)]
                                (cond
                                  (re-matches #"osc\.\d+\.(attack|decay|sustain|release)" key-name) 0
                                  (re-matches #"osc\.\d+\.freq" key-name) 1
                                  (re-matches #"osc\.\d+\.pulse-width" key-name) 2
                                  (re-matches #"osc\.\d+\.wave\..*" key-name) 3
                                  (re-matches #"osc\.\d+\.gate" key-name) 4
                                  :else 5)))
                            (keys event))]
          (p/loop [ks sorted-keys]
            (when (seq ks)
              (p/let [k (first ks)
                      v (get event k)
                      key-name (name k)
                      _ (cond
                          (re-matches #"osc\.\d+\.freq" key-name)
                          (when-let [freq-hz (note->frequency v)]
                            (write-frequency port osc freq-hz))

                          (re-matches #"osc\.\d+\.pulse-width" key-name)
                          (when-let [base-reg (get-osc-registers osc)]
                            (let [pw-sid-value (pulse-width->sid-value v)
                                  pw-lo (bit-and pw-sid-value 0xFF)
                                  pw-hi (bit-and (bit-shift-right pw-sid-value 8) 0x0F)
                                  pw-lo-reg (+ base-reg 0x02)
                                  pw-hi-reg (+ base-reg 0x03)]
                              (p/do!
                                (write-sid-register port pw-lo-reg pw-lo)
                                (write-sid-register port pw-hi-reg pw-hi))))

                          (re-matches #"osc\.\d+\.wave\..*" key-name)
                          (when (and wave-bits (> wave-bits 0))
                            (when-let [base-reg (get-osc-registers osc)]
                              (let [ctrl-reg (+ base-reg 0x04)
                                    waveform-mask (bit-or SID_TRIANGLE SID_SAWTOOTH SID_PULSE SID_NOISE)]
                                (update-register port ctrl-reg wave-bits waveform-mask))))

                          (re-matches #"osc\.\d+\.gate" key-name)
                          (when-let [base-reg (get-osc-registers osc)]
                            (let [ctrl-reg (+ base-reg 0x04)]
                              (if (= v 1)
                                (update-register port ctrl-reg SID_GATE nil)
                                (update-register port ctrl-reg 0x00 SID_GATE))))

                          (re-matches #"osc\.\d+\.attack" key-name)
                          (when-let [base-reg (get-osc-registers osc)]
                            (let [ad-reg (+ base-reg 0x05)
                                  attack-val (js/Math.min 15 (js/Math.max 0 v))
                                  attack-bits (bit-shift-left attack-val 4)]
                              (update-register port ad-reg attack-bits 0xF0)))

                          (re-matches #"osc\.\d+\.decay" key-name)
                          (when-let [base-reg (get-osc-registers osc)]
                            (let [ad-reg (+ base-reg 0x05)
                                  decay-val (js/Math.min 15 (js/Math.max 0 v))]
                              (update-register port ad-reg decay-val 0x0F)))

                          (re-matches #"osc\.\d+\.sustain" key-name)
                          (when-let [base-reg (get-osc-registers osc)]
                            (let [sr-reg (+ base-reg 0x06)
                                  sustain-val (js/Math.min 15 (js/Math.max 0 v))
                                  sustain-bits (bit-shift-left sustain-val 4)]
                              (update-register port sr-reg sustain-bits 0xF0)))

                          (re-matches #"osc\.\d+\.release" key-name)
                          (when-let [base-reg (get-osc-registers osc)]
                            (let [sr-reg (+ base-reg 0x06)
                                  release-val (js/Math.min 15 (js/Math.max 0 v))]
                              (update-register port sr-reg release-val 0x0F))))]
                (p/recur (rest ks))))))
        (cond
          (= type :gate-on) (swap! state update :active-gates conj osc)
          (= type :gate-off) (swap! state update :active-gates disj osc))))))

(defn schedule-event [port now-ms time-ms event-info]
  (let [delay-ms (- time-ms now-ms)]
    #_ (js/console.log "SCHEDULE: now=" now-ms
                       "event-time=" time-ms
                       "delay=" delay-ms
                       "event=" (pr-str event-info))
    (when (>= delay-ms 0)
      (let [timer (NanoTimer.)]
        (.setTimeout timer
                     (fn []
                       (execute-event port event-info))
                     ""
                     (str delay-ms "m"))
        (assoc event-info :timer timer)))))

(defn fire-immediate-gate-off [port osc]
  ; (js/console.log (now) "Firing immediate gate-off for osc" osc)
  (when-let [base-reg (get-osc-registers osc)]
    (let [ctrl-reg (+ base-reg 0x04)]
      (update-register port ctrl-reg 0x00 SID_GATE))))

(defn has-gate-on-at-time? [scheduled time osc]
  (contains? scheduled [time :gate-on osc]))

(defn reconcile []
  (try
    (let [now-ms (now)
          state-val @state
          {:keys [loop-data start-time-ms last-error]} state-val]
      (when last-error
        (js/console.log "Continuing with previous loop data due to error in new file."))
      (when (and loop-data (nil? start-time-ms))
        (js/console.log "Setting start-time-ms to" now-ms)
        (swap! state assoc :start-time-ms now-ms))
      (let [state-val @state
            {:keys [loop-data start-time-ms scheduled active-gates port]} state-val]
        (when (and loop-data start-time-ms)
          (let [events-in-window (compute-events-in-window loop-data start-time-ms now-ms look-ahead-ms)
                expanded-window-events (expand-events events-in-window loop-data)
                #_#_
                _ (js/console.log "First events after start:"
                                       (pr-str (take 5 expanded-window-events)))
                window-map (reduce (fn [acc {:keys [time type osc] :as event}]
                                     (assoc acc [time type osc] event))
                                   {} expanded-window-events)
                current-keys (set (keys scheduled))
                window-keys (set (keys window-map))
                to-add (set/difference window-keys current-keys)]

            (doseq [key to-add]
              (let [[time type osc] key
                    event-info (get window-map key)]
                (if (and (= type :gate-off)
                         (has-gate-on-at-time? window-map time osc))
                  (js/console.log "SKIP gate-off at" time "for osc" osc "- gate-on at same time")
                  (let [scheduled-event (schedule-event port now-ms time event-info)]
                    (when scheduled-event
                      (swap! state assoc-in [:scheduled key] scheduled-event))))))

            (let [all-loop-events (compute-all-loop-events loop-data start-time-ms now-ms)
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
    (catch :default e
      (js/console.error "Error in reconcile (will continue):" (.toString e)))))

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
    (swap! state assoc :port port)
    (add-watch state :watcher audio-data-watcher)
    (start-reconciler)))

(defn setup-exit-handler []
  (let [exit-handler (fn [signal]
                       (js/console.log "Received" signal "- cleaning up...")
                       (when-let [port (:port @state)]
                         (p/let [_ (silence-sid port)]
                           (js/console.log "Cleanup complete.")
                           (js/process.exit 0))))]
    (.on js/process "SIGINT" #(exit-handler "SIGINT"))
    (.on js/process "SIGTERM" #(exit-handler "SIGTERM"))
    (.on js/process "exit" (fn [code]
                             (js/console.log "Process exiting with code" code)))
    (.on js/process "uncaughtException"
         (fn [error]
           (js/console.error "Uncaught exception:" (.toString error))
           (js/console.error "Stack:" (.-stack error))
           (js/console.error "This may be a bug in sidlive. Please report it if the error persists.")))
    (.on js/process "unhandledRejection"
         (fn [reason _promise]
           (js/console.error "Unhandled promise rejection:" reason)
           (js/console.error "This may be a bug in sidlive. Please report it if the error persists.")))))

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
        (setup-exit-handler)
        (js/console.log "Watching:" song-file)
        (start-watcher song-file)
        (p/let [port-path (:port options)
                port (p/catch (open port-path) (fn [err] {:error err}))]
          (if (:error port)
            (do
              (js/console.error (.toString (:error port)))
              (println "Couldn't connect to the SIDBlaster.")
              (js/process.exit 1))
            (p/let [_ (start-audio-engine port)
                    load-result (reload-loop-file song-file true)]
              (if (= load-result ::error)
                (do
                  (js/console.error "Failed to load initial song file. Exiting.")
                  (js/process.exit 1))
                (js/console.log "sidlive running. Press Ctrl+C to exit.")))))))))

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
