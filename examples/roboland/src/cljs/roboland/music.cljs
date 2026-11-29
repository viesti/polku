(ns roboland.music
  "Plays the looping background music with the Web Audio API, as Mine Valley does.
  Browsers start audio only after a click or key press, so the music begins with the first one.")

(def ^:private base "audio/roboland-loop")

;; The loop end is an exact sample count (32 bars at 48 kHz), so codec padding at the end
;; of the file never plays. The file's start is already crossfaded with what followed the
;; loop in the recording, so the wrap from the end back to the start is seamless.
(def ^:private loop-end (/ 3506048 48000))

(def ^:private volume 0.6)
(def ^:private fade 2)
(def ^:private muted-key "roboland-music-muted")

(defonce ^:private player
  (atom {:ctx nil :master nil :buffer nil :current nil
         :muted? (= "1" (try (js/localStorage.getItem muted-key) (catch :default _ nil)))}))

(defn- ext []
  (if (seq (.canPlayType (js/Audio.) "audio/ogg; codecs=opus")) "ogg" "m4a"))

(defn- load [^js ctx]
  (or (:buffer @player)
      (let [url (str base "." (ext))
            p (-> (js/fetch url)
                  (.then (fn [^js r]
                           (if (.-ok r)
                             (.arrayBuffer r)
                             (throw (js/Error. (str url ": " (.-status r)))))))
                  (.then #(.decodeAudioData ctx %)))]
        ;; a failed fetch is forgotten so the next attempt tries again
        (.catch p #(swap! player assoc :buffer nil))
        (swap! player assoc :buffer p)
        p)))

(defn- start! [^js ctx buffer]
  (let [now (.-currentTime ctx)
        src (.createBufferSource ctx)
        gain (.createGain ctx)]
    (set! (.-buffer src) buffer)
    (set! (.-loop src) true)
    (set! (.-loopStart src) 0)
    (set! (.-loopEnd src) loop-end)
    (.setValueAtTime (.-gain gain) 0 now)
    (.linearRampToValueAtTime (.-gain gain) 1 (+ now fade))
    (.connect (.connect src gain) (:master @player))
    (.start src now)
    (swap! player assoc :current {:src src :gain gain})))

(defn- stop! [^js ctx]
  (when-let [{:keys [^js src ^js gain]} (:current @player)]
    (let [t (.-currentTime ctx)
          g (.-gain gain)]
      (.cancelScheduledValues g t)
      (.setValueAtTime g (.-value g) t)
      (.linearRampToValueAtTime g 0 (+ t fade))
      (.stop src (+ t fade 0.05)))
    (swap! player assoc :current nil)))

(defn- sync!
  "Starts or stops the music so that it matches the mute setting."
  []
  (let [{:keys [^js ctx current muted? loading?]} @player]
    (when (and ctx (= "running" (.-state ctx)))
      (cond
        muted? (stop! ctx)
        (and (not current) (not loading?))
        (do (swap! player assoc :loading? true)
            (-> (load ctx)
                (.then (fn [buffer]
                         (swap! player assoc :loading? false)
                         (let [{:keys [current muted?]} @player]
                           (when (and (not current) (not muted?))
                             (start! ctx buffer)))))
                (.catch #(swap! player assoc :loading? false))))))))

(defn- unlock! []
  (let [{:keys [^js ctx]} @player]
    (if ctx
      (when (= "suspended" (.-state ctx))
        (.then (.resume ctx) sync!))
      (let [ctx (js/AudioContext.)
            master (.createGain ctx)]
        (set! (.. master -gain -value) volume)
        (.connect master (.-destination ctx))
        (swap! player assoc :ctx ctx :master master)
        (if (= "running" (.-state ctx))
          (sync!)
          (.then (.resume ctx) sync!))))))

(defonce listeners
  (do (.addEventListener js/window "pointerdown" #(unlock!))
      (.addEventListener js/window "keydown" #(unlock!))
      true))

(defn muted? [] (:muted? @player))

(defn toggle-muted!
  "Switches the music off or back on, remembering the choice in this browser."
  []
  (let [m (:muted? (swap! player update :muted? not))]
    (try (js/localStorage.setItem muted-key (if m "1" "0")) (catch :default _ nil))
    (sync!)
    m))
