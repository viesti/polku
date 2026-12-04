(ns demo.music
  "Plays looping background music with the Web Audio API and crossfades between tracks.
  The game names the track it wants on every frame with `want!`; browsers start audio
  only after a click or key press, so the music begins with the first one.")

(def ^:private base "audio/")

;; loop ends are exact sample counts, so codec padding at the end of a file never plays.
;; `:fade` is the crossfade in seconds into the track, and `:beat-fade` the shorter one
;; from the other track of its `:sync` pair.
(def ^:private tracks
  {:overworld-day {:file "overworld-day-loop" :loop-end (/ 851642 48000) :sync :overworld
                   :fade 2 :beat-fade 2}
   :overworld-night {:file "overworld-night-loop" :loop-end (/ 851641 48000) :sync :overworld
                     :fade 2 :beat-fade 2}
   :slime-hollow {:file "slime-hollow-loop" :loop-end (/ 3005218 48000) :fade 3}
   :boss-ground {:file "boss-ground-loop" :loop-end (/ 719360 48000) :sync :boss
                 :fade 0.5 :beat-fade 0.3}
   :boss-throw {:file "boss-throw-loop" :loop-end (/ 719360 48000) :sync :boss
                :fade 0.5 :beat-fade 0.3}
   ;; the Droid of Goo's fight from Sonic Pi, 8 bars at 128 BPM after Sam Aaron's
   ;; "rerezzed": the normal loop, the one while it lets out minions (doubled factory
   ;; loop, arp an octave up) and the one once its shield is broken (harsher arp,
   ;; snare and alarm); they switch on the beat
   :droid-normal {:file "droid-normal-loop" :loop-end (/ 720000 48000) :sync :droid
                  :fade 0.5 :beat-fade 0.3 :sprite :droid}
   :droid-deploy {:file "droid-deploy-loop" :loop-end (/ 720000 48000) :sync :droid
                  :fade 0.5 :beat-fade 0.3 :sprite :droid}
   :droid-exposed {:file "droid-exposed-loop" :loop-end (/ 720000 48000) :sync :droid
                   :fade 0.5 :beat-fade 0.3 :sprite :droid}
   :asteroid-drift {:file "asteroid-drift-loop" :loop-end (/ 1917184 48000) :fade 3}
   ;; 32 bars at 85 BPM from Sonic Pi: choir, wobble bass, pickaxe pings, an 8-bit lead,
   ;; bubbling lava and random lava showers
   :hotland {:file "hotland-loop" :loop-end (/ 4336941 48000) :fade 3}
   ;; Lava Lake's fight from Sonic Pi, 8 bars at 127.5 BPM: the normal loop, the one
   ;; for the lava flood (half-time beat, drone and glugging) and the one for the
   ;; two balls (doubled hats and a second lead voice); they switch on the beat
   :lava-lake-normal {:file "lava-lake-normal-loop" :loop-end (/ 722824 48000) :sync :lava
                      :fade 1 :beat-fade 0.3 :sprite :lava-lake}
   :lava-lake-flood {:file "lava-lake-flood-loop" :loop-end (/ 722824 48000) :sync :lava
                     :fade 1 :beat-fade 0.3 :sprite :lava-lake}
   :lava-lake-twins {:file "lava-lake-twins-loop" :loop-end (/ 722824 48000) :sync :lava
                     :fade 1 :beat-fade 0.3 :sprite :lava-lake}})

;; short sounds cut from one file; each clip is [start length] in seconds
(def ^:private sprites
  {:lava-lake {:file "lava-lake-moves"
               :clips {:hop [0 1.005] :crouch [1.255 1.205] :jump [2.71 1.505]
                       :slam [4.465 5.505] :tremble [10.22 2.005] :melt [12.475 4.905]
                       :reform [17.63 3.005] :split [20.885 3.505] :one-down [24.64 2.505]}}
   :droid {:file "droid-moves"
           :clips {:jump [0 1.005] :deploy [1.255 1.805] :shield [3.31 3.405] :laser [6.965 2.205]}}})

(def ^:private volume 0.6)
(def ^:private stop-fade 2)
(def ^:private muted-key "sandbox-music-muted")

(defonce ^:private player
  (atom {:ctx nil :master nil :buffers {} :current nil :wanted nil :radio nil
         :muted? (= "1" (try (js/localStorage.getItem muted-key) (catch :default _ nil)))}))

(defn- ext []
  (if (seq (.canPlayType (js/Audio.) "audio/ogg; codecs=opus")) "ogg" "m4a"))

(defn- load [ctx id]
  (or (get-in @player [:buffers id])
      (let [url (str base (:file (or (tracks id) (sprites id))) "." (ext))
            p (-> (js/fetch url)
                  (.then (fn [^js r]
                           (if (.-ok r)
                             (.arrayBuffer r)
                             (throw (js/Error. (str url ": " (.-status r)))))))
                  (.then #(.decodeAudioData ctx %)))]
        ;; a failed fetch is forgotten so the next request tries again
        (.catch p #(swap! player update :buffers dissoc id))
        (swap! player assoc-in [:buffers id] p)
        p)))

(defn- fade-out! [^js ctx entry fade]
  (when entry
    (let [t (.-currentTime ctx)
          g (.-gain ^js (:gain entry))]
      (.cancelScheduledValues g t)
      (.setValueAtTime g (.-value g) t)
      (.linearRampToValueAtTime g 0 (+ t fade))
      (.stop ^js (:src entry) (+ t fade 0.05)))))

(defn- start! [^js ctx id buffer]
  (let [{:keys [loop-end sync fade beat-fade]} (tracks id)
        now (.-currentTime ctx)
        prev (:current @player)
        radio (:radio @player)
        ;; a paused radio song goes on from where it stopped
        resume (when (= id (:id radio)) (:pos radio))
        ;; the tracks of a pair share chords and tempo, so the new one picks up on the same beat
        pair? (and (not resume) prev sync (= sync (:sync (tracks (:id prev)))))
        offset (cond resume resume
                     pair? (mod (- now (:started prev)) loop-end)
                     :else 0)
        fade (if pair? beat-fade fade)
        src (.createBufferSource ctx)
        gain (.createGain ctx)]
    (set! (.-buffer src) buffer)
    (set! (.-loop src) true)
    (set! (.-loopStart src) 0)
    (set! (.-loopEnd src) loop-end)
    (.setValueAtTime (.-gain gain) 0 now)
    (.linearRampToValueAtTime (.-gain gain) 1 (+ now fade))
    (.connect (.connect src gain) (:master @player))
    (.start src now offset)
    (fade-out! ctx prev fade)
    (swap! player #(cond-> (assoc % :current {:id id :src src :gain gain :started (- now offset)})
                     resume (update :radio dissoc :pos)))))

(defn- sync!
  "Starts, switches or stops the music so that it matches the wanted track."
  []
  (let [{:keys [^js ctx current wanted muted? radio]} @player
        ;; a radio song plays instead of the area's music, and a paused one keeps it quiet
        target (cond muted? nil
                     radio (when-not (:paused? radio) (:id radio))
                     :else wanted)]
    (when (and ctx (= "running" (.-state ctx)) (not= target (:id current)))
      (if target
        (when-not (= target (:loading @player))
          (swap! player assoc :loading target)
          ;; the other track of a pair starts loading too, so switching to it later is instant
          (doseq [[id t] tracks
                  :when (and (:sync t) (= (:sync t) (:sync (tracks target))))]
            (load ctx id))
          ;; and the track's short sounds, so they play on time
          (when-let [s (:sprite (tracks target))] (load ctx s))
          (.then (load ctx target)
                 (fn [buffer]
                   (swap! player #(cond-> % (= target (:loading %)) (dissoc :loading)))
                   (let [{:keys [current wanted muted? radio]} @player
                         now-target (if radio (when-not (:paused? radio) (:id radio)) wanted)]
                     (when (and (= target now-target) (not muted?) (not= target (:id current)))
                       (start! ctx target buffer))))))
        (do (fade-out! ctx current (if (:paused? radio) 0.3 stop-fade))
            (swap! player assoc :current nil))))))

(defn want!
  "Names the track that should play, or nil for silence."
  [id]
  (when (not= id (:wanted @player))
    (swap! player assoc :wanted id)
    (sync!)))

(defn sfx!
  "Plays one short sound of a sprite over the music, unless the music is off."
  [sprite clip]
  (let [{:keys [^js ctx muted?]} @player]
    (when-let [[offset length] (get-in sprites [sprite :clips clip])]
      (when (and ctx (not muted?) (= "running" (.-state ctx)))
        (.then (load ctx sprite)
               (fn [buffer]
                 (let [src (.createBufferSource ctx)]
                   (set! (.-buffer src) buffer)
                   (.connect src (:master @player))
                   (.start src (.-currentTime ctx) offset length))))))))

(defn radio
  "The radio's song as {:id :paused?}, or nil when the radio is off."
  []
  (some-> (:radio @player) (select-keys [:id :paused?])))

(defn radio-play!
  "Plays the song `id` on the radio instead of the area's music. Playing the paused
  song again goes on from where it stopped; another song starts from the beginning."
  [id]
  (swap! player (fn [{:keys [radio] :as p}]
                  (assoc p :radio (if (= id (:id radio)) (assoc radio :paused? false) {:id id}))))
  (sync!))

(defn radio-pause!
  "Pauses the radio's song, remembering where it was."
  []
  (let [{:keys [^js ctx current radio]} @player]
    (when (and radio (not (:paused? radio)))
      (let [pos (if (and ctx current (= (:id current) (:id radio)))
                  (mod (- (.-currentTime ctx) (:started current)) (:loop-end (tracks (:id radio))))
                  (:pos radio))]
        (swap! player assoc :radio (cond-> (assoc radio :paused? true) pos (assoc :pos pos)))
        (sync!)))))

(defn radio-stop!
  "Turns the radio off, so the area's music comes back."
  []
  (swap! player assoc :radio nil)
  (sync!))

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
