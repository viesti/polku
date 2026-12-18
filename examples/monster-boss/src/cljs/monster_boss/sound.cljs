(ns monster-boss.sound
  "Retro Web Audio API synthesizer for Monster Boss chiptune music and gameplay sound effects.
  Uses zero external audio files and attenuates distant off-screen effects cleanly.")

;; ---------------------------------------------------------------------------
;; Audio context & shared state (persists safely across hot reloads)

(defonce ^:private audio-state
  (atom {:ctx       nil
         :master    nil
         :noise-buf nil
         :muted?    false
         :music-id  nil
         :step      0}))

(def ^:private master-volume 0.42)

(defn- create-noise-buffer [^js ctx]
  (let [sr   (.-sampleRate ctx)
        len  (js/Math.floor (* sr 0.7))
        buf  (.createBuffer ctx 1 len sr)
        data (.getChannelData buf 0)]
    (dotimes [i len]
      (aset data i (- (* (js/Math.random) 2.0) 1.0)))
    buf))

(defn- ensure-ctx! []
  (let [{:keys [^js ctx]} @audio-state]
    (if ctx
      (do
        (when (= (.-state ctx) "suspended")
          (.catch (.resume ctx) (fn [_] nil)))
        ctx)
      (when-let [AudioCtx (or js/window.AudioContext js/window.webkitAudioContext)]
        (try
          (let [^js new-ctx (AudioCtx.)
                ^js master  (.createGain new-ctx)
                muted?      (:muted? @audio-state)]
            (set! (.. master -gain -value) (if muted? 0.0 master-volume))
            (.connect master (.-destination new-ctx))
            (swap! audio-state assoc
                   :ctx new-ctx
                   :master master
                   :noise-buf (create-noise-buffer new-ctx))
            new-ctx)
          (catch :default _
            nil))))))

(defn muted? []
  (:muted? @audio-state))

;; ---------------------------------------------------------------------------
;; Low-level synthesis primitives

(defn- tone!
  "Plays a shaped oscillator note on `ctx` routed to `master`."
  [^js ctx ^js master {:keys [type freq end-freq start dur gain filter-hz]
                       :or   {type "square" start 0 dur 0.12 gain 0.12}}]
  (when (and ctx master (> gain 0.002))
    (let [t0       (+ (.-currentTime ctx) start)
          t1       (+ t0 dur)
          ^js osc  (.createOscillator ctx)
          ^js env  (.createGain ctx)]
      (set! (.-type osc) type)
      (.setValueAtTime (.-frequency osc) (max 20 freq) t0)
      (when end-freq
        (.exponentialRampToValueAtTime (.-frequency osc) (max 20 end-freq) t1))
      (.setValueAtTime (.-gain env) 0.0001 t0)
      (.linearRampToValueAtTime (.-gain env) gain (+ t0 (min 0.012 (* dur 0.2))))
      (.exponentialRampToValueAtTime (.-gain env) 0.0001 t1)
      (if filter-hz
        (let [^js flt (.createBiquadFilter ctx)]
          (set! (.-type flt) "lowpass")
          (.setValueAtTime (.-frequency flt) filter-hz t0)
          (.connect osc flt)
          (.connect flt env))
        (.connect osc env))
      (.connect env master)
      (.start osc t0)
      (.stop osc (+ t1 0.015)))))

(defn- noise!
  "Plays a filtered white-noise burst for percussive hits, whooshes, crashes & explosions."
  [^js ctx ^js master ^js buf {:keys [filter-type freq end-freq q start dur gain]
                               :or   {filter-type "bandpass" freq 1200 q 1.2 start 0 dur 0.12 gain 0.14}}]
  (when (and ctx master buf (> gain 0.002))
    (let [t0      (+ (.-currentTime ctx) start)
          t1      (+ t0 dur)
          ^js src (.createBufferSource ctx)
          ^js flt (.createBiquadFilter ctx)
          ^js env (.createGain ctx)]
      (set! (.-buffer src) buf)
      (set! (.-type flt) filter-type)
      (.setValueAtTime (.-frequency flt) (max 40 freq) t0)
      (when end-freq
        (.exponentialRampToValueAtTime (.-frequency flt) (max 40 end-freq) t1))
      (.setValueAtTime (.-Q flt) q t0)
      (.setValueAtTime (.-gain env) 0.0001 t0)
      (.linearRampToValueAtTime (.-gain env) gain (+ t0 (min 0.008 (* dur 0.15))))
      (.exponentialRampToValueAtTime (.-gain env) 0.0001 t1)
      (.connect src flt)
      (.connect flt env)
      (.connect env master)
      (.start src t0)
      (.stop src (+ t1 0.02)))))

;; ---------------------------------------------------------------------------
;; Groovy twilight retro chiptune background music (A-minor playful monster groove)

(def ^:private note-hz
  {:E2  82.41  :F2  87.31  :G2  98.00  :Gs2 103.83 :A2  110.00
   :B2  123.47 :C3  130.81 :D3  146.83 :E3  164.81 :F3  174.61
   :G3  196.00 :Gs3 207.65 :A3  220.00 :B3  246.94 :C4  261.63
   :D4  293.66 :Ds4 311.13 :E4  329.63 :F4  349.23 :G4  392.00
   :Gs4 415.30 :A4  440.00 :B4  493.88 :C5  523.25 :D5  587.33
   :E5  659.25})

;; 32 eighth-note steps (4 bars at ~128 BPM)
(def ^:private lead-pattern
  [:A4  nil :C5  :B4  :A4  nil :E4  nil
   :F4  nil :A4  :G4  :E4  nil nil  nil
   :D4  nil :F4  :E4  :D4  :C4 :B3  nil
   :E4  :Gs4 :B4 :D5  :C5  :B4 :A4  nil])

(def ^:private bass-pattern
  [:A2  nil :E3  nil :A2  nil :G2  nil
   :F2  nil :C3  nil :E2  nil :G2  nil
   :D3  nil :A2  nil :D3  nil :B2  nil
   :E2  nil :Gs2 nil :E2  nil :Gs2 nil])

(defn- music-tick! []
  (let [{:keys [^js ctx ^js master ^js noise-buf muted? step]} @audio-state]
    (when (and ctx master (not muted?) (= (.-state ctx) "running"))
      (let [idx  (mod step 32)
            lead (nth lead-pattern idx)
            bass (nth bass-pattern idx)]
        (when-let [hz (get note-hz lead)]
          (tone! ctx master {:type "square" :freq hz :dur 0.16 :gain 0.045 :filter-hz 1350}))
        (when-let [hz (get note-hz bass)]
          (tone! ctx master {:type "triangle" :freq hz :dur 0.20 :gain 0.085 :filter-hz 620}))
        ;; Subtle retro offbeat hat & backbeat click
        (cond
          (or (= (mod idx 8) 4))
          (noise! ctx master noise-buf {:filter-type "bandpass" :freq 1900 :q 1.6 :dur 0.055 :gain 0.024})

          (odd? idx)
          (noise! ctx master noise-buf {:filter-type "highpass" :freq 5200 :q 0.9 :dur 0.025 :gain 0.012}))
        (swap! audio-state assoc :step (inc idx))))))

(defn start-music! []
  (when-not (:music-id @audio-state)
    (let [id (js/setInterval music-tick! 230)]
      (swap! audio-state assoc :music-id id))))

(defn stop-music! []
  (when-let [id (:music-id @audio-state)]
    (js/clearInterval id)
    (swap! audio-state assoc :music-id nil)))

(defn unlock!
  "Unlocks browser Web Audio on the first keypress or click and starts background music."
  []
  (when-let [^js ctx (ensure-ctx!)]
    (when (and (not (:muted? @audio-state)) (nil? (:music-id @audio-state)))
      (start-music!))
    ctx))

(defn set-muted! [muted?]
  (let [m (boolean muted?)]
    (swap! audio-state assoc :muted? m)
    (let [{:keys [^js ctx ^js master]} @audio-state]
      (when (and ctx master)
        (.setTargetAtTime (.-gain master) (if m 0.0 master-volume) (.-currentTime ctx) 0.02)))
    (if m
      (stop-music!)
      (unlock!))
    m))

(defn toggle-muted! []
  (set-muted! (not (:muted? @audio-state))))

;; ---------------------------------------------------------------------------
;; Gameplay sound effects (distance-scaled via optional `vol` in 0..1)

(defn- ready-nodes [vol]
  (let [v (max 0.0 (min 1.0 (or vol 1.0)))
        {:keys [^js ctx ^js master ^js noise-buf muted?]} @audio-state]
    (when (and ctx master (not muted?) (= (.-state ctx) "running") (> v 0.04))
      [ctx master noise-buf v])))

(defn play-dart-shot!
  "Crisp futuristic tranquilizer dart shot (pff-zzt!)."
  ([] (play-dart-shot! 1.0))
  ([vol]
   (when-let [[ctx master buf v] (ready-nodes vol)]
     (tone! ctx master {:type "triangle" :freq 1180 :end-freq 310 :dur 0.095 :gain (* 0.18 v)})
     (tone! ctx master {:type "sine"     :freq 1650 :end-freq 520 :dur 0.06  :gain (* 0.09 v)})
     (noise! ctx master buf {:filter-type "highpass" :freq 2400 :q 1.1 :dur 0.055 :gain (* 0.11 v)}))))

(defn play-sleep-hit!
  "Dreamy descending cartoon sleep chime when a dart tranquilizes an NPC or ally."
  ([] (play-sleep-hit! 1.0))
  ([vol]
   (when-let [[ctx master _ v] (ready-nodes vol)]
     (tone! ctx master {:type "sine" :freq 660 :end-freq 580 :start 0.00 :dur 0.11 :gain (* 0.15 v)})
     (tone! ctx master {:type "sine" :freq 523 :end-freq 440 :start 0.08 :dur 0.13 :gain (* 0.14 v)})
     (tone! ctx master {:type "triangle" :freq 392 :end-freq 310 :start 0.17 :dur 0.18 :gain (* 0.12 v)}))))

(defn play-player-sleep!
  "Longer playful lullaby descent when the active player monster gets tranquilized."
  []
  (when-let [[ctx master _ v] (ready-nodes 1.0)]
    (tone! ctx master {:type "triangle" :freq 784 :end-freq 720 :start 0.00 :dur 0.13 :gain (* 0.18 v)})
    (tone! ctx master {:type "triangle" :freq 659 :end-freq 600 :start 0.11 :dur 0.14 :gain (* 0.17 v)})
    (tone! ctx master {:type "sine"     :freq 523 :end-freq 460 :start 0.23 :dur 0.16 :gain (* 0.16 v)})
    (tone! ctx master {:type "sine"     :freq 392 :end-freq 294 :start 0.36 :dur 0.28 :gain (* 0.16 v)})))

(defn play-jump!
  "Bouncy retro jump boing (squelchier for slime ball)."
  ([vol slime?]
   (when-let [[ctx master _ v] (ready-nodes vol)]
     (if slime?
       (do
         (tone! ctx master {:type "sine"     :freq 175 :end-freq 610 :dur 0.14 :gain (* 0.16 v)})
         (tone! ctx master {:type "triangle" :freq 260 :end-freq 490 :start 0.04 :dur 0.10 :gain (* 0.09 v)}))
       (tone! ctx master {:type "square" :freq 195 :end-freq 470 :dur 0.12 :gain (* 0.10 v) :filter-hz 1500})))))

(defn play-grab!
  "Quick comic grab pop."
  ([] (play-grab! 1.0))
  ([vol]
   (when-let [[ctx master _ v] (ready-nodes vol)]
     (tone! ctx master {:type "triangle" :freq 260 :end-freq 560 :dur 0.08 :gain (* 0.17 v)}))))

(defn play-throw!
  "Airy retro throw whoosh."
  ([] (play-throw! 1.0))
  ([vol]
   (when-let [[ctx master buf v] (ready-nodes vol)]
     (noise! ctx master buf {:filter-type "bandpass" :freq 950 :end-freq 260 :q 1.3 :dur 0.14 :gain (* 0.16 v)})
     (tone! ctx master {:type "triangle" :freq 320 :end-freq 540 :dur 0.09 :gain (* 0.10 v)}))))

(defn play-thud!
  "Cartoon bonk when a thrown citizen or officer lands or bowls into someone."
  ([] (play-thud! 1.0))
  ([vol]
   (when-let [[ctx master buf v] (ready-nodes vol)]
     (tone! ctx master {:type "triangle" :freq 165 :end-freq 52 :dur 0.12 :gain (* 0.22 v)})
     (noise! ctx master buf {:filter-type "lowpass" :freq 700 :q 0.9 :dur 0.08 :gain (* 0.14 v)}))))

(defn play-punch!
  "Snappy comic boxing punch smack + mini backward tumble boing."
  ([] (play-punch! 1.0))
  ([vol]
   (when-let [[ctx master buf v] (ready-nodes vol)]
     (noise! ctx master buf {:filter-type "bandpass" :freq 1400 :q 1.1 :dur 0.075 :gain (* 0.22 v)})
     (tone! ctx master {:type "square" :freq 240 :end-freq 78 :dur 0.09 :gain (* 0.16 v) :filter-hz 1100})
     (tone! ctx master {:type "sine"   :freq 210 :end-freq 340 :start 0.06 :dur 0.09 :gain (* 0.11 v)})
     (tone! ctx master {:type "sine"   :freq 340 :end-freq 165 :start 0.14 :dur 0.11 :gain (* 0.10 v)}))))

(defn play-phone-call!
  "Short phone ring chirp when a citizen dials the police."
  ([] (play-phone-call! 1.0))
  ([vol]
   (when-let [[ctx master _ v] (ready-nodes vol)]
     (tone! ctx master {:type "sine" :freq 1180 :start 0.00 :dur 0.06 :gain (* 0.09 v)})
     (tone! ctx master {:type "sine" :freq 1480 :start 0.07 :dur 0.06 :gain (* 0.09 v)})
     (tone! ctx master {:type "sine" :freq 1180 :start 0.16 :dur 0.06 :gain (* 0.08 v)}))))

(defn play-siren!
  "Classic short two-tone police siren wail on dispatch / arrival."
  ([] (play-siren! 1.0))
  ([vol]
   (when-let [[ctx master _ v] (ready-nodes vol)]
     (tone! ctx master {:type "triangle" :freq 620 :end-freq 880 :start 0.00 :dur 0.24 :gain (* 0.13 v)})
     (tone! ctx master {:type "triangle" :freq 880 :end-freq 600 :start 0.24 :dur 0.26 :gain (* 0.12 v)}))))

(defn play-car-enter!
  "Car door clunk + quick engine rev."
  ([] (play-car-enter! 1.0))
  ([vol]
   (when-let [[ctx master _ v] (ready-nodes vol)]
     (tone! ctx master {:type "triangle" :freq 140 :end-freq 70  :start 0.00 :dur 0.07 :gain (* 0.18 v)})
     (tone! ctx master {:type "sawtooth" :freq 82  :end-freq 195 :start 0.06 :dur 0.16 :gain (* 0.12 v) :filter-hz 520})
     (tone! ctx master {:type "sawtooth" :freq 195 :end-freq 120 :start 0.21 :dur 0.12 :gain (* 0.09 v) :filter-hz 460}))))

(defn play-car-exit!
  "Short car door shut."
  ([] (play-car-exit! 1.0))
  ([vol]
   (when-let [[ctx master _ v] (ready-nodes vol)]
     (tone! ctx master {:type "triangle" :freq 150 :end-freq 65 :dur 0.08 :gain (* 0.16 v)}))))

(defn play-car-crash!
  "Metallic car-to-car crunch and clang."
  ([] (play-car-crash! 1.0))
  ([vol]
   (when-let [[ctx master buf v] (ready-nodes vol)]
     (noise! ctx master buf {:filter-type "bandpass" :freq 950 :end-freq 280 :q 0.9 :dur 0.24 :gain (* 0.28 v)})
     (tone! ctx master {:type "sawtooth" :freq 220 :end-freq 68 :dur 0.20 :gain (* 0.18 v) :filter-hz 900})
     (tone! ctx master {:type "square"   :freq 311 :end-freq 140 :dur 0.14 :gain (* 0.11 v) :filter-hz 1200}))))

(defn play-explosion!
  "Chunky retro car explosion boom."
  ([] (play-explosion! 1.0))
  ([vol]
   (when-let [[ctx master buf v] (ready-nodes vol)]
     (tone! ctx master {:type "sawtooth" :freq 135 :end-freq 26 :dur 0.48 :gain (* 0.26 v) :filter-hz 360})
     (noise! ctx master buf {:filter-type "lowpass" :freq 920 :end-freq 130 :q 0.8 :dur 0.62 :gain (* 0.34 v)})
     (noise! ctx master buf {:filter-type "bandpass" :freq 420 :q 1.1 :start 0.06 :dur 0.45 :gain (* 0.20 v)}))))

(defn play-dumpster-put!
  "Hollow steel dumpster lid clank when stuffing someone inside."
  ([] (play-dumpster-put! 1.0))
  ([vol]
   (when-let [[ctx master buf v] (ready-nodes vol)]
     (tone! ctx master {:type "triangle" :freq 230 :end-freq 95  :start 0.00 :dur 0.13 :gain (* 0.20 v)})
     (tone! ctx master {:type "square"   :freq 520 :end-freq 340 :start 0.03 :dur 0.08 :gain (* 0.09 v) :filter-hz 1300})
     (noise! ctx master buf {:filter-type "bandpass" :freq 1250 :q 1.6 :dur 0.09 :gain (* 0.14 v)}))))

(defn play-dumpster-lift!
  "Lid pop + rising lift sound when pulling someone back out of a dumpster."
  ([] (play-dumpster-lift! 1.0))
  ([vol]
   (when-let [[ctx master _ v] (ready-nodes vol)]
     (tone! ctx master {:type "triangle" :freq 190 :end-freq 460 :dur 0.12 :gain (* 0.17 v)})
     (tone! ctx master {:type "square"   :freq 420 :end-freq 640 :start 0.05 :dur 0.08 :gain (* 0.08 v) :filter-hz 1400}))))

(defn play-rescue!
  "Cheerful 3-note chime when a citizen frees someone from a dumpster."
  ([] (play-rescue! 1.0))
  ([vol]
   (when-let [[ctx master _ v] (ready-nodes vol)]
     (tone! ctx master {:type "triangle" :freq 523 :start 0.00 :dur 0.09 :gain (* 0.14 v)})
     (tone! ctx master {:type "triangle" :freq 659 :start 0.07 :dur 0.09 :gain (* 0.14 v)})
     (tone! ctx master {:type "triangle" :freq 784 :start 0.14 :dur 0.15 :gain (* 0.15 v)}))))

(defn play-rifle-steal!
  "Sparkly metallic pickup sound when stealing a tranquilizer rifle."
  ([] (play-rifle-steal! 1.0))
  ([vol]
   (when-let [[ctx master _ v] (ready-nodes vol)]
     (tone! ctx master {:type "square" :freq 523  :start 0.00 :dur 0.07 :gain (* 0.11 v) :filter-hz 1800})
     (tone! ctx master {:type "square" :freq 784  :start 0.06 :dur 0.07 :gain (* 0.11 v) :filter-hz 2000})
     (tone! ctx master {:type "sine"   :freq 1046 :start 0.12 :dur 0.14 :gain (* 0.13 v)}))))

(defn play-switch!
  "Playful magical arpeggio when switching to another monster."
  []
  (when-let [[ctx master _ v] (ready-nodes 1.0)]
    (tone! ctx master {:type "triangle" :freq 392 :start 0.00 :dur 0.07 :gain (* 0.14 v)})
    (tone! ctx master {:type "triangle" :freq 523 :start 0.05 :dur 0.07 :gain (* 0.14 v)})
    (tone! ctx master {:type "triangle" :freq 659 :start 0.10 :dur 0.07 :gain (* 0.14 v)})
    (tone! ctx master {:type "sine"     :freq 784 :start 0.15 :dur 0.13 :gain (* 0.15 v)})))

(defn play-boss-appear!
  "Dramatic low retro boss warning horn fanfare."
  []
  (when-let [[ctx master buf v] (ready-nodes 1.0)]
    (tone! ctx master {:type "sawtooth" :freq 130.8 :end-freq 128 :start 0.00 :dur 0.16 :gain (* 0.16 v) :filter-hz 620})
    (tone! ctx master {:type "sawtooth" :freq 155.6 :end-freq 152 :start 0.16 :dur 0.16 :gain (* 0.17 v) :filter-hz 680})
    (tone! ctx master {:type "sawtooth" :freq 185.0 :end-freq 92  :start 0.32 :dur 0.36 :gain (* 0.20 v) :filter-hz 760})
    (noise! ctx master buf {:filter-type "lowpass" :freq 420 :q 1.0 :start 0.32 :dur 0.28 :gain (* 0.18 v)})))

(defn play-boss-jump!
  "Heavy booming spring launch when a giant boss leaps high into the air."
  ([] (play-boss-jump! 1.0))
  ([vol]
   (when-let [[ctx master buf v] (ready-nodes vol)]
     (tone! ctx master {:type "sawtooth" :freq 78  :end-freq 260 :dur 0.22 :gain (* 0.17 v) :filter-hz 540})
     (tone! ctx master {:type "triangle" :freq 110 :end-freq 340 :dur 0.19 :gain (* 0.14 v)})
     (noise! ctx master buf {:filter-type "bandpass" :freq 360 :end-freq 820 :q 1.1 :dur 0.16 :gain (* 0.12 v)}))))

(defn play-boss-stomp!
  "Seismic ground-shaking thud when a giant boss lands."
  ([] (play-boss-stomp! 1.0))
  ([vol]
   (when-let [[ctx master buf v] (ready-nodes vol)]
     (tone! ctx master {:type "sawtooth" :freq 115 :end-freq 28 :dur 0.32 :gain (* 0.26 v) :filter-hz 320})
     (tone! ctx master {:type "sine"     :freq 92  :end-freq 30 :dur 0.30 :gain (* 0.24 v)})
     (noise! ctx master buf {:filter-type "lowpass" :freq 580 :end-freq 110 :q 0.9 :dur 0.34 :gain (* 0.28 v)}))))

(defn play-boss-defeat!
  "Satisfying boss collapse boom + triumphant retro victory chime."
  []
  (when-let [[ctx master buf v] (ready-nodes 1.0)]
    (noise! ctx master buf {:filter-type "lowpass" :freq 850 :end-freq 120 :q 0.9 :dur 0.50 :gain (* 0.26 v)})
    (tone! ctx master {:type "sawtooth" :freq 160 :end-freq 36 :dur 0.42 :gain (* 0.20 v) :filter-hz 480})
    (tone! ctx master {:type "triangle" :freq 523 :start 0.24 :dur 0.10 :gain (* 0.15 v)})
    (tone! ctx master {:type "triangle" :freq 659 :start 0.33 :dur 0.10 :gain (* 0.16 v)})
    (tone! ctx master {:type "triangle" :freq 784 :start 0.42 :dur 0.12 :gain (* 0.16 v)})
    (tone! ctx master {:type "sine"     :freq 1046 :start 0.52 :dur 0.24 :gain (* 0.18 v)})))

(defn play-boss-horn!
  "Heavy double-blast excavator air horn (TÖÖT-TÖÖT!) when calling mini-excavators."
  ([] (play-boss-horn! 1.0))
  ([vol]
   (when-let [[ctx master _ v] (ready-nodes vol)]
     ;; First horn blast
     (tone! ctx master {:type "sawtooth" :freq 185 :end-freq 182 :start 0.00 :dur 0.20 :gain (* 0.16 v) :filter-hz 820})
     (tone! ctx master {:type "sawtooth" :freq 233 :end-freq 230 :start 0.00 :dur 0.20 :gain (* 0.14 v) :filter-hz 880})
     ;; Second longer horn blast
     (tone! ctx master {:type "sawtooth" :freq 185 :end-freq 176 :start 0.26 :dur 0.34 :gain (* 0.18 v) :filter-hz 860})
     (tone! ctx master {:type "sawtooth" :freq 233 :end-freq 222 :start 0.26 :dur 0.34 :gain (* 0.15 v) :filter-hz 920}))))

(defn play-boss-sculpt!
  "Snowy packing & molding swoosh when the giant snowman sculpts mini-snowmen."
  ([] (play-boss-sculpt! 1.0))
  ([vol]
   (when-let [[ctx master buf v] (ready-nodes vol)]
     (noise! ctx master buf {:filter-type "bandpass" :freq 1100 :end-freq 650 :q 1.4 :start 0.00 :dur 0.22 :gain (* 0.16 v)})
     (noise! ctx master buf {:filter-type "bandpass" :freq 1350 :end-freq 780 :q 1.4 :start 0.24 :dur 0.24 :gain (* 0.16 v)})
     (tone! ctx master {:type "sine" :freq 440 :end-freq 660 :start 0.38 :dur 0.14 :gain (* 0.10 v)}))))

(defn play-boss-sketch!
  "Rapid pencil scribble scratch-scratch sound when the giant stickman draws mini-stickmen."
  ([] (play-boss-sketch! 1.0))
  ([vol]
   (when-let [[ctx master buf v] (ready-nodes vol)]
     (noise! ctx master buf {:filter-type "highpass" :freq 2200 :q 1.5 :start 0.00 :dur 0.11 :gain (* 0.14 v)})
     (noise! ctx master buf {:filter-type "highpass" :freq 2600 :q 1.6 :start 0.14 :dur 0.11 :gain (* 0.14 v)})
     (noise! ctx master buf {:filter-type "highpass" :freq 2400 :q 1.5 :start 0.28 :dur 0.14 :gain (* 0.15 v)})
     (tone! ctx master {:type "triangle" :freq 580 :end-freq 820 :start 0.36 :dur 0.10 :gain (* 0.08 v)}))))

(defn play-minion-pop!
  "Snappy 1-hit pop when defeating a boss minion."
  ([] (play-minion-pop! 1.0))
  ([vol]
   (when-let [[ctx master buf v] (ready-nodes vol)]
     (tone! ctx master {:type "triangle" :freq 380 :end-freq 120 :dur 0.11 :gain (* 0.20 v)})
     (tone! ctx master {:type "square"   :freq 620 :end-freq 880 :start 0.04 :dur 0.08 :gain (* 0.10 v) :filter-hz 1800})
     (noise! ctx master buf {:filter-type "bandpass" :freq 1300 :q 1.2 :dur 0.08 :gain (* 0.14 v)}))))

(defn play-boss-mummy!
  "Mystical ancient sand-rising rumble + Egyptian shimmer when the Giant Mummy raises mini-mummies from the sand."
  ([] (play-boss-mummy! 1.0))
  ([vol]
   (when-let [[ctx master buf v] (ready-nodes vol)]
     (noise! ctx master buf {:filter-type "bandpass" :freq 720 :end-freq 1350 :q 1.1 :start 0.00 :dur 0.48 :gain (* 0.18 v)})
     (tone! ctx master {:type "triangle" :freq 293.7 :start 0.00 :dur 0.11 :gain (* 0.13 v)})
     (tone! ctx master {:type "triangle" :freq 311.1 :start 0.10 :dur 0.11 :gain (* 0.13 v)})
     (tone! ctx master {:type "triangle" :freq 370.0 :start 0.20 :dur 0.12 :gain (* 0.14 v)})
     (tone! ctx master {:type "sine"     :freq 440.0 :start 0.31 :dur 0.22 :gain (* 0.14 v)}))))

(defn play-news-jingle!
  "Crisp 4-note retro TV breaking news broadcast stinger."
  []
  (when-let [[ctx master _ v] (ready-nodes 0.85)]
    (tone! ctx master {:type "triangle" :freq 659.3 :start 0.00 :dur 0.065 :gain (* 0.11 v)})
    (tone! ctx master {:type "triangle" :freq 784.0 :start 0.06 :dur 0.065 :gain (* 0.11 v)})
    (tone! ctx master {:type "triangle" :freq 987.8 :start 0.12 :dur 0.065 :gain (* 0.11 v)})
    (tone! ctx master {:type "sine"     :freq 1318.5 :start 0.18 :dur 0.15 :gain (* 0.12 v)})))

(defn play-map-piece!
  "Sparkly 4-note discovery chime when a defeated boss awards a new map piece."
  []
  (when-let [[ctx master _ v] (ready-nodes 1.0)]
    (tone! ctx master {:type "triangle" :freq 523.3  :start 0.00 :dur 0.10 :gain (* 0.16 v)})
    (tone! ctx master {:type "triangle" :freq 659.3  :start 0.09 :dur 0.10 :gain (* 0.16 v)})
    (tone! ctx master {:type "triangle" :freq 784.0  :start 0.18 :dur 0.12 :gain (* 0.17 v)})
    (tone! ctx master {:type "sine"     :freq 1046.5 :start 0.28 :dur 0.28 :gain (* 0.18 v)})))

(defn play-map-complete!
  "Grand triumphant fanfare when all 4 map pieces assemble into the complete map unlocking Story Mode!"
  []
  (when-let [[ctx master _ v] (ready-nodes 1.0)]
    (tone! ctx master {:type "triangle" :freq 523.3  :start 0.00 :dur 0.10 :gain (* 0.17 v)})
    (tone! ctx master {:type "triangle" :freq 659.3  :start 0.09 :dur 0.10 :gain (* 0.17 v)})
    (tone! ctx master {:type "triangle" :freq 784.0  :start 0.18 :dur 0.10 :gain (* 0.18 v)})
    (tone! ctx master {:type "triangle" :freq 1046.5 :start 0.27 :dur 0.14 :gain (* 0.19 v)})
    (tone! ctx master {:type "sine"     :freq 987.8  :start 0.40 :dur 0.10 :gain (* 0.15 v)})
    (tone! ctx master {:type "sine"     :freq 1318.5 :start 0.49 :dur 0.36 :gain (* 0.20 v)})))

(defn play-ghost-zap!
  "Crisp electric laser zap when the ghost hits a factory security hazard."
  []
  (when-let [[ctx master buf v] (ready-nodes 1.0)]
    (tone! ctx master {:type "sawtooth" :freq 720 :end-freq 110 :dur 0.24 :gain (* 0.18 v) :filter-hz 1400})
    (noise! ctx master buf {:filter-type "bandpass" :freq 1800 :end-freq 400 :q 1.4 :dur 0.22 :gain (* 0.22 v)})))

(defn play-story-win!
  "Joyful ghostly freedom fanfare when escaping the creepy factory!"
  []
  (when-let [[ctx master _ v] (ready-nodes 1.0)]
    (tone! ctx master {:type "sine"     :freq 587.3  :start 0.00 :dur 0.11 :gain (* 0.16 v)})
    (tone! ctx master {:type "sine"     :freq 740.0  :start 0.10 :dur 0.11 :gain (* 0.16 v)})
    (tone! ctx master {:type "sine"     :freq 880.0  :start 0.20 :dur 0.12 :gain (* 0.17 v)})
    (tone! ctx master {:type "triangle" :freq 1174.7 :start 0.32 :dur 0.34 :gain (* 0.19 v)})))

(defn play-drone-alert!
  "Sharp two-tone security radar alert when a patrolling factory drone spots the ghost in its spotlight."
  []
  (when-let [[ctx master _ v] (ready-nodes 0.9)]
    (tone! ctx master {:type "square" :freq 880.0  :start 0.00 :dur 0.08 :gain (* 0.11 v) :filter-hz 2200})
    (tone! ctx master {:type "square" :freq 1318.5 :start 0.09 :dur 0.11 :gain (* 0.12 v) :filter-hz 2400})))

(defn play-drone-laser!
  "Crisp sci-fi pew when an alerted factory drone fires a red laser bolt toward the ghost."
  []
  (when-let [[ctx master _ v] (ready-nodes 0.95)]
    (tone! ctx master {:type "sawtooth" :freq 1120.0 :end-freq 260.0 :dur 0.15 :gain (* 0.13 v) :filter-hz 2100})
    (tone! ctx master {:type "triangle" :freq 680.0  :end-freq 190.0 :dur 0.13 :gain (* 0.10 v)})))

(defn play-ghosts-freed!
  "Sparkling glass-capsule release + grand joyful liberation fanfare when all imprisoned ghosts are freed!"
  []
  (when-let [[ctx master buf v] (ready-nodes 1.0)]
    ;; Sparkling glass shatter shimmer
    (noise! ctx master buf {:filter-type "highpass" :freq 2600 :q 1.2 :start 0.00 :dur 0.22 :gain (* 0.16 v)})
    (tone! ctx master {:type "sine"     :freq 1568.0 :end-freq 2093.0 :start 0.02 :dur 0.12 :gain (* 0.11 v)})
    ;; Uplifting multi-ghost freedom fanfare
    (tone! ctx master {:type "triangle" :freq 523.3  :start 0.12 :dur 0.12 :gain (* 0.16 v)})
    (tone! ctx master {:type "triangle" :freq 659.3  :start 0.22 :dur 0.12 :gain (* 0.17 v)})
    (tone! ctx master {:type "triangle" :freq 784.0  :start 0.32 :dur 0.14 :gain (* 0.18 v)})
    (tone! ctx master {:type "sine"     :freq 1046.5 :start 0.44 :dur 0.16 :gain (* 0.19 v)})
    (tone! ctx master {:type "sine"     :freq 1318.5 :start 0.56 :dur 0.42 :gain (* 0.20 v)})))

(defn play-villain-rant!
  "Dramatic angry aristocratic villain sting when he discovers the ghosts have escaped!"
  []
  (when-let [[ctx master _ v] (ready-nodes 1.0)]
    (tone! ctx master {:type "sawtooth" :freq 220.0 :end-freq 185.0 :start 0.00 :dur 0.18 :gain (* 0.15 v) :filter-hz 950})
    (tone! ctx master {:type "sawtooth" :freq 207.7 :end-freq 174.6 :start 0.18 :dur 0.18 :gain (* 0.15 v) :filter-hz 950})
    (tone! ctx master {:type "sawtooth" :freq 196.0 :end-freq 130.8 :start 0.36 :dur 0.36 :gain (* 0.17 v) :filter-hz 900})))

(defn play-droid-roll-out!
  "Heavy mechanical siren + bass thump as the wheeled Destroyer Droids deploy!"
  []
  (when-let [[ctx master buf v] (ready-nodes 0.95)]
    (tone! ctx master {:type "square" :freq 440.0 :end-freq 660.0 :start 0.00 :dur 0.16 :gain (* 0.12 v) :filter-hz 1500})
    (tone! ctx master {:type "square" :freq 440.0 :end-freq 660.0 :start 0.20 :dur 0.16 :gain (* 0.12 v) :filter-hz 1500})
    (tone! ctx master {:type "triangle" :freq 120.0 :end-freq 55.0 :start 0.12 :dur 0.26 :gain (* 0.19 v)})
    (noise! ctx master buf {:filter-type "lowpass" :freq 450 :start 0.10 :dur 0.28 :gain (* 0.16 v)})))

(defn play-droid-grab!
  "Snappy metallic claw clamp sound when a Destroyer Droid snaps its giant hands!"
  []
  (when-let [[ctx master buf v] (ready-nodes 0.9)]
    (tone! ctx master {:type "square" :freq 320.0 :end-freq 140.0 :dur 0.10 :gain (* 0.13 v) :filter-hz 1200})
    (noise! ctx master buf {:filter-type "bandpass" :freq 1500 :q 1.6 :dur 0.09 :gain (* 0.15 v)})))

(defn play-arm-launch!
  "Spring-loaded hydraulic metallic zip when a Destroyer Droid launches its stretching claw-hand!"
  []
  (when-let [[ctx master buf v] (ready-nodes 0.95)]
    (tone! ctx master {:type "sawtooth" :freq 240.0 :end-freq 780.0 :dur 0.16 :gain (* 0.12 v) :filter-hz 1900})
    (noise! ctx master buf {:filter-type "bandpass" :freq 1200 :end-freq 2400 :q 1.5 :dur 0.14 :gain (* 0.15 v)})))

(defn play-ghost-gasp!
  "Cute startled realization chime when the lounging ghost suddenly remembers its imprisoned friends!"
  []
  (when-let [[ctx master _ v] (ready-nodes 0.95)]
    (tone! ctx master {:type "sine"     :freq 440.0 :end-freq 880.0  :start 0.00 :dur 0.12 :gain (* 0.14 v)})
    (tone! ctx master {:type "triangle" :freq 659.3 :end-freq 1046.5 :start 0.10 :dur 0.18 :gain (* 0.15 v)})))

(defn play-teleporter-warp!
  "Swirling sci-fi portal warp whoosh + electric crackle when the Teleporter pulls the Ghost back to the factory!"
  []
  (when-let [[ctx master buf v] (ready-nodes 1.0)]
    (tone! ctx master {:type "sine"     :freq 190.0 :end-freq 980.0  :start 0.00 :dur 0.42 :gain (* 0.16 v)})
    (tone! ctx master {:type "triangle" :freq 320.0 :end-freq 1420.0 :start 0.14 :dur 0.44 :gain (* 0.14 v)})
    (tone! ctx master {:type "sawtooth" :freq 880.0 :end-freq 160.0  :start 0.48 :dur 0.36 :gain (* 0.13 v) :filter-hz 1400})
    (noise! ctx master buf {:filter-type "bandpass" :freq 900 :end-freq 2600 :q 1.8 :start 0.05 :dur 0.55 :gain (* 0.15 v)})))

(defn play-owl-hoot!
  "Deep nocturnal Eagle Owl twin hoot (huu-huu!) when a perched owl spots the Ghost and takes flight."
  []
  (when-let [[ctx master _ v] (ready-nodes 0.9)]
    (tone! ctx master {:type "sine"     :freq 315.0 :end-freq 265.0 :start 0.00 :dur 0.18 :gain (* 0.16 v)})
    (tone! ctx master {:type "triangle" :freq 295.0 :end-freq 235.0 :start 0.22 :dur 0.24 :gain (* 0.14 v)})))

(defn play-owl-swoop!
  "Crisp feathered air-whoosh and sharp warning chirp when an Eagle Owl swoops down at the Ghost."
  []
  (when-let [[ctx master buf v] (ready-nodes 0.9)]
    (tone! ctx master {:type "triangle" :freq 680.0 :end-freq 240.0 :start 0.00 :dur 0.20 :gain (* 0.11 v)})
    (noise! ctx master buf {:filter-type "bandpass" :freq 1400 :end-freq 520 :q 1.3 :start 0.02 :dur 0.24 :gain (* 0.16 v)})))
