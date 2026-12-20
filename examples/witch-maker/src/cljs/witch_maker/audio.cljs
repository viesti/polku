(ns witch-maker.audio
  "Background music and sound effects, all synthesised with the Web Audio API.
  Browsers only allow sound after the person has interacted with the page, so
  everything starts from the first click.")

(def muted-key "witch-maker/muted")

(defonce state
  (atom {:ctx    nil
         :muted? (= "1" (js/localStorage.getItem muted-key))
         :mode   :calm      ; :calm on the maker page, :forest in the adventure
         :music  nil}))     ; {:next-time :step :drone [...] :timer id}

;; --- Plumbing ----------------------------------------------------------------

(defn- ctx [] (:ctx @state))
(defn- now [] (.-currentTime (ctx)))

(defn- midi->hz [m] (* 440 (js/Math.pow 2 (/ (- m 69) 12))))

(defn- build-graph [c]
  (let [master (.createGain c)
        music  (.createGain c)
        sfx    (.createGain c)
        delay  (.createDelay c 1.0)
        fb     (.createGain c)
        wet    (.createGain c)
        noise  (.createBuffer c 1 (* 2 (.-sampleRate c)) (.-sampleRate c))
        data   (.getChannelData noise 0)]
    (dotimes [i (.-length data)]
      (aset data i (- (* 2 (js/Math.random)) 1)))
    (set! (.. master -gain -value) 0.7)
    (set! (.. music -gain -value) 0.32)
    (set! (.. sfx -gain -value) 0.55)
    ;; a soft echo gives the music some space
    (set! (.. delay -delayTime -value) 0.38)
    (set! (.. fb -gain -value) 0.35)
    (set! (.. wet -gain -value) 0.4)
    (.connect music master)
    (.connect music delay)
    (.connect delay fb)
    (.connect fb delay)
    (.connect delay wet)
    (.connect wet master)
    (.connect sfx master)
    (.connect master (.-destination c))
    {:master master :music-bus music :sfx-bus sfx :noise noise}))

(defn- ensure-ctx!
  "Creates the audio context on first use, and wakes it if the browser paused it."
  []
  (when-not (ctx)
    (when-let [AC (or js/window.AudioContext js/window.webkitAudioContext)]
      (let [c (AC.)]
        (swap! state merge {:ctx c} (build-graph c)))))
  (when-let [c (ctx)]
    (when (= "suspended" (.-state c)) (.resume c)))
  (ctx))

(defn- env!
  "Shapes `param` into a quick attack and an exponential fade."
  [param t attack peak dur]
  (.setValueAtTime param 0.0001 t)
  (.linearRampToValueAtTime param peak (+ t attack))
  (.exponentialRampToValueAtTime param 0.0001 (+ t dur)))

(defn- tone!
  "One oscillator note. :freq can glide to :to over the note."
  [{:keys [type freq to t dur peak attack dest detune vibrato]
    :or   {type "sine" peak 0.3 attack 0.01 detune 0}}]
  (let [c   (ctx)
        o   (.createOscillator c)
        g   (.createGain c)
        t   (or t (now))]
    (set! (.-type o) type)
    (.setValueAtTime (.-frequency o) freq t)
    (when to (.exponentialRampToValueAtTime (.-frequency o) to (+ t dur)))
    (set! (.. o -detune -value) detune)
    (when vibrato
      (let [lfo  (.createOscillator c)
            lg   (.createGain c)]
        (set! (.. lfo -frequency -value) 5)
        (set! (.. lg -gain -value) vibrato)
        (.connect lfo lg)
        (.connect lg (.-frequency o))
        (.start lfo t)
        (.stop lfo (+ t dur 0.1))))
    (env! (.-gain g) t attack peak dur)
    (.connect o g)
    (.connect g (or dest (:sfx-bus @state)))
    (.start o t)
    (.stop o (+ t dur 0.05))))

(defn- noise!
  "A burst of filtered noise; the filter can sweep from :f0 to :f1."
  [{:keys [t dur peak filter f0 f1 q attack dest]
    :or   {peak 0.3 filter "lowpass" f0 1000 q 1 attack 0.01}}]
  (let [c   (ctx)
        src (.createBufferSource c)
        flt (.createBiquadFilter c)
        g   (.createGain c)
        t   (or t (now))]
    (set! (.-buffer src) (:noise @state))
    (set! (.-loop src) true)
    (set! (.-type flt) filter)
    (set! (.. flt -Q -value) q)
    (.setValueAtTime (.-frequency flt) f0 t)
    (when f1 (.exponentialRampToValueAtTime (.-frequency flt) f1 (+ t dur)))
    (env! (.-gain g) t attack peak dur)
    (.connect src flt)
    (.connect flt g)
    (.connect g (or dest (:sfx-bus @state)))
    (.start src t (* 1.5 (js/Math.random)))
    (.stop src (+ t dur 0.05))))

(defn- arpeggio! [notes {:keys [gap type peak dur] :or {gap 0.07 type "triangle" peak 0.2 dur 0.6}}]
  (let [t (now)]
    (doseq [[i m] (map-indexed vector notes)]
      (tone! {:type type :freq (midi->hz m) :t (+ t (* i gap)) :dur dur :peak peak}))))

;; --- Music -------------------------------------------------------------------

(def songs
  ;; chords as midi notes, one chord per bar of eight steps
  {:calm   {:bpm 68 :chords [[57 60 64] [53 57 60] [55 59 62] [52 55 59]]
            :arp [0 1 2 1 0 2 1 2] :harp-every 1 :flute-chance 0.55 :pulse? false}
   :forest {:bpm 92 :chords [[57 60 64] [50 53 57] [52 56 59] [57 60 64]]
            :arp [0 2 1 2 0 2 1 0] :harp-every 1 :flute-chance 0.35 :pulse? true}})

(def flute-scale [69 72 74 76 79 81 84])   ; A minor pentatonic

(defonce flute-at (atom 2))                ; index into flute-scale, wanders

(defn- play-step! [t step]
  (let [{:keys [bpm chords arp flute-chance pulse?]} (get songs (:mode @state))
        bus     (:music-bus @state)
        beat    (/ 60 bpm)
        bar     (quot step 8)
        in-bar  (mod step 8)
        chord   (nth chords (mod bar (count chords)))
        harp    (+ 12 (nth chord (nth arp in-bar)))]
    ;; harp-like plucks
    (tone! {:type "triangle" :freq (midi->hz harp) :t t :dur 1.4 :peak 0.16 :attack 0.004 :dest bus})
    (when (zero? in-bar)
      (tone! {:type "triangle" :freq (midi->hz (- (first chord) 12)) :t t :dur (* beat 4) :peak 0.14
              :attack 0.02 :dest bus}))
    ;; a wandering flute
    (when (and (#{0 4} in-bar) (< (js/Math.random) flute-chance))
      (swap! flute-at #(-> % (+ (rand-nth [-2 -1 -1 0 1 1 2])) (max 0) (min (dec (count flute-scale)))))
      (tone! {:type "sine" :freq (midi->hz (nth flute-scale @flute-at)) :t t :dur (* beat 2.2)
              :peak 0.12 :attack 0.25 :vibrato 4 :dest bus}))
    ;; a soft heartbeat in the forest
    (when (and pulse? (even? in-bar))
      (tone! {:type "sine" :freq 70 :to 45 :t t :dur 0.25 :peak (if (zero? (mod in-bar 4)) 0.35 0.18) :dest bus}))))

(defn- schedule! []
  (when-let [{:keys [next-time step]} (:music @state)]
    (let [beat (/ 60 (get-in songs [(:mode @state) :bpm]))
          dt   (/ beat 2)]
      (loop [t (max next-time (now)) s step]
        (if (< t (+ (now) 0.4))
          (do (play-step! t s) (recur (+ t dt) (inc s)))
          (swap! state update :music assoc :next-time t :step s))))))

(defn- start-drone! []
  (let [c    (ctx)
        flt  (.createBiquadFilter c)
        g    (.createGain c)
        lfo  (.createOscillator c)
        lfog (.createGain c)
        oscs (for [[type m det] [["triangle" 45 0] ["sawtooth" 45 7] ["sine" 52 0]]]
               (let [o (.createOscillator c)]
                 (set! (.-type o) type)
                 (set! (.. o -frequency -value) (midi->hz m))
                 (set! (.. o -detune -value) det)
                 (.connect o flt)
                 (.start o)
                 o))]
    (set! (.-type flt) "lowpass")
    (set! (.. flt -frequency -value) 420)
    (set! (.. lfo -frequency -value) 0.08)
    (set! (.. lfog -gain -value) 180)
    (.connect lfo lfog)
    (.connect lfog (.-frequency flt))
    (.start lfo)
    (.setValueAtTime (.-gain g) 0.0001 (now))
    (.linearRampToValueAtTime (.-gain g) 0.07 (+ (now) 3))
    (.connect flt g)
    (.connect g (:music-bus @state))
    {:nodes (conj (vec oscs) lfo) :gain g}))

(defn- start-music! []
  (when (and (ensure-ctx!) (not (:music @state)) (not (:muted? @state)))
    (swap! state assoc :music {:next-time (+ (now) 0.1)
                               :step      0
                               :drone     (start-drone!)
                               :timer     (js/setInterval #(schedule!) 150)})))

(defn- stop-music! []
  (when-let [{:keys [timer drone]} (:music @state)]
    (js/clearInterval timer)
    (let [t (now)]
      (.setValueAtTime (.. (:gain drone) -gain) (.. (:gain drone) -gain -value) t)
      (.linearRampToValueAtTime (.. (:gain drone) -gain) 0.0001 (+ t 0.5))
      (doseq [n (:nodes drone)] (.stop n (+ t 0.6))))
    (swap! state assoc :music nil)))

(defn set-mode!
  "Switches the music between :calm and :forest."
  [mode]
  (swap! state assoc :mode mode))

;; --- Muting --------------------------------------------------------------------

(defn muted? [] (:muted? @state))

(defn set-muted! [muted?]
  (swap! state assoc :muted? muted?)
  (js/localStorage.setItem muted-key (if muted? "1" "0"))
  (if muted?
    (stop-music!)
    (start-music!)))

;; The music starts with the first click anywhere on the page.
(defonce first-gesture
  (do (.addEventListener js/document "pointerdown" (fn [] (start-music!)) #js {:once true})
      true))

;; --- Sound effects -------------------------------------------------------------

(defmulti effect (fn [kind & _] kind))

(defmethod effect :default [_ & _] nil)

(defmethod effect :click [_]
  (tone! {:type "sine" :freq 880 :to 520 :dur 0.08 :peak 0.18}))

(defmethod effect :chime [_]
  (arpeggio! [84 88 91 96] {:gap 0.06 :type "sine" :peak 0.14 :dur 0.9})
  (arpeggio! [91 96] {:gap 0.11 :type "triangle" :peak 0.05 :dur 1.2}))

(defmethod effect :pet [_]
  (arpeggio! [79 84 88] {:gap 0.08 :type "triangle" :peak 0.15 :dur 0.5}))

(defmethod effect :power [_ element-id]
  (case element-id
    "fire"      (do (noise! {:dur 0.8 :peak 0.45 :filter "lowpass" :f0 300 :f1 3000 :attack 0.05})
                    (tone! {:type "sawtooth" :freq 90 :to 60 :dur 0.6 :peak 0.12}))
    "ice"       (do (tone! {:type "sine" :freq 2400 :to 1300 :dur 0.7 :peak 0.14})
                    (tone! {:type "sine" :freq 2460 :to 1340 :dur 0.7 :peak 0.1})
                    (noise! {:dur 0.4 :peak 0.12 :filter "highpass" :f0 6000}))
    "water"     (do (noise! {:dur 0.9 :peak 0.35 :filter "bandpass" :f0 400 :f1 1500 :q 2 :attack 0.15})
                    (doseq [i (range 4)]
                      (tone! {:type "sine" :freq (+ 500 (* 150 i)) :to (+ 900 (* 200 i)) :t (+ (now) 0.1 (* 0.09 i))
                              :dur 0.08 :peak 0.12})))
    "light"     (arpeggio! [76 81 84 88 93] {:gap 0.045 :type "triangle" :peak 0.16 :dur 0.7})
    "earth"     (do (tone! {:type "square" :freq 80 :to 38 :dur 0.6 :peak 0.25})
                    (noise! {:dur 0.6 :peak 0.4 :filter "lowpass" :f0 500 :f1 120}))
    "air"       (noise! {:dur 0.9 :peak 0.4 :filter "bandpass" :f0 300 :f1 2500 :q 4 :attack 0.2})
    "darkness"  (do (tone! {:type "sawtooth" :freq 220 :to 70 :dur 1.0 :peak 0.12 :detune 15})
                    (tone! {:type "sawtooth" :freq 233 :to 74 :dur 1.0 :peak 0.1}))
    "lightning" (do (noise! {:dur 0.25 :peak 0.5 :filter "highpass" :f0 2000 :attack 0.002})
                    (tone! {:type "square" :freq 1600 :to 120 :dur 0.35 :peak 0.12}))
    "nature"    (do (arpeggio! [67 71 74 79] {:gap 0.08 :type "triangle" :peak 0.14 :dur 0.5})
                    (noise! {:dur 0.5 :peak 0.12 :filter "bandpass" :f0 3000 :q 1}))
    (effect :click)))

(defmethod effect :pet-power [_]
  (tone! {:type "triangle" :freq 700 :to 1400 :dur 0.15 :peak 0.18})
  (tone! {:type "triangle" :freq 1400 :to 900 :t (+ (now) 0.15) :dur 0.2 :peak 0.15}))

(defmethod effect :enemy-appears [_]
  (tone! {:type "sawtooth" :freq 98 :dur 0.9 :peak 0.1 :attack 0.2})
  (tone! {:type "sawtooth" :freq 104 :dur 0.9 :peak 0.08 :attack 0.2}))

(defmethod effect :enemy-attack [_]
  (tone! {:type "sawtooth" :freq 140 :to 60 :dur 0.35 :peak 0.22})
  (noise! {:dur 0.2 :peak 0.4 :filter "lowpass" :f0 900 :f1 200 :t (+ (now) 0.12)}))

(defmethod effect :blocked [_]
  (tone! {:type "triangle" :freq 1250 :dur 0.6 :peak 0.18})
  (tone! {:type "triangle" :freq 1870 :dur 0.5 :peak 0.1}))

(defmethod effect :enemy-falls [_]
  (arpeggio! [64 60 57 52] {:gap 0.09 :type "triangle" :peak 0.14 :dur 0.4})
  (noise! {:dur 0.5 :peak 0.2 :filter "lowpass" :f0 1500 :f1 200 :t (+ (now) 0.3)}))

(defmethod effect :unlock [_]
  (arpeggio! [72 76 79 84 88 91] {:gap 0.09 :type "triangle" :peak 0.17 :dur 1.0})
  (effect :chime))

(defmethod effect :tired [_]
  (tone! {:type "sine" :freq 440 :to 200 :dur 1.2 :peak 0.18 :attack 0.05}))

(defmethod effect :over [_]
  (doseq [m [45 48 52]]
    (tone! {:type "triangle" :freq (midi->hz m) :dur 2.2 :peak 0.12 :attack 0.05})))

(defn play!
  "Plays the sound effect `kind` (with optional argument), unless sound is off."
  [kind & args]
  (when (and (not (:muted? @state)) (ensure-ctx!))
    (start-music!)
    (apply effect kind args)))
