(ns monster-boss.game
  "2D side-view pixel-art city street where the player controls a zombie with arrow keys.")

;; ---------------------------------------------------------------------------
;; World constants (virtual pixel coordinates)

(def ^:private virtual-height 240)
(def ^:private ground-y 204)
(def ^:private world-width 2200)
(def ^:private min-x 46)
(def ^:private max-x (- world-width 46))

(def ^:private walk-speed 78.0)
(def ^:private crouch-speed 34.0)
(def ^:private jump-velocity -205.0)
(def ^:private gravity 560.0)

;; ---------------------------------------------------------------------------
;; Deterministic pseudo-random helpers

(defn- hash1 [n]
  (let [s (* (js/Math.sin (+ (* n 127.1) 311.7)) 43758.5453)]
    (- s (js/Math.floor s))))

(defn- hash2 [a b]
  (let [s (* (js/Math.sin (+ (* a 127.1) (* b 311.7))) 43758.5453)]
    (- s (js/Math.floor s))))

(defn- rand-range [seed lo hi]
  (+ lo (* (hash1 seed) (- hi lo))))

(defn- rand-int-range [seed lo hi]
  (+ lo (js/Math.floor (* (hash1 seed) (inc (- hi lo))))))

;; ---------------------------------------------------------------------------
;; Level generation (skyline, apartment buildings, street props)

(def ^:private building-palettes
  [{:wall "#4d5566" :shade "#3a404f" :trim "#636c80" :roof "#2d323e"}
   {:wall "#6d524c" :shade "#543d38" :trim "#856760" :roof "#3c2c29"}
   {:wall "#5b5c58" :shade "#454642" :trim "#72736d" :roof "#333430"}
   {:wall "#4a585c" :shade "#374347" :trim "#617176" :roof "#2a3336"}
   {:wall "#685c4e" :shade "#51473b" :trim "#7e7060" :roof "#3b332a"}
   {:wall "#544d60" :shade "#3f394a" :trim "#6b6378" :roof "#2f2a38"}])

(defn- generate-stars []
  (vec (for [i (range 75)]
         {:x     (js/Math.floor (rand-range (+ i 10) 0 900))
          :y     (js/Math.floor (rand-range (+ i 200) 6 105))
          :phase (rand-range (+ i 400) 0 6.28)
          :size  (if (> (hash1 (+ i 600)) 0.85) 2 1)})))

(defn- generate-clouds []
  (vec (for [i (range 10)]
         {:x     (rand-range (+ i 800) 0 900)
          :y     (js/Math.floor (rand-range (+ i 900) 18 82))
          :w     (rand-int-range (+ i 1000) 38 78)
          :h     (rand-int-range (+ i 1100) 8 15)
          :speed (rand-range (+ i 1200) 2.0 5.5)})))

(defn- generate-distant-skyline []
  (loop [x -20 idx 0 acc []]
    (if (> x 950)
      acc
      (let [w (rand-int-range (+ idx 2000) 26 52)
            h (rand-int-range (+ idx 2100) 42 118)
            cols (max 2 (quot (- w 8) 7))
            rows (max 3 (quot (- h 12) 9))]
        (recur (+ x w (rand-int-range (+ idx 2200) 2 10))
               (inc idx)
               (conj acc {:x x :w w :h h :cols cols :rows rows :id idx}))))))

(defn- generate-buildings []
  (loop [x 36 idx 0 acc []]
    (if (> x (- world-width 110))
      acc
      (let [floors    (rand-int-range (+ idx 3000) 3 7)
            cols      (rand-int-range (+ idx 3100) 3 5)
            w         (+ 16 (* cols 15))
            h         (+ 26 (* floors 18))
            palette   (nth building-palettes (mod (+ idx (rand-int-range (+ idx 3200) 0 5))
                                                  (count building-palettes)))
            roof-type (rand-int-range (+ idx 3300) 0 3)
            balconies (> (hash1 (+ idx 3400)) 0.48)
            door-col  (rand-int-range (+ idx 3500) 0 (dec cols))
            gap       (rand-int-range (+ idx 3600) 8 24)]
        (recur (+ x w gap)
               (inc idx)
               (conj acc {:id        idx
                          :x         x
                          :w         w
                          :h         h
                          :floors    floors
                          :cols      cols
                          :palette   palette
                          :roof-type roof-type
                          :balconies balconies
                          :door-col  door-col}))))))

(defn- generate-props []
  (let [lamps (for [x (range 110 (- world-width 80) 168)]
                {:kind :lamp :x x})
        extras (for [i (range 16)
                     :let [x (+ 85 (* i 130) (rand-int-range (+ i 4000) -24 24))
                           r (hash1 (+ i 4100))]
                     :when (< x (- world-width 70))]
                 {:kind (cond (< r 0.4) :trash
                              (< r 0.72) :hydrant
                              :else :bench)
                  :x    x})]
    (vec (concat lamps extras
                 [{:kind :barricade :x 24}
                  {:kind :barricade :x (- world-width 42)}]))))

;; ---------------------------------------------------------------------------
;; Drawing helpers

(defn- rect! [^js ctx x y w h color]
  (set! (.-fillStyle ctx) color)
  (.fillRect ctx (js/Math.floor x) (js/Math.floor y) (js/Math.floor w) (js/Math.floor h)))

(defn- draw-sky! [^js ctx vw t stars clouds]
  ;; Banded twilight sky for a subtle retro pixel feel
  (let [bands [[0   38 "#12152a"]
               [38  34 "#1a1f3c"]
               [72  34 "#262b4d"]
               [106 32 "#36385c"]
               [138 30 "#494466"]
               [168 38 "#5c506c"]]]
    (doseq [[y h col] bands]
      (rect! ctx 0 y vw h col)))
  ;; Subtle dither lines between sky bands
  (doseq [by [38 72 106 138 168]]
    (set! (.-fillStyle ctx) "rgba(255,255,255,0.03)")
    (loop [x 0]
      (when (< x vw)
        (.fillRect ctx x by 2 1)
        (recur (+ x 4)))))
  ;; Pixel moon in upper right sky
  (let [mx (- vw 72) my 28]
    (rect! ctx (- mx 12) (- my 12) 24 24 "rgba(235, 240, 200, 0.08)")
    (rect! ctx (- mx 9)  (- my 9)  18 18 "rgba(235, 240, 200, 0.14)")
    (rect! ctx (- mx 6)  (- my 7)  12 14 "#e7e8c9")
    (rect! ctx (- mx 7)  (- my 5)  14 10 "#e7e8c9")
    (rect! ctx (- mx 2)  (- my 4)  3  3  "#cdd0ad")
    (rect! ctx (+ mx 1)  (+ my 1)  3  2  "#cdd0ad"))
  ;; Twinkling stars
  (doseq [{:keys [x y phase size]} stars]
    (let [sx (mod x (max 1 vw))
          twinkle (+ 0.45 (* 0.55 (js/Math.sin (+ (* t 1.8) phase))))]
      (set! (.-fillStyle ctx) (str "rgba(232, 238, 255, " (.toFixed twinkle 2) ")"))
      (.fillRect ctx sx y size size)))
  ;; Slow drifting dark clouds
  (doseq [{:keys [x y w h speed]} clouds]
    (let [span (+ vw 120)
          cx (- (mod (+ x (* t speed)) span) 80)]
      (rect! ctx cx y w h "#1f233e")
      (rect! ctx (+ cx 6) (- y 3) (- w 12) 4 "#252a48")
      (rect! ctx (+ cx 4) (+ y h -2) (- w 8) 2 "#191d34"))))

(defn- draw-distant-skyline! [^js ctx vw cam-x skyline]
  (let [px (* cam-x 0.22)]
    (doseq [{:keys [x w h cols rows id]} skyline]
      (let [sx (js/Math.floor (- x px))]
        (when (and (> (+ sx w) -10) (< sx (+ vw 10)))
          (let [top (- ground-y h 6)]
            (rect! ctx sx top w (+ h 6) "#24273f")
            (rect! ctx sx top 2 (+ h 6) "#2d314d")
            (dotimes [r rows]
              (dotimes [c cols]
                (let [lit (hash2 (+ id (* r 13)) (+ c (* id 7)))]
                  (when (> lit 0.72)
                    (rect! ctx (+ sx 4 (* c 7)) (+ top 6 (* r 9)) 3 4
                           (if (> lit 0.9) "#8ea3b8" "#99875c"))))))))))))

(defn- draw-building! [^js ctx cam-x vw {:keys [id x w h floors cols palette roof-type balconies door-col]}]
  (let [sx (js/Math.floor (- x cam-x))]
    (when (and (> (+ sx w) -20) (< sx (+ vw 20)))
      (let [top (- ground-y h)
            {:keys [wall shade trim roof]} palette]
        ;; Main facade + right-side shadow + top cornice
        (rect! ctx sx top w h wall)
        (rect! ctx (+ sx w -6) top 6 h shade)
        (rect! ctx (- sx 2) (- top 3) (+ w 4) 4 roof)
        (rect! ctx sx (+ top 1) w 2 trim)
        ;; Ground-floor base plinth
        (rect! ctx sx (- ground-y 18) w 18 shade)
        (rect! ctx sx (- ground-y 19) w 1 trim)
        ;; Rooftop details
        (case roof-type
          0 (do (rect! ctx (+ sx 8) (- top 12) 14 9 roof)
                (rect! ctx (+ sx 10) (- top 10) 4 4 "#202534")
                (rect! ctx (+ sx w -18) (- top 16) 1 13 "#252a38")
                (rect! ctx (+ sx w -22) (- top 14) 9 1 "#252a38"))
          1 (do (rect! ctx (+ sx (- (quot w 2) 10)) (- top 10) 20 7 roof)
                (rect! ctx (+ sx 10) (- top 9) 5 6 shade))
          2 (do (rect! ctx (+ sx 12) (- top 13) 6 10 shade)
                (rect! ctx (+ sx 22) (- top 10) 5 7 shade)
                (rect! ctx (+ sx w -16) (- top 15) 1 12 "#252a38"))
          (do (rect! ctx (+ sx (- w 22)) (- top 11) 12 8 roof)
              (rect! ctx (+ sx 8) (- top 7) 10 4 roof)))
        ;; Apartment windows per floor
        (dotimes [f floors]
          (let [wy (+ top 8 (* f 18))]
            (dotimes [c cols]
              (let [wx (+ sx 8 (* c 15))
                    r  (hash2 (+ (* id 31) f) (+ (* c 17) id))
                    win-col (cond
                              (> r 0.72) "#f0c965"  ; warm yellow room
                              (> r 0.56) "#d89c47"  ; dim amber room
                              (> r 0.44) "#7eb0c8"  ; cool TV glow
                              :else      "#1e2536")] ; unlit room
                ;; Frame + glass + sill
                (rect! ctx (- wx 1) (- wy 1) 11 12 "#232836")
                (rect! ctx wx wy 9 10 win-col)
                ;; Subtle window pane cross
                (rect! ctx (+ wx 4) wy 1 10 "#2b3142")
                (rect! ctx wx (+ wy 4) 9 1 "#2b3142")
                ;; Highlight / curtain hint on lit windows
                (when (> r 0.44)
                  (rect! ctx (+ wx 1) (+ wy 1) 2 3 "rgba(255,255,255,0.28)"))
                ;; Sill
                (rect! ctx (- wx 2) (+ wy 10) 13 2 trim)
                ;; Occasional balcony railing
                (when (and balconies (even? c) (< f (dec floors)))
                  (rect! ctx (- wx 3) (+ wy 8) 15 5 "#2a3040")
                  (rect! ctx (- wx 3) (+ wy 8) 15 1 trim)
                  (rect! ctx (- wx 1) (+ wy 9) 1 3 "#4a5368")
                  (rect! ctx (+ wx 3) (+ wy 9) 1 3 "#4a5368")
                  (rect! ctx (+ wx 7) (+ wy 9) 1 3 "#4a5368")
                  (rect! ctx (+ wx 11) (+ wy 9) 1 3 "#4a5368"))))))
        ;; Ground-floor entrance door & awning
        (let [dx (+ sx 7 (* door-col 15))
              dy (- ground-y 16)]
          (rect! ctx (- dx 2) (- dy 3) 15 3 "#232836")
          (rect! ctx (- dx 1) dy 13 16 "#1c202c")
          (rect! ctx (+ dx 1) (+ dy 2) 9 14 "#2f3545")
          (rect! ctx (+ dx 3) (+ dy 4) 5 5 "#8ab0bd")
          ;; Warm entrance lamp
          (rect! ctx (+ dx 5) (- dy 2) 2 2 "#ffe382")
          (rect! ctx (+ dx 2) dy 8 10 "rgba(255, 224, 128, 0.12)"))))))

(defn- draw-street! [^js ctx vw cam-x]
  ;; Sidewalk
  (rect! ctx 0 ground-y vw 8 "#676c78")
  (rect! ctx 0 ground-y vw 1 "#838896")
  ;; Curbstone
  (rect! ctx 0 (+ ground-y 8) vw 3 "#4c515c")
  ;; Sidewalk paving joints
  (let [offset (mod (js/Math.floor cam-x) 24)]
    (loop [x (- offset)]
      (when (< x vw)
        (rect! ctx x (+ ground-y 1) 1 7 "#545966")
        (recur (+ x 24)))))
  ;; Asphalt road
  (rect! ctx 0 (+ ground-y 11) vw (- virtual-height ground-y 11) "#2b2f3a")
  (rect! ctx 0 (+ ground-y 11) vw 2 "#20242d")
  ;; Dashed center road line
  (let [offset (mod (js/Math.floor cam-x) 36)]
    (loop [x (- offset)]
      (when (< x vw)
        (rect! ctx x (+ ground-y 22) 18 2 "#9c966a")
        (recur (+ x 36)))))
  ;; Subtle dark road speckles / cracks
  (let [offset (mod (js/Math.floor cam-x) 48)]
    (loop [x (- offset)]
      (when (< x vw)
        (rect! ctx (+ x 6)  (+ ground-y 15) 4 1 "#363b48")
        (rect! ctx (+ x 28) (+ ground-y 29) 6 1 "#232731")
        (recur (+ x 48))))))

(defn- draw-props! [^js ctx vw cam-x props]
  (doseq [{:keys [kind x]} props]
    (let [sx (js/Math.floor (- x cam-x))]
      (when (and (> sx -40) (< sx (+ vw 40)))
        (case kind
          :lamp
          (do
            ;; Pole + arm + lamp head
            (rect! ctx sx (- ground-y 52) 2 52 "#353b4a")
            (rect! ctx (- sx 1) (- ground-y 4) 4 4 "#2a2f3c")
            (rect! ctx (+ sx 2) (- ground-y 52) 9 2 "#353b4a")
            (rect! ctx (+ sx 7) (- ground-y 50) 5 2 "#ffe994")
            ;; Warm pixel light cone
            (rect! ctx (+ sx 4)  (- ground-y 48) 11 10 "rgba(255, 228, 138, 0.08)")
            (rect! ctx (- sx 1)  (- ground-y 38) 21 18 "rgba(255, 228, 138, 0.06)")
            (rect! ctx (- sx 7)  (- ground-y 20) 33 22 "rgba(255, 228, 138, 0.05)"))

          :trash
          (do
            (rect! ctx sx (- ground-y 11) 8 11 "#3d4a46")
            (rect! ctx (- sx 1) (- ground-y 12) 10 2 "#50615b")
            (rect! ctx (+ sx 2) (- ground-y 9) 1 7 "#2c3633")
            (rect! ctx (+ sx 5) (- ground-y 9) 1 7 "#2c3633"))

          :hydrant
          (do
            (rect! ctx sx (- ground-y 9) 5 9 "#a63a3a")
            (rect! ctx (- sx 1) (- ground-y 7) 7 2 "#c24b4b")
            (rect! ctx (+ sx 1) (- ground-y 11) 3 2 "#c24b4b"))

          :bench
          (do
            (rect! ctx sx (- ground-y 9) 22 2 "#6b4f3a")
            (rect! ctx sx (- ground-y 6) 22 2 "#7c5c44")
            (rect! ctx (+ sx 2) (- ground-y 9) 2 9 "#2f3440")
            (rect! ctx (+ sx 18) (- ground-y 9) 2 9 "#2f3440"))

          :barricade
          (do
            (rect! ctx sx (- ground-y 14) 18 5 "#d89c2e")
            (rect! ctx (+ sx 3)  (- ground-y 14) 3 5 "#232730")
            (rect! ctx (+ sx 11) (- ground-y 14) 3 5 "#232730")
            (rect! ctx (+ sx 2)  (- ground-y 9) 2 9 "#525866")
            (rect! ctx (+ sx 14) (- ground-y 9) 2 9 "#525866")))))))

;; ---------------------------------------------------------------------------
;; Zombie pixel sprite

(defn- draw-zombie!
  "Draws the pixel-art zombie anchored at bottom-center (px, py) on screen."
  [^js ctx px py {:keys [facing crouch on-ground vy walk-phase t squash]}]
  (let [skin      "#73ab59"
        skin-dark "#4f7d3c"
        skin-hi   "#93c977"
        hair      "#24292e"
        coat      "#39445c"
        coat-dark "#273042"
        shirt     "#6e6552"
        pants     "#2c313d"
        boot      "#1b1d24"
        eye-glow  "#f5f27a"
        moving    (> (js/Math.abs walk-phase) 0.001)
        stride    (if moving (js/Math.sin walk-phase) 0)
        bob       (cond
                    (not on-ground) 0
                    crouch (if moving (if (> (js/Math.sin (* walk-phase 2)) 0) 1 0) 0)
                    moving (if (> (js/Math.abs stride) 0.55) -1 0)
                    :else  (if (> (js/Math.sin (* t 2.6)) 0.3) 1 0))
        sq-y      (if (> squash 0) 2 0)]
    ;; Soft shadow on the ground beneath the zombie
    (let [dist-above (max 0 (- ground-y py))
          shadow-w (max 8 (- 18 (js/Math.floor (* dist-above 0.14))))]
      (rect! ctx (- px (quot shadow-w 2)) (+ ground-y 1) shadow-w 3 "rgba(10, 12, 18, 0.42)"))

    (.save ctx)
    (.translate ctx (js/Math.floor px) (js/Math.floor (+ py bob sq-y)))
    (when (neg? facing)
      (.scale ctx -1 1))

    (if crouch
      ;; --- CROUCHING / CREEPING POSE (approx 22px tall) ---
      (let [step (js/Math.round (* stride 2.2))]
        ;; Back leg bent
        (rect! ctx (- -5 step) -7 5 4 pants)
        (rect! ctx (- -6 step) -3 6 3 boot)
        ;; Front leg bent forward (with torn knee showing green skin)
        (rect! ctx (+ 0 step) -7 5 4 pants)
        (rect! ctx (+ 2 step) -6 2 2 skin)
        (rect! ctx (+ 1 step) -3 6 3 boot)
        ;; Hunched torso / tattered coat
        (rect! ctx -6 -15 12 9 coat)
        (rect! ctx -6 -15 4 9 coat-dark)
        (rect! ctx -2 -13 6 5 shirt)
        ;; Jagged torn coat hem
        (rect! ctx -5 -6 2 2 coat-dark)
        (rect! ctx -1 -6 2 1 coat)
        ;; Back arm reaching low
        (rect! ctx 3 -12 6 3 skin-dark)
        ;; Head tucked forward & low
        (rect! ctx -3 -23 11 9 skin)
        (rect! ctx -3 -23 3 9 skin-dark)
        (rect! ctx 1 -22 6 2 skin-hi)
        ;; Messy hair
        (rect! ctx -4 -24 11 3 hair)
        (rect! ctx -4 -21 3 3 hair)
        (rect! ctx 4 -25 2 1 hair)
        ;; Sunken eye + glowing pupil + mouth
        (rect! ctx 3 -20 4 3 "#1b2419")
        (rect! ctx 5 -19 2 2 eye-glow)
        (rect! ctx 4 -16 4 1 "#2a3324")
        (rect! ctx 5 -16 1 1 "#d6d9c5")
        ;; Front arm lowered in crouch
        (rect! ctx 1 -11 7 3 coat)
        (rect! ctx 6 -10 4 3 skin))

      ;; --- STANDING / WALKING / JUMPING POSE (approx 34px tall) ---
      (let [airborne (not on-ground)
            leg-l (cond airborne -3 :else (js/Math.round (* stride 3.2)))
            leg-r (cond airborne  3 :else (- leg-l))
            lift-l (if (and airborne (< vy 0)) -2 0)
            lift-r (if (and airborne (< vy 0)) -3 0)
            arm-sway (if airborne -3 (js/Math.round (* stride 1.5)))]
        ;; Back arm outstretched (zombie shamble)
        (rect! ctx 2 (+ -21 arm-sway) 7 3 coat-dark)
        (rect! ctx 8 (+ -21 arm-sway) 5 3 skin-dark)
        ;; Back leg
        (rect! ctx (- -3 leg-r) (+ -11 lift-r) 4 8 pants)
        (rect! ctx (- -3 leg-r) (+ -3 lift-r) 6 3 boot)
        ;; Front leg with torn knee
        (rect! ctx (+ -1 leg-l) (+ -11 lift-l) 5 8 pants)
        (rect! ctx (+ 1 leg-l)  (+ -8 lift-l)  2 2 skin)
        (rect! ctx (+ -1 leg-l) (+ -3 lift-l)  6 3 boot)
        ;; Torso (slightly hunched forward)
        (rect! ctx -5 -23 11 13 coat)
        (rect! ctx -5 -23 3 13 coat-dark)
        (rect! ctx 0 -21 5 9 shirt)
        ;; Torn coat hem & patch
        (rect! ctx -5 -10 2 2 coat-dark)
        (rect! ctx -2 -10 2 1 coat)
        (rect! ctx 3 -10 2 2 coat)
        (rect! ctx -4 -17 3 3 "#4f5b75")
        ;; Neck
        (rect! ctx -1 -25 4 2 skin-dark)
        ;; Head
        (rect! ctx -4 -34 11 10 skin)
        (rect! ctx -4 -34 3 10 skin-dark)
        (rect! ctx 0 -33 6 2 skin-hi)
        ;; Messy zombie hair
        (rect! ctx -5 -35 11 3 hair)
        (rect! ctx -5 -32 3 4 hair)
        (rect! ctx 2 -36 3 1 hair)
        ;; Sunken eye socket + glowing eye
        (rect! ctx 2 -31 4 3 "#1b2419")
        (rect! ctx 4 -30 2 2 eye-glow)
        ;; Open zombie jaw & teeth
        (rect! ctx 2 -26 5 2 "#263021")
        (rect! ctx 3 -26 1 1 "#dfe3cc")
        (rect! ctx 5 -26 1 1 "#dfe3cc")
        ;; Front outstretched zombie arm
        (rect! ctx -1 (- -20 arm-sway) 8 3 coat)
        (rect! ctx 6  (- -20 arm-sway) 6 3 skin)
        (rect! ctx 10 (- -18 arm-sway) 2 2 skin-dark)))

    (.restore ctx)))

;; ---------------------------------------------------------------------------
;; Dust particles

(defn- spawn-dust! [^js state x y count]
  (dotimes [i count]
    (.push (.-particles state)
           #js {:x    (+ x (- (* (js/Math.random) 8) 4))
                :y    (- y (* (js/Math.random) 2))
                :vx   (- (* (js/Math.random) 28) 14)
                :vy   (- -6 (* (js/Math.random) 18))
                :life (+ 0.25 (* (js/Math.random) 0.25))
                :age  0})))

(defn- update-and-draw-particles! [^js ctx ^js state cam-x dt]
  (let [^js arr (.-particles state)]
    (loop [i (dec (.-length arr))]
      (when (>= i 0)
        (let [^js p (aget arr i)]
          (set! (.-age p) (+ (.-age p) dt))
          (if (>= (.-age p) (.-life p))
            (.splice arr i 1)
            (let [alpha (- 1 (/ (.-age p) (.-life p)))]
              (set! (.-x p) (+ (.-x p) (* (.-vx p) dt)))
              (set! (.-y p) (+ (.-y p) (* (.-vy p) dt)))
              (set! (.-fillStyle ctx) (str "rgba(180, 185, 198, " (.toFixed (* alpha 0.55) 2) ")"))
              (.fillRect ctx (js/Math.floor (- (.-x p) cam-x)) (js/Math.floor (.-y p)) 2 2))))
        (recur (dec i))))))

;; ---------------------------------------------------------------------------
;; Game loop

(defn- typing-in-input? [^js e]
  (when-let [^js target (.-target e)]
    (let [tag (.-tagName target)]
      (or (= tag "INPUT")
          (= tag "TEXTAREA")
          (= tag "SELECT")
          (.-isContentEditable target)))))

(defn start!
  "Mounts the canvas game inside container. Returns a cleanup function."
  [^js container]
  (let [canvas    (js/document.createElement "canvas")
        ctx       (.getContext canvas "2d")
        stars     (generate-stars)
        clouds    (generate-clouds)
        skyline   (generate-distant-skyline)
        buildings (generate-buildings)
        props     (generate-props)
        keys-held #js {:left false :right false :down false :up false}
        state     #js {:x          (/ world-width 2)
                       :y          ground-y
                       :vx         0
                       :vy         0
                       :facing     1
                       :crouch     false
                       :on-ground  true
                       :walk-phase 0
                       :step-timer 0
                       :squash     0
                       :cam-x      (- (/ world-width 2) 200)
                       :vw         426
                       :t          0
                       :last       nil
                       :raf        nil
                       :particles  #js []}
        resize!   (fn []
                    (let [w  (max 1 (.-clientWidth container))
                          h  (max 1 (.-clientHeight container))
                          vw (max 320 (js/Math.round (* virtual-height (/ w h))))]
                      (set! (.-vw state) vw)
                      (set! (.-width canvas) vw)
                      (set! (.-height canvas) virtual-height)
                      (set! (.-imageSmoothingEnabled ctx) false)))
        on-keydown (fn [^js e]
                     (when-not (typing-in-input? e)
                       (case (.-key e)
                         "ArrowLeft"  (do (.preventDefault e) (set! (.-left keys-held) true))
                         "ArrowRight" (do (.preventDefault e) (set! (.-right keys-held) true))
                         "ArrowDown"  (do (.preventDefault e) (set! (.-down keys-held) true))
                         "ArrowUp"    (do (.preventDefault e) (set! (.-up keys-held) true))
                         nil)))
        on-keyup   (fn [^js e]
                     (case (.-key e)
                       "ArrowLeft"  (set! (.-left keys-held) false)
                       "ArrowRight" (set! (.-right keys-held) false)
                       "ArrowDown"  (set! (.-down keys-held) false)
                       "ArrowUp"    (set! (.-up keys-held) false)
                       nil))
        on-blur    (fn []
                     (set! (.-left keys-held) false)
                     (set! (.-right keys-held) false)
                     (set! (.-down keys-held) false)
                     (set! (.-up keys-held) false))
        frame      (fn frame [now]
                     (let [dt (if (.-last state) (min 0.05 (/ (- now (.-last state)) 1000)) 0)
                           _  (set! (.-last state) now)
                           t  (+ (.-t state) dt)
                           vw (.-vw state)
                           dir (+ (if (.-right keys-held) 1 0)
                                  (if (.-left keys-held) -1 0))
                           wants-jump   (.-up keys-held)
                           wants-crouch (and (.-down keys-held) (.-on-ground state) (not wants-jump))
                           max-spd      (if wants-crouch crouch-speed walk-speed)
                           target-vx    (* dir max-spd)
                           accel        (if (.-on-ground state) 14.0 7.0)
                           vx           (+ (.-vx state) (* (- target-vx (.-vx state)) (min 1 (* accel dt))))
                           vx           (if (and (= dir 0) (< (js/Math.abs vx) 1.5)) 0 vx)]
                       (set! (.-t state) t)
                       (set! (.-crouch state) wants-crouch)
                       (when-not (zero? dir)
                         (set! (.-facing state) dir))
                       ;; Jump when pressing Up on the ground
                       (when (and wants-jump (.-on-ground state))
                         (set! (.-vy state) jump-velocity)
                         (set! (.-on-ground state) false)
                         (set! (.-crouch state) false)
                         (spawn-dust! state (.-x state) ground-y 5))
                       ;; Integrate horizontal & vertical motion
                       (let [nx (-> (+ (.-x state) (* vx dt))
                                    (max min-x)
                                    (min max-x))
                             vy (+ (.-vy state) (* gravity dt))
                             ny (+ (.-y state) (* vy dt))]
                         (set! (.-vx state) vx)
                         (set! (.-x state) nx)
                         (if (>= ny ground-y)
                           (do
                             (when-not (.-on-ground state)
                               (set! (.-squash state) 0.12)
                               (spawn-dust! state nx ground-y 6))
                             (set! (.-y state) ground-y)
                             (set! (.-vy state) 0)
                             (set! (.-on-ground state) true))
                           (do
                             (set! (.-y state) ny)
                             (set! (.-vy state) vy)
                             (set! (.-on-ground state) false))))
                       ;; Walk cycle & footstep dust
                       (if (and (.-on-ground state) (> (js/Math.abs (.-vx state)) 4))
                         (let [rate (if (.-crouch state) 6.5 10.5)]
                           (set! (.-walk-phase state) (+ (.-walk-phase state) (* dt rate)))
                           (set! (.-step-timer state) (+ (.-step-timer state) dt))
                           (when (and (not (.-crouch state)) (> (.-step-timer state) 0.32))
                             (set! (.-step-timer state) 0)
                             (spawn-dust! state (.-x state) ground-y 2)))
                         (do
                           (set! (.-walk-phase state) 0)
                           (set! (.-step-timer state) 0)))
                       (when (> (.-squash state) 0)
                         (set! (.-squash state) (max 0 (- (.-squash state) dt))))
                       ;; Smooth horizontal camera tracking the zombie
                       (let [desired-cam (-> (- (+ (.-x state) (* (.-facing state) 26)) (* vw 0.5))
                                             (max 0)
                                             (min (max 0 (- world-width vw))))
                             cam-x (+ (.-cam-x state) (* (- desired-cam (.-cam-x state)) (min 1 (* 6 dt))))]
                         (set! (.-cam-x state) cam-x)
                         ;; Render scene
                         (set! (.-imageSmoothingEnabled ctx) false)
                         (draw-sky! ctx vw t stars clouds)
                         (draw-distant-skyline! ctx vw cam-x skyline)
                         (doseq [b buildings]
                           (draw-building! ctx cam-x vw b))
                         (draw-street! ctx vw cam-x)
                         (draw-props! ctx vw cam-x props)
                         (draw-zombie! ctx
                                       (- (.-x state) cam-x)
                                       (.-y state)
                                       {:facing     (.-facing state)
                                        :crouch     (.-crouch state)
                                        :on-ground  (.-on-ground state)
                                        :vy         (.-vy state)
                                        :walk-phase (.-walk-phase state)
                                        :t          t
                                        :squash     (.-squash state)})
                         (update-and-draw-particles! ctx state cam-x dt))
                       (set! (.-raf state) (js/requestAnimationFrame frame))))]
    (set! (.-className canvas) "block h-full w-full")
    (set! (.. canvas -style -imageRendering) "pixelated")
    (.appendChild container canvas)
    (resize!)
    (set! (.-cam-x state) (-> (- (.-x state) (* (.-vw state) 0.5))
                              (max 0)
                              (min (max 0 (- world-width (.-vw state))))))
    (.addEventListener js/window "resize" resize!)
    (.addEventListener js/window "keydown" on-keydown)
    (.addEventListener js/window "keyup" on-keyup)
    (.addEventListener js/window "blur" on-blur)
    (set! (.-raf state) (js/requestAnimationFrame frame))
    (fn stop! []
      (js/cancelAnimationFrame (.-raf state))
      (.removeEventListener js/window "resize" resize!)
      (.removeEventListener js/window "keydown" on-keydown)
      (.removeEventListener js/window "keyup" on-keyup)
      (.removeEventListener js/window "blur" on-blur)
      (.remove canvas))))
