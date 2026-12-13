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
(def ^:private carry-walk-speed 48.0)
(def ^:private carry-crouch-speed 24.0)
(def ^:private jump-velocity -205.0)
(def ^:private gravity 560.0)

(def ^:private person-walk-speed 25.0)
(def ^:private person-flee-speed 56.0)
(def ^:private scare-dist-stand 102.0)
(def ^:private scare-dist-crouch 48.0)
(def ^:private calm-dist 210.0)
(def ^:private grab-range-x 24.0)
(def ^:private grab-range-y 26.0)
(def ^:private dazed-duration 4.5)
(def ^:private throw-vx 155.0)
(def ^:private throw-vy -145.0)
(def ^:private throw-gravity 500.0)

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
;; Citizens (pedestrians)

(def ^:private person-outfits
  [{:skin "#f0c3a0" :skin-d "#cf9f7c" :hair "#3a281e" :hat nil       :coat "#c44545" :coat-d "#912d2d" :pants "#6794cf" :pants-d "#496c9e" :shoe "#e6ebf2" :shoe-d "#b8c0cc"}
   {:skin "#d8a37c" :skin-d "#b5805b" :hair "#1f1d24" :hat "#d9a438" :coat "#3f6f8a" :coat-d "#2b5066" :pants "#d9c28f" :pants-d "#a89162" :shoe "#d95b5b" :shoe-d "#a33c3c"}
   {:skin "#f5d0b5" :skin-d "#d4ab8e" :hair "#b57a3a" :hat nil       :coat "#5a8c57" :coat-d "#3e663c" :pants "#a3b5cc" :pants-d "#73859c" :shoe "#e8dec8" :shoe-d "#b8ae99"}
   {:skin "#8d5b3e" :skin-d "#6b4129" :hair "#18181f" :hat nil       :coat "#d49c3d" :coat-d "#a67626" :pants "#5d87bd" :pants-d "#42638f" :shoe "#ebf0f7" :shoe-d "#bdc5d1"}
   {:skin "#eac1a4" :skin-d "#c79d80" :hair "#6e3828" :hat "#7a4468" :coat "#7c5896" :coat-d "#593d6e" :pants "#cbb594" :pants-d "#9c8768" :shoe "#dfe4eb" :shoe-d "#aeb5bf"}
   {:skin "#c99570" :skin-d "#a67452" :hair "#2c2420" :hat nil       :coat "#b59d7a" :coat-d "#8c7657" :pants "#7399c7" :pants-d "#517096" :shoe "#c96a4b" :shoe-d "#964a32"}
   {:skin "#f2c8a7" :skin-d "#d1a382" :hair "#d9c27a" :hat nil       :coat "#3e7d78" :coat-d "#2a5c58" :pants "#c4cbd6" :pants-d "#9199a6" :shoe "#e8edf5" :shoe-d "#b5bcc7"}])

(defn- generate-people []
  (let [xs [150 310 470 640 810 975 1235 1390 1560 1720 1890 2050]]
    (to-array
     (map-indexed
      (fn [idx x]
        (let [outfit (nth person-outfits (mod idx (count person-outfits)))
              dir    (if (even? idx) 1 -1)
              span   (rand-range (+ idx 5000) 90 180)
              lo     (max (+ min-x 8) (- x span))
              hi     (min (- max-x 8) (+ x span))]
          #js {:id          idx
               :x           x
               :y           ground-y
               :vx          (* dir person-walk-speed)
               :vy          0
               :facing      dir
               :state       "walk"
               :patrol-lo   lo
               :patrol-hi   hi
               :walk-phase  (* idx 1.3)
               :startled    0
               :flee-timer  0
               :dazed-timer 0
               :pause-timer 0
               :can-hit     false
               :outfit      outfit}))
      xs))))

(defn- draw-exclamation! [^js ctx x y]
  (rect! ctx (- x 3) (- y 11) 7 10 "#1b1f2b")
  (rect! ctx (- x 2) (- y 10) 5 8 "#ffe054")
  (rect! ctx x (- y 9) 1 4 "#1b1f2b")
  (rect! ctx x (- y 4) 1 1 "#1b1f2b"))

(defn- draw-grab-hint! [^js ctx x y t]
  (let [bob (if (> (js/Math.sin (* t 8)) 0) -1 0)
        hy  (+ y bob)]
    (rect! ctx (- x 4) (- hy 9) 9 9 "rgba(18, 22, 34, 0.82)")
    ;; Pixel up-arrow in bright lime
    (rect! ctx x       (- hy 8) 1 7 "#b8f26b")
    (rect! ctx (- x 1) (- hy 7) 3 1 "#b8f26b")
    (rect! ctx (- x 2) (- hy 6) 5 1 "#b8f26b")))

(defn- draw-person!
  [^js ctx ^js p cam-x vw t grabbable?]
  (let [px (js/Math.floor (- (.-x p) cam-x))
        py (js/Math.floor (.-y p))]
    (when (and (> px -30) (< px (+ vw 30)))
      (let [{:keys [skin skin-d hair hat coat coat-d pants pants-d shoe shoe-d]} (.-outfit p)
            st     (.-state p)
            facing (.-facing p)
            phase  (.-walk-phase p)
            stride (js/Math.sin phase)]
        ;; Ground shadow (except while carried overhead)
        (when (not= st "carried")
          (let [dist-above (max 0 (- ground-y py))
                sw (if (= st "dazed") 22 (max 6 (- 14 (js/Math.floor (* dist-above 0.12)))))]
            (rect! ctx (- px (quot sw 2)) (+ ground-y 1) sw 2 "rgba(10, 12, 18, 0.38)")))

        (case st
          "dazed"
          ;; Sprawled flat on the sidewalk with orbiting stars
          (do
            (.save ctx)
            (.translate ctx px py)
            (when (neg? facing) (.scale ctx -1 1))
            ;; Sneakers & legs stretched left (two distinct legs)
            (rect! ctx -13 -5 3 3 shoe-d)
            (rect! ctx -10 -5 8 2 pants-d)
            (rect! ctx -13 -3 4 3 shoe)
            (rect! ctx -9  -3 7 3 pants)
            ;; Torso lying flat
            (rect! ctx -2  -5 9 5 coat)
            (rect! ctx -1  -5 4 2 coat-d)
            ;; Arm flopped out
            (rect! ctx 2   -2 5 2 skin-d)
            ;; Head resting on ground
            (rect! ctx 7   -7 7 7 skin)
            (rect! ctx 7   -7 3 2 skin-d)
            (rect! ctx 10  -8 5 3 (or hat hair))
            ;; Dizzy closed/squint eyes
            (rect! ctx 11  -4 2 1 "#1b1e26")
            (.restore ctx)
            ;; Three orbiting yellow pixel stars above the head
            (let [hx (+ px (* facing 10))
                  hy (- py 12)]
              (dotimes [i 3]
                (let [a (+ (* t 4.8) (* i (/ (* 2 js/Math.PI) 3)))
                      sx (+ hx (js/Math.round (* 7 (js/Math.cos a))))
                      sy (+ hy (js/Math.round (* 2.5 (js/Math.sin a))))]
                  (rect! ctx sx sy 2 2 "#ffe96b")
                  (rect! ctx (+ sx 1) (- sy 1) 1 1 "#fff7b8"))))
            (when grabbable?
              (draw-grab-hint! ctx px (- py 17) t)))

          ("carried" "thrown")
          ;; Horizontal struggling / tumbling pose
          (let [kick (js/Math.round (* (js/Math.sin (* t 18)) 2))]
            (.save ctx)
            (.translate ctx px py)
            (when (neg? facing) (.scale ctx -1 1))
            ;; Kicking legs
            (rect! ctx -11 (+ -5 kick) 7 3 pants-d)
            (rect! ctx -13 (+ -5 kick) 3 3 shoe-d)
            (rect! ctx -10 (- -2 kick) 6 3 pants)
            (rect! ctx -12 (- -2 kick) 3 3 shoe)
            ;; Torso
            (rect! ctx -4 -6 10 6 coat)
            (rect! ctx -4 -6 4 6 coat-d)
            ;; Flailing arms
            (rect! ctx 1  (+ -9 (quot kick 2)) 3 4 skin)
            (rect! ctx -2 (- -9 (quot kick 2)) 3 4 skin-d)
            ;; Head with panicked open mouth
            (rect! ctx 6 -7 7 7 skin)
            (rect! ctx 8 -8 6 3 (or hat hair))
            (rect! ctx 10 -4 1 1 "#1b1e26")
            (rect! ctx 10 -2 2 2 "#2b1c1c")
            (.restore ctx))

          ;; Default: "walk" or "flee"
          (let [fleeing  (= st "flee")
                moving   (> (js/Math.abs phase) 0.001)
                amp      (if fleeing 4.8 3.2)
                swing    (if moving (js/Math.round (* stride amp)) 0)
                front-x  (if moving (+ -1 swing) 1)
                back-x   (if moving (- -2 swing) -4)
                front-ly (if (and moving (> stride 0.2)) (if fleeing -2 -1) 0)
                back-ly  (if (and moving (< stride -0.2)) (if fleeing -2 -1) 0)
                bob      (if (and moving (> (js/Math.abs stride) 0.55)) -1 0)]
            (.save ctx)
            (.translate ctx px (+ py bob))
            (when (neg? facing) (.scale ctx -1 1))
            ;; Back arm (raised in panic when fleeing)
            (if fleeing
              (do (rect! ctx 2 -25 2 6 coat-d)
                  (rect! ctx 3 -28 2 3 skin-d))
              (do (rect! ctx (- 1 (quot swing 2)) -18 2 6 coat-d)
                  (rect! ctx (- 1 (quot swing 2)) -12 2 2 skin-d)))
            ;; Back leg (darker trousers + sneaker, swings opposite to front leg)
            (rect! ctx (js/Math.round (/ (+ -2 back-x) 2)) -10 3 5 pants-d)
            (rect! ctx back-x (+ -6 back-ly) 3 4 pants-d)
            (rect! ctx back-x (+ -2 back-ly) 4 2 shoe-d)
            (rect! ctx back-x (+ -1 back-ly) 4 1 "#cbd2de")
            ;; Front leg (brighter trousers + sneaker with crisp light sole)
            (rect! ctx (js/Math.round (/ (+ 0 front-x) 2)) -10 3 5 pants)
            (rect! ctx front-x (+ -6 front-ly) 3 4 pants)
            (rect! ctx front-x (+ -2 front-ly) 4 2 shoe)
            (rect! ctx front-x (+ -1 front-ly) 4 1 "#f5f7fa")
            ;; Torso / jacket
            (rect! ctx -4 -20 8 11 coat)
            (rect! ctx -4 -20 2 11 coat-d)
            ;; Neck + Head
            (rect! ctx -1 -22 3 2 skin-d)
            (rect! ctx -3 -29 7 7 skin)
            (rect! ctx -3 -29 2 7 skin-d)
            ;; Hair or beanie hat
            (if hat
              (do (rect! ctx -4 -31 9 3 hat)
                  (rect! ctx -2 -32 5 1 hat))
              (do (rect! ctx -4 -30 8 3 hair)
                  (rect! ctx -4 -27 2 3 hair)))
            ;; Face (wide-eyed + open mouth when fleeing)
            (rect! ctx 2 -26 1 2 "#1b1e26")
            (when fleeing
              (rect! ctx 2 -23 2 2 "#3a1e1e"))
            ;; Front arm
            (if fleeing
              (do (rect! ctx -4 -26 2 6 coat)
                  (rect! ctx -5 -29 2 3 skin))
              (do (rect! ctx (+ -2 (quot swing 2)) -18 3 6 coat)
                  (rect! ctx (+ -2 (quot swing 2)) -12 2 2 skin)))
            (.restore ctx)
            ;; Startled exclamation mark
            (when (> (.-startled p) 0)
              (draw-exclamation! ctx px (- py 35)))
            ;; Subtle grab prompt when zombie is right beside them
            (when grabbable?
              (draw-grab-hint! ctx px (- py (if (> (.-startled p) 0) 48 35)) t))))))))

;; ---------------------------------------------------------------------------
;; Zombie pixel sprite

(defn- draw-zombie!
  "Draws the pixel-art zombie anchored at bottom-center (px, py) on screen."
  [^js ctx px py {:keys [facing crouch carrying on-ground vy walk-phase t squash]}]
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
        ;; Back arm reaching low (or raised when carrying)
        (if carrying
          (do (rect! ctx 2 -24 3 10 coat-dark)
              (rect! ctx 2 -27 3 3 skin-dark))
          (rect! ctx 3 -12 6 3 skin-dark))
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
        ;; Front arm lowered in crouch (or raised when carrying)
        (if carrying
          (do (rect! ctx -3 -24 3 10 coat)
              (rect! ctx -3 -27 3 3 skin))
          (do (rect! ctx 1 -11 7 3 coat)
              (rect! ctx 6 -10 4 3 skin))))

      ;; --- STANDING / WALKING / JUMPING POSE (approx 34px tall) ---
      (let [airborne (not on-ground)
            leg-l (cond airborne -3 :else (js/Math.round (* stride 3.2)))
            leg-r (cond airborne  3 :else (- leg-l))
            lift-l (if (and airborne (< vy 0)) -2 0)
            lift-r (if (and airborne (< vy 0)) -3 0)
            arm-sway (if airborne -3 (js/Math.round (* stride 1.5)))]
        ;; Back arm outstretched (or raised overhead when carrying)
        (if carrying
          (do (rect! ctx 2 -34 3 12 coat-dark)
              (rect! ctx 2 -37 3 3 skin-dark))
          (do (rect! ctx 2 (+ -21 arm-sway) 7 3 coat-dark)
              (rect! ctx 8 (+ -21 arm-sway) 5 3 skin-dark)))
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
        ;; Front outstretched zombie arm (or raised overhead when carrying)
        (if carrying
          (do (rect! ctx -4 -34 3 12 coat)
              (rect! ctx -4 -37 3 3 skin))
          (do (rect! ctx -1 (- -20 arm-sway) 8 3 coat)
              (rect! ctx 6  (- -20 arm-sway) 6 3 skin)
              (rect! ctx 10 (- -18 arm-sway) 2 2 skin-dark)))))

    (.restore ctx)))

;; ---------------------------------------------------------------------------
;; Dust & impact particles

(defn- spawn-dust! [^js state x y count]
  (dotimes [_ count]
    (.push (.-particles state)
           #js {:x     (+ x (- (* (js/Math.random) 8) 4))
                :y     (- y (* (js/Math.random) 2))
                :vx    (- (* (js/Math.random) 28) 14)
                :vy    (- -6 (* (js/Math.random) 18))
                :life  (+ 0.25 (* (js/Math.random) 0.25))
                :age   0
                :rgb   "180, 185, 198"
                :alpha 0.55
                :size  2})))

(defn- spawn-impact! [^js state x y]
  (dotimes [i 12]
    (let [angle (+ (* i (/ (* 2 js/Math.PI) 12)) (* (js/Math.random) 0.35))
          spd   (+ 35 (* (js/Math.random) 55))
          spark (even? i)]
      (.push (.-particles state)
             #js {:x     x
                  :y     y
                  :vx    (* (js/Math.cos angle) spd)
                  :vy    (- (* (js/Math.sin angle) spd) 18)
                  :life  (+ 0.22 (* (js/Math.random) 0.18))
                  :age   0
                  :rgb   (if spark "255, 232, 110" "255, 250, 224")
                  :alpha 0.95
                  :size  (if spark 3 2)})))
  (spawn-dust! state x (+ y 8) 6))

(defn- update-and-draw-particles! [^js ctx ^js state cam-x dt]
  (let [^js arr (.-particles state)]
    (loop [i (dec (.-length arr))]
      (when (>= i 0)
        (let [^js p (aget arr i)]
          (set! (.-age p) (+ (.-age p) dt))
          (if (>= (.-age p) (.-life p))
            (.splice arr i 1)
            (let [fade  (- 1 (/ (.-age p) (.-life p)))
                  rgb   (or (.-rgb p) "180, 185, 198")
                  base  (or (.-alpha p) 0.55)
                  sz    (or (.-size p) 2)]
              (set! (.-x p) (+ (.-x p) (* (.-vx p) dt)))
              (set! (.-y p) (+ (.-y p) (* (.-vy p) dt)))
              (set! (.-fillStyle ctx) (str "rgba(" rgb ", " (.toFixed (* fade base) 2) ")"))
              (.fillRect ctx (js/Math.floor (- (.-x p) cam-x)) (js/Math.floor (.-y p)) sz sz))))
        (recur (dec i))))))

;; ---------------------------------------------------------------------------
;; Pedestrian AI & physics

(defn- nearest-grabbable [^js people zx zy]
  (let [n (.-length people)]
    (loop [i 0 best nil best-d 1e9]
      (if (= i n)
        best
        (let [^js p (aget people i)
              st    (.-state p)]
          (if (or (= st "walk") (= st "flee") (= st "dazed"))
            (let [dx (js/Math.abs (- (.-x p) zx))
                  dy (js/Math.abs (- (.-y p) zy))]
              (if (and (<= dx grab-range-x) (<= dy grab-range-y) (< dx best-d))
                (recur (inc i) p dx)
                (recur (inc i) best best-d)))
            (recur (inc i) best best-d)))))))

(defn- update-people! [^js state ^js people dt]
  (let [zx        (.-x state)
        zy        (.-y state)
        crouching (.-crouch state)
        scare-d   (if crouching scare-dist-crouch scare-dist-stand)
        n         (.-length people)]
    (dotimes [i n]
      (let [^js p (aget people i)
            st    (.-state p)
            dx    (- (.-x p) zx)
            adx   (js/Math.abs dx)]
        (when (> (.-startled p) 0)
          (set! (.-startled p) (max 0 (- (.-startled p) dt))))
        (case st
          "carried"
          (do
            (set! (.-x p) zx)
            (set! (.-y p) (- zy (if crouching 26 36)))
            (set! (.-facing p) (.-facing state)))

          "thrown"
          (let [vx (.-vx p)
                vy (+ (.-vy p) (* throw-gravity dt))
                nx (+ (.-x p) (* vx dt))
                ny (+ (.-y p) (* vy dt))]
            (set! (.-vy p) vy)
            (cond
              (< nx min-x) (do (set! (.-x p) min-x) (set! (.-vx p) (* -0.4 vx)))
              (> nx max-x) (do (set! (.-x p) max-x) (set! (.-vx p) (* -0.4 vx)))
              :else        (set! (.-x p) nx))
            ;; Check collision with other standing/running citizens
            (when (and (.-can-hit p)
                       (>= ny (- ground-y 44))
                       (<= ny (+ ground-y 4)))
              (loop [j 0]
                (when (< j n)
                  (let [^js q (aget people j)
                        qst   (.-state q)]
                    (if (and (not (identical? p q))
                             (or (= qst "walk") (= qst "flee"))
                             (<= (js/Math.abs (- (.-x p) (.-x q))) 16))
                      (let [impact-dir (if (zero? vx) (.-facing p) (if (pos? vx) 1 -1))]
                        (set! (.-can-hit p) false)
                        (set! (.-vx p) (* -0.22 vx))
                        (set! (.-vy p) (min vy -45))
                        ;; Knock the hit citizen slightly backward and daze them on landing
                        (set! (.-state q) "thrown")
                        (set! (.-can-hit q) false)
                        (set! (.-x q) (-> (+ (.-x q) (* impact-dir 4)) (max min-x) (min max-x)))
                        (set! (.-y q) (- ground-y 4))
                        (set! (.-vx q) (* impact-dir 72))
                        (set! (.-vy q) -95)
                        (set! (.-facing q) (- impact-dir))
                        (set! (.-startled q) 0)
                        (spawn-impact! state (/ (+ (.-x p) (.-x q)) 2) (- ground-y 16)))
                      (recur (inc j)))))))
            (if (>= ny ground-y)
              (do
                (set! (.-y p) ground-y)
                (set! (.-vx p) 0)
                (set! (.-vy p) 0)
                (set! (.-can-hit p) false)
                (set! (.-state p) "dazed")
                (set! (.-dazed-timer p) dazed-duration)
                (spawn-dust! state (.-x p) ground-y 9))
              (set! (.-y p) ny)))

          "dazed"
          (let [rem (- (.-dazed-timer p) dt)]
            (set! (.-dazed-timer p) rem)
            (when (<= rem 0)
              (if (< adx scare-dist-stand)
                (let [away (if (>= dx 0) 1 -1)]
                  (set! (.-state p) "flee")
                  (set! (.-facing p) away)
                  (set! (.-startled p) 0.6)
                  (set! (.-flee-timer p) 1.5))
                (do
                  (set! (.-state p) "walk")
                  (set! (.-vx p) (* (.-facing p) person-walk-speed))))))

          "flee"
          (let [away  (if (>= dx 0) 1 -1)
                at-edge (or (and (neg? away) (<= (.-x p) (+ min-x 2)))
                            (and (pos? away) (>= (.-x p) (- max-x 2))))
                speed (if at-edge 0 (* away person-flee-speed))
                nx    (-> (+ (.-x p) (* speed dt)) (max min-x) (min max-x))]
            (set! (.-facing p) away)
            (set! (.-x p) nx)
            (set! (.-y p) ground-y)
            (set! (.-walk-phase p)
                  (if at-edge 0 (+ (.-walk-phase p) (* dt 14.0))))
            (set! (.-flee-timer p) (max 0 (- (.-flee-timer p) dt)))
            (when (and (> adx calm-dist) (<= (.-flee-timer p) 0))
              (set! (.-state p) "walk")
              (set! (.-patrol-lo p) (max (+ min-x 8) (- nx 120)))
              (set! (.-patrol-hi p) (min (- max-x 8) (+ nx 120)))
              (set! (.-vx p) (* (.-facing p) person-walk-speed))))

          ;; Default: "walk"
          (if (< adx scare-d)
            (let [away (if (>= dx 0) 1 -1)]
              (set! (.-state p) "flee")
              (set! (.-facing p) away)
              (set! (.-startled p) 0.75)
              (set! (.-flee-timer p) 1.6))
            (let [pause (.-pause-timer p)]
              (if (> pause 0)
                (do
                  (set! (.-pause-timer p) (- pause dt))
                  (set! (.-walk-phase p) 0))
                (let [dir (.-facing p)
                      nx  (+ (.-x p) (* dir person-walk-speed dt))]
                  (cond
                    (<= nx (.-patrol-lo p))
                    (do (set! (.-x p) (.-patrol-lo p))
                        (set! (.-facing p) 1)
                        (set! (.-pause-timer p) 0.6))

                    (>= nx (.-patrol-hi p))
                    (do (set! (.-x p) (.-patrol-hi p))
                        (set! (.-facing p) -1)
                        (set! (.-pause-timer p) 0.6))

                    :else
                    (do (set! (.-x p) nx)
                        (set! (.-walk-phase p) (+ (.-walk-phase p) (* dt 6.5))))))))))))))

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
        people    (generate-people)
        keys-held #js {:left false :right false :down false :up false :up-pressed false}
        state     #js {:x               (/ world-width 2)
                       :y               ground-y
                       :vx              0
                       :vy              0
                       :facing          1
                       :crouch          false
                       :carrying        nil
                       :action-cooldown 0
                       :on-ground       true
                       :walk-phase      0
                       :step-timer      0
                       :squash          0
                       :cam-x           (- (/ world-width 2) 200)
                       :vw              426
                       :t               0
                       :last            nil
                       :raf             nil
                       :particles       #js []}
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
                         "ArrowUp"    (do (.preventDefault e)
                                          (when-not (.-up keys-held)
                                            (set! (.-up-pressed keys-held) true))
                                          (set! (.-up keys-held) true))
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
                     (set! (.-up keys-held) false)
                     (set! (.-up-pressed keys-held) false))
        frame      (fn frame [now]
                     (let [dt (if (.-last state) (min 0.05 (/ (- now (.-last state)) 1000)) 0)
                           _  (set! (.-last state) now)
                           t  (+ (.-t state) dt)
                           vw (.-vw state)
                           up-pressed   (.-up-pressed keys-held)
                           _            (set! (.-up-pressed keys-held) false)
                           dir (+ (if (.-right keys-held) 1 0)
                                  (if (.-left keys-held) -1 0))]
                       (set! (.-t state) t)
                       (when (> (.-action-cooldown state) 0)
                         (set! (.-action-cooldown state) (max 0 (- (.-action-cooldown state) dt))))
                       (when-not (zero? dir)
                         (set! (.-facing state) dir))

                       ;; Up-arrow action: throw carried person, grab nearby person, or jump
                       (let [^js carried (.-carrying state)
                             ^js target  (when-not carried
                                           (nearest-grabbable people (.-x state) (.-y state)))]
                         (cond
                           ;; Throw carried person forward in an arc
                           (and up-pressed carried)
                           (do
                             (set! (.-carrying state) nil)
                             (set! (.-state carried) "thrown")
                             (set! (.-x carried) (+ (.-x state) (* (.-facing state) 6)))
                             (set! (.-y carried) (- (.-y state) (if (.-crouch state) 22 32)))
                             (set! (.-vx carried) (+ (* (.-facing state) throw-vx) (* (.-vx state) 0.4)))
                             (set! (.-vy carried) throw-vy)
                             (set! (.-facing carried) (.-facing state))
                             (set! (.-can-hit carried) true)
                             (set! (.-action-cooldown state) 0.25))

                           ;; Grab nearby person onto shoulders/head
                           (and up-pressed target)
                           (do
                             (set! (.-carrying state) target)
                             (set! (.-state target) "carried")
                             (set! (.-startled target) 0)
                             (set! (.-dazed-timer target) 0)
                             (set! (.-action-cooldown state) 0.25))

                           ;; Normal jump when hands are free and nobody is within grab range
                           (and (.-on-ground state)
                                (not carried)
                                (not target)
                                (<= (.-action-cooldown state) 0)
                                (or up-pressed (.-up keys-held)))
                           (do
                             (set! (.-vy state) jump-velocity)
                             (set! (.-on-ground state) false)
                             (set! (.-crouch state) false)
                             (spawn-dust! state (.-x state) ground-y 5))))

                       ;; Zombie movement (slower while carrying a person)
                       (let [carrying?    (some? (.-carrying state))
                             wants-crouch (and (.-down keys-held) (.-on-ground state))
                             max-spd      (cond
                                            (and carrying? wants-crouch) carry-crouch-speed
                                            carrying?                    carry-walk-speed
                                            wants-crouch                 crouch-speed
                                            :else                        walk-speed)
                             target-vx    (* dir max-spd)
                             accel        (if (.-on-ground state) 14.0 7.0)
                             vx           (+ (.-vx state) (* (- target-vx (.-vx state)) (min 1 (* accel dt))))
                             vx           (if (and (= dir 0) (< (js/Math.abs vx) 1.5)) 0 vx)
                             nx           (-> (+ (.-x state) (* vx dt)) (max min-x) (min max-x))
                             vy           (+ (.-vy state) (* gravity dt))
                             ny           (+ (.-y state) (* vy dt))]
                         (set! (.-crouch state) wants-crouch)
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
                         (let [rate (cond
                                      (.-crouch state)   6.5
                                      (.-carrying state) 7.5
                                      :else              10.5)]
                           (set! (.-walk-phase state) (+ (.-walk-phase state) (* dt rate)))
                           (set! (.-step-timer state) (+ (.-step-timer state) dt))
                           (when (and (not (.-crouch state)) (> (.-step-timer state) 0.34))
                             (set! (.-step-timer state) 0)
                             (spawn-dust! state (.-x state) ground-y 2)))
                         (do
                           (set! (.-walk-phase state) 0)
                           (set! (.-step-timer state) 0)))
                       (when (> (.-squash state) 0)
                         (set! (.-squash state) (max 0 (- (.-squash state) dt))))

                       ;; Update all pedestrians
                       (update-people! state people dt)

                       ;; Smooth horizontal camera tracking the zombie
                       (let [desired-cam (-> (- (+ (.-x state) (* (.-facing state) 26)) (* vw 0.5))
                                             (max 0)
                                             (min (max 0 (- world-width vw))))
                             cam-x (+ (.-cam-x state) (* (- desired-cam (.-cam-x state)) (min 1 (* 6 dt))))
                             grabbable (when-not (.-carrying state)
                                         (nearest-grabbable people (.-x state) (.-y state)))]
                         (set! (.-cam-x state) cam-x)
                         ;; Render scene
                         (set! (.-imageSmoothingEnabled ctx) false)
                         (draw-sky! ctx vw t stars clouds)
                         (draw-distant-skyline! ctx vw cam-x skyline)
                         (doseq [b buildings]
                           (draw-building! ctx cam-x vw b))
                         (draw-street! ctx vw cam-x)
                         (draw-props! ctx vw cam-x props)
                         ;; Ground/airborne people behind zombie
                         (dotimes [i (.-length people)]
                           (let [^js p (aget people i)]
                             (when (not= (.-state p) "carried")
                               (draw-person! ctx p cam-x vw t (identical? p grabbable)))))
                         (draw-zombie! ctx
                                       (- (.-x state) cam-x)
                                       (.-y state)
                                       {:facing     (.-facing state)
                                        :crouch     (.-crouch state)
                                        :carrying   (some? (.-carrying state))
                                        :on-ground  (.-on-ground state)
                                        :vy         (.-vy state)
                                        :walk-phase (.-walk-phase state)
                                        :t          t
                                        :squash     (.-squash state)})
                         ;; Carried person drawn on top of zombie's raised hands
                         (when-let [^js carried (.-carrying state)]
                           (draw-person! ctx carried cam-x vw t false))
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
