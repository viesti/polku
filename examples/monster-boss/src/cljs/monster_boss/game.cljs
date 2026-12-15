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
(def ^:private person-angry-speed 42.0)
(def ^:private punch-range 19.0)
(def ^:private punch-cooldown 1.05)
(def ^:private punch-anim-duration 0.24)
(def ^:private tumble-duration 0.42)
(def ^:private scare-dist-stand 102.0)
(def ^:private scare-dist-crouch 48.0)
(def ^:private calm-dist 210.0)
(def ^:private grab-range-x 24.0)
(def ^:private grab-range-y 26.0)
(def ^:private dazed-duration 4.5)
(def ^:private throw-vx 155.0)
(def ^:private throw-vy -145.0)
(def ^:private throw-gravity 500.0)

(def ^:private call-duration 3.2)
(def ^:private repeat-call-cooldown 18.0)
(def ^:private police-response-delay 2.6)
(def ^:private dispatch-wave-cooldown 6.0)
(def ^:private max-police-officers 8)
(def ^:private max-police-cars 4)
(def ^:private officer-walk-speed 44.0)
(def ^:private officer-aim-time 0.75)
(def ^:private dart-speed 165.0)
(def ^:private dart-y (- ground-y 27))
(def ^:private sleep-reset-duration 1.8)
(def ^:private npc-sleep-duration 8.0)
(def ^:private car-enter-range 40.0)
(def ^:private car-drive-speed 175.0)
(def ^:private car-min-x 60.0)
(def ^:private car-max-x (- world-width 60.0))
(def ^:private car-scare-dist 145.0)
(def ^:private car-max-hp 100.0)
(def ^:private car-collision-dist 54.0)
(def ^:private car-crash-damage 30.0)
(def ^:private car-hit-cooldown 0.65)
(def ^:private officer-car-speed 160.0)
(def ^:private explode-reset-duration 2.0)
(def ^:private spectator-cam-speed 220.0)
(def ^:private restart-grace-delay 0.45)
(def ^:private rifle-steal-range 30.0)
(def ^:private zombie-fire-cooldown 3.5)
(def ^:private zombie-aim-telegraph 0.45)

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
          #js {:id            idx
               :kind          "person"
               :x             x
               :y             ground-y
               :vx            (* dir person-walk-speed)
               :vy            0
               :facing        dir
               :state         "walk"
               :patrol_lo     lo
               :patrol_hi     hi
               :walk_phase    (* idx 1.3)
               :startled      0
               :flee_timer    0
               :dazed_timer   0
               :sleep_timer   0
               :pause_timer   0
               :can_hit       false
               :seen_monster  false
               :called_police false
               :call_timer    0
               :call_cooldown 0
               :punch_cd      0
               :punch_anim    0
               :angry_timer   0
               :outfit        outfit}))
      xs))))

(defn- draw-exclamation! [^js ctx x y]
  (rect! ctx (- x 3) (- y 11) 7 10 "#1b1f2b")
  (rect! ctx (- x 2) (- y 10) 5 8 "#ffe054")
  (rect! ctx x (- y 9) 1 4 "#1b1f2b")
  (rect! ctx x (- y 4) 1 1 "#1b1f2b"))

(defn- draw-angry-mark! [^js ctx x y t]
  (let [pulse (if (< (mod t 0.36) 0.18) 0 -1)
        c1    (if (zero? pulse) "#ff3b5c" "#ff6680")
        ay    (+ y pulse)]
    ;; Dark badge behind comic anger vein so it reads cleanly against any background
    (rect! ctx (- x 5) (- ay 10) 11 11 "rgba(20, 14, 24, 0.78)")
    ;; 4-corner comic anger vein symbol
    (rect! ctx (- x 3) (- ay 8) 2 1 c1)
    (rect! ctx (- x 2) (- ay 7) 1 2 c1)
    (rect! ctx (+ x 2) (- ay 8) 2 1 c1)
    (rect! ctx (+ x 2) (- ay 7) 1 2 c1)
    (rect! ctx (- x 3) (- ay 2) 2 1 c1)
    (rect! ctx (- x 2) (- ay 4) 1 2 c1)
    (rect! ctx (+ x 2) (- ay 2) 2 1 c1)
    (rect! ctx (+ x 2) (- ay 4) 1 2 c1)
    (rect! ctx x (- ay 5) 1 1 "#ffd6de")))

(defn- draw-grab-hint! [^js ctx x y t]
  (let [bob (if (> (js/Math.sin (* t 8)) 0) -1 0)
        hy  (+ y bob)]
    (rect! ctx (- x 4) (- hy 9) 9 9 "rgba(18, 22, 34, 0.82)")
    ;; Pixel up-arrow in bright lime
    (rect! ctx x       (- hy 8) 1 7 "#b8f26b")
    (rect! ctx (- x 1) (- hy 7) 3 1 "#b8f26b")
    (rect! ctx (- x 2) (- hy 6) 5 1 "#b8f26b")))

(defn- draw-phone-bubble! [^js ctx x y progress t]
  (let [pulse (if (< (mod t 0.4) 0.2) "#ff4d6d" "#4da6ff")
        w     15
        h     13
        bx    (- x 7)
        by    (- y 15)]
    ;; Bubble background + border
    (rect! ctx bx by w h "#141926")
    (rect! ctx (+ bx 1) (+ by 1) (- w 2) (- h 2) "#232d45")
    ;; Pixel phone handset
    (rect! ctx (+ bx 3) (+ by 3) 3 7 "#52e5ff")
    (rect! ctx (+ bx 4) (+ by 4) 1 4 "#d4faff")
    ;; Animated signal waves
    (rect! ctx (+ bx 8) (+ by 5) 1 3 pulse)
    (when (< (mod t 0.5) 0.35)
      (rect! ctx (+ bx 10) (+ by 4) 1 5 pulse))
    (when (< (mod t 0.5) 0.22)
      (rect! ctx (+ bx 12) (+ by 3) 1 7 pulse))
    ;; Progress bar at bottom of bubble
    (rect! ctx (+ bx 1) (+ by h -2) (- w 2) 1 "#10141f")
    (rect! ctx (+ bx 1) (+ by h -2) (js/Math.round (* (- w 2) (max 0 (min 1 progress)))) 1 pulse)))

(defn- draw-pixel-z! [^js ctx x y scale color]
  (let [s scale]
    (rect! ctx x y (* 4 s) s color)
    (rect! ctx (+ x (* 2 s)) (+ y s) s s color)
    (rect! ctx (+ x s) (+ y (* 2 s)) s s color)
    (rect! ctx x (+ y (* 3 s)) (* 4 s) s color)))

(defn- draw-floating-zzz! [^js ctx hx hy t]
  (dotimes [i 3]
    (let [cycle (mod (+ (* t 0.9) (* i 0.33)) 1.0)
          zx    (+ hx (js/Math.round (* 5 (js/Math.sin (+ (* t 3) i)))))
          zy    (- hy (js/Math.round (* cycle 22)))]
      (draw-pixel-z! ctx zx zy 1 (if (even? i) "#b8f7ff" "#ffffff")))))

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
                sw (if (or (= st "dazed") (= st "sleeping")) 22 (max 6 (- 14 (js/Math.floor (* dist-above 0.12)))))]
            (rect! ctx (- px (quot sw 2)) (+ ground-y 1) sw 2 "rgba(10, 12, 18, 0.38)")))

        (case st
          ("dazed" "sleeping")
          ;; Sprawled flat on the sidewalk (orbiting stars if dazed, dart + Zzz if sleeping)
          (let [asleep? (= st "sleeping")]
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
            ;; Tranquilizer dart sticking out of shoulder when asleep
            (when asleep?
              (rect! ctx 2 -9  2 4 "#4ef2ff")
              (rect! ctx 1 -10 4 2 "#ff5ea8"))
            ;; Arm flopped out
            (rect! ctx 2   -2 5 2 skin-d)
            ;; Head resting on ground
            (rect! ctx 7   -7 7 7 skin)
            (rect! ctx 7   -7 3 2 skin-d)
            (rect! ctx 10  -8 5 3 (or hat hair))
            ;; Closed eyes
            (rect! ctx 11  -4 2 1 "#1b1e26")
            (.restore ctx)
            (if asleep?
              ;; Floating cyan/white Zzz rising above head
              (draw-floating-zzz! ctx (+ px (* facing 10)) (- py 13) t)
              ;; Three orbiting yellow pixel stars above the head
              (let [hx (+ px (* facing 10))
                    hy (- py 12)]
                (dotimes [i 3]
                  (let [a (+ (* t 4.8) (* i (/ (* 2 js/Math.PI) 3)))
                        sx (+ hx (js/Math.round (* 7 (js/Math.cos a))))
                        sy (+ hy (js/Math.round (* 2.5 (js/Math.sin a))))]
                    (rect! ctx sx sy 2 2 "#ffe96b")
                    (rect! ctx (+ sx 1) (- sy 1) 1 1 "#fff7b8")))))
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

          ;; Default: "walk", "flee", "calling", or "angry"
          (let [fleeing   (= st "flee")
                angry?    (= st "angry")
                punching? (and angry? (> (or (.-punch-anim p) 0) 0))
                guard-bob (if angry? (js/Math.round (* (js/Math.sin (* t 13)) 1)) 0)
                moving    (> (js/Math.abs phase) 0.001)
                amp       (cond fleeing 4.8 angry? 3.8 :else 3.2)
                swing     (if moving (js/Math.round (* stride amp)) 0)
                front-x   (if moving (+ -1 swing) (if angry? 2 1))
                back-x    (if moving (- -2 swing) (if angry? -5 -4))
                front-ly  (if (and moving (> stride 0.2)) (if fleeing -2 -1) 0)
                back-ly   (if (and moving (< stride -0.2)) (if fleeing -2 -1) 0)
                bob       (if (and moving (> (js/Math.abs stride) 0.55)) -1 0)]
            (.save ctx)
            (.translate ctx px (+ py bob))
            (when (neg? facing) (.scale ctx -1 1))
            ;; Back arm (boxing guard when angry, raised in panic when fleeing)
            (cond
              punching?
              (do (rect! ctx 0 -20 3 4 coat-d)
                  (rect! ctx 2 -22 3 3 skin-d))

              angry?
              (do (rect! ctx 3 (+ -22 guard-bob) 3 4 coat-d)
                  (rect! ctx 5 (+ -24 guard-bob) 3 3 skin-d))

              fleeing
              (do (rect! ctx 2 -25 2 6 coat-d)
                  (rect! ctx 3 -28 2 3 skin-d))

              :else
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
            ;; Face (furrowed angry glare + gritting scowl when angry, wide-eyed when fleeing)
            (if angry?
              (do
                ;; Flushed cheek
                (rect! ctx 0 -25 2 2 "#e86a6a")
                ;; Slanted angry furrowed eyebrow
                (rect! ctx 0 -28 2 1 "#1b1e26")
                (rect! ctx 2 -27 2 1 "#1b1e26")
                ;; Glaring eye
                (rect! ctx 2 -26 2 1 "#1b1e26")
                ;; Gritting scowl mouth with tiny tooth
                (rect! ctx 1 -23 3 2 "#2e1616")
                (rect! ctx 2 -23 1 1 "#f5f5f5"))
              (do
                (rect! ctx 2 -26 1 2 "#1b1e26")
                (when fleeing
                  (rect! ctx 2 -23 2 2 "#3a1e1e"))))
            ;; Front arm (punching, boxing guard, phone call, panic, or walk swing)
            (cond
              (= st "calling")
              (do (rect! ctx 0 -22 3 5 coat)
                  (rect! ctx 2 -25 2 3 skin)
                  (rect! ctx 3 -27 2 4 "#202736")
                  (rect! ctx 4 -26 1 2 "#66f2ff"))

              punching?
              (do (rect! ctx 1  -20 7 3 coat)
                  (rect! ctx 8  -21 4 4 skin)
                  (rect! ctx 10 -20 2 2 skin-d)
                  ;; Comic punch impact streaks
                  (rect! ctx 13 -21 3 1 "#fff5b8")
                  (rect! ctx 12 -18 2 1 "#ffe054"))

              angry?
              (do (rect! ctx -1 (+ -19 (- guard-bob)) 4 4 coat)
                  (rect! ctx 2  (+ -22 (- guard-bob)) 3 4 skin)
                  (rect! ctx 3  (+ -21 (- guard-bob)) 2 1 skin-d))

              fleeing
              (do (rect! ctx -4 -26 2 6 coat)
                  (rect! ctx -5 -29 2 3 skin))

              :else
              (do (rect! ctx (+ -2 (quot swing 2)) -18 3 6 coat)
                  (rect! ctx (+ -2 (quot swing 2)) -12 2 2 skin)))
            (.restore ctx)
            ;; Calling phone bubble with progress
            (when (= st "calling")
              (let [prog (- 1 (/ (.-call-timer p) call-duration))]
                (draw-phone-bubble! ctx px (- py 34) prog t)))
            ;; Red comic anger mark above angry boxer
            (when angry?
              (draw-angry-mark! ctx px (- py 34) t))
            ;; Startled exclamation mark
            (when (and (not= st "calling") (not angry?) (> (.-startled p) 0))
              (draw-exclamation! ctx px (- py 35)))
            ;; Subtle grab prompt when zombie is right beside them
            (when grabbable?
              (draw-grab-hint! ctx px (- py (cond
                                              (= st "calling") 51
                                              (or angry? (> (.-startled p) 0)) 48
                                              :else 35)) t))))))))

;; ---------------------------------------------------------------------------
;; Police car, officers & tranquilizer darts

(defn- draw-car-enter-hint! [^js ctx x y t]
  (let [bob (if (> (js/Math.sin (* t 8)) 0) 1 0)
        hy  (+ y bob)]
    (rect! ctx (- x 4) (- hy 9) 9 9 "rgba(18, 22, 34, 0.85)")
    ;; Pixel down-arrow in bright lime
    (rect! ctx x       (- hy 8) 1 7 "#b8f26b")
    (rect! ctx (- x 2) (- hy 4) 5 1 "#b8f26b")
    (rect! ctx (- x 1) (- hy 3) 3 1 "#b8f26b")))

(defn- draw-rifle-steal-hint! [^js ctx x y t]
  (let [bob (if (> (js/Math.sin (* t 8)) 0) 1 0)
        hy  (+ y bob)]
    (rect! ctx (- x 4) (- hy 9) 9 9 "rgba(18, 22, 34, 0.88)")
    ;; Pixel down-arrow in glowing cyan (tranquilizer rifle)
    (rect! ctx x       (- hy 8) 1 7 "#4ef2ff")
    (rect! ctx (- x 2) (- hy 4) 5 1 "#4ef2ff")
    (rect! ctx (- x 1) (- hy 3) 3 1 "#4ef2ff")))

(defn- draw-switch-hint! [^js ctx x y t]
  (let [bob (if (> (js/Math.sin (* t 8)) 0) -1 0)
        hy  (+ y bob)]
    (rect! ctx (- x 4) (- hy 9) 9 9 "rgba(24, 14, 38, 0.9)")
    ;; Pixel up-arrow in bright violet/purple (switch monster)
    (rect! ctx x       (- hy 8) 1 7 "#d08aff")
    (rect! ctx (- x 1) (- hy 7) 3 1 "#d08aff")
    (rect! ctx (- x 2) (- hy 6) 5 1 "#d08aff")))

(defn- draw-police-car! [^js ctx ^js car cam-x vw t driver-monster enterable?]
  (let [cx (js/Math.floor (- (.-x car) cam-x))
        cy (+ ground-y 26)]
    (when (and (> cx -80) (< cx (+ vw 80)))
      (let [driven? (some? driver-monster)
            dir     (.-dir car)
            period  (if driven? 0.28 0.36)
            flash   (< (mod t period) (/ period 2))
            red?    flash
            spin    (js/Math.floor (mod (.-wheel car) 2))]
        ;; Ground shadow under car
        (rect! ctx (- cx 30) (+ cy -2) 60 4 "rgba(8, 10, 16, 0.5)")
        (.save ctx)
        (.translate ctx cx cy)
        (when (neg? dir) (.scale ctx -1 1))
        ;; Main lower body (white/navy police cruiser)
        (rect! ctx -28 -12 56 9 "#dde4f0")
        (rect! ctx -28 -6  56 3 "#1b2e52")
        (rect! ctx -26 -10 12 2 "#2e64b8")
        (rect! ctx -6  -10 16 2 "#2e64b8")
        ;; Cabin / roof + windows
        (rect! ctx -16 -20 30 9 "#1b2e52")
        (rect! ctx -14 -19 26 2 "#dde4f0")
        (rect! ctx -13 -17 10 5 "#6b92b8")
        (rect! ctx 0   -17 11 5 "#8ab8de")
        ;; Active monster visible through the driver's window when driving
        (when driven?
          ;; Darker cabin backdrop behind head
          (rect! ctx 1 -17 9 5 "#385270")
          (case driver-monster
            "vampire"
            (do
              ;; High dark/red cape collar + pale face
              (rect! ctx 1 -16 2 4 "#261830")
              (rect! ctx 2 -15 1 3 "#a8203a")
              (rect! ctx 3 -16 5 4 "#e6dff0")
              ;; Slicked dark hair
              (rect! ctx 2 -17 6 2 "#181a24")
              ;; Glowing crimson eye
              (rect! ctx 6 -15 2 1 "#ff3b5c")
              ;; Pale hand on wheel
              (rect! ctx 9 -14 2 2 "#e6dff0")
              (rect! ctx 9 -13 1 1 "#232a38"))

            "slime"
            (do
              ;; Squished bright neon-green slime ball in driver seat
              (rect! ctx 2 -16 7 4 "#5ce65c")
              (rect! ctx 3 -17 5 1 "#a3ff8a")
              (rect! ctx 2 -13 7 1 "#2ea843")
              ;; Glossy highlight + cute dark eyes
              (rect! ctx 3 -16 1 1 "#e8ffea")
              (rect! ctx 5 -15 1 2 "#16291a")
              (rect! ctx 7 -15 1 2 "#16291a")
              ;; Little green pseudopod on wheel
              (rect! ctx 9 -14 2 2 "#5ce65c")
              (rect! ctx 9 -13 1 1 "#232a38"))

            "officer"
            (do
              ;; Police officer with peaked cap & gold badge driving in pursuit!
              (rect! ctx 2 -15 6 3 "#e8ba96")
              (rect! ctx 2 -15 2 3 "#c99874")
              ;; Peaked police cap + visor + gold emblem
              (rect! ctx 1 -17 7 2 "#162542")
              (rect! ctx 6 -16 3 1 "#0f1829")
              (rect! ctx 4 -17 2 1 "#f5d259")
              ;; Focused eye + hand on steering wheel
              (rect! ctx 6 -14 1 1 "#1b1e26")
              (rect! ctx 9 -14 2 2 "#e8ba96")
              (rect! ctx 9 -13 1 1 "#232a38"))

            ;; Default: "zombie"
            (do
              ;; Zombie head + shaded side
              (rect! ctx 2 -16 6 4 "#73ab59")
              (rect! ctx 2 -16 2 4 "#4f7d3c")
              ;; Messy zombie hair
              (rect! ctx 1 -17 7 2 "#24292e")
              ;; Sunken eye socket + glowing yellow eye looking forward
              (rect! ctx 5 -15 3 2 "#1b2419")
              (rect! ctx 6 -15 2 1 "#f5f27a")
              ;; Green hand gripping steering wheel
              (rect! ctx 9 -14 2 2 "#73ab59")
              (rect! ctx 9 -13 1 1 "#232a38"))))
        ;; Visible hood dents/scorch marks when car is damaged
        (let [hp (or (.-hp car) car-max-hp)]
          (when (< hp 70)
            (rect! ctx 14 -12 5 2 "#2d323e")
            (rect! ctx 18 -11 4 1 "#1b1e26"))
          (when (< hp 35)
            (rect! ctx 12 -12 8 3 "#23252e")
            (rect! ctx 16 -13 3 2 "#ff6e24")))
        ;; Headlight & taillight
        (rect! ctx 26  -11 2  4 "#fff1a8")
        (rect! ctx 28  -12 (if driven? 24 18) 7 (if driven? "rgba(255, 244, 178, 0.18)" "rgba(255, 244, 178, 0.12)"))
        (rect! ctx -28 -11 2  3 "#e04848")
        ;; Lightbar on roof (alternating red/blue siren flash)
        (rect! ctx -6  -23 10 3 "#232a38")
        (rect! ctx -5  -23 4  3 (if red? "#ff3b5c" "#6e1c2b"))
        (rect! ctx 0   -23 4  3 (if red? "#1d386e" "#3da6ff"))
        ;; Siren glow halo
        (if red?
          (rect! ctx -13 -30 20 14 "rgba(255, 59, 92, 0.18)")
          (rect! ctx -6  -30 20 14 "rgba(61, 166, 255, 0.2)"))
        ;; Wheels
        (doseq [wx [-18 16]]
          (rect! ctx (- wx 4) -6 8 6 "#14171f")
          (rect! ctx (- wx 2) -4 4 3 "#7c8699")
          (rect! ctx (- wx (if (zero? spin) 1 0)) -4 1 3 "#cfd6e3"))
        (.restore ctx)
        ;; Mini damage bar above damaged cars so collisions feel readable everywhere
        (let [hp (or (.-hp car) car-max-hp)]
          (when (< hp car-max-hp)
            (let [pct  (max 0 (min 1 (/ hp car-max-hp)))
                  bw   28
                  bx   (- cx 14)
                  by   (- cy 28)
                  col  (cond (> pct 0.6) "#4ade80"
                             (> pct 0.3) "#facc15"
                             :else       "#fb7185")]
              (rect! ctx (- bx 1) (- by 1) (+ bw 2) 4 "rgba(12, 16, 26, 0.85)")
              (rect! ctx bx by (js/Math.round (* bw pct)) 2 col))))
        ;; Down-arrow prompt above parked police car when player is beside it
        (when enterable?
          (draw-car-enter-hint! ctx cx (- cy 27) t))))))

(defn- draw-officer! [^js ctx ^js o cam-x vw t grabbable? stealable?]
  (let [px (js/Math.floor (- (.-x o) cam-x))
        py (js/Math.floor (.-y o))]
    (when (and (> px -30) (< px (+ vw 30)))
      (let [st         (.-state o)
            facing     (.-facing o)
            has-rifle? (.-has-rifle o)]
        ;; Ground shadow (except while carried overhead)
        (when (not= st "carried")
          (let [dist-above (max 0 (- ground-y py))
                sw (if (or (= st "dazed") (= st "sleeping")) 22 (max 6 (- 14 (js/Math.floor (* dist-above 0.12)))))]
            (rect! ctx (- px (quot sw 2)) (+ ground-y 1) sw 2 "rgba(10, 12, 18, 0.4)")))

        (case st
          ("dazed" "sleeping")
          ;; Sprawled flat on the sidewalk in police uniform (stars if dazed, dart + Zzz if sleeping)
          (let [asleep? (= st "sleeping")]
            (.save ctx)
            (.translate ctx px py)
            (when (neg? facing) (.scale ctx -1 1))
            ;; Boots & steel-blue uniform legs
            (rect! ctx -13 -5 3 3 "#1b1f29")
            (rect! ctx -10 -5 8 2 "#385078")
            (rect! ctx -13 -3 4 3 "#232836")
            (rect! ctx -9  -3 7 3 "#5477b0")
            ;; Navy jacket + light-blue stripe + gold badge
            (rect! ctx -2  -6 9 6 "#1f345c")
            (rect! ctx 0   -6 3 6 "#63a4de")
            (rect! ctx 3   -5 2 2 "#f5d259")
            ;; Tranquilizer dart sticking out of shoulder when asleep
            (when asleep?
              (rect! ctx 2 -10 2 4 "#4ef2ff")
              (rect! ctx 1 -11 4 2 "#ff5ea8"))
            ;; Arm flopped out
            (rect! ctx 2   -2 5 2 "#c99874")
            ;; Tranquilizer rifle resting beside fallen officer if not yet stolen
            (when has-rifle?
              (rect! ctx -6 -2 12 2 "#262c38")
              (rect! ctx -2 -3 4  2 "#4ef2ff")
              (rect! ctx 6  -2 3  1 "#8d99ad"))
            ;; Head & peaked cap resting on ground
            (rect! ctx 7   -7 7 7 "#e8ba96")
            (rect! ctx 10  -9 5 4 "#162542")
            (rect! ctx 12  -8 1 2 "#f5d259")
            (rect! ctx 11  -4 2 1 "#1b1e26")
            (.restore ctx)
            (if asleep?
              ;; Floating cyan/white Zzz rising above head
              (draw-floating-zzz! ctx (+ px (* facing 10)) (- py 13) t)
              ;; Three orbiting yellow pixel stars above head
              (let [hx (+ px (* facing 10))
                    hy (- py 12)]
                (dotimes [i 3]
                  (let [a (+ (* t 4.8) (* i (/ (* 2 js/Math.PI) 3)))
                        sx (+ hx (js/Math.round (* 7 (js/Math.cos a))))
                        sy (+ hy (js/Math.round (* 2.5 (js/Math.sin a))))]
                    (rect! ctx sx sy 2 2 "#ffe96b")
                    (rect! ctx (+ sx 1) (- sy 1) 1 1 "#fff7b8")))))
            (cond
              (and grabbable? stealable?)
              (do
                (draw-grab-hint! ctx (- px 6) (- py 17) t)
                (draw-rifle-steal-hint! ctx (+ px 6) (- py 17) t))
              grabbable?
              (draw-grab-hint! ctx px (- py 17) t)
              stealable?
              (draw-rifle-steal-hint! ctx px (- py 17) t)))

          ("carried" "thrown")
          ;; Horizontal struggling / tumbling pose in uniform & cap
          (let [kick (js/Math.round (* (js/Math.sin (* t 18)) 2))]
            (.save ctx)
            (.translate ctx px py)
            (when (neg? facing) (.scale ctx -1 1))
            ;; Kicking legs
            (rect! ctx -11 (+ -5 kick) 7 3 "#385078")
            (rect! ctx -13 (+ -5 kick) 3 3 "#1b1f29")
            (rect! ctx -10 (- -2 kick) 6 3 "#5477b0")
            (rect! ctx -12 (- -2 kick) 3 3 "#232836")
            ;; Navy uniform torso
            (rect! ctx -4 -6 10 6 "#1f345c")
            (rect! ctx -1 -6 2  6 "#63a4de")
            (rect! ctx 2  -5 2  2 "#f5d259")
            ;; Flailing arms
            (rect! ctx 1  (+ -9 (quot kick 2)) 3 4 "#e8ba96")
            (rect! ctx -2 (- -9 (quot kick 2)) 3 4 "#c99874")
            ;; Head & peaked cap with panicked open mouth
            (rect! ctx 6  -7 7 7 "#e8ba96")
            (rect! ctx 8  -9 6 3 "#162542")
            (rect! ctx 11 -8 2 1 "#f5d259")
            (rect! ctx 10 -4 1 1 "#1b1e26")
            (rect! ctx 10 -2 2 2 "#2b1c1c")
            (.restore ctx))

          ;; Default: "move", "aim", "cooldown", "walk", "flee", or "calling"
          (let [aiming?      (and has-rifle? (= st "aim"))
                fleeing?     (= st "flee")
                calling?     (= st "calling")
                nervous?     (and (not has-rifle?) (not fleeing?))
                pausing?     (and nervous? (not calling?) (> (or (.-pause-timer o) 0) 0))
                glance-flip? (and pausing?
                                  (> (.-pause-timer o) 0.25)
                                  (< (.-pause-timer o) 0.72))
                draw-facing  (if glance-flip? (- facing) facing)
                jitter-x     (if nervous?
                               (js/Math.round (js/Math.sin (+ (* t 42) (* (or (.-x o) 0) 0.1))))
                               0)
                phase        (.-walk-phase o)
                moving       (> (js/Math.abs phase) 0.001)
                stride       (if moving (js/Math.sin phase) 0)
                amp          (cond fleeing? 4.4 nervous? 2.6 :else 3.2)
                swing        (if moving (js/Math.round (* stride amp)) 0)
                front-x      (if moving (+ -1 swing) 1)
                back-x       (if moving (- -2 swing) -4)
                front-ly     (if (and moving (> stride 0.2)) (if fleeing? -2 -1) 0)
                back-ly      (if (and moving (< stride -0.2)) (if fleeing? -2 -1) 0)
                bob          (if (and moving (> (js/Math.abs stride) 0.55)) -1 0)]
            (.save ctx)
            (.translate ctx (+ px jitter-x) (+ py bob))
            (when (neg? draw-facing) (.scale ctx -1 1))
            ;; Back arm (raised in panic when fleeing, tucked nervously when unarmed)
            (cond
              (and (not has-rifle?) fleeing?)
              (do (rect! ctx 2 -25 2 6 "#142340")
                  (rect! ctx 3 -28 2 3 "#c99874"))

              (and nervous? (not calling?))
              (do (rect! ctx 2 -19 3 4 "#142340")
                  (rect! ctx 4 -20 2 2 "#c99874"))

              :else nil)
            ;; Back leg (high-contrast steel-blue uniform trousers + boot)
            (rect! ctx (js/Math.round (/ (+ -2 back-x) 2)) -10 3 5 "#385078")
            (rect! ctx back-x (+ -6 back-ly) 3 4 "#385078")
            (rect! ctx back-x (+ -2 back-ly) 4 2 "#1b1f29")
            (rect! ctx back-x (+ -1 back-ly) 4 1 "#9ca6b8")
            ;; Front leg
            (rect! ctx (js/Math.round (/ (+ 0 front-x) 2)) -10 3 5 "#5477b0")
            (rect! ctx front-x (+ -6 front-ly) 3 4 "#5477b0")
            (rect! ctx front-x (+ -2 front-ly) 4 2 "#232836")
            (rect! ctx front-x (+ -1 front-ly) 4 1 "#cfd7e6")
            ;; Navy police jacket + light-blue stripe + gold badge
            (rect! ctx -4 -21 9 12 "#1f345c")
            (rect! ctx -4 -21 3 12 "#142340")
            (rect! ctx -4 -14 9 2  "#63a4de")
            (rect! ctx 2  -18 2 2  "#f5d259")
            ;; Head & face
            (rect! ctx -1 -23 3 2 "#c99874")
            (rect! ctx -3 -30 7 7 "#e8ba96")
            (rect! ctx -3 -30 2 7 "#c99874")
            (if nervous?
              ;; Wide anxious eyes & tense mouth
              (do (rect! ctx 1 -28 2 2 "#eef4ff")
                  (rect! ctx 2 -28 1 1 "#1b1e26")
                  (rect! ctx 1 -24 3 1 "#2e1f1f"))
              (do (rect! ctx 2 -27 1 2 "#1b1e26")
                  (when fleeing?
                    (rect! ctx 2 -24 2 2 "#3a1e1e"))))
            ;; Peaked police cap with gold emblem
            (rect! ctx -4 -33 9 3 "#162542")
            (rect! ctx -3 -34 7 1 "#263f6e")
            (rect! ctx 2  -31 4 1 "#0f1829")
            (rect! ctx 1  -33 2 1 "#f5d259")
            ;; Nervous sweat drop sliding from temple when unarmed
            (when (not has-rifle?)
              (let [drop-y (+ -30 (js/Math.floor (* (mod (* t 1.7) 1.0) 6)))]
                (rect! ctx -4 drop-y 1 2 "#8ee8ff")
                (when (< (mod t 0.9) 0.55)
                  (rect! ctx 4 (+ -30 (js/Math.floor (* (mod (+ (* t 1.7) 0.5) 1.0) 5))) 1 1 "#c9f7ff"))))
            ;; Arms (+ tranquilizer rifle if armed, phone if calling, tense/panicked if unarmed)
            (cond
              has-rifle?
              (let [ry (if aiming? -27 -18)]
                (rect! ctx -2 (+ ry 1) 6 3 "#1f345c")
                (rect! ctx 3  (+ ry 1) 3 2 "#e8ba96")
                ;; Rifle stock, barrel, and glowing cyan tranquilizer chamber
                (rect! ctx 0  ry       13 2 "#262c38")
                (rect! ctx 4  (- ry 1) 4  2 "#4ef2ff")
                (rect! ctx 12 ry       3  1 "#8d99ad")
                ;; Aiming telegraph glint at muzzle
                (when aiming?
                  (let [blink (< (mod t 0.2) 0.1)]
                    (rect! ctx 15 (- ry 1) 3 3 (if blink "#ff4f7a" "#4ef2ff"))
                    (rect! ctx 16 ry       1 1 "#ffffff"))))

              calling?
              (do (rect! ctx 0 -22 3 5 "#1f345c")
                  (rect! ctx 2 -25 2 3 "#e8ba96")
                  (rect! ctx 3 -27 2 4 "#202736")
                  (rect! ctx 4 -26 1 2 "#66f2ff"))

              fleeing?
              (do (rect! ctx -4 -26 2 6 "#1f345c")
                  (rect! ctx -5 -29 2 3 "#e8ba96"))

              :else
              ;; Tense arms clutched nervously near chest
              (do (rect! ctx -2 -18 5 3 "#1f345c")
                  (rect! ctx 1  -20 2 3 "#1f345c")
                  (rect! ctx 2  -21 2 2 "#e8ba96")))
            (.restore ctx)
            ;; Calling phone bubble with progress
            (when calling?
              (let [prog (- 1 (/ (.-call-timer o) call-duration))]
                (draw-phone-bubble! ctx px (- py 37) prog t)))
            ;; Startled exclamation mark
            (when (and (not calling?) (> (or (.-startled o) 0) 0))
              (draw-exclamation! ctx px (- py 38)))
            (when grabbable?
              (draw-grab-hint! ctx px (- py (cond
                                              calling? 54
                                              (> (or (.-startled o) 0) 0) 51
                                              :else 38)) t))))))))

(defn- draw-darts! [^js ctx ^js darts cam-x vw]
  (dotimes [i (.-length darts)]
    (let [^js d (aget darts i)
          dx    (js/Math.floor (- (.-x d) cam-x))
          dy    (js/Math.floor (.-y d))
          dir   (.-dir d)]
      (when (and (> dx -20) (< dx (+ vw 20)))
        ;; Motion trail behind dart
        (rect! ctx (- dx (* dir 7)) dy 6 1 "rgba(78, 242, 255, 0.45)")
        ;; Magenta feathered tail
        (rect! ctx (- dx (* dir 4)) (- dy 1) 2 3 "#ff5ea8")
        ;; Glowing cyan tranquilizer tube
        (rect! ctx (- dx (* dir 2)) dy 4 1 "#4ef2ff")
        ;; Silver needle tip
        (rect! ctx (+ dx (* dir 2)) dy 2 1 "#eef6ff")))))

(defn- draw-sleeping-zombie! [^js ctx px py facing t]
  (let [skin      "#73ab59"
        skin-dark "#4f7d3c"
        hair      "#24292e"
        coat      "#39445c"
        coat-dark "#273042"
        pants     "#2c313d"
        boot      "#1b1d24"]
    ;; Ground shadow
    (rect! ctx (- px 16) (+ ground-y 1) 32 3 "rgba(10, 12, 18, 0.45)")
    (.save ctx)
    (.translate ctx (js/Math.floor px) (js/Math.floor py))
    (when (neg? facing) (.scale ctx -1 1))
    ;; Legs stretched flat
    (rect! ctx -16 -4 5 4 boot)
    (rect! ctx -11 -5 9 5 pants)
    (rect! ctx -7  -5 2 2 skin)
    ;; Torso lying flat
    (rect! ctx -2  -7 11 7 coat)
    (rect! ctx 0   -7 5 3 coat-dark)
    ;; Tranquilizer dart sticking out of shoulder
    (rect! ctx 3   -11 2 4 "#4ef2ff")
    (rect! ctx 2   -12 4 2 "#ff5ea8")
    ;; Arm flopped down
    (rect! ctx 1   -2 6 2 skin-dark)
    ;; Head resting peacefully on sidewalk with closed eye
    (rect! ctx 9   -9 9 9 skin)
    (rect! ctx 9   -9 3 3 skin-dark)
    (rect! ctx 14  -10 5 4 hair)
    (rect! ctx 13  -5 3 1 "#1b2419")
    (.restore ctx)
    ;; Floating cyan/white Zzz rising above head
    (draw-floating-zzz! ctx (+ px (* facing 12)) (- py 15) t)))

(defn- draw-sleeping-vampire! [^js ctx px py facing t]
  (rect! ctx (- px 16) (+ ground-y 1) 32 3 "rgba(10, 12, 18, 0.45)")
  (.save ctx)
  (.translate ctx (js/Math.floor px) (js/Math.floor py))
  (when (neg? facing) (.scale ctx -1 1))
  ;; Cape & boots stretched flat
  (rect! ctx -16 -4 5 4 "#171820")
  (rect! ctx -12 -6 19 6 "#261830")
  (rect! ctx -10 -3 15 2 "#a8203a")
  ;; Tuxedo torso peeking from cape
  (rect! ctx -1 -7 9 6 "#1f2230")
  (rect! ctx 2  -6 4 4 "#8c1d35")
  ;; Tranquilizer dart sticking out of shoulder
  (rect! ctx 3 -11 2 4 "#4ef2ff")
  (rect! ctx 2 -12 4 2 "#ff5ea8")
  ;; Pale head resting on sidewalk with closed eye
  (rect! ctx 8  -9 9 9 "#e6dff0")
  (rect! ctx 8  -9 3 3 "#c4bad4")
  (rect! ctx 13 -10 5 4 "#181a24")
  (rect! ctx 12 -5 3 1 "#1b1e26")
  (.restore ctx)
  (draw-floating-zzz! ctx (+ px (* facing 12)) (- py 15) t))

(defn- draw-sleeping-slime! [^js ctx px py facing t]
  (rect! ctx (- px 17) (+ ground-y 1) 34 3 "rgba(10, 12, 18, 0.42)")
  (.save ctx)
  (.translate ctx (js/Math.floor px) (js/Math.floor py))
  (when (neg? facing) (.scale ctx -1 1))
  ;; Flat melted green slime puddle
  (rect! ctx -16 -4 32 4 "#2ea843")
  (rect! ctx -14 -8 28 5 "#5ce65c")
  (rect! ctx -10 -10 20 3 "#7ff576")
  (rect! ctx -7  -9 5 2 "#c8ffbe")
  ;; Tranquilizer dart sticking straight out of slime top
  (rect! ctx -1 -14 2 5 "#4ef2ff")
  (rect! ctx -2 -15 4 2 "#ff5ea8")
  ;; Peaceful closed eyes
  (rect! ctx 3 -6 3 1 "#16291a")
  (rect! ctx 8 -6 3 1 "#16291a")
  (.restore ctx)
  (draw-floating-zzz! ctx (+ px (* facing 8)) (- py 16) t))

(defn- draw-sleeping-monster! [^js ctx monster px py facing t]
  (case monster
    "vampire" (draw-sleeping-vampire! ctx px py facing t)
    "slime"   (draw-sleeping-slime! ctx px py facing t)
    (draw-sleeping-zombie! ctx px py facing t)))

;; ---------------------------------------------------------------------------
;; Zombie pixel sprite

(defn- draw-zombie!
  "Draws the pixel-art zombie anchored at bottom-center (px, py) on screen."
  [^js ctx px py {:keys [facing crouch carrying has-rifle rifle-aiming? on-ground vy walk-phase t squash tumble?]}]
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
                    tumble? 2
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
    (when tumble?
      (.rotate ctx -0.36))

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
        ;; Front arm lowered in crouch (or raised when carrying, or holding stolen rifle)
        (cond
          carrying
          (do (rect! ctx -3 -24 3 10 coat)
              (rect! ctx -3 -27 3 3 skin))

          has-rifle
          (let [ry -12]
            (rect! ctx 0 (+ ry 1) 6 3 coat)
            (rect! ctx 5 (+ ry 1) 3 2 skin)
            ;; Stolen tranquilizer rifle held low
            (rect! ctx 2  ry       13 2 "#262c38")
            (rect! ctx 6  (- ry 1) 4  2 "#4ef2ff")
            (rect! ctx 14 ry       3  1 "#8d99ad")
            (when rifle-aiming?
              (let [blink (< (mod t 0.2) 0.1)]
                (rect! ctx 17 (- ry 1) 3 3 (if blink "#ff4f7a" "#4ef2ff"))
                (rect! ctx 18 ry       1 1 "#ffffff"))))

          :else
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
        ;; Front outstretched zombie arm (or raised overhead when carrying, or holding stolen rifle)
        (cond
          carrying
          (do (rect! ctx -4 -34 3 12 coat)
              (rect! ctx -4 -37 3 3 skin))

          has-rifle
          (let [ry -21]
            (rect! ctx -2 (+ ry 1) 6 3 coat)
            (rect! ctx 3  (+ ry 1) 3 2 skin)
            ;; Stolen tranquilizer rifle
            (rect! ctx 0  ry       13 2 "#262c38")
            (rect! ctx 4  (- ry 1) 4  2 "#4ef2ff")
            (rect! ctx 12 ry       3  1 "#8d99ad")
            (when rifle-aiming?
              (let [blink (< (mod t 0.2) 0.1)]
                (rect! ctx 15 (- ry 1) 3 3 (if blink "#ff4f7a" "#4ef2ff"))
                (rect! ctx 16 ry       1 1 "#ffffff"))))

          :else
          (do (rect! ctx -1 (- -20 arm-sway) 8 3 coat)
              (rect! ctx 6  (- -20 arm-sway) 6 3 skin)
              (rect! ctx 10 (- -18 arm-sway) 2 2 skin-dark)))))

    (.restore ctx)))

(defn- draw-vampire!
  "Draws the pixel-art vampire anchored at bottom-center (px, py) on screen."
  [^js ctx px py {:keys [facing crouch carrying has-rifle rifle-aiming? on-ground vy walk-phase t squash tumble?]}]
  (let [skin      "#e6dff0"
        skin-dark "#c4bad4"
        hair      "#181a24"
        cape      "#261830"
        cape-hi   "#392447"
        lining    "#a8203a"
        suit      "#1f2230"
        vest      "#8c1d35"
        eye-red   "#ff3b5c"
        moving    (> (js/Math.abs walk-phase) 0.001)
        stride    (if moving (js/Math.sin walk-phase) 0)
        flutter   (js/Math.round (* (js/Math.sin (+ (* t 9) walk-phase)) 2))
        bob       (cond
                    tumble? 2
                    (not on-ground) 0
                    crouch (if moving (if (> (js/Math.sin (* walk-phase 2)) 0) 1 0) 0)
                    moving (if (> (js/Math.abs stride) 0.55) -1 0)
                    :else  (if (> (js/Math.sin (* t 2.4)) 0.35) -1 0))
        sq-y      (if (> squash 0) 2 0)]
    (let [dist-above (max 0 (- ground-y py))
          shadow-w (max 8 (- 18 (js/Math.floor (* dist-above 0.14))))]
      (rect! ctx (- px (quot shadow-w 2)) (+ ground-y 1) shadow-w 3 "rgba(10, 12, 18, 0.42)"))

    (.save ctx)
    (.translate ctx (js/Math.floor px) (js/Math.floor (+ py bob sq-y)))
    (when (neg? facing)
      (.scale ctx -1 1))
    (when tumble?
      (.rotate ctx -0.36))

    (if crouch
      ;; --- CROUCHING / CAPE-SHROUD POSE (~22px tall) ---
      (let [step (js/Math.round (* stride 2.0))]
        ;; Flowing dark cape wrapped low with red inner lining
        (rect! ctx (- -10 (max 0 flutter)) -16 14 14 cape)
        (rect! ctx -7 -15 8 12 lining)
        ;; Boots peeking under cape
        (rect! ctx (- -5 step) -3 5 3 "#15161f")
        (rect! ctx (+ 1 step) -3 5 3 "#15161f")
        ;; Suit & crimson vest
        (rect! ctx -5 -15 10 10 suit)
        (rect! ctx 0  -14 5  8  vest)
        ;; High pointed collar behind head
        (rect! ctx -6 -22 5 9 cape)
        (rect! ctx -4 -21 3 7 lining)
        ;; Back arm raised if carrying
        (when carrying
          (rect! ctx 2 -24 3 10 suit)
          (rect! ctx 2 -27 3 3 skin-dark))
        ;; Pale head tucked behind collar
        (rect! ctx -2 -22 10 8 skin)
        (rect! ctx -2 -22 3  8 skin-dark)
        ;; Slicked black hair + widow's peak
        (rect! ctx -3 -24 11 3 hair)
        (rect! ctx 3  -21 2  1 hair)
        ;; Glowing crimson eye + tiny fangs
        (rect! ctx 4 -19 3 2 "#290c14")
        (rect! ctx 5 -19 2 1 eye-red)
        (rect! ctx 4 -16 4 1 "#361822")
        (rect! ctx 4 -15 1 1 "#ffffff")
        (rect! ctx 7 -15 1 1 "#ffffff")
        ;; Front arm (carrying, rifle, or dramatic cape hold)
        (cond
          carrying
          (do (rect! ctx -3 -24 3 10 suit)
              (rect! ctx -3 -27 3 3 skin))

          has-rifle
          (let [ry -12]
            (rect! ctx 0 (+ ry 1) 6 3 suit)
            (rect! ctx 5 (+ ry 1) 3 2 skin)
            (rect! ctx 2  ry       13 2 "#262c38")
            (rect! ctx 6  (- ry 1) 4  2 "#4ef2ff")
            (rect! ctx 14 ry       3  1 "#8d99ad")
            (when rifle-aiming?
              (let [blink (< (mod t 0.2) 0.1)]
                (rect! ctx 17 (- ry 1) 3 3 (if blink "#ff4f7a" "#4ef2ff"))
                (rect! ctx 18 ry       1 1 "#ffffff"))))

          :else
          (do (rect! ctx -1 -14 8 6 cape-hi)
              (rect! ctx 5  -13 3 2 skin))))

      ;; --- STANDING / WALKING / JUMPING POSE (~34px tall) ---
      (let [airborne (not on-ground)
            leg-l (cond airborne -3 :else (js/Math.round (* stride 3.2)))
            leg-r (cond airborne  3 :else (- leg-l))
            lift-l (if (and airborne (< vy 0)) -2 0)
            lift-r (if (and airborne (< vy 0)) -3 0)
            arm-sway (if airborne -3 (js/Math.round (* stride 1.5)))]
        ;; Dramatic billowing cape behind vampire
        (rect! ctx (- -11 (if airborne 3 (max 0 flutter))) -24 10 21 cape)
        (rect! ctx (- -9  (if airborne 2 (max 0 flutter))) -23 6  19 lining)
        (rect! ctx (- -13 (if airborne 4 flutter)) -11 5 9 cape-hi)
        ;; High vampire collar behind head
        (rect! ctx -7 -32 5 11 cape)
        (rect! ctx -5 -31 3 9  lining)
        ;; Back arm
        (if carrying
          (do (rect! ctx 2 -34 3 12 suit)
              (rect! ctx 2 -37 3 3 skin-dark))
          (do (rect! ctx 2 (+ -21 arm-sway) 6 3 suit)
              (rect! ctx 7 (+ -21 arm-sway) 4 3 skin-dark)))
        ;; Back leg & boot
        (rect! ctx (- -3 leg-r) (+ -11 lift-r) 4 8 "#181a24")
        (rect! ctx (- -3 leg-r) (+ -3 lift-r)  6 3 "#101118")
        ;; Front leg & boot
        (rect! ctx (+ -1 leg-l) (+ -11 lift-l) 4 8 "#232636")
        (rect! ctx (+ -1 leg-l) (+ -3 lift-l)  6 3 "#151721")
        ;; Tuxedo torso + crimson vest + white cravat
        (rect! ctx -4 -23 10 13 suit)
        (rect! ctx 0  -22 5  10 vest)
        (rect! ctx 1  -23 3  3  "#eef2fa")
        ;; Neck & pale head
        (rect! ctx -1 -25 3 2 skin-dark)
        (rect! ctx -3 -34 10 9 skin)
        (rect! ctx -3 -34 3  9 skin-dark)
        ;; Slicked black vampire hair with widow's peak
        (rect! ctx -4 -36 11 3 hair)
        (rect! ctx -4 -33 3  4 hair)
        (rect! ctx 2  -33 2  1 hair)
        ;; Glowing crimson eyes + sharp white fangs
        (rect! ctx 3 -31 3 2 "#290c14")
        (rect! ctx 4 -31 2 1 eye-red)
        (rect! ctx 2 -27 5 1 "#361822")
        (rect! ctx 3 -26 1 2 "#ffffff")
        (rect! ctx 6 -26 1 2 "#ffffff")
        ;; Front arm (carrying, rifle, or clawed hand)
        (cond
          carrying
          (do (rect! ctx -4 -34 3 12 suit)
              (rect! ctx -4 -37 3 3 skin))

          has-rifle
          (let [ry -21]
            (rect! ctx -2 (+ ry 1) 6 3 suit)
            (rect! ctx 3  (+ ry 1) 3 2 skin)
            (rect! ctx 0  ry       13 2 "#262c38")
            (rect! ctx 4  (- ry 1) 4  2 "#4ef2ff")
            (rect! ctx 12 ry       3  1 "#8d99ad")
            (when rifle-aiming?
              (let [blink (< (mod t 0.2) 0.1)]
                (rect! ctx 15 (- ry 1) 3 3 (if blink "#ff4f7a" "#4ef2ff"))
                (rect! ctx 16 ry       1 1 "#ffffff"))))

          :else
          (do (rect! ctx -1 (- -20 arm-sway) 7 3 suit)
              (rect! ctx 5  (- -20 arm-sway) 5 3 skin)
              (rect! ctx 9  (- -18 arm-sway) 2 2 skin-dark)))))

    (.restore ctx)))

(defn- draw-slime!
  "Draws the bouncy neon-green pixel-art slime ball anchored at bottom-center (px, py) on screen."
  [^js ctx px py {:keys [facing crouch carrying has-rifle rifle-aiming? on-ground vy walk-phase t squash tumble?]}]
  (let [body      "#5ce65c"
        hi        "#98ff80"
        top-hi    "#c9ffbd"
        shade     "#2ea843"
        rim       "#1c6e2d"
        moving    (> (js/Math.abs walk-phase) 0.001)
        wobble    (if moving
                    (js/Math.round (* (js/Math.sin (* walk-phase 1.6)) 2))
                    (js/Math.round (* (js/Math.sin (* t 4.2)) 1)))
        airborne  (not on-ground)
        stretch-y (cond
                    crouch -8
                    tumble? -4
                    (> squash 0) -3
                    (and airborne (< vy -30)) 4
                    (and airborne (> vy 40)) 2
                    :else wobble)
        stretch-x (- stretch-y)]
    (let [dist-above (max 0 (- ground-y py))
          shadow-w (max 10 (- (if crouch 30 22) (js/Math.floor (* dist-above 0.14))))]
      (rect! ctx (- px (quot shadow-w 2)) (+ ground-y 1) shadow-w 3 "rgba(10, 12, 18, 0.38)"))

    (.save ctx)
    (.translate ctx (js/Math.floor px) (js/Math.floor py))
    (when (neg? facing)
      (.scale ctx -1 1))
    (when tumble?
      (.rotate ctx -0.3))

    (if crouch
      ;; --- FLATTENED PUDDLE CROUCH (~12px tall, ~30px wide) ---
      (do
        ;; Stretchy tentacles reaching overhead if carrying
        (when carrying
          (rect! ctx -6 -26 3 16 shade)
          (rect! ctx 3  -26 3 16 body))
        ;; Wide squished slime body
        (rect! ctx -15 -5 30 5 rim)
        (rect! ctx -14 -7 28 6 shade)
        (rect! ctx -13 -10 26 7 body)
        (rect! ctx -9  -12 18 3 hi)
        (rect! ctx -6  -11 5  2 top-hi)
        ;; Internal tiny bubble
        (rect! ctx -7 -6 2 2 hi)
        ;; Cute intense eyes peeking low
        (rect! ctx 2  -8 3 3 "#16291a")
        (rect! ctx 7  -8 3 3 "#16291a")
        (rect! ctx 3  -8 1 1 "#f5ff8a")
        (rect! ctx 8  -8 1 1 "#f5ff8a")
        ;; Stolen rifle held by a slime pseudopod
        (when (and has-rifle (not carrying))
          (let [ry -10]
            (rect! ctx 4  (+ ry 1) 5 3 body)
            (rect! ctx 2  ry       13 2 "#262c38")
            (rect! ctx 6  (- ry 1) 4  2 "#4ef2ff")
            (rect! ctx 14 ry       3  1 "#8d99ad")
            (when rifle-aiming?
              (let [blink (< (mod t 0.2) 0.1)]
                (rect! ctx 17 (- ry 1) 3 3 (if blink "#ff4f7a" "#4ef2ff"))
                (rect! ctx 18 ry       1 1 "#ffffff"))))))

      ;; --- BOUNCY DOME / HOPPING SLIME (~23px tall) ---
      (let [w  (+ 22 (* stretch-x 2))
            h  (+ 21 stretch-y)
            hw (quot w 2)]
        ;; Stretchy green slime tentacles reaching overhead when carrying someone
        (when carrying
          (rect! ctx -6 -36 3 18 shade)
          (rect! ctx -5 -36 2 16 body)
          (rect! ctx 3  -36 3 18 body)
          (rect! ctx 4  -36 1 16 hi))
        ;; Base & rounded pixel dome
        (rect! ctx (- hw)        -4         w        4       rim)
        (rect! ctx (- 1 hw)      (- 3 h)    (- w 2)  (- h 5) shade)
        (rect! ctx (- 1 hw)      (- 2 h)    (- w 2)  (- h 6) body)
        (rect! ctx (- 3 hw)      (- h)      (- w 6)  4       body)
        (rect! ctx (- 5 hw)      (- -1 h)   (- w 10) 2       hi)
        ;; Glossy highlight + floating jelly bubbles inside
        (rect! ctx (- 4 hw)      (- 2 h)    4        2       top-hi)
        (rect! ctx (- 2 hw)      (- 5 h)    2        2       top-hi)
        (rect! ctx (- 5 hw)      (- -6 (quot h 3)) 2 2       hi)
        (rect! ctx (+ -1 (quot w 5)) -8     2        2       hi)
        ;; Expressive glowing eyes + mischievous smile
        (let [ey (- 7 h)]
          (rect! ctx 1 ey 3 4 "#16291a")
          (rect! ctx 6 ey 3 4 "#16291a")
          (rect! ctx 2 (+ ey 1) 1 2 "#f5ff8a")
          (rect! ctx 7 (+ ey 1) 1 2 "#f5ff8a")
          (rect! ctx 2 (+ ey 6) 5 1 "#16291a"))
        ;; Stolen rifle held by a stretchy slime pseudopod
        (when (and has-rifle (not carrying))
          (let [ry -18]
            (rect! ctx 2  (+ ry 1) 6 3 body)
            (rect! ctx 4  (+ ry 1) 3 2 hi)
            (rect! ctx 0  ry       13 2 "#262c38")
            (rect! ctx 4  (- ry 1) 4  2 "#4ef2ff")
            (rect! ctx 12 ry       3  1 "#8d99ad")
            (when rifle-aiming?
              (let [blink (< (mod t 0.2) 0.1)]
                (rect! ctx 15 (- ry 1) 3 3 (if blink "#ff4f7a" "#4ef2ff"))
                (rect! ctx 16 ry       1 1 "#ffffff")))))))

    (.restore ctx)))

(defn- draw-monster!
  "Dispatches drawing for zombie, vampire, or slime."
  [^js ctx monster px py opts]
  (case monster
    "vampire" (draw-vampire! ctx px py opts)
    "slime"   (draw-slime! ctx px py opts)
    (draw-zombie! ctx px py opts)))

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

(defn- spawn-switch-sparks! [^js state x y]
  (dotimes [i 12]
    (let [angle (* i (/ (* 2 js/Math.PI) 12))
          spd   (+ 26 (* (js/Math.random) 38))]
      (.push (.-particles state)
             #js {:x     x
                  :y     y
                  :vx    (* (js/Math.cos angle) spd)
                  :vy    (- (* (js/Math.sin angle) spd) 14)
                  :life  (+ 0.32 (* (js/Math.random) 0.22))
                  :age   0
                  :rgb   (if (even? i) "208, 138, 255" "255, 196, 255")
                  :alpha 0.95
                  :size  2}))))

(defn- spawn-smoke! [^js state x y critical?]
  (.push (.-particles state)
         #js {:x     (+ x (- (* (js/Math.random) 10) 5))
              :y     y
              :vx    (- (* (js/Math.random) 14) 7)
              :vy    (- -18 (* (js/Math.random) 18))
              :life  (+ 0.45 (* (js/Math.random) 0.35))
              :age   0
              :rgb   (cond
                       (and critical? (< (js/Math.random) 0.35)) "255, 115, 38"
                       critical? "48, 52, 64"
                       :else "115, 122, 138")
              :alpha (if critical? 0.85 0.6)
              :size  (if critical? 3 2)}))

(defn- spawn-explosion! [^js state x y]
  ;; Fiery core, orange flames, and dark billowing debris
  (dotimes [i 36]
    (let [angle (+ (* i (/ (* 2 js/Math.PI) 36)) (* (js/Math.random) 0.25))
          layer (mod i 3)
          spd   (case layer
                  0 (+ 24 (* (js/Math.random) 45))
                  1 (+ 52 (* (js/Math.random) 78))
                  (+ 35 (* (js/Math.random) 95)))
          rgb   (case layer
                  0 "255, 245, 150"
                  1 "255, 105, 30"
                  "54, 58, 72")]
      (.push (.-particles state)
             #js {:x     (+ x (- (* (js/Math.random) 16) 8))
                  :y     (+ y (- (* (js/Math.random) 10) 5))
                  :vx    (* (js/Math.cos angle) spd)
                  :vy    (- (* (js/Math.sin angle) spd) 36)
                  :life  (+ 0.45 (* (js/Math.random) 0.5))
                  :age   0
                  :rgb   rgb
                  :alpha 0.96
                  :size  (case layer 0 4 1 4 3)}))))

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

(defn- grabbable-state? [^js actor]
  (let [st (.-state actor)]
    (if (= (.-kind actor) "officer")
      (or (= st "move") (= st "aim") (= st "cooldown") (= st "walk") (= st "flee") (= st "calling") (= st "dazed") (= st "sleeping"))
      (or (= st "walk") (= st "flee") (= st "angry") (= st "dazed") (= st "sleeping") (= st "calling")))))

(defn- nearest-stealable-officer [^js officers zx on-ground?]
  (when on-ground?
    (let [n (.-length officers)]
      (loop [i 0 best nil best-d 1e9]
        (if (= i n)
          best
          (let [^js o (aget officers i)
                st    (.-state o)]
            (if (and (.-has-rifle o)
                     (or (= st "dazed") (= st "sleeping")))
              (let [dx (js/Math.abs (- (.-x o) zx))]
                (if (and (<= dx rifle-steal-range) (< dx best-d))
                  (recur (inc i) o dx)
                  (recur (inc i) best best-d)))
              (recur (inc i) best best-d))))))))

(defn- car-driver-monster
  "Returns the driver kind string driving `car` (player, ally, or officer), or nil if unoccupied."
  [^js state ^js car]
  (if (identical? car (.-driving state))
    (.-monster state)
    (let [^js allies (.-allies state)
          na         (if allies (.-length allies) 0)
          ally-drv   (loop [i 0]
                       (when (< i na)
                         (let [^js a (aget allies i)]
                           (if (identical? car (.-driving a))
                             (.-monster a)
                             (recur (inc i))))))]
      (or ally-drv
          (let [^js officers (.-officers state)
                no           (if officers (.-length officers) 0)]
            (loop [i 0]
              (when (< i no)
                (let [^js o (aget officers i)]
                  (if (identical? car (.-driving o))
                    "officer"
                    (recur (inc i)))))))))))

(defn- nearest-unoccupied-parked-car
  "Returns the closest unoccupied parked police car within `max-dist` of `x`."
  [^js state ^js cars x max-dist]
  (let [n (.-length cars)]
    (loop [i 0 best nil best-d 1e9]
      (if (= i n)
        best
        (let [^js car (aget cars i)]
          (if (and (.-parked car) (nil? (car-driver-monster state car)))
            (let [dx (js/Math.abs (- (.-x car) x))]
              (if (and (<= dx max-dist) (< dx best-d))
                (recur (inc i) car dx)
                (recur (inc i) best best-d)))
            (recur (inc i) best best-d)))))))

(defn- any-monster-driving-car
  "Returns the police car driven by the closest awake monster (player or ally) to `ox`, or nil."
  [^js state ox]
  (let [^js pcar (when (and (<= (.-sleeping state) 0)
                            (<= (or (.-exploded state) 0) 0))
                   (.-driving state))
        ^js als  (.-allies state)
        n        (if als (.-length als) 0)]
    (loop [i        0
           best     pcar
           best-adx (if pcar (js/Math.abs (- (.-x pcar) ox)) 1e9)]
      (if (= i n)
        best
        (let [^js a  (aget als i)
              ^js ac (when (<= (or (.-sleep-timer a) 0) 0) (.-driving a))]
          (if ac
            (let [adx (js/Math.abs (- (.-x ac) ox))]
              (if (< adx best-adx)
                (recur (inc i) ac adx)
                (recur (inc i) best best-adx)))
            (recur (inc i) best best-adx)))))))

(defn- nearest-enterable-car [^js state ^js cars zx on-ground?]
  (when on-ground?
    (let [n (.-length cars)]
      (loop [i 0 best nil best-d 1e9]
        (if (= i n)
          best
          (let [^js car (aget cars i)]
            (if (and (.-parked car) (nil? (car-driver-monster state car)))
              (let [dx (js/Math.abs (- (.-x car) zx))]
                (if (and (<= dx car-enter-range) (< dx best-d))
                  (recur (inc i) car dx)
                  (recur (inc i) best best-d)))
              (recur (inc i) best best-d))))))))

(defn- nearest-switchable-ally [^js allies zx zy]
  (let [n (.-length allies)]
    (loop [i 0 best nil best-d 1e9]
      (if (= i n)
        best
        (let [^js a (aget allies i)]
          (if (and (<= (or (.-sleep-timer a) 0) 0)
                   (nil? (.-driving a)))
            (let [dx (js/Math.abs (- (.-x a) zx))
                  dy (js/Math.abs (- (.-y a) zy))]
              (if (and (<= dx 28.0) (<= dy 28.0) (< dx best-d))
                (recur (inc i) a dx)
                (recur (inc i) best best-d)))
            (recur (inc i) best best-d)))))))

(defn- nearest-grabbable [^js people ^js officers zx zy]
  (let [scan (fn [^js arr best best-d]
               (let [n (.-length arr)]
                 (loop [i 0 b best bd best-d]
                   (if (= i n)
                     [b bd]
                     (let [^js a (aget arr i)]
                       (if (grabbable-state? a)
                         (let [dx (js/Math.abs (- (.-x a) zx))
                               dy (js/Math.abs (- (.-y a) zy))]
                           (if (and (<= dx grab-range-x) (<= dy grab-range-y) (< dx bd))
                             (recur (inc i) a dx)
                             (recur (inc i) b bd)))
                         (recur (inc i) b bd)))))))
        [b1 d1] (scan people nil 1e9)
        [b2 _]  (scan officers b1 d1)]
    b2))

(defn- hittable-state? [^js actor]
  (let [st (.-state actor)]
    (if (= (.-kind actor) "officer")
      (or (= st "move") (= st "aim") (= st "cooldown") (= st "walk") (= st "flee") (= st "calling"))
      (or (= st "walk") (= st "flee") (= st "angry") (= st "calling")))))

(defn- check-throw-collision!
  "Checks if thrown actor `p` collides with any standing/moving citizen or police officer."
  [^js state ^js p vx vy ny]
  (when (and (.-can-hit p)
             (>= ny (- ground-y 44))
             (<= ny (+ ground-y 4)))
    (let [check-group
          (fn [^js arr]
            (let [n (.-length arr)]
              (loop [j 0]
                (when (< j n)
                  (let [^js q (aget arr j)]
                    (if (and (not (identical? p q))
                             (hittable-state? q)
                             (<= (js/Math.abs (- (.-x p) (.-x q))) 16))
                      (let [impact-dir (if (zero? vx) (.-facing p) (if (pos? vx) 1 -1))]
                        (set! (.-can-hit p) false)
                        (set! (.-vx p) (* -0.22 vx))
                        (set! (.-vy p) (min vy -45))
                        (set! (.-state q) "thrown")
                        (set! (.-can-hit q) false)
                        (set! (.-x q) (-> (+ (.-x q) (* impact-dir 4)) (max min-x) (min max-x)))
                        (set! (.-y q) (- ground-y 4))
                        (set! (.-vx q) (* impact-dir 72))
                        (set! (.-vy q) -95)
                        (set! (.-facing q) (- impact-dir))
                        (when (= (.-kind q) "person")
                          (set! (.-seen-monster q) true)
                          (set! (.-startled q) 0))
                        (spawn-impact! state (/ (+ (.-x p) (.-x q)) 2) (- ground-y 16))
                        true)
                      (recur (inc j))))))))]
      (or (check-group (.-people state))
          (check-group (.-officers state))))))

(defn- spawn-sleep-sparks! [^js state x y]
  (dotimes [i 10]
    (let [angle (* i (/ (* 2 js/Math.PI) 10))
          spd   (+ 22 (* (js/Math.random) 34))]
      (.push (.-particles state)
             #js {:x     x
                  :y     y
                  :vx    (* (js/Math.cos angle) spd)
                  :vy    (- (* (js/Math.sin angle) spd) 10)
                  :life  (+ 0.35 (* (js/Math.random) 0.25))
                  :age   0
                  :rgb   (if (even? i) "78, 242, 255" "255, 130, 195")
                  :alpha 0.95
                  :size  2}))))

(defn- armed-officer-count [^js officers]
  (let [n (.-length officers)]
    (loop [i 0 c 0]
      (if (= i n)
        c
        (let [^js o (aget officers i)]
          (recur (inc i) (if (.-has-rifle o) (inc c) c)))))))

(defn- can-dispatch-police? [^js state]
  (let [^js officers (.-officers state)
        ^js cars     (.-police-cars state)]
    (and (<= (.-police-eta state) 0)
         (<= (or (.-dispatch-cd state) 0) 0)
         (< (.-length officers) max-police-officers)
         (< (.-length cars) max-police-cars))))

(defn- dispatch-police! [^js state call-x]
  (when (can-dispatch-police? state)
    (set! (.-police-eta state) police-response-delay)
    (set! (.-dispatch-cd state) dispatch-wave-cooldown)
    (set! (.-call-spot state) call-x)
    (when-not (= (.-police-alert state) "arrived")
      (set! (.-police-alert state) "dispatched"))))

(defn- anyone-calling? [^js state]
  (let [check (fn [^js arr]
                (let [n (.-length arr)]
                  (loop [i 0]
                    (cond
                      (= i n) false
                      (= (.-state (aget arr i)) "calling") true
                      :else (recur (inc i))))))]
    (or (check (.-people state))
        (check (.-officers state)))))

(defn- maybe-start-call! [^js state ^js p adx]
  (when (and (or (= (.-kind p) "officer") (.-seen-monster p))
             (<= (.-call-cooldown p) 0)
             (can-dispatch-police? state)
             (not (anyone-calling? state))
             (>= adx 135)
             (<= adx 260))
    (if (< (js/Math.random) 0.25)
      (do
        (set! (.-state p) "calling")
        (set! (.-call-timer p) call-duration)
        (set! (.-walk-phase p) 0)
        (set! (.-startled p) 0)
        true)
      (do
        (set! (.-call-cooldown p) 9.0)
        false))))

(defn- generate-allies []
  (let [center (/ world-width 2)]
    #js [#js {:monster     "vampire"
              :x           (+ center 126)
              :y           ground-y
              :vx          0
              :vy          0
              :facing      -1
              :on_ground   true
              :crouch      false
              :carrying    nil
              :carry_timer 0
              :has_rifle   false
              :rifle_timer 0
              :driving     nil
              :drive_timer 0
              :drive_cd    0
              :drive_step  0
              :walk_phase  0
              :squash      0
              :patrol_lo   (max (+ min-x 24) (- (+ center 126) 240))
              :patrol_hi   (min (- max-x 24) (+ (+ center 126) 240))
              :pause_timer 0.35
              :grab_cd     2.4
              :jump_timer  3.6
              :sleep_timer 0
              :tumble_timer 0}
         #js {:monster     "slime"
              :x           (- center 126)
              :y           ground-y
              :vx          0
              :vy          0
              :facing      1
              :on_ground   true
              :crouch      false
              :carrying    nil
              :carry_timer 0
              :has_rifle   false
              :rifle_timer 0
              :driving     nil
              :drive_timer 0
              :drive_cd    0
              :drive_step  0
              :walk_phase  0
              :squash      0
              :patrol_lo   (max (+ min-x 24) (- (- center 126) 240))
              :patrol_hi   (min (- max-x 24) (+ (- center 126) 240))
              :pause_timer 0.15
              :grab_cd     2.0
              :jump_timer  1.5
              :sleep_timer 0
              :tumble_timer 0}]))

(defn- nearest-threat
  "Returns [dx adx scared?] from position `px` relative to the closest awake monster (player or ally)."
  [^js state px player-scare-d]
  (let [p-awake? (and (<= (.-sleeping state) 0)
                      (<= (or (.-exploded state) 0) 0))
        pdx      (- px (.-x state))
        padx     (js/Math.abs pdx)
        ^js als  (.-allies state)
        n        (if als (.-length als) 0)]
    (loop [i       0
           best-dx pdx
           best-adx (if p-awake? padx 1e9)
           scared? (and p-awake? (< padx player-scare-d))]
      (if (= i n)
        [best-dx best-adx scared?]
        (let [^js a (aget als i)]
          (if (<= (or (.-sleep-timer a) 0) 0)
            (let [dx    (- px (.-x a))
                  adx   (js/Math.abs dx)
                  sc-d  (if (.-driving a) car-scare-dist scare-dist-stand)
                  sc?   (< adx sc-d)]
              (if (or (and sc? (not scared?))
                      (and (= sc? scared?) (< adx best-adx)))
                (recur (inc i) dx adx sc?)
                (recur (inc i) best-dx best-adx scared?)))
            (recur (inc i) best-dx best-adx scared?)))))))

(defn- nearest-awake-monster
  "Returns [dx adx] from `ox` to the closest awake monster (player or ally), or nil if none awake."
  [^js state ox]
  (let [p-awake? (and (<= (.-sleeping state) 0)
                      (<= (or (.-exploded state) 0) 0))
        pdx      (- (.-x state) ox)
        padx     (js/Math.abs pdx)
        ^js als  (.-allies state)
        n        (if als (.-length als) 0)]
    (loop [i        0
           best-dx  (when p-awake? pdx)
           best-adx (if p-awake? padx 1e9)]
      (if (= i n)
        (when best-dx [best-dx best-adx])
        (let [^js a (aget als i)]
          (if (<= (or (.-sleep-timer a) 0) 0)
            (let [dx  (- (.-x a) ox)
                  adx (js/Math.abs dx)]
              (if (< adx best-adx)
                (recur (inc i) dx adx)
                (recur (inc i) best-dx best-adx)))
            (recur (inc i) best-dx best-adx)))))))

(defn- nearest-onfoot-monster
  "Returns [target target-x dx adx] for the closest awake on-foot monster (player or ally) to `px`,
  where `target` is :player or an ally object and `dx` is (- target-x px)."
  [^js state px]
  (let [p-ok?    (and (<= (.-sleeping state) 0)
                      (<= (or (.-exploded state) 0) 0)
                      (nil? (.-driving state)))
        pdx      (- (.-x state) px)
        padx     (js/Math.abs pdx)
        ^js als  (.-allies state)
        n        (if als (.-length als) 0)]
    (loop [i        0
           best     (when p-ok? :player)
           best-x   (when p-ok? (.-x state))
           best-dx  (when p-ok? pdx)
           best-adx (if p-ok? padx 1e9)]
      (if (= i n)
        (when best [best best-x best-dx best-adx])
        (let [^js a (aget als i)]
          (if (and (<= (or (.-sleep-timer a) 0) 0)
                   (nil? (.-driving a)))
            (let [ax  (.-x a)
                  dx  (- ax px)
                  adx (js/Math.abs dx)]
              (if (< adx best-adx)
                (recur (inc i) a ax dx adx)
                (recur (inc i) best best-x best-dx best-adx)))
            (recur (inc i) best best-x best-dx best-adx)))))))

(defn- maybe-turn-angry!
  "Roughly 1 in 4 startled citizens decide to stand their ground and box the nearest on-foot monster."
  [^js state ^js p]
  (when (< (js/Math.random) 0.28)
    (when-let [[_ _ dx adx] (nearest-onfoot-monster state (.-x p))]
      (when (<= adx (+ scare-dist-stand 40))
        (set! (.-state p) "angry")
        (set! (.-seen-monster p) true)
        (set! (.-facing p) (if (>= dx 0) 1 -1))
        (set! (.-startled p) 0)
        (set! (.-angry-timer p) 8.5)
        (set! (.-punch-cd p) 0.35)
        (set! (.-punch-anim p) 0)
        true))))

(defn- update-allies! [^js state dt]
  (let [^js allies   (.-allies state)
        ^js people   (.-people state)
        ^js officers (.-officers state)
        ^js cars     (.-police-cars state)
        n            (.-length allies)]
    (dotimes [i n]
      (let [^js a     (aget allies i)
            sleep-rem (or (.-sleep-timer a) 0)]
        (if (> sleep-rem 0)
          (do
            (set! (.-sleep-timer a) (max 0 (- sleep-rem dt)))
            (set! (.-vx a) 0)
            (set! (.-vy a) 0)
            (set! (.-y a) ground-y)
            (set! (.-on-ground a) true)
            (set! (.-walk-phase a) 0))
          (let [monster   (.-monster a)
                slime?    (= monster "slime")
                grab-cd   (max 0 (- (.-grab-cd a) dt))
                drive-cd  (max 0 (- (or (.-drive-cd a) 0) dt))
                jump-t    (- (.-jump-timer a) dt)]
            (set! (.-grab-cd a) grab-cd)
            (set! (.-drive-cd a) drive-cd)
            (when (> (.-squash a) 0)
              (set! (.-squash a) (max 0 (- (.-squash a) dt))))
            (when (> (or (.-tumble-timer a) 0) 0)
              (set! (.-tumble-timer a) (max 0 (- (.-tumble-timer a) dt))))

            (cond
              ;; --- TUMBLING BACKWARD FROM AN ANGRY CITIZEN'S PUNCH ---
              (and (nil? (.-driving a)) (> (or (.-tumble-timer a) 0) 0))
              (let [vx (* (.-vx a) (js/Math.pow 0.08 dt))
                    nx (-> (+ (.-x a) (* vx dt)) (max min-x) (min max-x))]
                (set! (.-vx a) vx)
                (set! (.-x a) nx)
                (set! (.-walk-phase a) 0)
                (when-let [^js ac (.-carrying a)]
                  (set! (.-x ac) nx)
                  (set! (.-y ac) (- (.-y a) 36))))

              ;; --- DRIVING A POLICE CAR ---
              (some? (.-driving a))
              (let [^js car (.-driving a)
                    rem     (- (.-drive-timer a) dt)]
                (set! (.-drive-timer a) rem)
                (if (<= rem 0)
                  ;; Park the car and hop back onto the sidewalk
                  (do
                    (set! (.-driving a) nil)
                    (set! (.-vx car) 0)
                    (set! (.-parked car) true)
                    (set! (.-x a) (-> (.-x car) (max min-x) (min max-x)))
                    (set! (.-y a) ground-y)
                    (set! (.-vx a) 0)
                    (set! (.-vy a) 0)
                    (set! (.-on-ground a) true)
                    (set! (.-patrol-lo a) (max (+ min-x 24) (- (.-x a) 240)))
                    (set! (.-patrol-hi a) (min (- max-x 24) (+ (.-x a) 240)))
                    (set! (.-drive-cd a) (+ 9.0 (* (js/Math.random) 5.0)))
                    (spawn-dust! state (.-x a) ground-y 6))
                  ;; Cruise smoothly along the street in the police car
                  (let [d         (if (neg? (.-dir car)) -1 1)
                        target-vx (* d (* car-drive-speed 0.78))
                        cur-vx    (or (.-vx car) 0)
                        vx        (+ cur-vx (* (- target-vx cur-vx) (min 1 (* 6.5 dt))))
                        raw-nx    (+ (.-x car) (* vx dt))
                        lo        (+ car-min-x 30)
                        hi        (- car-max-x 30)
                        nx        (-> raw-nx (max lo) (min hi))
                        turn?     (or (<= nx lo) (>= nx hi))]
                    (when turn?
                      (set! (.-dir car) (- d))
                      (set! (.-vx car) (* -0.25 vx)))
                    (when-not turn?
                      (set! (.-vx car) vx))
                    (set! (.-x car) nx)
                    (set! (.-wheel car) (+ (.-wheel car) (* (js/Math.abs vx) dt 0.16)))
                    (set! (.-x a) nx)
                    (set! (.-y a) ground-y)
                    (set! (.-facing a) (.-dir car))
                    (set! (.-walk-phase a) 0)
                    (set! (.-drive-step a) (+ (or (.-drive-step a) 0) dt))
                    (when (> (.-drive-step a) 0.14)
                      (set! (.-drive-step a) 0)
                      (spawn-dust! state (- nx (* (.-dir car) 28)) (+ ground-y 24) 2)))))

              ;; --- CARRYING A CITIZEN OR OFFICER ---
              (some? (.-carrying a))
              (let [^js c (.-carrying a)
                    rem   (- (.-carry-timer a) dt)
                    f     (.-facing a)
                    spd   (* carry-walk-speed 0.8)
                    nx    (-> (+ (.-x a) (* f spd dt)) (max min-x) (min max-x))]
                (set! (.-carry-timer a) rem)
                (set! (.-x a) nx)
                (set! (.-walk-phase a) (+ (.-walk-phase a) (* dt 7.5)))
                (when (= (.-kind c) "person")
                  (set! (.-seen-monster c) true))
                (set! (.-x c) nx)
                (set! (.-y c) (- (.-y a) 36))
                (set! (.-facing c) f)
                (when (<= rem 0)
                  (set! (.-carrying a) nil)
                  (set! (.-state c) "thrown")
                  (set! (.-x c) (+ nx (* f 6)))
                  (set! (.-y c) (- (.-y a) 32))
                  (set! (.-vx c) (* f throw-vx))
                  (set! (.-vy c) throw-vy)
                  (set! (.-facing c) f)
                  (set! (.-can-hit c) true)
                  (set! (.-grab-cd a) (+ 4.5 (* (js/Math.random) 2.5)))))

              ;; --- FREE HANDS ON FOOT: STEAL RIFLE, ENTER CAR, GRAB/THROW, ROAM & FIRE ---
              :else
              (let [pause (.-pause-timer a)]
                ;; 1. Steal tranquilizer rifle from a nearby fallen armed officer
                (when (and (not (.-has-rifle a)) (.-on-ground a))
                  (when-let [^js o (nearest-stealable-officer officers (.-x a) true)]
                    (set! (.-has-rifle o) false)
                    (set! (.-has-rifle a) true)
                    (set! (.-rifle-timer a) 0.9)
                    (spawn-sleep-sparks! state (.-x o) (- ground-y 8))))

                ;; 2. Hop into an unoccupied parked police car for a joyride
                (when (and (<= drive-cd 0) (.-on-ground a))
                  (when-let [^js car (nearest-enterable-car state cars (.-x a) true)]
                    (set! (.-driving a) car)
                    (set! (.-drive-timer a) (+ 6.5 (* (js/Math.random) 4.0)))
                    (set! (.-vx car) 0)
                    (set! (.-x a) (.-x car))
                    (set! (.-y a) ground-y)
                    (set! (.-facing a) (.-dir car))
                    (spawn-dust! state (.-x car) (+ ground-y 22) 6)))

                ;; 3. If still on foot, try grabbing a nearby citizen or police officer
                (when (and (nil? (.-driving a)) (<= grab-cd 0) (.-on-ground a))
                  (let [try-grab (fn [^js arr]
                                   (let [an (.-length arr)]
                                     (loop [j 0]
                                       (when (< j an)
                                         (let [^js t (aget arr j)]
                                           (if (and (grabbable-state? t)
                                                    (<= (js/Math.abs (- (.-x t) (.-x a))) grab-range-x)
                                                    (<= (js/Math.abs (- (.-y t) (.-y a))) grab-range-y))
                                             (do
                                               (set! (.-carrying a) t)
                                               (set! (.-carry-timer a) (+ 0.75 (* (js/Math.random) 0.5)))
                                               (set! (.-state t) "carried")
                                               (when (= (.-kind t) "person")
                                                 (set! (.-seen-monster t) true)
                                                 (set! (.-startled t) 0))
                                               (set! (.-dazed-timer t) 0)
                                               (set! (.-sleep-timer t) 0)
                                               (set! (.-facing a) (if (>= (- (.-x t) (.-x a)) 0) 1 -1))
                                               true)
                                             (recur (inc j))))))))]
                    (or (try-grab officers)
                        (try-grab people))))

                ;; 4. Patrol & playful hops while on foot with empty hands
                (when (and (nil? (.-driving a)) (nil? (.-carrying a)))
                  (if (> pause 0)
                    (do
                      (set! (.-pause-timer a) (- pause dt))
                      (set! (.-walk-phase a) 0))
                    (let [spd   (if slime? 44.0 48.0)
                          f     (.-facing a)
                          nx    (+ (.-x a) (* f spd dt))]
                      (cond
                        (<= nx (.-patrol-lo a))
                        (do (set! (.-x a) (.-patrol-lo a))
                            (set! (.-facing a) 1)
                            (set! (.-pause-timer a) (+ 0.4 (* (js/Math.random) 0.5))))

                        (>= nx (.-patrol-hi a))
                        (do (set! (.-x a) (.-patrol-hi a))
                            (set! (.-facing a) -1)
                            (set! (.-pause-timer a) (+ 0.4 (* (js/Math.random) 0.5))))

                        :else
                        (do (set! (.-x a) nx)
                            (set! (.-walk-phase a) (+ (.-walk-phase a) (* dt (if slime? 8.5 9.0))))))))

                  ;; Auto-fire stolen tranquilizer rifle at police pace (monster-team darts!)
                  (when (.-has-rifle a)
                    (let [rem (- (.-rifle-timer a) dt)]
                      (if (<= rem 0)
                        (let [f  (.-facing a)
                              mx (+ (.-x a) (* f 15))
                              my (- (.-y a) (if slime? 18 21))]
                          (.push (.-darts state)
                                 #js {:x           mx
                                      :y           my
                                      :start_x     mx
                                      :vx          (* f dart-speed)
                                      :dir         f
                                      :life        2.2
                                      :shooter     a
                                      :from_zombie true})
                          (spawn-dust! state mx my 3)
                          (set! (.-rifle-timer a) zombie-fire-cooldown))
                        (set! (.-rifle-timer a) rem))))

                  ;; Playful hops (frequent for slime ball, occasional for others)
                  (if (and (.-on-ground a) (<= jump-t 0))
                    (do
                      (set! (.-vy a) (if slime? -148.0 -168.0))
                      (set! (.-on-ground a) false)
                      (set! (.-jump-timer a) (if slime?
                                               (+ 1.5 (* (js/Math.random) 1.2))
                                               (+ 4.2 (* (js/Math.random) 2.8))))
                      (spawn-dust! state (.-x a) ground-y 3))
                    (set! (.-jump-timer a) jump-t)))))

            ;; Vertical gravity for ally hops (only when not driving)
            (when (and (nil? (.-driving a)) (not (.-on-ground a)))
              (let [vy (+ (.-vy a) (* gravity dt))
                    ny (+ (.-y a) (* vy dt))]
                (if (>= ny ground-y)
                  (do
                    (set! (.-y a) ground-y)
                    (set! (.-vy a) 0)
                    (set! (.-on-ground a) true)
                    (set! (.-squash a) 0.14)
                    (spawn-dust! state (.-x a) ground-y 4))
                  (do
                    (set! (.-y a) ny)
                    (set! (.-vy a) vy)))))))))))

(defn- update-people! [^js state ^js people dt]
  (let [zx        (.-x state)
        zy        (.-y state)
        driving?  (some? (.-driving state))
        crouching (.-crouch state)
        scare-d   (cond
                    driving?  car-scare-dist
                    crouching scare-dist-crouch
                    :else     scare-dist-stand)
        n         (.-length people)]
    (dotimes [i n]
      (let [^js p             (aget people i)
            st                (.-state p)
            [dx adx scared?]  (nearest-threat state (.-x p) scare-d)]
        (when (> (.-startled p) 0)
          (set! (.-startled p) (max 0 (- (.-startled p) dt))))
        (when (> (.-call-cooldown p) 0)
          (set! (.-call-cooldown p) (max 0 (- (.-call-cooldown p) dt))))
        (when (> (or (.-punch-cd p) 0) 0)
          (set! (.-punch-cd p) (max 0 (- (.-punch-cd p) dt))))
        (when (> (or (.-punch-anim p) 0) 0)
          (set! (.-punch-anim p) (max 0 (- (.-punch-anim p) dt))))
        (when (> (or (.-angry-timer p) 0) 0)
          (set! (.-angry-timer p) (max 0 (- (.-angry-timer p) dt))))
        (case st
          "carried"
          (when (identical? p (.-carrying state))
            (set! (.-seen-monster p) true)
            (set! (.-x p) zx)
            (set! (.-y p) (- zy (if crouching 26 36)))
            (set! (.-facing p) (.-facing state)))

          "calling"
          (if (< adx (if driving? 75 44))
            ;; Monster (or police car) closed in — interrupt the call and flee!
            (let [away (if (>= dx 0) 1 -1)]
              (set! (.-state p) "flee")
              (set! (.-facing p) away)
              (set! (.-startled p) 0.6)
              (set! (.-flee-timer p) 1.6)
              (set! (.-call-cooldown p) 6.0))
            (let [rem (- (.-call-timer p) dt)]
              (set! (.-call-timer p) rem)
              (set! (.-walk-phase p) 0)
              (when (<= rem 0)
                (set! (.-called-police p) true)
                (set! (.-call-cooldown p) repeat-call-cooldown)
                (set! (.-state p) "flee")
                (set! (.-facing p) (if (>= dx 0) 1 -1))
                (set! (.-flee-timer p) 1.8)
                (dispatch-police! state (.-x p)))))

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
            ;; Check collision with other standing/running/calling citizens or police officers
            (check-throw-collision! state p vx vy ny)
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

          "sleeping"
          (let [rem (- (.-sleep-timer p) dt)]
            (set! (.-sleep-timer p) rem)
            (when (<= rem 0)
              (if scared?
                (let [away (if (>= dx 0) 1 -1)]
                  (set! (.-state p) "flee")
                  (set! (.-seen-monster p) true)
                  (set! (.-facing p) away)
                  (set! (.-startled p) 0.6)
                  (set! (.-flee-timer p) 1.5))
                (do
                  (set! (.-state p) "walk")
                  (set! (.-vx p) (* (.-facing p) person-walk-speed))))))

          "dazed"
          (let [rem (- (.-dazed-timer p) dt)]
            (set! (.-dazed-timer p) rem)
            (when (<= rem 0)
              (if scared?
                (when-not (maybe-turn-angry! state p)
                  (let [away (if (>= dx 0) 1 -1)]
                    (set! (.-state p) "flee")
                    (set! (.-seen-monster p) true)
                    (set! (.-facing p) away)
                    (set! (.-startled p) 0.6)
                    (set! (.-flee-timer p) 1.5)))
                (do
                  (set! (.-state p) "walk")
                  (set! (.-vx p) (* (.-facing p) person-walk-speed))))))

          "angry"
          (let [target-info (nearest-onfoot-monster state (.-x p))
                [target tx tdx tadx] target-info]
            (if (or (nil? target) (> tadx calm-dist) (<= (or (.-angry-timer p) 0) 0))
              (if scared?
                (let [away (if (>= dx 0) 1 -1)]
                  (set! (.-state p) "flee")
                  (set! (.-facing p) away)
                  (set! (.-startled p) 0.5)
                  (set! (.-flee-timer p) 1.6))
                (let [cx (.-x p)]
                  (set! (.-state p) "walk")
                  (set! (.-patrol-lo p) (max (+ min-x 8) (- cx 120)))
                  (set! (.-patrol-hi p) (min (- max-x 8) (+ cx 120)))
                  (set! (.-vx p) (* (.-facing p) person-walk-speed))))
              (let [dir (if (>= tdx 0) 1 -1)]
                (set! (.-facing p) dir)
                (set! (.-y p) ground-y)
                (if (> tadx punch-range)
                  (let [nx (-> (+ (.-x p) (* dir person-angry-speed dt)) (max min-x) (min max-x))]
                    (set! (.-x p) nx)
                    (set! (.-walk-phase p) (+ (.-walk-phase p) (* dt 11.5))))
                  (do
                    (set! (.-walk-phase p) 0)
                    (when (<= (or (.-punch-cd p) 0) 0)
                      (set! (.-punch-anim p) punch-anim-duration)
                      (set! (.-punch-cd p) punch-cooldown)
                      (if (= target :player)
                        (when (<= (or (.-tumble-timer state) 0) 0)
                          (set! (.-tumble-timer state) tumble-duration)
                          (set! (.-facing state) (- dir))
                          (set! (.-vx state) (* dir 125.0))
                          (set! (.-vy state) -76.0)
                          (set! (.-on-ground state) false)
                          (set! (.-crouch state) false)
                          (set! (.-squash state) 0.18)
                          (spawn-impact! state (/ (+ (.-x p) tx) 2) (- (.-y state) 18))
                          (spawn-dust! state tx ground-y 6))
                        (let [^js a target]
                          (when (<= (or (.-tumble-timer a) 0) 0)
                            (set! (.-tumble-timer a) tumble-duration)
                            (set! (.-facing a) (- dir))
                            (set! (.-vx a) (* dir 125.0))
                            (set! (.-vy a) -76.0)
                            (set! (.-on-ground a) false)
                            (set! (.-crouch a) false)
                            (set! (.-squash a) 0.18)
                            (spawn-impact! state (/ (+ (.-x p) tx) 2) (- (.-y a) 18))
                            (spawn-dust! state tx ground-y 6))))))))))

          "flee"
          (if-not (maybe-start-call! state p adx)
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
                (set! (.-vx p) (* (.-facing p) person-walk-speed)))))

          ;; Default: "walk"
          (if scared?
            (when-not (maybe-turn-angry! state p)
              (let [away (if (>= dx 0) 1 -1)]
                (set! (.-state p) "flee")
                (set! (.-seen-monster p) true)
                (set! (.-facing p) away)
                (set! (.-startled p) 0.75)
                (set! (.-flee-timer p) 1.6)))
            (when-not (maybe-start-call! state p adx)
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
                          (set! (.-walk-phase p) (+ (.-walk-phase p) (* dt 6.5)))))))))))))))

;; ---------------------------------------------------------------------------
;; Police AI & tranquilizer darts

(defn- pick-car-stop-x [^js cars preferred-x dir]
  (let [occupied? (fn [x]
                    (let [n (.-length cars)]
                      (loop [i 0]
                        (cond
                          (= i n) false
                          (< (js/Math.abs (- (.-x (aget cars i)) x)) 64) true
                          :else (recur (inc i))))))]
    (loop [step 0]
      (let [offset (if (zero? step) 0 (* (if (odd? step) 1 -1) (js/Math.ceil (/ step 2)) 72))
            cand   (-> (+ preferred-x (* dir offset))
                       (max 95)
                       (min (- world-width 95)))]
        (if (or (not (occupied? cand)) (>= step 8))
          cand
          (recur (inc step)))))))

(defn- spawn-police-car! [^js state]
  (let [spot   (or (.-call-spot state) (.-x state))
        cam-x  (.-cam-x state)
        vw     (.-vw state)
        ^js cars (.-police-cars state)
        from-r (< (- world-width spot) spot)
        ;; Spawn off-screen on the side with more room, driving toward the alert spot
        dir    (if from-r 1 -1)
        pref-x (-> (if (pos? dir) (- spot 120) (+ spot 120))
                   (max 95)
                   (min (- world-width 95)))
        stop-x (pick-car-stop-x cars pref-x dir)
        start  (if (pos? dir)
                 (max 20 (min (- cam-x 70) (- stop-x 180)))
                 (min (- world-width 20) (max (+ cam-x vw 70) (+ stop-x 180))))]
    (.push cars
           #js {:x           start
                :vx          0
                :hp          car-max-hp
                :hit_cd      0
                :smoke_timer 0
                :target      stop-x
                :dir         dir
                :parked      false
                :spawned     false
                :wheel       0})
    (set! (.-police-alert state) "arrived")))

(defn- handoff-player-to-allies!
  "Moves the player's knocked-out monster into the AI allies list so it sleeps and then wakes up
  as an autonomous monster while the player remains in spectator mode."
  [^js state sleep-secs]
  (let [px (-> (.-x state) (max min-x) (min max-x))]
    (.push (.-allies state)
           #js {:monster     (.-monster state)
                :x           px
                :y           ground-y
                :vx          0
                :vy          0
                :facing      (.-facing state)
                :on_ground   true
                :crouch      false
                :carrying    nil
                :carry_timer 0
                :has_rifle   (boolean (.-has-rifle state))
                :rifle_timer (or (.-rifle-timer state) 0.9)
                :driving     nil
                :drive_timer 0
                :drive_cd    (if (<= sleep-secs dazed-duration) 8.0 2.0)
                :drive_step  0
                :walk_phase  0
                :squash      0
                :patrol_lo   (max (+ min-x 24) (- px 240))
                :patrol_hi   (min (- max-x 24) (+ px 240))
                :pause_timer 0.3
                :grab_cd     2.0
                :jump_timer  2.8
                :sleep_timer sleep-secs
                :tumble_timer 0})))

(defn- explode-car!
  "Destroys `car` in a fiery explosion and ejects whoever was driving it."
  [^js state ^js car]
  (let [^js cars     (.-police-cars state)
        ^js allies   (.-allies state)
        ^js officers (.-officers state)
        cx           (.-x car)
        cdir         (if (neg? (.-dir car)) -1 1)]
    (spawn-explosion! state cx (+ ground-y 14))
    ;; Remove car from active cars array
    (let [idx (.indexOf cars car)]
      (when (>= idx 0)
        (.splice cars idx 1)))
    ;; If player was driving this car -> enter explosion spectator mode & hand monster to AI allies
    (when (identical? car (.-driving state))
      (set! (.-driving state) nil)
      (set! (.-x state) (-> cx (max min-x) (min max-x)))
      (set! (.-vx state) 0)
      (set! (.-vy state) 0)
      (set! (.-y state) ground-y)
      (set! (.-exploded state) 1)
      (set! (.-restart-grace state) restart-grace-delay)
      (handoff-player-to-allies! state dazed-duration))
    ;; If an ally monster was driving this car -> knock them out onto sidewalk (no reset)
    (dotimes [i (.-length allies)]
      (let [^js a (aget allies i)]
        (when (identical? car (.-driving a))
          (set! (.-driving a) nil)
          (set! (.-x a) (-> cx (max min-x) (min max-x)))
          (set! (.-y a) ground-y)
          (set! (.-vx a) 0)
          (set! (.-vy a) 0)
          (set! (.-on-ground a) true)
          (set! (.-sleep-timer a) dazed-duration)
          (set! (.-drive-cd a) 10.0)
          (set! (.-patrol-lo a) (max (+ min-x 24) (- (.-x a) 240)))
          (set! (.-patrol-hi a) (min (- max-x 24) (+ (.-x a) 240))))))
    ;; If a police officer was driving this car -> toss them onto the sidewalk dazed!
    (dotimes [i (.-length officers)]
      (let [^js o (aget officers i)]
        (when (identical? car (.-driving o))
          (set! (.-driving o) nil)
          (set! (.-state o) "thrown")
          (set! (.-x o) (-> cx (max min-x) (min max-x)))
          (set! (.-y o) (- ground-y 10))
          (set! (.-vx o) (* (- cdir) 68))
          (set! (.-vy o) -135)
          (set! (.-can-hit o) false)
          (set! (.-drive-cd o) 8.0))))))

(defn- update-car-collisions! [^js state dt]
  (let [^js cars (.-police-cars state)]
    ;; Update damage smoke & hit cooldowns on every car
    (dotimes [i (.-length cars)]
      (let [^js car (aget cars i)
            hp      (or (.-hp car) car-max-hp)]
        (when (> (or (.-hit-cd car) 0) 0)
          (set! (.-hit-cd car) (max 0 (- (.-hit-cd car) dt))))
        (when (< hp 70)
          (let [crit?    (< hp 35)
                interval (if crit? 0.08 0.18)
                st       (+ (or (.-smoke-timer car) 0) dt)]
            (if (>= st interval)
              (do
                (set! (.-smoke-timer car) 0)
                (spawn-smoke! state (+ (.-x car) (* (.-dir car) 16)) (+ ground-y 10) crit?))
              (set! (.-smoke-timer car) st))))))
    ;; Check collisions between any two actively driven cars!
    (let [to-explode #js []]
      (dotimes [i (.-length cars)]
        (let [^js ca (aget cars i)
              da     (car-driver-monster state ca)]
          (when (and da (.-parked ca))
            (loop [j (inc i)]
              (when (< j (.-length cars))
                (let [^js cb (aget cars j)
                      db     (car-driver-monster state cb)]
                  (when (and db
                             (.-parked cb)
                             (<= (or (.-hit-cd ca) 0) 0)
                             (<= (or (.-hit-cd cb) 0) 0)
                             (<= (js/Math.abs (- (.-x ca) (.-x cb))) car-collision-dist))
                    (let [xa      (.-x ca)
                          xb      (.-x cb)
                          sep-dir (if (<= xa xb) -1 1)
                          mid-x   (/ (+ xa xb) 2)
                          rel-spd (js/Math.abs (- (or (.-vx ca) 0) (or (.-vx cb) 0)))
                          dmg     (-> (* car-crash-damage (+ 0.85 (min 0.4 (/ rel-spd 300))))
                                      (js/Math.round))
                          push    (/ (max 0 (- (+ car-collision-dist 4) (js/Math.abs (- xa xb)))) 2)
                          nxa     (-> (+ xa (* sep-dir push)) (max car-min-x) (min car-max-x))
                          nxb     (-> (- xb (* sep-dir push)) (max car-min-x) (min car-max-x))
                          hpa     (max 0 (- (or (.-hp ca) car-max-hp) dmg))
                          hpb     (max 0 (- (or (.-hp cb) car-max-hp) dmg))]
                      (set! (.-x ca) nxa)
                      (set! (.-x cb) nxb)
                      (set! (.-vx ca) (* sep-dir 115))
                      (set! (.-vx cb) (* (- sep-dir) 115))
                      (set! (.-hit-cd ca) car-hit-cooldown)
                      (set! (.-hit-cd cb) car-hit-cooldown)
                      (set! (.-hp ca) hpa)
                      (set! (.-hp cb) hpb)
                      (spawn-impact! state mid-x (+ ground-y 15))
                      (when (<= hpa 0) (.push to-explode ca))
                      (when (<= hpb 0) (.push to-explode cb)))))
                (recur (inc j)))))))
      ;; Explode any cars whose HP reached 0
      (dotimes [k (.-length to-explode)]
        (let [^js dead-car (aget to-explode k)]
          (when (>= (.indexOf cars dead-car) 0)
            (explode-car! state dead-car)))))))

(defn- update-police! [^js state dt]
  ;; Countdown wave cooldown & pending police arrival
  (when (> (or (.-dispatch-cd state) 0) 0)
    (set! (.-dispatch-cd state) (max 0 (- (.-dispatch-cd state) dt))))
  (when (> (.-police-eta state) 0)
    (let [rem (- (.-police-eta state) dt)]
      (set! (.-police-eta state) (max 0 rem))
      (when (<= rem 0)
        (spawn-police-car! state))))

  ;; Update police cars
  (let [^js cars     (.-police-cars state)
        ^js officers (.-officers state)]
    (dotimes [i (.-length cars)]
      (let [^js car (aget cars i)]
        (when-not (.-parked car)
          (let [dx   (- (.-target car) (.-x car))
                dist (js/Math.abs dx)]
            (if (<= dist 3)
              (do
                (set! (.-x car) (.-target car))
                (set! (.-parked car) true)
                (when-not (.-spawned car)
                  (set! (.-spawned car) true)
                  (let [need (min 2 (- max-police-officers (.-length officers)))
                        base (.-length officers)]
                    (dotimes [k (max 0 need)]
                      (let [idx (+ base k)
                            ox  (-> (+ (.-x car) (if (zero? k) -12 14))
                                    (max min-x)
                                    (min max-x))]
                        (.push officers
                               #js {:kind          "officer"
                                    :x             ox
                                    :y             ground-y
                                    :vx            0
                                    :vy            0
                                    :facing        (if (>= (- (.-x state) ox) 0) 1 -1)
                                    :state         "move"
                                    :timer         (+ 1.1 (* k 1.5))
                                    :walk_phase    0
                                    :pref_dist     (+ 78 (* (mod idx 4) 24))
                                    :patrol_lo     (max (+ min-x 8) (- ox 120))
                                    :patrol_hi     (min (- max-x 8) (+ ox 120))
                                    :pause_timer   0
                                    :flee_timer    0
                                    :startled      0
                                    :called_police false
                                    :call_timer    0
                                    :call_cooldown 0
                                    :dazed_timer   0
                                    :sleep_timer   0
                                    :driving       nil
                                    :drive_cd      0
                                    :drive_step    0
                                    :has_rifle     true
                                    :can_hit       false}))))))
              (let [dir   (if (pos? dx) 1 -1)
                    speed (min 150 (max 42 (* dist 3.2)))]
                (set! (.-dir car) dir)
                (set! (.-x car) (+ (.-x car) (* dir speed dt)))
                (set! (.-wheel car) (+ (.-wheel car) (* dt 16))))))))))

  ;; Update officers
  (let [^js officers (.-officers state)
        ^js darts    (.-darts state)
        zx           (.-x state)
        zy           (.-y state)
        driving?     (some? (.-driving state))
        crouching    (.-crouch state)
        scare-d      (cond
                       driving?  car-scare-dist
                       crouching scare-dist-crouch
                       :else     scare-dist-stand)]
    (dotimes [i (.-length officers)]
      (let [^js o             (aget officers i)
            st                (.-state o)
            [tdx tadx scared?] (nearest-threat state (.-x o) scare-d)
            away-threat       (if (>= tdx 0) 1 -1)]
        (when (> (or (.-startled o) 0) 0)
          (set! (.-startled o) (max 0 (- (.-startled o) dt))))
        (when (> (or (.-call-cooldown o) 0) 0)
          (set! (.-call-cooldown o) (max 0 (- (.-call-cooldown o) dt))))
        (when (> (or (.-drive-cd o) 0) 0)
          (set! (.-drive-cd o) (max 0 (- (.-drive-cd o) dt))))
        (case st
          "driving"
          (if-let [^js car (.-driving o)]
            (if-let [^js target-car (any-monster-driving-car state (.-x car))]
              ;; Ram & chase the monster's car!
              (let [cdx       (- (.-x target-car) (.-x car))
                    cdir      (if (>= cdx 0) 1 -1)
                    target-vx (* cdir officer-car-speed)
                    cur-vx    (or (.-vx car) 0)
                    accel     (if (neg? (* cdir cur-vx)) 10.5 6.5)
                    vx        (+ cur-vx (* (- target-vx cur-vx) (min 1 (* accel dt))))
                    raw-nx    (+ (.-x car) (* vx dt))
                    nx        (-> raw-nx (max car-min-x) (min car-max-x))
                    vx        (if (not= nx raw-nx) 0 vx)]
                (set! (.-dir car) cdir)
                (set! (.-vx car) vx)
                (set! (.-x car) nx)
                (set! (.-wheel car) (+ (.-wheel car) (* (js/Math.abs vx) dt 0.16)))
                (set! (.-x o) nx)
                (set! (.-y o) ground-y)
                (set! (.-facing o) cdir)
                (set! (.-walk-phase o) 0)
                (when (> (js/Math.abs vx) 22)
                  (set! (.-drive-step o) (+ (or (.-drive-step o) 0) dt))
                  (when (> (.-drive-step o) 0.13)
                    (set! (.-drive-step o) 0)
                    (spawn-dust! state (- nx (* cdir 28)) (+ ground-y 24) 2))))
              ;; All monsters left their cars -> park and hop back onto sidewalk
              (do
                (set! (.-driving o) nil)
                (set! (.-vx car) 0)
                (set! (.-parked car) true)
                (set! (.-x o) (-> (.-x car) (max min-x) (min max-x)))
                (set! (.-y o) ground-y)
                (set! (.-state o) "cooldown")
                (set! (.-timer o) 1.0)
                (set! (.-drive-cd o) 3.0)
                (spawn-dust! state (.-x o) ground-y 6)))
            (set! (.-state o) "cooldown"))

          "carried"
          (when (identical? o (.-carrying state))
            (set! (.-x o) zx)
            (set! (.-y o) (- zy (if crouching 26 36)))
            (set! (.-facing o) (.-facing state)))

          "thrown"
          (let [vx (.-vx o)
                vy (+ (.-vy o) (* throw-gravity dt))
                nx (+ (.-x o) (* vx dt))
                ny (+ (.-y o) (* vy dt))]
            (set! (.-vy o) vy)
            (cond
              (< nx min-x) (do (set! (.-x o) min-x) (set! (.-vx o) (* -0.4 vx)))
              (> nx max-x) (do (set! (.-x o) max-x) (set! (.-vx o) (* -0.4 vx)))
              :else        (set! (.-x o) nx))
            (check-throw-collision! state o vx vy ny)
            (if (>= ny ground-y)
              (do
                (set! (.-y o) ground-y)
                (set! (.-vx o) 0)
                (set! (.-vy o) 0)
                (set! (.-can-hit o) false)
                (set! (.-state o) "dazed")
                (set! (.-dazed-timer o) dazed-duration)
                (spawn-dust! state (.-x o) ground-y 9))
              (set! (.-y o) ny)))

          "sleeping"
          (let [rem (- (.-sleep-timer o) dt)]
            (set! (.-sleep-timer o) rem)
            (when (<= rem 0)
              (if (.-has-rifle o)
                (do (set! (.-state o) "cooldown")
                    (set! (.-timer o) 1.4))
                (if scared?
                  (do (set! (.-state o) "flee")
                      (set! (.-facing o) away-threat)
                      (set! (.-startled o) 0.6)
                      (set! (.-flee-timer o) 1.5))
                  (do (set! (.-state o) "walk")
                      (set! (.-patrol-lo o) (max (+ min-x 8) (- (.-x o) 120)))
                      (set! (.-patrol-hi o) (min (- max-x 8) (+ (.-x o) 120)))
                      (set! (.-pause-timer o) 0.5))))))

          "dazed"
          (let [rem (- (.-dazed-timer o) dt)]
            (set! (.-dazed-timer o) rem)
            (when (<= rem 0)
              (if (.-has-rifle o)
                (do (set! (.-state o) "cooldown")
                    (set! (.-timer o) 1.4))
                (if scared?
                  (do (set! (.-state o) "flee")
                      (set! (.-facing o) away-threat)
                      (set! (.-startled o) 0.6)
                      (set! (.-flee-timer o) 1.5))
                  (do (set! (.-state o) "walk")
                      (set! (.-patrol-lo o) (max (+ min-x 8) (- (.-x o) 120)))
                      (set! (.-patrol-hi o) (min (- max-x 8) (+ (.-x o) 120)))
                      (set! (.-pause-timer o) 0.5))))))

          ;; Standing/active officer
          (if-not (.-has-rifle o)
            ;; Disarmed officer behaves like a regular citizen, walking nervously when calm
            (case st
              "calling"
              (if (< tadx (if driving? 75 44))
                (do
                  (set! (.-state o) "flee")
                  (set! (.-facing o) away-threat)
                  (set! (.-startled o) 0.6)
                  (set! (.-flee-timer o) 1.6)
                  (set! (.-call-cooldown o) 6.0))
                (let [rem (- (.-call-timer o) dt)]
                  (set! (.-call-timer o) rem)
                  (set! (.-walk-phase o) 0)
                  (when (<= rem 0)
                    (set! (.-called-police o) true)
                    (set! (.-call-cooldown o) repeat-call-cooldown)
                    (set! (.-state o) "flee")
                    (set! (.-facing o) away-threat)
                    (set! (.-flee-timer o) 1.8)
                    (dispatch-police! state (.-x o)))))

              "flee"
              (if-not (maybe-start-call! state o tadx)
                (let [away    away-threat
                      at-edge (or (and (neg? away) (<= (.-x o) (+ min-x 2)))
                                  (and (pos? away) (>= (.-x o) (- max-x 2))))
                      speed   (if at-edge 0 (* away person-flee-speed))
                      nx      (-> (+ (.-x o) (* speed dt)) (max min-x) (min max-x))]
                  (set! (.-facing o) away)
                  (set! (.-x o) nx)
                  (set! (.-y o) ground-y)
                  (set! (.-walk-phase o) (if at-edge 0 (+ (.-walk-phase o) (* dt 14.0))))
                  (set! (.-flee-timer o) (max 0 (- (.-flee-timer o) dt)))
                  (when (and (> tadx calm-dist) (<= (.-flee-timer o) 0))
                    (set! (.-state o) "walk")
                    (set! (.-patrol-lo o) (max (+ min-x 8) (- nx 120)))
                    (set! (.-patrol-hi o) (min (- max-x 8) (+ nx 120)))
                    (set! (.-pause-timer o) 0.8))))

              ;; "walk" (or transitioned from "move"/"cooldown")
              (do
                (when (not= st "walk")
                  (set! (.-state o) "walk")
                  (set! (.-patrol-lo o) (max (+ min-x 8) (- (.-x o) 120)))
                  (set! (.-patrol-hi o) (min (- max-x 8) (+ (.-x o) 120))))
                (if scared?
                  (do
                    (set! (.-state o) "flee")
                    (set! (.-facing o) away-threat)
                    (set! (.-startled o) 0.75)
                    (set! (.-flee-timer o) 1.6))
                  (when-not (maybe-start-call! state o tadx)
                    (let [pause (.-pause-timer o)]
                      (if (> pause 0)
                        (do
                          (set! (.-pause-timer o) (- pause dt))
                          (set! (.-walk-phase o) 0))
                        (let [f  (.-facing o)
                              nx (+ (.-x o) (* f person-walk-speed dt))]
                          (cond
                            (<= nx (.-patrol-lo o))
                            (do (set! (.-x o) (.-patrol-lo o))
                                (set! (.-facing o) 1)
                                (set! (.-pause-timer o) 1.0))

                            (>= nx (.-patrol-hi o))
                            (do (set! (.-x o) (.-patrol-hi o))
                                (set! (.-facing o) -1)
                                (set! (.-pause-timer o) 1.0))

                            :else
                            (do (set! (.-x o) nx)
                                (set! (.-walk-phase o) (+ (.-walk-phase o) (* dt 7.2))))))))))))
            ;; Armed officer: if a monster is driving a car, try hopping into a free police car to chase!
            (let [^js chase-target (when (<= (or (.-drive-cd o) 0) 0)
                                     (any-monster-driving-car state (.-x o)))
                  ^js free-car     (when chase-target
                                     (nearest-unoccupied-parked-car state (.-police-cars state) (.-x o) 240))]
              (if free-car
                (let [cdx (- (.-x free-car) (.-x o))]
                  (if (<= (js/Math.abs cdx) car-enter-range)
                    ;; Hop into the police car and start pursuing!
                    (do
                      (set! (.-driving o) free-car)
                      (set! (.-state o) "driving")
                      (set! (.-vx free-car) 0)
                      (set! (.-x o) (.-x free-car))
                      (set! (.-y o) ground-y)
                      (set! (.-walk-phase o) 0)
                      (spawn-dust! state (.-x free-car) (+ ground-y 22) 6))
                    ;; Hurry toward the free parked police car
                    (let [cdir (if (>= cdx 0) 1 -1)
                          nx   (-> (+ (.-x o) (* cdir (* officer-walk-speed 1.35) dt))
                                   (max min-x)
                                   (min max-x))]
                      (set! (.-state o) "move")
                      (set! (.-facing o) cdir)
                      (set! (.-x o) nx)
                      (set! (.-walk-phase o) (+ (.-walk-phase o) (* dt 11.0))))))
                ;; Normal on-foot tracking & shooting closest awake monster
                (if-let [[mdx madx] (nearest-awake-monster state (.-x o))]
                  (let [dir (if (>= mdx 0) 1 -1)]
                    (set! (.-facing o) dir)
                    (case st
                      "aim"
                      (let [rem (- (.-timer o) dt)]
                        (set! (.-walk-phase o) 0)
                        (set! (.-timer o) rem)
                        (when (<= rem 0)
                          (let [mx (+ (.-x o) (* dir 13))]
                            (.push darts #js {:x mx :y dart-y :start_x mx :vx (* dir dart-speed) :dir dir :life 2.2 :shooter o :from_zombie false})
                            (spawn-dust! state mx dart-y 3))
                          (set! (.-state o) "cooldown")
                          (set! (.-timer o) (+ 3.2 (* (js/Math.random) 1.0)))))

                      ;; "move" or "cooldown"
                      (let [rem   (max 0 (- (.-timer o) dt))
                            pref  (.-pref-dist o)
                            mv    (cond
                                    (> madx (+ pref 22)) dir
                                    (< madx 56)          (- dir)
                                    :else                0)]
                        (set! (.-timer o) rem)
                        (if-not (zero? mv)
                          (let [nx (-> (+ (.-x o) (* mv officer-walk-speed dt))
                                       (max min-x)
                                       (min max-x))]
                            (set! (.-x o) nx)
                            (set! (.-walk-phase o) (+ (.-walk-phase o) (* dt 8.5))))
                          (set! (.-walk-phase o) 0))
                        (when (and (<= rem 0) (<= madx 210) (>= madx 42))
                          (set! (.-state o) "aim")
                          (set! (.-timer o) officer-aim-time)))))
                  ;; All monsters asleep -> stand idle
                  (do
                    (set! (.-state o) "move")
                    (set! (.-walk-phase o) 0))))))))))

  ;; Resolve car-to-car collisions, damage smoke, and explosions
  (update-car-collisions! state dt)

  ;; Update tranquilizer darts & check player, ally monster, citizen, and other officer hits
  (let [^js darts    (.-darts state)
        ^js allies   (.-allies state)
        ^js people   (.-people state)
        ^js officers (.-officers state)
        zx           (.-x state)
        zy           (.-y state)
        crouch?      (.-crouch state)
        hit-top      (- zy (if crouch? 22 34))
        hit-bot      (- zy 2)
        hit-ally!    (fn [^js d nx]
                       (when-not (.-from-zombie d)
                         (let [dy (.-y d)
                               n  (.-length allies)]
                           (loop [j 0]
                             (when (< j n)
                               (let [^js a (aget allies j)]
                                 (if (and (<= (or (.-sleep-timer a) 0) 0)
                                          (nil? (.-driving a))
                                          (<= (js/Math.abs (- nx (.-x a))) 10)
                                          (>= dy (- (.-y a) 34))
                                          (<= dy (- (.-y a) 2)))
                                   (do
                                     (spawn-sleep-sparks! state (.-x a) dy)
                                     (when-let [^js ac (.-carrying a)]
                                       (set! (.-carrying a) nil)
                                       (set! (.-y ac) ground-y)
                                       (if (and (= (.-kind ac) "officer") (.-has-rifle ac))
                                         (do (set! (.-state ac) "cooldown")
                                             (set! (.-timer ac) 1.5))
                                         (do (set! (.-state ac) "flee")
                                             (set! (.-flee-timer ac) 1.8))))
                                     (set! (.-sleep-timer a) npc-sleep-duration)
                                     (set! (.-vx a) 0)
                                     (set! (.-vy a) 0)
                                     (set! (.-y a) ground-y)
                                     (set! (.-on-ground a) true)
                                     (set! (.-walk-phase a) 0)
                                     true)
                                   (recur (inc j)))))))))
        hit-npc!     (fn [^js d nx]
                       (let [dy           (.-y d)
                             shooter      (.-shooter d)
                             from-zombie? (.-from-zombie d)
                             start-x      (or (.-start-x d) nx)
                             check        (fn [^js arr officer?]
                                            (let [n (.-length arr)]
                                              (loop [j 0]
                                                (when (< j n)
                                                  (let [^js a (aget arr j)]
                                                    (if (and (hittable-state? a)
                                                             (or (not officer?)
                                                                 from-zombie?
                                                                 (and (not (identical? a shooter))
                                                                      (>= (js/Math.abs (- nx start-x)) 48)))
                                                             (<= (js/Math.abs (- nx (.-x a))) 8)
                                                             (>= dy (- (.-y a) 32))
                                                             (<= dy (- (.-y a) 2)))
                                                      (do
                                                        (spawn-sleep-sparks! state (.-x a) dy)
                                                        (set! (.-state a) "sleeping")
                                                        (set! (.-sleep-timer a) npc-sleep-duration)
                                                        (set! (.-vx a) 0)
                                                        (set! (.-vy a) 0)
                                                        (set! (.-walk-phase a) 0)
                                                        (set! (.-dazed-timer a) 0)
                                                        (set! (.-startled a) 0)
                                                        (set! (.-call-timer a) 0)
                                                        true)
                                                      (recur (inc j))))))))]
                         (or (check people false)
                             (check officers true))))]
    (loop [i (dec (.-length darts))]
      (when (>= i 0)
        (let [^js d (aget darts i)
              nx    (+ (.-x d) (* (.-vx d) dt))
              rem   (- (.-life d) dt)]
          (set! (.-x d) nx)
          (set! (.-life d) rem)
          (cond
            (and (<= (.-sleeping state) 0)
                 (<= (or (.-exploded state) 0) 0)
                 (not (.-from-zombie d))
                 (nil? (.-driving state))
                 (<= (js/Math.abs (- nx zx)) 8)
                 (>= (.-y d) hit-top)
                 (<= (.-y d) hit-bot))
            (do
              (.splice darts i 1)
              (spawn-sleep-sparks! state zx (.-y d))
              ;; Release any carried citizen or officer safely
              (when-let [^js carried (.-carrying state)]
                (set! (.-carrying state) nil)
                (set! (.-y carried) ground-y)
                (if (= (.-kind carried) "officer")
                  (do (set! (.-state carried) "cooldown")
                      (set! (.-timer carried) 1.5))
                  (do (set! (.-state carried) "flee")
                      (set! (.-flee-timer carried) 2.0))))
              (set! (.-sleeping state) 1)
              (set! (.-restart-grace state) restart-grace-delay)
              (set! (.-vx state) 0)
              (set! (.-vy state) 0)
              (set! (.-y state) ground-y)
              (set! (.-crouch state) false)
              (handoff-player-to-allies! state npc-sleep-duration))

            (hit-ally! d nx)
            (.splice darts i 1)

            (hit-npc! d nx)
            (.splice darts i 1)

            (or (<= rem 0) (< nx 0) (> nx world-width))
            (.splice darts i 1)

            :else nil))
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
  "Mounts the canvas game inside container. Optional `on-hud!` receives {:police-alert :sleeping :driving}
  updates when status changes. Returns a cleanup function."
  ([^js container] (start! container nil))
  ([^js container on-hud!]
   (let [canvas    (js/document.createElement "canvas")
         ctx       (.getContext canvas "2d")
         stars     (generate-stars)
         clouds    (generate-clouds)
         skyline   (generate-distant-skyline)
         buildings (generate-buildings)
         props     (generate-props)
         keys-held #js {:left false :right false :down false :down_pressed false :suppress_crouch false :up false :up_pressed false}
         state     #js {:monster          "zombie"
                        :x                (/ world-width 2)
                        :y                ground-y
                        :vx               0
                        :vy               0
                        :facing           1
                        :crouch           false
                        :carrying         nil
                        :driving          nil
                        :has_rifle        false
                        :rifle_timer      0
                        :action_cooldown  0
                        :on_ground        true
                        :walk_phase       0
                        :step_timer       0
                        :squash           0
                        :tumble_timer     0
                        :sleeping         0
                        :exploded         0
                        :restart_grace    0
                        :allies           (generate-allies)
                        :people           (generate-people)
                        :police_cars      #js []
                        :officers         #js []
                        :darts            #js []
                        :police_eta           0
                        :dispatch_cd          0
                        :police_alert         nil
                        :call_spot            (/ world-width 2)
                        :last_hud_alert       nil
                        :last_hud_sleep       false
                        :last_hud_exploded    false
                        :last_hud_driving     false
                        :last_hud_car_hp      nil
                        :last_hud_rifle       false
                        :last_hud_monster     "zombie"
                        :last_hud_police_cnt  0
                        :cam_x                (- (/ world-width 2) 200)
                        :vw                   426
                        :t                    0
                        :last                 nil
                        :raf                  nil
                        :particles            #js []}
         sync-hud! (fn []
                     (when on-hud!
                       (let [alert      (.-police-alert state)
                             sleep?     (> (.-sleeping state) 0)
                             exploded?  (> (.-exploded state) 0)
                             ^js dcar   (.-driving state)
                             driving?   (some? dcar)
                             car-hp     (when dcar (js/Math.max 0 (js/Math.round (or (.-hp dcar) car-max-hp))))
                             rifle?     (.-has-rifle state)
                             monster    (.-monster state)
                             police-cnt (.-length (.-officers state))]
                         (when (or (not= alert (.-last-hud-alert state))
                                   (not= sleep? (.-last-hud-sleep state))
                                   (not= exploded? (.-last-hud-exploded state))
                                   (not= driving? (.-last-hud-driving state))
                                   (not= car-hp (.-last-hud-car-hp state))
                                   (not= rifle? (.-last-hud-rifle state))
                                   (not= monster (.-last-hud-monster state))
                                   (not= police-cnt (.-last-hud-police-cnt state)))
                           (set! (.-last-hud-alert state) alert)
                           (set! (.-last-hud-sleep state) sleep?)
                           (set! (.-last-hud-exploded state) exploded?)
                           (set! (.-last-hud-driving state) driving?)
                           (set! (.-last-hud-car-hp state) car-hp)
                           (set! (.-last-hud-rifle state) rifle?)
                           (set! (.-last-hud-monster state) monster)
                           (set! (.-last-hud-police-cnt state) police-cnt)
                           (on-hud! {:police-alert alert
                                     :police-count police-cnt
                                     :sleeping     sleep?
                                     :exploded     exploded?
                                     :driving      driving?
                                     :car-hp       car-hp
                                     :has-rifle    rifle?
                                     :monster      monster})))))
         reset-game! (fn []
                       (set! (.-monster state) "zombie")
                       (set! (.-x state) (/ world-width 2))
                       (set! (.-y state) ground-y)
                       (set! (.-vx state) 0)
                       (set! (.-vy state) 0)
                       (set! (.-facing state) 1)
                       (set! (.-crouch state) false)
                       (set! (.-carrying state) nil)
                       (set! (.-driving state) nil)
                       (set! (.-has-rifle state) false)
                       (set! (.-rifle-timer state) 0)
                       (set! (.-action-cooldown state) 0)
                       (set! (.-on-ground state) true)
                       (set! (.-walk-phase state) 0)
                       (set! (.-step-timer state) 0)
                       (set! (.-squash state) 0)
                       (set! (.-tumble-timer state) 0)
                       (set! (.-sleeping state) 0)
                       (set! (.-exploded state) 0)
                       (set! (.-restart-grace state) 0)
                       (set! (.-allies state) (generate-allies))
                       (set! (.-people state) (generate-people))
                       (set! (.-police-cars state) #js [])
                       (set! (.-officers state) #js [])
                       (set! (.-darts state) #js [])
                       (set! (.-particles state) #js [])
                       (set! (.-police-eta state) 0)
                       (set! (.-dispatch-cd state) 0)
                       (set! (.-police-alert state) nil)
                       (set! (.-cam-x state) (-> (- (.-x state) (* (.-vw state) 0.5))
                                                 (max 0)
                                                 (min (max 0 (- world-width (.-vw state))))))
                       (sync-hud!))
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
                          "ArrowDown"  (do (.preventDefault e)
                                           (when-not (.-down keys-held)
                                             (set! (.-down-pressed keys-held) true))
                                           (set! (.-down keys-held) true))
                          "ArrowUp"    (do (.preventDefault e)
                                           (when-not (.-up keys-held)
                                             (set! (.-up-pressed keys-held) true))
                                           (set! (.-up keys-held) true))
                          nil)))
         on-keyup   (fn [^js e]
                      (case (.-key e)
                        "ArrowLeft"  (set! (.-left keys-held) false)
                        "ArrowRight" (set! (.-right keys-held) false)
                        "ArrowDown"  (do (set! (.-down keys-held) false)
                                         (set! (.-suppress-crouch keys-held) false))
                        "ArrowUp"    (set! (.-up keys-held) false)
                        nil))
         on-blur    (fn []
                      (set! (.-left keys-held) false)
                      (set! (.-right keys-held) false)
                      (set! (.-down keys-held) false)
                      (set! (.-down-pressed keys-held) false)
                      (set! (.-suppress-crouch keys-held) false)
                      (set! (.-up keys-held) false)
                      (set! (.-up-pressed keys-held) false))
         frame      (fn frame [now]
                      (let [dt (if (.-last state) (min 0.05 (/ (- now (.-last state)) 1000)) 0)
                            _  (set! (.-last state) now)
                            t  (+ (.-t state) dt)
                            vw (.-vw state)
                            up-pressed   (.-up-pressed keys-held)
                            _            (set! (.-up-pressed keys-held) false)
                            down-pressed (.-down-pressed keys-held)
                            _            (set! (.-down-pressed keys-held) false)
                            ^js people   (.-people state)]
                        (set! (.-t state) t)
                        (if (or (> (.-exploded state) 0) (> (.-sleeping state) 0))
                          ;; Spectator mode: city keeps running, ←/→ pans camera, ↑ restarts game
                          (let [pan-dir (+ (if (.-right keys-held) 1 0)
                                           (if (.-left keys-held) -1 0))]
                            (when (> (or (.-restart-grace state) 0) 0)
                              (set! (.-restart-grace state) (max 0 (- (.-restart-grace state) dt))))
                            (when-not (zero? pan-dir)
                              (set! (.-cam-x state)
                                    (-> (+ (.-cam-x state) (* pan-dir spectator-cam-speed dt))
                                        (max 0)
                                        (min (max 0 (- world-width vw))))))
                            (update-allies! state dt)
                            (update-people! state people dt)
                            (update-police! state dt)
                            (when (and up-pressed (<= (or (.-restart-grace state) 0) 0))
                              (reset-game!)))

                          ;; Normal active gameplay
                          (let [dir (+ (if (.-right keys-held) 1 0)
                                       (if (.-left keys-held) -1 0))]
                            (when (> (.-action-cooldown state) 0)
                              (set! (.-action-cooldown state) (max 0 (- (.-action-cooldown state) dt))))

                            ;; Down-arrow action: exit car, steal rifle from fallen officer, or enter parked car
                            (if-let [^js car (.-driving state)]
                              (when down-pressed
                                (set! (.-driving state) nil)
                                (set! (.-vx car) 0)
                                (set! (.-parked car) true)
                                (set! (.-x state) (-> (.-x car) (max min-x) (min max-x)))
                                (set! (.-y state) ground-y)
                                (set! (.-vx state) 0)
                                (set! (.-vy state) 0)
                                (set! (.-on-ground state) true)
                                (set! (.-crouch state) false)
                                (set! (.-suppress-crouch keys-held) true)
                                (spawn-dust! state (.-x state) ground-y 6))
                              (when down-pressed
                                (if-let [^js o (when-not (.-has-rifle state)
                                                 (nearest-stealable-officer (.-officers state)
                                                                            (.-x state)
                                                                            (.-on-ground state)))]
                                  (do
                                    (set! (.-has-rifle o) false)
                                    (set! (.-has-rifle state) true)
                                    (set! (.-rifle-timer state) 0.9)
                                    (spawn-sleep-sparks! state (.-x o) (- ground-y 8)))
                                  (when-let [^js car (nearest-enterable-car state
                                                                            (.-police-cars state)
                                                                            (.-x state)
                                                                            (.-on-ground state))]
                                    ;; Release any carried person/officer safely onto the sidewalk
                                    (when-let [^js carried (.-carrying state)]
                                      (set! (.-carrying state) nil)
                                      (set! (.-y carried) ground-y)
                                      (if (= (.-kind carried) "officer")
                                        (do (set! (.-state carried) "cooldown")
                                            (set! (.-timer carried) 1.5))
                                        (do (set! (.-state carried) "flee")
                                            (set! (.-flee-timer carried) 2.0))))
                                    (set! (.-driving state) car)
                                    (set! (.-vx car) 0)
                                    (set! (.-x state) (.-x car))
                                    (set! (.-y state) ground-y)
                                    (set! (.-vx state) 0)
                                    (set! (.-vy state) 0)
                                    (set! (.-crouch state) false)
                                    (set! (.-tumble-timer state) 0)
                                    (set! (.-facing state) (.-dir car))
                                    (set! (.-suppress-crouch keys-held) true)
                                    (spawn-dust! state (.-x car) (+ ground-y 22) 6)))))

                            (if-let [^js car (.-driving state)]
                              ;; --- DRIVING THE POLICE CAR ---
                              (let [target-vx (* dir car-drive-speed)
                                    cur-vx    (or (.-vx car) 0)
                                    accel     (cond
                                                (zero? dir) 5.5
                                                (neg? (* dir cur-vx)) 11.0
                                                :else 7.5)
                                    vx        (+ cur-vx (* (- target-vx cur-vx) (min 1 (* accel dt))))
                                    vx        (if (and (zero? dir) (< (js/Math.abs vx) 2.0)) 0 vx)
                                    raw-nx    (+ (.-x car) (* vx dt))
                                    nx        (-> raw-nx (max car-min-x) (min car-max-x))
                                    vx        (if (not= nx raw-nx) 0 vx)]
                                (when-not (zero? dir)
                                  (set! (.-dir car) dir)
                                  (set! (.-facing state) dir))
                                (set! (.-vx car) vx)
                                (set! (.-x car) nx)
                                (set! (.-wheel car) (+ (.-wheel car) (* (js/Math.abs vx) dt 0.16)))
                                (set! (.-x state) nx)
                                (set! (.-y state) ground-y)
                                (set! (.-vx state) vx)
                                (set! (.-vy state) 0)
                                (set! (.-on-ground state) true)
                                (set! (.-crouch state) false)
                                (set! (.-walk-phase state) 0)
                                ;; Exhaust & tire dust when driving
                                (if (> (js/Math.abs vx) 20)
                                  (do
                                    (set! (.-step-timer state) (+ (.-step-timer state) dt))
                                    (when (> (.-step-timer state) 0.12)
                                      (set! (.-step-timer state) 0)
                                      (spawn-dust! state (- nx (* (.-dir car) 28)) (+ ground-y 24) 2)))
                                  (set! (.-step-timer state) 0)))

                              ;; --- ON FOOT ---
                              (do
                                (when (> (or (.-tumble-timer state) 0) 0)
                                  (set! (.-tumble-timer state) (max 0 (- (.-tumble-timer state) dt))))
                                (let [tumbling? (> (or (.-tumble-timer state) 0) 0)]
                                  (when (and (not tumbling?) (not (zero? dir)))
                                    (set! (.-facing state) dir)))

                                ;; Up-arrow action: throw carried person/officer, switch to nearby monster, grab nearby, or jump
                                (let [^js carried      (.-carrying state)
                                      ^js switch-ally  (when-not carried
                                                         (nearest-switchable-ally (.-allies state) (.-x state) (.-y state)))
                                      ^js target       (when (and (not carried) (not switch-ally))
                                                         (nearest-grabbable people (.-officers state) (.-x state) (.-y state)))]
                                  (cond
                                    ;; Throw carried person/officer forward in an arc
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

                                    ;; Switch / transform into the nearby ally monster!
                                    (and up-pressed switch-ally)
                                    (let [old-monster (.-monster state)
                                          old-x       (.-x state)
                                          old-y       (.-y state)
                                          old-facing  (.-facing state)
                                          old-rifle   (.-has-rifle state)
                                          old-rtimer  (.-rifle-timer state)
                                          new-monster (.-monster switch-ally)
                                          new-x       (.-x switch-ally)
                                          new-y       (.-y switch-ally)
                                          new-facing  (.-facing switch-ally)
                                          new-rifle   (boolean (.-has-rifle switch-ally))
                                          new-rtimer  (or (.-rifle-timer switch-ally) 0)]
                                      ;; Safely release anyone the target ally was carrying
                                      (when-let [^js ac (.-carrying switch-ally)]
                                        (set! (.-carrying switch-ally) nil)
                                        (set! (.-y ac) ground-y)
                                        (if (and (= (.-kind ac) "officer") (.-has-rifle ac))
                                          (do (set! (.-state ac) "cooldown")
                                              (set! (.-timer ac) 1.5))
                                          (do (set! (.-state ac) "flee")
                                              (set! (.-flee-timer ac) 1.6))))
                                      ;; Swap player <-> ally monster, position, and each monster's own rifle
                                      (set! (.-monster state) new-monster)
                                      (set! (.-x state) new-x)
                                      (set! (.-y state) new-y)
                                      (set! (.-vx state) 0)
                                      (set! (.-vy state) 0)
                                      (set! (.-facing state) new-facing)
                                      (set! (.-has-rifle state) new-rifle)
                                      (set! (.-rifle-timer state) new-rtimer)
                                      (set! (.-on-ground state) (>= new-y ground-y))
                                      (set! (.-crouch state) false)
                                      (set! (.-tumble-timer state) 0)
                                      (set! (.-action-cooldown state) 0.28)
                                      (set! (.-monster switch-ally) old-monster)
                                      (set! (.-x switch-ally) old-x)
                                      (set! (.-y switch-ally) old-y)
                                      (set! (.-vx switch-ally) 0)
                                      (set! (.-vy switch-ally) 0)
                                      (set! (.-facing switch-ally) old-facing)
                                      (set! (.-has-rifle switch-ally) old-rifle)
                                      (set! (.-rifle-timer switch-ally) old-rtimer)
                                      (set! (.-on-ground switch-ally) (>= old-y ground-y))
                                      (set! (.-tumble-timer switch-ally) 0)
                                      (set! (.-patrol-lo switch-ally) (max (+ min-x 24) (- old-x 240)))
                                      (set! (.-patrol-hi switch-ally) (min (- max-x 24) (+ old-x 240)))
                                      (set! (.-pause-timer switch-ally) 0.45)
                                      (set! (.-grab-cd switch-ally) 2.2)
                                      (spawn-switch-sparks! state new-x (- new-y 16))
                                      (spawn-switch-sparks! state old-x (- old-y 16)))

                                    ;; Grab nearby person or officer onto shoulders/head
                                    (and up-pressed target)
                                    (do
                                      (set! (.-carrying state) target)
                                      (set! (.-state target) "carried")
                                      (when (= (.-kind target) "person")
                                        (set! (.-seen-monster target) true)
                                        (set! (.-startled target) 0))
                                      (set! (.-dazed-timer target) 0)
                                      (set! (.-sleep-timer target) 0)
                                      (set! (.-action-cooldown state) 0.25))

                                    ;; Normal jump when hands are free and nobody is within grab/switch range
                                    (and (.-on-ground state)
                                         (not carried)
                                         (not switch-ally)
                                         (not target)
                                         (<= (.-action-cooldown state) 0)
                                         (or up-pressed (.-up keys-held)))
                                    (do
                                      (set! (.-vy state) jump-velocity)
                                      (set! (.-on-ground state) false)
                                      (set! (.-crouch state) false)
                                      (spawn-dust! state (.-x state) ground-y 5))))

                                ;; Zombie movement (slower while carrying a person; comic slide back when tumbling from a punch)
                                (let [tumbling?    (> (or (.-tumble-timer state) 0) 0)
                                      carrying?    (some? (.-carrying state))
                                      wants-crouch (and (not tumbling?)
                                                        (.-down keys-held)
                                                        (not (.-suppress-crouch keys-held))
                                                        (.-on-ground state))
                                      max-spd      (cond
                                                     (and carrying? wants-crouch) carry-crouch-speed
                                                     carrying?                    carry-walk-speed
                                                     wants-crouch                 crouch-speed
                                                     :else                        walk-speed)
                                      target-vx    (* dir max-spd)
                                      accel        (if (.-on-ground state) 14.0 7.0)
                                      vx           (if tumbling?
                                                     (* (.-vx state) (js/Math.pow 0.08 dt))
                                                     (let [v (+ (.-vx state) (* (- target-vx (.-vx state)) (min 1 (* accel dt))))]
                                                       (if (and (= dir 0) (< (js/Math.abs v) 1.5)) 0 v)))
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
                                (if (and (.-on-ground state)
                                         (<= (or (.-tumble-timer state) 0) 0)
                                         (> (js/Math.abs (.-vx state)) 4))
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

                                ;; Auto-fire stolen tranquilizer rifle at the same pace as police
                                (when (and (.-has-rifle state) (nil? (.-carrying state)))
                                  (let [rem (- (.-rifle-timer state) dt)]
                                    (if (<= rem 0)
                                      (let [facing  (.-facing state)
                                            crouch? (.-crouch state)
                                            slime?  (= (.-monster state) "slime")
                                            mx      (+ (.-x state) (* facing (if crouch? 17 15)))
                                            my      (- (.-y state) (cond
                                                                     (and slime? crouch?) 10
                                                                     slime?               18
                                                                     crouch?              12
                                                                     :else                21))]
                                        (.push (.-darts state)
                                               #js {:x           mx
                                                    :y           my
                                                    :start_x     mx
                                                    :vx          (* facing dart-speed)
                                                    :dir         facing
                                                    :life        2.2
                                                    :shooter     "zombie"
                                                    :from_zombie true})
                                        (spawn-dust! state mx my 3)
                                        (set! (.-rifle-timer state) zombie-fire-cooldown))
                                      (set! (.-rifle-timer state) rem))))))

                            ;; Update ally monsters, pedestrians, police & tranquilizer darts
                            (update-allies! state dt)
                            (update-people! state people dt)
                            (update-police! state dt)))

                        (sync-hud!)

                        ;; Smooth horizontal camera tracking the active monster (or manual pan in spectator mode)
                        (let [cur-people        (.-people state)
                              cur-officers      (.-officers state)
                              cur-allies        (.-allies state)
                              cur-cars          (.-police-cars state)
                              ^js driven        (.-driving state)
                              sleeping?         (> (.-sleeping state) 0)
                              exploded?         (> (.-exploded state) 0)
                              spectating?       (or sleeping? exploded?)
                              look-ahead        (if driven 52 26)
                              desired-cam       (-> (- (+ (.-x state) (* (.-facing state) look-ahead)) (* vw 0.5))
                                                    (max 0)
                                                    (min (max 0 (- world-width vw))))
                              cam-x             (if spectating?
                                                  (-> (.-cam-x state) (max 0) (min (max 0 (- world-width vw))))
                                                  (+ (.-cam-x state) (* (- desired-cam (.-cam-x state)) (min 1 (* 6 dt)))))
                              switch-ally       (when (and (not spectating?) (not driven) (not (.-carrying state)))
                                                  (nearest-switchable-ally cur-allies (.-x state) (.-y state)))
                              grabbable         (when (and (not spectating?) (not driven) (not (.-carrying state)) (not switch-ally))
                                                  (nearest-grabbable cur-people cur-officers (.-x state) (.-y state)))
                              stealable-officer (when (and (not spectating?) (not driven) (not (.-has-rifle state)))
                                                  (nearest-stealable-officer cur-officers (.-x state) (.-on-ground state)))
                              enterable-car     (when (and (not spectating?) (not driven) (not stealable-officer))
                                                  (nearest-enterable-car state cur-cars (.-x state) (.-on-ground state)))]
                          (set! (.-cam-x state) cam-x)
                          ;; Render scene
                          (set! (.-imageSmoothingEnabled ctx) false)
                          (draw-sky! ctx vw t stars clouds)
                          (draw-distant-skyline! ctx vw cam-x skyline)
                          (doseq [b buildings]
                            (draw-building! ctx cam-x vw b))
                          (draw-street! ctx vw cam-x)
                          (draw-props! ctx vw cam-x props)
                          ;; Citizens on sidewalk
                          (dotimes [i (.-length cur-people)]
                            (let [^js p (aget cur-people i)]
                              (when (not= (.-state p) "carried")
                                (draw-person! ctx p cam-x vw t (identical? p grabbable)))))
                          ;; Police officers on sidewalk (hidden when carried or driving a car)
                          (dotimes [i (.-length cur-officers)]
                            (let [^js o (aget cur-officers i)
                                  ost   (.-state o)]
                              (when (and (not= ost "carried") (not= ost "driving"))
                                (draw-officer! ctx o cam-x vw t
                                               (identical? o grabbable)
                                               (identical? o stealable-officer)))))
                          ;; Ally monsters roaming the street (vampire, slime, or zombie; hidden when inside a police car)
                          (dotimes [i (.-length cur-allies)]
                            (let [^js a (aget cur-allies i)
                                  ax    (- (.-x a) cam-x)
                                  ay    (.-y a)]
                              (when (and (nil? (.-driving a)) (> ax -40) (< ax (+ vw 40)))
                                (if (> (or (.-sleep-timer a) 0) 0)
                                  (draw-sleeping-monster! ctx (.-monster a) ax ay (.-facing a) t)
                                  (let [holding-rifle? (and (.-has-rifle a) (nil? (.-carrying a)))]
                                    (draw-monster! ctx
                                                   (.-monster a)
                                                   ax
                                                   ay
                                                   {:facing        (.-facing a)
                                                    :crouch        (.-crouch a)
                                                    :carrying      (some? (.-carrying a))
                                                    :has-rifle     holding-rifle?
                                                    :rifle-aiming? (and holding-rifle?
                                                                        (<= (.-rifle-timer a) zombie-aim-telegraph))
                                                    :on-ground     (.-on-ground a)
                                                    :vy            (.-vy a)
                                                    :walk-phase    (.-walk-phase a)
                                                    :t             t
                                                    :squash        (.-squash a)
                                                    :tumble?       (> (or (.-tumble-timer a) 0) 0)})
                                    (when-let [^js ac (.-carrying a)]
                                      (if (= (.-kind ac) "officer")
                                        (draw-officer! ctx ac cam-x vw t false false)
                                        (draw-person! ctx ac cam-x vw t false)))
                                    (when (identical? a switch-ally)
                                      (draw-switch-hint! ctx ax (- ay (if (= (.-monster a) "slime") 28 40)) t)))))))
                          ;; Active player monster (hidden when inside police car or handed off to allies in spectator mode)
                          (when (and (not driven) (not spectating?))
                            (let [holding-rifle? (and (.-has-rifle state) (nil? (.-carrying state)))]
                              (draw-monster! ctx
                                             (.-monster state)
                                             (- (.-x state) cam-x)
                                             (.-y state)
                                             {:facing        (.-facing state)
                                              :crouch        (.-crouch state)
                                              :carrying      (some? (.-carrying state))
                                              :has-rifle     holding-rifle?
                                              :rifle-aiming? (and holding-rifle?
                                                                  (<= (.-rifle-timer state) zombie-aim-telegraph))
                                              :on-ground     (.-on-ground state)
                                              :vy            (.-vy state)
                                              :walk-phase    (.-walk-phase state)
                                              :t             t
                                              :squash        (.-squash state)
                                              :tumble?       (> (or (.-tumble-timer state) 0) 0)})))
                          ;; Carried person or officer drawn on top of active monster's raised hands
                          (when-let [^js carried (.-carrying state)]
                            (if (= (.-kind carried) "officer")
                              (draw-officer! ctx carried cam-x vw t false false)
                              (draw-person! ctx carried cam-x vw t false)))
                          ;; Tranquilizer darts
                          (draw-darts! ctx (.-darts state) cam-x vw)
                          ;; Particles
                          (update-and-draw-particles! ctx state cam-x dt)
                          ;; Police cars on the foreground road lane
                          (dotimes [i (.-length cur-cars)]
                            (let [^js car (aget cur-cars i)]
                              (draw-police-car! ctx car cam-x vw t
                                                (car-driver-monster state car)
                                                (identical? car enterable-car)))))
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
       (.remove canvas)))))
