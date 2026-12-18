(ns monster-boss.game
  "2D side-view pixel-art city street where the player controls a zombie with arrow keys."
  (:require [monster-boss.sound :as sfx]
            [monster-boss.story :as story]))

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
(def ^:private angry-turn-chance 0.125)
(def ^:private max-angry-people 2)
(def ^:private punch-range 19.0)
(def ^:private punch-cooldown 1.05)
(def ^:private punch-anim-duration 0.24)
(def ^:private suspicious-sight-range 210.0)
(def ^:private suspicious-duration 4.8)
(def ^:private suspicious-monster-break-dist 46.0)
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
(def ^:private car-crash-damage 17.0)
(def ^:private car-hit-cooldown 0.8)
(def ^:private officer-car-speed 160.0)
(def ^:private explode-reset-duration 2.0)
(def ^:private spectator-cam-speed 220.0)
(def ^:private restart-grace-delay 0.45)
(def ^:private rifle-steal-range 30.0)
(def ^:private dumpster-range 30.0)
(def ^:private rescue-duration 1.7)
(def ^:private rescue-chance 0.34)
(def ^:private rescue-detect-range 78.0)
(def ^:private rescue-cooldown 12.0)
(def ^:private zombie-fire-cooldown 3.5)
(def ^:private zombie-aim-telegraph 0.45)
(def ^:private boss-first-min 25.0)
(def ^:private boss-first-max 38.0)
(def ^:private boss-next-min 40.0)
(def ^:private boss-next-max 64.0)
(def ^:private boss-max-hp 5)
(def ^:private boss-gravity 490.0)
(def ^:private boss-stomp-aim-duration 1.5)
(def ^:private boss-over-windup-duration 0.72)
(def ^:private boss-recover-duration 0.56)
(def ^:private boss-summon-duration 1.35)
(def ^:private max-boss-minions 4)
(def ^:private ally-boss-stun-duration 10.0)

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

(defn- generate-dumpsters []
  (let [xs [180 420 675 910 1052 1295 1540 1795 2030]]
    (to-array
     (map-indexed
      (fn [idx x]
        #js {:id       idx
             :x        x
             :occupant nil
             :shake    0})
      xs))))

(defn- generate-winter-mountains []
  (loop [x -40 idx 0 acc []]
    (if (> x 980)
      acc
      (let [w (rand-int-range (+ idx 7000) 68 128)
            h (rand-int-range (+ idx 7100) 56 112)]
        (recur (+ x (quot w 2) (rand-int-range (+ idx 7200) 14 34))
               (inc idx)
               (conj acc {:x x :w w :h h :id idx}))))))

(defn- generate-winter-scenery []
  (loop [x 36 idx 0 acc []]
    (if (> x (- world-width 90))
      acc
      (let [cabin? (= (mod idx 4) 1)]
        (if cabin?
          (let [w   (rand-int-range (+ idx 7300) 64 82)
                h   (rand-int-range (+ idx 7400) 44 56)
                gap (rand-int-range (+ idx 7500) 16 32)]
            (recur (+ x w gap)
                   (inc idx)
                   (conj acc {:kind :cabin :id idx :x x :w w :h h})))
          (let [h   (rand-int-range (+ idx 7600) 46 86)
                w   (js/Math.floor (* h 0.56))
                gap (rand-int-range (+ idx 7700) 8 24)]
            (recur (+ x (max 24 (quot w 2)) gap)
                   (inc idx)
                   (conj acc {:kind :pine :id idx :x x :w w :h h}))))))))

(defn- generate-winter-props []
  (let [lamps  (for [x (range 110 (- world-width 80) 176)]
                 {:kind :lamp :x x})
        extras (for [i (range 15)
                     :let [x (+ 95 (* i 136) (rand-int-range (+ i 7800) -22 22))
                           r (hash1 (+ i 7900))]
                     :when (< x (- world-width 75))]
                 {:kind (cond (< r 0.55) :snowman
                              :else      :bench)
                  :x    x
                  :id   i})]
    (vec (concat lamps extras
                 [{:kind :barricade :x 24}
                  {:kind :barricade :x (- world-width 42)}]))))

(defn- generate-snowflakes []
  (vec (for [i (range 90)]
         {:x     (rand-range (+ i 8100) 0 1000)
          :y     (rand-range (+ i 8200) 0 virtual-height)
          :speed (rand-range (+ i 8300) 14 34)
          :drift (rand-range (+ i 8400) 4 14)
          :phase (rand-range (+ i 8500) 0 6.28)
          :size  (if (> (hash1 (+ i 8600)) 0.72) 2 1)})))

(defn- generate-drawing-doodles
  "Deterministic set of faint sketchbook background scribbles for the Piirustus world."
  []
  {:sky-clouds
   (vec (for [i (range 9)]
          {:x     (+ (* i 96) (rand-range (+ i 9100) -18 22))
           :y     (rand-int-range (+ i 9150) 14 58)
           :w     (rand-int-range (+ i 9200) 32 54)
           :speed (rand-range (+ i 9250) 2.0 5.5)
           :id    i}))
   :sky-marks
   (vec (for [i (range 28)]
          {:x    (rand-range (+ i 9300) 10 920)
           :y    (rand-int-range (+ i 9350) 12 96)
           :kind (nth [:star :spiral :bird :zigzag :loop] (mod i 5))
           :id   i}))
   :hills
   (loop [x -40 idx 0 acc []]
     (if (> x 960)
       acc
       (let [w (rand-int-range (+ idx 9400) 76 140)
             h (rand-int-range (+ idx 9450) 26 58)]
         (recur (+ x (quot w 2) (rand-int-range (+ idx 9500) 16 42))
                (inc idx)
                (conj acc {:x x :w w :h h :id idx})))))
   :scenery
   (loop [x 28 idx 0 acc []]
     (if (> x 1450)
       acc
       (let [kind (case (mod idx 5)
                    0 :house
                    2 :house
                    3 :pine
                    4 :squiggle
                    :tree)
             w    (case kind
                    :house    (rand-int-range (+ idx 9600) 46 68)
                    :tree     (rand-int-range (+ idx 9620) 26 36)
                    :pine     (rand-int-range (+ idx 9640) 24 34)
                    :squiggle (rand-int-range (+ idx 9660) 24 38))
             h    (case kind
                    :house    (rand-int-range (+ idx 9680) 34 52)
                    :tree     (rand-int-range (+ idx 9700) 42 64)
                    :pine     (rand-int-range (+ idx 9720) 44 68)
                    :squiggle (rand-int-range (+ idx 9740) 18 32))
             gap  (rand-int-range (+ idx 9760) 16 38)]
         (recur (+ x w gap)
                (inc idx)
                (conj acc {:kind kind :x x :w w :h h :id idx})))))
   :grass
   (vec (for [i (range 44)]
          {:x    (+ 24 (* i 49) (rand-int-range (+ i 9800) -14 14))
           :kind (if (< (hash1 (+ i 9850)) 0.72) :tuft :pebble)
           :id   i}))})

(defn- generate-desert-dunes
  "Deterministic pyramids and rolling golden dunes for the Aavikko world."
  []
  {:pyramids
   (loop [x -20 idx 0 acc []]
     (if (> x 960)
       acc
       (let [h (rand-int-range (+ idx 10100) 48 96)
             w (js/Math.floor (* h 1.65))]
         (recur (+ x (quot (* w 3) 4) (rand-int-range (+ idx 10150) 24 62))
                (inc idx)
                (conj acc {:x x :w w :h h :id idx})))))
   :dunes
   (loop [x -60 idx 0 acc []]
     (if (> x 1100)
       acc
       (let [w (rand-int-range (+ idx 10200) 90 165)
             h (rand-int-range (+ idx 10250) 18 36)]
         (recur (+ x (quot w 2) (rand-int-range (+ idx 10300) 16 40))
                (inc idx)
                (conj acc {:x x :w w :h h :id idx})))))})

(defn- generate-desert-scenery
  "Deterministic midground oasis palms, saguaro cacti, sandstone huts, and obelisks for Aavikko."
  []
  (loop [x 32 idx 0 acc []]
    (if (> x (- world-width 80))
      acc
      (let [kind (case (mod idx 5)
                   0 :palm
                   1 :cactus
                   2 :hut
                   3 :palm
                   :obelisk)
            w    (case kind
                   :palm    36
                   :cactus  20
                   :hut     (rand-int-range (+ idx 10400) 50 66)
                   :obelisk 18)
            h    (case kind
                   :palm    (rand-int-range (+ idx 10450) 58 84)
                   :cactus  (rand-int-range (+ idx 10500) 28 46)
                   :hut     (rand-int-range (+ idx 10550) 32 42)
                   :obelisk (rand-int-range (+ idx 10600) 52 72))
            gap  (rand-int-range (+ idx 10650) 26 62)]
        (recur (+ x w gap)
               (inc idx)
               (conj acc {:kind kind :x x :w w :h h :id idx}))))))

;; ---------------------------------------------------------------------------
;; Drawing helpers

(defn- rect! [^js ctx x y w h color]
  (set! (.-fillStyle ctx) color)
  (.fillRect ctx (js/Math.floor x) (js/Math.floor y) (js/Math.floor w) (js/Math.floor h)))

(defn- sound-vol
  "Returns 0..1 volume attenuated by horizontal distance from the visible screen center."
  [^js state world-x]
  (let [vw     (or (.-vw state) 426)
        center (+ (or (.-cam-x state) 0) (* vw 0.5))
        dist   (js/Math.abs (- world-x center))
        half   (* vw 0.55)]
    (cond
      (<= dist half)         1.0
      (>= dist (* vw 1.05))  0.0
      :else                  (- 1.0 (/ (- dist half) (* vw 0.5))))))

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

(defn- draw-winter-sky! [^js ctx vw t stars]
  ;; Crisp arctic twilight bands
  (let [bands [[0   38 "#091226"]
               [38  34 "#0e1d3b"]
               [72  34 "#152b52"]
               [106 32 "#1e3c69"]
               [138 30 "#2a5080"]
               [168 38 "#3a6696"]]]
    (doseq [[y h col] bands]
      (rect! ctx 0 y vw h col)))
  ;; Shimmering pixel aurora borealis ribbons across the upper sky
  (loop [x 0]
    (when (< x vw)
      (let [wave1   (js/Math.sin (+ (* x 0.018) (* t 0.75)))
            wave2   (js/Math.sin (+ (* x 0.031) (* t -0.45) 1.6))
            shimmer (+ 0.5 (* 0.5 (js/Math.sin (+ (* x 0.025) (* t 1.1)))))
            ay      (js/Math.floor (+ 24 (* wave1 12) (* wave2 6)))
            ah      (js/Math.floor (+ 18 (* shimmer 16)))]
        (rect! ctx x ay 4 ah (str "rgba(74, 245, 190, " (.toFixed (* 0.14 shimmer) 2) ")"))
        (rect! ctx x (- ay 8) 4 (quot ah 2) (str "rgba(96, 215, 255, " (.toFixed (* 0.11 shimmer) 2) ")"))
        (rect! ctx x (- ay 13) 4 6 (str "rgba(165, 128, 255, " (.toFixed (* 0.08 shimmer) 2) ")")))
      (recur (+ x 4))))
  ;; Bright icy winter moon
  (let [mx (- vw 72) my 28]
    (rect! ctx (- mx 13) (- my 13) 26 26 "rgba(210, 238, 255, 0.09)")
    (rect! ctx (- mx 9)  (- my 9)  18 18 "rgba(220, 242, 255, 0.16)")
    (rect! ctx (- mx 6)  (- my 7)  12 14 "#eef7ff")
    (rect! ctx (- mx 7)  (- my 5)  14 10 "#eef7ff")
    (rect! ctx (- mx 2)  (- my 4)  3  3  "#cfe4f5")
    (rect! ctx (+ mx 1)  (+ my 1)  3  2  "#cfe4f5"))
  ;; Crisp twinkling winter stars
  (doseq [{:keys [x y phase size]} stars]
    (let [sx (mod x (max 1 vw))
          twinkle (+ 0.5 (* 0.5 (js/Math.sin (+ (* t 2.1) phase))))]
      (set! (.-fillStyle ctx) (str "rgba(235, 246, 255, " (.toFixed twinkle 2) ")"))
      (.fillRect ctx sx y size size))))

(defn- draw-winter-mountains! [^js ctx vw cam-x mountains]
  (let [px (* cam-x 0.18)]
    ;; Distant snow-capped fells (stepped pixel peaks)
    (doseq [{:keys [x w h]} mountains]
      (let [sx (js/Math.floor (- x px))]
        (when (and (> (+ sx w) -16) (< sx (+ vw 16)))
          (let [steps  10
                step-h (max 3 (js/Math.ceil (/ h steps)))]
            (dotimes [s steps]
              (let [frac (/ (inc s) steps)
                    sw   (max 4 (js/Math.floor (* w frac)))
                    rx   (+ sx (quot (- w sw) 2))
                    ry   (- ground-y h (- (* s step-h)))]
                ;; Shaded mountain body
                (rect! ctx rx ry sw (+ step-h 1) "#253e63")
                ;; Moonlit left ridge
                (rect! ctx rx ry (max 2 (quot sw 2)) (+ step-h 1) "#335380")
                ;; Crisp snowy cap on upper peak
                (when (< s 4)
                  (rect! ctx rx ry sw (+ step-h 1) "#c5def5")
                  (rect! ctx rx ry (max 2 (quot sw 2)) (+ step-h 1) "#ebf6ff"))))))))
    ;; Distant dark snowy forest ridge along the base
    (let [fpx (* cam-x 0.34)
          off (mod (js/Math.floor fpx) 18)]
      (rect! ctx 0 (- ground-y 14) vw 16 "#172b3d")
      (loop [x (- off)]
        (when (< x (+ vw 18))
          (rect! ctx (+ x 4) (- ground-y 22) 8 8 "#1b3347")
          (rect! ctx (+ x 6) (- ground-y 26) 4 4 "#213d54")
          (rect! ctx (+ x 6) (- ground-y 26) 4 2 "#bcd8f0")
          (recur (+ x 18)))))))

(defn- draw-winter-scenery! [^js ctx cam-x vw t scenery]
  (doseq [{:keys [kind id x w h]} scenery]
    (let [sx (js/Math.floor (- x cam-x))]
      (when (and (> (+ sx w) -30) (< sx (+ vw 30)))
        (case kind
          :pine
          (let [cx      (+ sx (quot w 2))
                trunk-w (max 4 (quot w 7))
                trunk-h (max 10 (quot h 5))]
            ;; Sturdy trunk
            (rect! ctx (- cx (quot trunk-w 2)) (- ground-y trunk-h) trunk-w trunk-h "#4a3228")
            (rect! ctx (- cx (quot trunk-w 2)) (- ground-y trunk-h) (max 1 (quot trunk-w 2)) trunk-h "#38241c")
            ;; 4 layered snowy spruce bough tiers
            (let [tiers     4
                  foliage-h (- h trunk-h)]
              (dotimes [i tiers]
                (let [tier-frac (- 1 (* i 0.21))
                      tw        (max 8 (js/Math.floor (* w tier-frac)))
                      th        (max 10 (js/Math.floor (/ foliage-h 2.6)))
                      ty        (- ground-y trunk-h (js/Math.floor (* i (/ foliage-h 3.7))) th)]
                  (rect! ctx (- cx (quot tw 2)) ty tw th "#1b473b")
                  (rect! ctx (- cx (quot tw 2)) ty (max 2 (quot tw 3)) th "#13362d")
                  (rect! ctx (+ cx (quot tw 6)) (+ ty 2) (max 2 (quot tw 4)) (- th 3) "#255e4e")
                  ;; Thick fluffy snow cap along top of each bough tier
                  (rect! ctx (- cx (quot tw 2) -1) ty (- tw 2) 3 "#d6ebfa")
                  (rect! ctx (- cx (quot tw 2) -2) (- ty 1) (- tw 4) 2 "#f2faff")
                  (rect! ctx (- cx (quot tw 2) -2) (+ ty 3) 3 2 "#b8d6ed")
                  (rect! ctx (+ cx (quot tw 2) -5) (+ ty 3) 3 2 "#c8e1f5"))))
            ;; Snowy tree tip
            (rect! ctx (- cx 2) (- ground-y h 2) 4 4 "#24594a")
            (rect! ctx (- cx 2) (- ground-y h 3) 4 2 "#f5fbff"))

          :cabin
          (let [top (- ground-y h)]
            ;; Brick chimney with gently rising smoke puffs
            (let [chx (+ sx w -16)
                  chy (- top 12)]
              (rect! ctx chx chy 8 14 "#6e423b")
              (rect! ctx (- chx 1) (- chy 2) 10 3 "#edf6ff")
              (dotimes [p 3]
                (let [cy  (mod (+ (* t 10) (* p 9) (* id 3)) 26)
                      px  (+ chx 2 (js/Math.round (* 3 (js/Math.sin (+ (* t 1.8) p id)))))
                      alp (.toFixed (* 0.35 (- 1 (/ cy 26))) 2)]
                  (rect! ctx px (- chy 4 cy) 4 4 (str "rgba(225, 240, 255, " alp ")")))))
            ;; Warm timber log cabin walls
            (rect! ctx sx top w h "#633f2e")
            (rect! ctx sx top 4 h "#4a2e21")
            (rect! ctx (+ sx w -4) top 4 h "#4a2e21")
            (loop [ly (+ top 6)]
              (when (< ly ground-y)
                (rect! ctx sx ly w 1 "#4f3123")
                (recur (+ ly 6))))
            ;; Heavy snow-covered pitched roof
            (rect! ctx (- sx 5) (- top 6) (+ w 10) 7 "#3b2c2a")
            (rect! ctx (- sx 3) (- top 10) (+ w 6) 5 "#473533")
            (rect! ctx (- sx 5) (- top 8) (+ w 10) 4 "#dceefa")
            (rect! ctx (- sx 3) (- top 12) (+ w 6) 5 "#f2faff")
            ;; Icicles dangling under eaves
            (loop [ix (+ sx 2)]
              (when (< ix (+ sx w -2))
                (rect! ctx ix (+ top 1) 1 (if (even? ix) 3 2) "#c7e6ff")
                (recur (+ ix 9))))
            ;; Cozy wooden door with warm porch light
            (let [dx (+ sx (quot w 2) -6)
                  dy (- ground-y 18)]
              (rect! ctx (- dx 1) (- dy 2) 14 20 "#3d251b")
              (rect! ctx (+ dx 1) dy 10 18 "#523224")
              (rect! ctx (+ dx 3) (+ dy 3) 6 5 "#ffd972")
              (rect! ctx (+ dx 5) (- dy 4) 2 2 "#ffe999"))
            ;; Warm glowing cabin windows with snowy sills
            (doseq [wx [(+ sx 8) (+ sx w -20)]]
              (let [wy (+ top 10)]
                (rect! ctx (- wx 1) (- wy 1) 12 12 "#36221a")
                (rect! ctx wx wy 10 10 "#ffcf66")
                (rect! ctx (+ wx 4) wy 2 10 "#4a2f24")
                (rect! ctx wx (+ wy 4) 10 2 "#4a2f24")
                (rect! ctx (- wx 2) (+ wy 10) 14 2 "#edf6ff")))))))))

(defn- draw-winter-street! [^js ctx vw cam-x]
  ;; Seamless deep snow ground covering the verge and snowy country lane
  (rect! ctx 0 ground-y vw (- virtual-height ground-y) "#d7e8f7")
  ;; Crisp sunlit/moonlit snow crust along the footpath edge
  (rect! ctx 0 ground-y vw 2 "#f4faff")
  ;; Soft undulating snowdrift verge blending into the country lane (no concrete city curb!)
  (let [offset (mod (js/Math.floor cam-x) 36)]
    (loop [x (- offset)]
      (when (< x vw)
        (rect! ctx (+ x 2)  (+ ground-y 4) 16 3 "#e7f3fc")
        (rect! ctx (+ x 18) (+ ground-y 6) 14 2 "#c5dcf0")
        (recur (+ x 36)))))
  ;; Subtle compacted snowy country road band (only faintly darker than surrounding snow)
  (rect! ctx 0 (+ ground-y 11) vw 20 "#c5dbf0")
  (rect! ctx 0 (+ ground-y 12) vw 18 "#cde1f3")
  ;; Soft snowy lower verge at the bottom edge of the screen
  (rect! ctx 0 (+ ground-y 31) vw (- virtual-height ground-y 31) "#d9eaf8")
  (let [offset (mod (js/Math.floor cam-x) 44)]
    (loop [x (- offset)]
      (when (< x vw)
        (rect! ctx (+ x 6)  (+ ground-y 10) 18 2 "#e5f2fc")
        (rect! ctx (+ x 24) (+ ground-y 30) 20 2 "#e8f4fd")
        (recur (+ x 44)))))
  ;; Two faint parallel sleigh-runner / winter tire tracks pressed into the snow!
  (rect! ctx 0 (+ ground-y 16) vw 2 "#a4c0db")
  (rect! ctx 0 (+ ground-y 18) vw 1 "#e2f0fb")
  (rect! ctx 0 (+ ground-y 24) vw 2 "#a4c0db")
  (rect! ctx 0 (+ ground-y 26) vw 1 "#e2f0fb")
  ;; Delicate snow-texture dashes breaking up the tracks naturally
  (let [offset (mod (js/Math.floor cam-x) 40)]
    (loop [x (- offset)]
      (when (< x vw)
        (rect! ctx (+ x 5)  (+ ground-y 16) 4 1 "#bfd6ec")
        (rect! ctx (+ x 23) (+ ground-y 24) 5 1 "#bfd6ec")
        (rect! ctx (+ x 14) (+ ground-y 21) 8 1 "#d6e8f7")
        (recur (+ x 40))))))

(defn- draw-winter-props! [^js ctx vw cam-x props]
  (doseq [{:keys [kind x id]} props]
    (let [sx (js/Math.floor (- x cam-x))]
      (when (and (> sx -40) (< sx (+ vw 40)))
        (case kind
          :lamp
          (do
            (rect! ctx sx (- ground-y 52) 2 52 "#37465c")
            (rect! ctx (- sx 1) (- ground-y 4) 4 4 "#2b384a")
            (rect! ctx (+ sx 2) (- ground-y 52) 9 2 "#37465c")
            (rect! ctx (+ sx 1) (- ground-y 54) 10 2 "#eaf5ff")
            (rect! ctx (+ sx 7) (- ground-y 50) 5 2 "#ffe88c")
            (rect! ctx (+ sx 4)  (- ground-y 48) 11 10 "rgba(255, 228, 138, 0.09)")
            (rect! ctx (- sx 1)  (- ground-y 38) 21 18 "rgba(255, 228, 138, 0.07)")
            (rect! ctx (- sx 7)  (- ground-y 20) 33 22 "rgba(255, 228, 138, 0.06)"))

          :snowman
          (let [scarf (if (even? (or id 0)) "#e0485a" "#38a89d")]
            (rect! ctx (- sx 2) (+ ground-y 1) 14 2 "rgba(20, 35, 58, 0.35)")
            (rect! ctx sx       (- ground-y 8) 10 8 "#dcecf8")
            (rect! ctx (+ sx 1) (- ground-y 9) 8  2 "#f2faff")
            (rect! ctx (+ sx 1) (- ground-y 15) 8 6 "#e6f3fc")
            (rect! ctx (+ sx 4) (- ground-y 13) 2 1 "#1e2430")
            (rect! ctx (+ sx 4) (- ground-y 10) 2 1 "#1e2430")
            (rect! ctx (- sx 3) (- ground-y 13) 4 1 "#5c3d2e")
            (rect! ctx (+ sx 9) (- ground-y 13) 4 1 "#5c3d2e")
            (rect! ctx (+ sx 1) (- ground-y 16) 8 2 scarf)
            (rect! ctx (+ sx 7) (- ground-y 15) 2 4 scarf)
            (rect! ctx (+ sx 2) (- ground-y 22) 6 6 "#f2faff")
            (rect! ctx (+ sx 3) (- ground-y 20) 1 1 "#1b1e26")
            (rect! ctx (+ sx 6) (- ground-y 20) 1 1 "#1b1e26")
            (rect! ctx (+ sx 5) (- ground-y 19) 3 1 "#ff7f2a")
            (rect! ctx (+ sx 1) (- ground-y 24) 8 2 scarf)
            (rect! ctx (+ sx 3) (- ground-y 25) 4 1 "#ffffff"))

          :bench
          (do
            (rect! ctx sx (- ground-y 9) 22 2 "#6b4f3a")
            (rect! ctx sx (- ground-y 10) 22 2 "#eaf5ff")
            (rect! ctx sx (- ground-y 6) 22 2 "#7c5c44")
            (rect! ctx (+ sx 2) (- ground-y 9) 2 9 "#2f3440")
            (rect! ctx (+ sx 18) (- ground-y 9) 2 9 "#2f3440"))

          :barricade
          (do
            (rect! ctx sx (- ground-y 14) 18 5 "#d94a4a")
            (rect! ctx (+ sx 3)  (- ground-y 14) 3 5 "#f2f9ff")
            (rect! ctx (+ sx 11) (- ground-y 14) 3 5 "#f2f9ff")
            (rect! ctx sx (- ground-y 15) 18 2 "#f2faff")
            (rect! ctx (+ sx 2)  (- ground-y 9) 2 9 "#525866")
            (rect! ctx (+ sx 14) (- ground-y 9) 2 9 "#525866")))))))

(defn- draw-snowflakes! [^js ctx vw cam-x t snowflakes]
  (doseq [{:keys [x y speed drift phase size]} snowflakes]
    (let [span (+ vw 40)
          sy   (mod (+ y (* t speed)) virtual-height)
          sx   (- (mod (+ x (* t drift) (* 6 (js/Math.sin (+ (* t 1.4) phase))) (- (* cam-x 0.35))) span) 20)]
      (set! (.-fillStyle ctx) (if (= size 2) "rgba(240, 250, 255, 0.85)" "rgba(220, 240, 255, 0.65)"))
      (.fillRect ctx (js/Math.floor sx) (js/Math.floor sy) size size))))

;; ---------------------------------------------------------------------------
;; Piirustus (Drawing / Sketchbook) world rendering helpers

(defn- sketch-hline!
  "Draws a slightly wobbly hand-drawn horizontal pencil line of length `len`."
  [^js ctx x y len color seed]
  (set! (.-fillStyle ctx) color)
  (let [ix (js/Math.floor x)
        iy (js/Math.floor y)
        n  (max 0 (js/Math.floor len))]
    (loop [i 0]
      (when (< i n)
        (let [seg  (quot i 5)
              wob  (dec (js/Math.floor (* (hash2 (+ seg seed) (+ iy seed)) 3)))
              dy   (if (zero? (mod (+ seg seed) 3)) wob 0)]
          (.fillRect ctx (+ ix i) (+ iy dy) 1 1)
          (recur (inc i)))))))

(defn- sketch-vline!
  "Draws a slightly wobbly hand-drawn vertical pencil line of length `len`."
  [^js ctx x y len color seed]
  (set! (.-fillStyle ctx) color)
  (let [ix (js/Math.floor x)
        iy (js/Math.floor y)
        n  (max 0 (js/Math.floor len))]
    (loop [i 0]
      (when (< i n)
        (let [seg  (quot i 5)
              wob  (dec (js/Math.floor (* (hash2 (+ ix seed) (+ seg seed)) 3)))
              dx   (if (zero? (mod (+ seg seed) 3)) wob 0)]
          (.fillRect ctx (+ ix dx) (+ iy i) 1 1)
          (recur (inc i)))))))

(defn- sketch-line!
  "Draws a slightly wobbly hand-drawn pixel line from (x0, y0) to (x1, y1)."
  [^js ctx x0 y0 x1 y1 color seed]
  (set! (.-fillStyle ctx) color)
  (let [dx    (- x1 x0)
        dy    (- y1 y0)
        steps (max 1 (js/Math.ceil (max (js/Math.abs dx) (js/Math.abs dy))))]
    (loop [i 0]
      (when (<= i steps)
        (let [u   (/ i steps)
              seg (quot i 5)
              jit (if (and (> i 1) (< i (dec steps)) (zero? (mod (+ seg seed) 3)))
                    (if (> (hash2 (+ seg seed) (+ i 17)) 0.5) 1 -1)
                    0)
              px  (js/Math.round (+ x0 (* dx u) (if (>= (js/Math.abs dy) (js/Math.abs dx)) jit 0)))
              py  (js/Math.round (+ y0 (* dy u) (if (> (js/Math.abs dx) (js/Math.abs dy)) jit 0)))]
          (.fillRect ctx px py 1 1)
          (recur (inc i)))))))

(defn- sketch-hatch-rect!
  "Fills a rectangle with diagonal hand-drawn pencil hatching spaced by `step` pixels."
  [^js ctx x y w h step color]
  (set! (.-fillStyle ctx) color)
  (let [ix (js/Math.floor x)
        iy (js/Math.floor y)
        iw (js/Math.floor w)
        ih (js/Math.floor h)]
    (loop [d (- ih)]
      (when (< d iw)
        (loop [k 0]
          (when (< k ih)
            (let [px (+ ix d k)
                  py (+ iy (- ih 1 k))]
              (when (and (>= px ix) (< px (+ ix iw))
                         (>= py iy) (< py (+ iy ih)))
                (.fillRect ctx px py 1 1)))
            (recur (inc k))))
        (recur (+ d step))))))

(defn- create-sketch-hatch-pattern
  "Creates a tiny repeating colored-pencil / paper-grain hatch canvas pattern for foreground actors."
  []
  (let [c    (js/document.createElement "canvas")
        pctx (.getContext c "2d")]
    (set! (.-width c) 8)
    (set! (.-height c) 8)
    ;; Diagonal subtle cream paper-tooth streaks (uncolored pencil gaps)
    (set! (.-fillStyle pctx) "rgba(250, 245, 232, 0.28)")
    (dotimes [i 8]
      (.fillRect pctx i (mod (- 7 i) 8) 1 1))
    ;; Subtle secondary graphite pencil grain flecks
    (set! (.-fillStyle pctx) "rgba(34, 40, 56, 0.16)")
    (.fillRect pctx 2 1 1 1)
    (.fillRect pctx 6 4 1 1)
    (.fillRect pctx 1 6 1 1)
    (.fillRect pctx 5 7 1 1)
    (.createPattern pctx c "repeat")))

(defn- draw-drawing-paper!
  "Draws a warm textured sheet of drawing paper (piirustuspaperi) filling the viewport."
  [^js ctx vw]
  ;; Warm cream sketchbook paper base
  (rect! ctx 0 0 vw virtual-height "#f6f1e4")
  ;; Very subtle warm vignette bands near top & bottom of paper sheet
  (rect! ctx 0 0 vw 18 "rgba(218, 206, 184, 0.24)")
  (rect! ctx 0 (- virtual-height 12) vw 12 "rgba(214, 201, 178, 0.22)")
  ;; Subtle horizontal & vertical paper fiber tooth speckles (stationary on the paper!)
  (set! (.-fillStyle ctx) "rgba(182, 170, 148, 0.14)")
  (loop [y 4]
    (when (< y virtual-height)
      (loop [x (mod (* y 13) 19)]
        (when (< x vw)
          (let [h (hash2 x y)]
            (when (> h 0.45)
              (.fillRect ctx x y (if (> h 0.78) 4 2) 1)))
          (recur (+ x 17))))
      (recur (+ y 7))))
  (set! (.-fillStyle ctx) "rgba(255, 253, 247, 0.42)")
  (loop [y 9]
    (when (< y virtual-height)
      (loop [x (mod (* y 23) 29)]
        (when (< x vw)
          (when (> (hash2 (+ x 7) (+ y 11)) 0.62)
            (.fillRect ctx x y 3 1))
          (recur (+ x 23))))
      (recur (+ y 11)))))

(defn- draw-drawing-doodles!
  "Draws deliberately fainter background pencil scribbles (sun, clouds, stars, spirals,
  rolling hills, crooked houses, scribble trees) so foreground elements pop clearly."
  [^js ctx vw cam-x t {:keys [sky-clouds sky-marks hills scenery]}]
  (let [faint-ink   "rgba(88, 98, 122, 0.26)"
        softer-ink  "rgba(96, 108, 134, 0.18)"
        faint-blue  "rgba(94, 134, 178, 0.22)"
        faint-green "rgba(92, 142, 92, 0.22)"
        faint-red   "rgba(176, 102, 98, 0.20)"
        faint-gold  "rgba(208, 162, 54, 0.30)"]
    ;; 1. Faint hand-drawn scribble sun in upper right corner
    (let [sx (- vw 58)
          sy 32]
      ;; Soft yellow colored-pencil circle fill
      (rect! ctx (- sx 8) (- sy 8) 16 16 "rgba(235, 198, 88, 0.18)")
      (rect! ctx (- sx 10) (- sy 5) 20 10 "rgba(235, 198, 88, 0.16)")
      ;; Wobbly hand-drawn outer ring + inner spiral scribble
      (sketch-line! ctx (- sx 7) (- sy 9) (+ sx 7) (- sy 9) faint-gold 11)
      (sketch-line! ctx (+ sx 7) (- sy 9) (+ sx 10) (+ sy 2) faint-gold 12)
      (sketch-line! ctx (+ sx 10) (+ sy 2) (+ sx 5) (+ sy 10) faint-gold 13)
      (sketch-line! ctx (+ sx 5) (+ sy 10) (- sx 7) (+ sy 9) faint-gold 14)
      (sketch-line! ctx (- sx 7) (+ sy 9) (- sx 10) (- sy 2) faint-gold 15)
      (sketch-line! ctx (- sx 10) (- sy 2) (- sx 6) (- sy 9) faint-gold 16)
      ;; Inner spiral scribble
      (sketch-line! ctx (- sx 4) (- sy 4) (+ sx 4) (- sy 3) faint-gold 17)
      (sketch-line! ctx (+ sx 4) (- sy 3) (+ sx 3) (+ sy 4) faint-gold 18)
      (sketch-line! ctx (+ sx 3) (+ sy 4) (- sx 3) (+ sy 3) faint-gold 19)
      (sketch-line! ctx (- sx 3) (+ sy 3) (- sx 1) (- sy 1) faint-gold 20)
      ;; Uneven scribbled sunbeams
      (doseq [[dx0 dy0 dx1 dy1 s]
              [[0 -12 1 -19 21] [10 -9 16 -14 22] [13 0 21 1 23] [10 9 15 15 24]
               [0 12 -1 19 25] [-10 9 -16 14 26] [-13 0 -20 -2 27] [-10 -9 -15 -15 28]]]
        (sketch-line! ctx (+ sx dx0) (+ sy dy0) (+ sx dx1) (+ sy dy1) faint-gold s)))

    ;; 2. Faint drifting loopy scribble clouds
    (doseq [{:keys [x y w speed id]} sky-clouds]
      (let [span (+ vw 120)
            cx   (js/Math.floor (- (mod (+ x (* t speed)) span) 70))
            h    11]
        ;; Pale sky-blue pencil interior hatch
        (sketch-hatch-rect! ctx (+ cx 3) (+ y 2) (- w 6) (- h 2) 4 faint-blue)
        ;; Loose bumpy scribble outline
        (sketch-hline! ctx cx (+ y h) w faint-blue (+ id 30))
        (sketch-line! ctx cx (+ y h) (+ cx 4) (+ y 3) faint-blue (+ id 31))
        (sketch-line! ctx (+ cx 4) (+ y 3) (+ cx (quot w 3)) y faint-blue (+ id 32))
        (sketch-line! ctx (+ cx (quot w 3)) y (+ cx (quot (* w 2) 3)) (+ y 2) faint-blue (+ id 33))
        (sketch-line! ctx (+ cx (quot (* w 2) 3)) (+ y 2) (- (+ cx w) 4) (+ y 4) faint-blue (+ id 34))
        (sketch-line! ctx (- (+ cx w) 4) (+ y 4) (+ cx w) (+ y h) faint-blue (+ id 35))))

    ;; 3. Scattered faint sky scribbles (stars, spirals, birds, zigzags, loops)
    (doseq [{:keys [x y kind id]} sky-marks]
      (let [mx (js/Math.floor (- (mod (- x (* cam-x 0.14)) (+ vw 80)) 40))]
        (case kind
          :star
          (do
            (sketch-line! ctx (- mx 3) y (+ mx 3) y faint-ink (+ id 40))
            (sketch-line! ctx mx (- y 3) mx (+ y 3) faint-ink (+ id 41))
            (sketch-line! ctx (- mx 2) (- y 2) (+ mx 2) (+ y 2) softer-ink (+ id 42))
            (sketch-line! ctx (+ mx 2) (- y 2) (- mx 2) (+ y 2) softer-ink (+ id 43)))

          :spiral
          (do
            (sketch-line! ctx (- mx 4) (- y 4) (+ mx 4) (- y 4) softer-ink (+ id 50))
            (sketch-line! ctx (+ mx 4) (- y 4) (+ mx 4) (+ y 3) softer-ink (+ id 51))
            (sketch-line! ctx (+ mx 4) (+ y 3) (- mx 3) (+ y 3) softer-ink (+ id 52))
            (sketch-line! ctx (- mx 3) (+ y 3) (- mx 3) (- y 2) softer-ink (+ id 53))
            (sketch-line! ctx (- mx 3) (- y 2) (+ mx 1) (- y 2) softer-ink (+ id 54))
            (sketch-line! ctx (+ mx 1) (- y 2) (+ mx 1) (+ y 1) softer-ink (+ id 55)))

          :bird
          (do
            (sketch-line! ctx (- mx 5) (- y 1) (- mx 2) (- y 3) faint-ink (+ id 60))
            (sketch-line! ctx (- mx 2) (- y 3) mx y faint-ink (+ id 61))
            (sketch-line! ctx mx y (+ mx 2) (- y 3) faint-ink (+ id 62))
            (sketch-line! ctx (+ mx 2) (- y 3) (+ mx 5) (- y 1) faint-ink (+ id 63)))

          :zigzag
          (do
            (sketch-line! ctx (- mx 6) y (- mx 3) (- y 4) softer-ink (+ id 70))
            (sketch-line! ctx (- mx 3) (- y 4) mx (+ y 1) softer-ink (+ id 71))
            (sketch-line! ctx mx (+ y 1) (+ mx 3) (- y 4) softer-ink (+ id 72))
            (sketch-line! ctx (+ mx 3) (- y 4) (+ mx 6) y softer-ink (+ id 73)))

          :loop
          (do
            (sketch-line! ctx (- mx 5) (+ y 2) (- mx 2) (- y 3) softer-ink (+ id 80))
            (sketch-line! ctx (- mx 2) (- y 3) (+ mx 2) (- y 3) softer-ink (+ id 81))
            (sketch-line! ctx (+ mx 2) (- y 3) (+ mx 4) (+ y 1) softer-ink (+ id 82))
            (sketch-line! ctx (+ mx 4) (+ y 1) (- mx 1) (+ y 3) softer-ink (+ id 83))
            (sketch-line! ctx (- mx 1) (+ y 3) (- mx 4) y softer-ink (+ id 84))))))

    ;; 4. Distant faint rolling hills / doodle mountains (parallax 0.25)
    (let [ox (* cam-x 0.25)]
      (doseq [{:keys [x w h id]} hills]
        (let [hx   (js/Math.floor (- x ox))
              peak (+ hx (quot w 2))
              top  (- ground-y h)]
          (when (and (> (+ hx w) -10) (< hx (+ vw 10)))
            (sketch-line! ctx hx ground-y peak top softer-ink (+ id 100))
            (sketch-line! ctx peak top (+ hx w) ground-y softer-ink (+ id 101))
            ;; Faint pencil shading strokes on the right slope
            (dotimes [k 4]
              (let [sy (+ top 6 (* k 8))
                    sx (+ peak 3 (* k 5))]
                (when (< sy (- ground-y 4))
                  (sketch-line! ctx sx sy (+ sx 10) (+ sy 6) softer-ink (+ id 110 k)))))))))

    ;; 5. Midground faint crooked doodle houses, scribble trees & squiggles (parallax 0.52)
    (let [ox (* cam-x 0.52)]
      (doseq [{:keys [kind x w h id]} scenery]
        (let [sx (js/Math.floor (- x ox))]
          (when (and (> (+ sx w) -24) (< sx (+ vw 24)))
            (case kind
              :house
              (let [wall-h (js/Math.floor (* h 0.62))
                    roof-h (- h wall-h)
                    top-y  (- ground-y wall-h)
                    apex-x (+ sx (quot w 2) (if (even? id) -2 2))
                    apex-y (- ground-y h)]
                ;; Faint colored-pencil roof shading
                (sketch-hatch-rect! ctx (+ sx 6) (+ apex-y (quot roof-h 2)) (- w 12) (quot roof-h 2) 4 faint-red)
                ;; Crooked house walls
                (sketch-vline! ctx sx top-y wall-h faint-ink (+ id 200))
                (sketch-vline! ctx (+ sx w) (+ top-y 1) (- wall-h 1) faint-ink (+ id 201))
                (sketch-hline! ctx (- sx 2) top-y (+ w 4) faint-ink (+ id 202))
                ;; Crooked pitched roof
                (sketch-line! ctx (- sx 4) (+ top-y 2) apex-x apex-y faint-ink (+ id 203))
                (sketch-line! ctx apex-x apex-y (+ sx w 4) (+ top-y 2) faint-ink (+ id 204))
                ;; Leaning chimney + curly faint smoke scribble
                (let [chx (+ sx (quot (* w 3) 4))
                      chy (+ apex-y 5)]
                  (sketch-vline! ctx chx (- chy 8) 9 faint-ink (+ id 205))
                  (sketch-vline! ctx (+ chx 5) (- chy 8) 10 faint-ink (+ id 206))
                  (sketch-hline! ctx (- chx 1) (- chy 8) 7 faint-ink (+ id 207))
                  (sketch-line! ctx (+ chx 2) (- chy 10) (+ chx 6) (- chy 15) softer-ink (+ id 208))
                  (sketch-line! ctx (+ chx 6) (- chy 15) (+ chx 3) (- chy 20) softer-ink (+ id 209))
                  (sketch-line! ctx (+ chx 3) (- chy 20) (+ chx 8) (- chy 24) softer-ink (+ id 210)))
                ;; Wobbly door & cross-paned doodle windows
                (let [dx (+ sx (quot w 2) -5)
                      dy (- ground-y 14)]
                  (sketch-vline! ctx dx dy 14 softer-ink (+ id 211))
                  (sketch-vline! ctx (+ dx 9) dy 14 softer-ink (+ id 212))
                  (sketch-hline! ctx dx dy 9 softer-ink (+ id 213)))
                (doseq [wx [(+ sx 6) (+ sx w -14)]]
                  (let [wy (+ top-y 6)]
                    (when (> w 44)
                      (sketch-hline! ctx wx wy 8 faint-ink (+ id 214 wx))
                      (sketch-hline! ctx wx (+ wy 8) 8 faint-ink (+ id 215 wx))
                      (sketch-vline! ctx wx wy 8 faint-ink (+ id 216 wx))
                      (sketch-vline! ctx (+ wx 8) wy 8 faint-ink (+ id 217 wx))
                      (sketch-hline! ctx wx (+ wy 4) 8 softer-ink (+ id 218 wx))
                      (sketch-vline! ctx (+ wx 4) wy 8 softer-ink (+ id 219 wx))))))

              :tree
              ;; Loopy lollipop scribble tree
              (let [cx     (+ sx (quot w 2))
                    trunk  (js/Math.floor (* h 0.45))
                    top-y  (- ground-y h)
                    crown  (- h trunk)
                    r      (quot w 2)]
                ;; Faint green pencil hatching inside crown
                (sketch-hatch-rect! ctx (+ sx 3) (+ top-y 3) (- w 6) (- crown 4) 4 faint-green)
                ;; Sketchy trunk
                (sketch-vline! ctx (- cx 2) (- ground-y trunk) trunk faint-ink (+ id 240))
                (sketch-vline! ctx (+ cx 2) (- ground-y trunk) trunk faint-ink (+ id 241))
                ;; Loose circular scribble loops for foliage
                (sketch-line! ctx (- cx r) (+ top-y (quot crown 2)) (- cx (quot r 2)) top-y faint-green (+ id 242))
                (sketch-line! ctx (- cx (quot r 2)) top-y (+ cx (quot r 2)) (+ top-y 1) faint-green (+ id 243))
                (sketch-line! ctx (+ cx (quot r 2)) (+ top-y 1) (+ cx r) (+ top-y (quot crown 2)) faint-green (+ id 244))
                (sketch-line! ctx (+ cx r) (+ top-y (quot crown 2)) (+ cx (quot r 2)) (+ top-y crown) faint-green (+ id 245))
                (sketch-line! ctx (+ cx (quot r 2)) (+ top-y crown) (- cx (quot r 2)) (+ top-y crown) faint-green (+ id 246))
                (sketch-line! ctx (- cx (quot r 2)) (+ top-y crown) (- cx r) (+ top-y (quot crown 2)) faint-green (+ id 247))
                ;; Inner scribble curl inside foliage
                (sketch-line! ctx (- cx 5) (+ top-y 6) (+ cx 5) (+ top-y 9) faint-green (+ id 248))
                (sketch-line! ctx (+ cx 5) (+ top-y 9) (- cx 4) (+ top-y 15) faint-green (+ id 249)))

              :pine
              ;; Zig-zag hand-drawn doodle spruce
              (let [cx    (+ sx (quot w 2))
                    top-y (- ground-y h)]
                (sketch-vline! ctx cx (- ground-y 10) 10 faint-ink (+ id 260))
                (sketch-line! ctx cx top-y (- cx (quot w 2)) (- ground-y 9) faint-green (+ id 261))
                (sketch-line! ctx cx top-y (+ cx (quot w 2)) (- ground-y 9) faint-green (+ id 262))
                (sketch-hline! ctx (- cx (quot w 2)) (- ground-y 9) w faint-green (+ id 263))
                ;; Inner zig-zag scribble branches
                (sketch-line! ctx (- cx 5) (+ top-y 12) (+ cx 6) (+ top-y 18) faint-green (+ id 264))
                (sketch-line! ctx (+ cx 6) (+ top-y 18) (- cx 8) (+ top-y 26) faint-green (+ id 265))
                (sketch-line! ctx (- cx 8) (+ top-y 26) (+ cx 9) (+ top-y 35) faint-green (+ id 266)))

              :squiggle
              ;; Playful loose pencil scribble tangle / doodle fence in the background
              (let [base (- ground-y 3)]
                (sketch-line! ctx sx base (+ sx 7) (- base h) softer-ink (+ id 280))
                (sketch-line! ctx (+ sx 7) (- base h) (+ sx 13) (- base 4) softer-ink (+ id 281))
                (sketch-line! ctx (+ sx 13) (- base 4) (+ sx 21) (- base (quot (* h 3) 4)) softer-ink (+ id 282))
                (sketch-line! ctx (+ sx 21) (- base (quot (* h 3) 4)) (+ sx w) (- base 2) softer-ink (+ id 283))))))))))

(defn- draw-drawing-street!
  "Draws the hand-drawn sketchbook ground line, hatched curb, sketchy road lane, and doodle grass tufts."
  [^js ctx vw cam-x {:keys [grass]}]
  (let [ink      "#262c3b"
        ink-soft "rgba(42, 48, 66, 0.42)"
        ink-pale "rgba(62, 70, 92, 0.24)"
        off      (js/Math.floor (mod cam-x 16))]
    ;; Subtle warm paper shading for sidewalk & road lane
    (rect! ctx 0 ground-y vw 8 "#efe7d6")
    (rect! ctx 0 (+ ground-y 8) vw (- virtual-height ground-y 8) "#eae0cc")
    ;; Faint doodle grass tufts & pebbles along the back edge of the ground line
    (doseq [{:keys [x kind id]} grass]
      (let [gx (js/Math.floor (- x cam-x))]
        (when (and (> gx -10) (< gx (+ vw 10)))
          (if (= kind :tuft)
            (do
              (sketch-line! ctx gx ground-y (- gx 2) (- ground-y 4) ink-soft (+ id 310))
              (sketch-line! ctx gx ground-y gx (- ground-y 5) ink-soft (+ id 311))
              (sketch-line! ctx gx ground-y (+ gx 3) (- ground-y 4) ink-soft (+ id 312)))
            (do
              (rect! ctx gx (- ground-y 2) 3 1 ink-soft)
              (rect! ctx (+ gx 4) (- ground-y 1) 2 1 ink-pale))))))
    ;; Bold hand-drawn double-stroked wobbly sidewalk ground line
    (let [tile0 (js/Math.floor (/ cam-x 24))]
      (loop [sx (- (mod (js/Math.floor cam-x) 24)) t-idx tile0]
        (when (< sx (+ vw 24))
          (sketch-hline! ctx sx ground-y 25 ink (+ t-idx 400))
          (sketch-hline! ctx sx (+ ground-y 1) 25 ink-soft (+ t-idx 450))
          ;; Road top curb line
          (sketch-hline! ctx sx (+ ground-y 8) 25 ink-soft (+ t-idx 500))
          (recur (+ sx 24) (inc t-idx)))))
    ;; Sketchy diagonal pencil curb cross-hatching under sidewalk line
    (loop [x (- off)]
      (when (< x (+ vw 16))
        (sketch-line! ctx x (+ ground-y 7) (+ x 5) (+ ground-y 2) ink-pale (+ x 600))
        (recur (+ x 9))))
    ;; Sketchy hand-drawn dashed road centerline
    (let [dash-off (js/Math.floor (mod cam-x 40))]
      (loop [x (- dash-off)]
        (when (< x (+ vw 40))
          (sketch-hline! ctx x (+ ground-y 21) 18 ink-soft (+ x 700))
          (sketch-hline! ctx (+ x 1) (+ ground-y 22) 16 ink-pale (+ x 730))
          (recur (+ x 40)))))
    ;; Loose faint horizontal pencil shading strokes on lower road
    (let [s-off (js/Math.floor (mod cam-x 56))]
      (loop [x (- s-off)]
        (when (< x (+ vw 56))
          (sketch-hline! ctx (+ x 4) (+ ground-y 30) 22 ink-pale (+ x 780))
          (sketch-hline! ctx (+ x 28) (+ ground-y 33) 14 ink-pale (+ x 810))
          (recur (+ x 56)))))))

;; ---------------------------------------------------------------------------
;; Aavikko (Desert) world rendering helpers

(defn- draw-desert-sky!
  "Draws a sunlit golden-turquoise desert sky with blazing sun and warm drifting clouds."
  [^js ctx vw t clouds]
  (let [bands [[0   34 "#2985b2"]
               [34  32 "#46a3c4"]
               [66  32 "#75c0cb"]
               [98  30 "#b4d5b6"]
               [128 34 "#e9cc86"]
               [162 44 "#f5b864"]]]
    (doseq [[y h col] bands]
      (rect! ctx 0 y vw h col)))
  ;; Subtle shimmering heat dither lines
  (doseq [by [66 98 128 162]]
    (set! (.-fillStyle ctx) "rgba(255, 245, 210, 0.08)")
    (loop [x 0]
      (when (< x vw)
        (.fillRect ctx x by 2 1)
        (recur (+ x 4)))))
  ;; Blazing golden desert sun in upper right sky
  (let [sx (- vw 68)
        sy 34]
    (rect! ctx (- sx 22) (- sy 22) 44 44 "rgba(255, 232, 140, 0.12)")
    (rect! ctx (- sx 15) (- sy 15) 30 30 "rgba(255, 238, 165, 0.22)")
    (rect! ctx (- sx 9)  (- sy 10) 18 20 "#fff2a8")
    (rect! ctx (- sx 11) (- sy 8)  22 16 "#fff2a8")
    (rect! ctx (- sx 7)  (- sy 7)  14 14 "#fffce0"))
  ;; Warm sunlit wispy desert clouds
  (doseq [{:keys [x y w h speed]} clouds]
    (let [span (+ vw 130)
          cx   (- (mod (+ x (* t (* speed 0.65))) span) 80)]
      (rect! ctx cx y w (max 4 (quot h 2)) "rgba(255, 246, 224, 0.42)")
      (rect! ctx (+ cx 8) (- y 2) (max 6 (- w 16)) 3 "rgba(255, 250, 235, 0.55)"))))

(defn- draw-desert-dunes!
  "Draws distant Egyptian pyramids and rolling sunlit golden sand dunes."
  [^js ctx vw cam-x {:keys [pyramids dunes]}]
  ;; 1. Distant monumental pyramids (parallax 0.20)
  (let [ox (* cam-x 0.20)]
    (doseq [{:keys [x w h]} pyramids]
      (let [px   (js/Math.floor (- x ox))
            half (quot w 2)
            apex (+ px half)
            top  (- ground-y h)]
        (when (and (> (+ px w) -20) (< px (+ vw 20)))
          (loop [row 0]
            (when (< row h)
              (let [span (max 2 (js/Math.floor (* half (/ (inc row) h))))
                    y    (+ top row)]
                ;; Sunlit golden left face & warm ochre shaded right face
                (rect! ctx (- apex span) y span 2 "#e3b566")
                (rect! ctx apex          y span 2 "#b8823c")
                ;; Subtle stepped stone course lines
                (when (zero? (mod row 8))
                  (rect! ctx (- apex span) y (* span 2) 1 "rgba(130, 86, 36, 0.28)")))
              (recur (+ row 2))))))))
  ;; 2. Rolling mid-distant sand dunes (parallax 0.36)
  (let [ox (* cam-x 0.36)]
    (doseq [{:keys [x w h]} dunes]
      (let [dx   (js/Math.floor (- x ox))
            half (quot w 2)
            mid  (+ dx half)]
        (when (and (> (+ dx w) -20) (< dx (+ vw 20)))
          (loop [row 0]
            (when (< row h)
              (let [u    (/ (inc row) h)
                    span (max 4 (js/Math.floor (* half (js/Math.sqrt u))))
                    y    (+ (- ground-y h) row)]
                (rect! ctx (- mid span) y (* span 2) 2 "#e8bd72")
                (rect! ctx (+ mid 2)    y (max 2 (- span 2)) 2 "#d4a052"))
              (recur (+ row 2)))))))))

(defn- draw-desert-scenery!
  "Draws midground desert palms, saguaro cacti, mud-brick desert huts, and ancient obelisks."
  [^js ctx cam-x vw t scenery]
  (doseq [{:keys [kind x w h id]} scenery]
    (let [sx (js/Math.floor (- x cam-x))]
      (when (and (> (+ sx w) -36) (< sx (+ vw 36)))
        (case kind
          :palm
          (let [lean  (if (even? id) 1 -1)
                sway  (js/Math.round (* (js/Math.sin (+ (* t 1.6) id)) 1.2))
                top-y (- ground-y h)
                top-x (+ sx 18 (* lean 8) sway)]
            ;; Curved segmented palm trunk
            (dotimes [k 10]
              (let [u  (/ k 10.0)
                    tx (+ sx 18 (js/Math.round (* lean 8 u u)) (js/Math.round (* sway u)))
                    ty (- ground-y (js/Math.floor (* h u)) 5)]
                (rect! ctx (- tx 2) ty 5 6 (if (even? k) "#7d5430" "#694425"))
                (rect! ctx (- tx 2) ty 2 6 "#946840")))
            ;; Coconuts tucked under palm crown
            (rect! ctx (- top-x 3) (+ top-y 3) 3 3 "#4f3218")
            (rect! ctx (+ top-x 1) (+ top-y 4) 3 3 "#5c3b1e")
            ;; Lush arching emerald palm fronds
            (rect! ctx (- top-x 16) (+ top-y 1) 14 3 "#2e7d47")
            (rect! ctx (- top-x 19) (+ top-y 4) 8  3 "#256639")
            (rect! ctx (- top-x 12) (- top-y 3) 12 3 "#469e5c")
            (rect! ctx (+ top-x 2)  (+ top-y 1) 15 3 "#2e7d47")
            (rect! ctx (+ top-x 11) (+ top-y 4) 8  3 "#256639")
            (rect! ctx (+ top-x 1)  (- top-y 3) 12 3 "#469e5c")
            (rect! ctx (- top-x 5)  (- top-y 6) 10 4 "#59b56e"))

          :cactus
          (let [cx    (+ sx 10)
                top-y (- ground-y h)]
            ;; Main ribbed green saguaro trunk
            (rect! ctx (- cx 3) top-y 6 h "#347d44")
            (rect! ctx (- cx 2) (+ top-y 1) 2 (- h 1) "#4da35e")
            (rect! ctx (+ cx 1) (+ top-y 2) 1 (- h 2) "#245930")
            ;; Left & right raised cactus arms
            (rect! ctx (- cx 10) (+ top-y 12) 7 4 "#347d44")
            (rect! ctx (- cx 10) (+ top-y 5)  4 10 "#347d44")
            (rect! ctx (- cx 9)  (+ top-y 6)  1 8  "#4da35e")
            (rect! ctx (+ cx 3)  (+ top-y 16) 7 4 "#347d44")
            (rect! ctx (+ cx 6)  (+ top-y 9)  4 10 "#347d44")
            (rect! ctx (+ cx 7)  (+ top-y 10) 1 8  "#4da35e")
            ;; Tiny desert cactus blossom on top
            (rect! ctx (- cx 1) (- top-y 2) 3 2 "#ff7b8a"))

          :hut
          (let [top (- ground-y h)]
            ;; Warm sandstone / adobe desert hut with rounded doorway & cloth awning
            (rect! ctx sx top w h "#d9ad6c")
            (rect! ctx (+ sx w -8) top 8 h "#b58648")
            (rect! ctx (- sx 2) (- top 3) (+ w 4) 4 "#e8c589")
            ;; Timber roof beams poking out
            (doseq [bx (range (+ sx 4) (+ sx w -4) 10)]
              (rect! ctx bx (+ top 2) 2 2 "#6b4728"))
            ;; Shaded arched doorway
            (let [dx (+ sx (quot w 2) -6)]
              (rect! ctx dx (- ground-y 18) 12 18 "#47301c")
              (rect! ctx (+ dx 2) (- ground-y 20) 8 3 "#47301c"))
            ;; Striped desert market canopy awning
            (rect! ctx (+ sx 4) (+ top 8) (- w 8) 4 "#c94a38")
            (doseq [ax (range (+ sx 6) (+ sx w -6) 6)]
              (rect! ctx ax (+ top 8) 3 4 "#f7eed2")))

          :obelisk
          (let [top (- ground-y h)]
            ;; Weathered ancient sandstone obelisk with golden pyramidion cap
            (rect! ctx (+ sx 2) (+ top 8) 14 (- h 8) "#d4a65e")
            (rect! ctx (+ sx 11) (+ top 8) 5 (- h 8) "#ad7f3e")
            ;; Golden cap
            (rect! ctx (+ sx 4) (+ top 4) 10 4 "#f2c541")
            (rect! ctx (+ sx 6) (+ top 1) 6  3 "#ffe27a")
            (rect! ctx (+ sx 8) top       2  1 "#fff5b8")
            ;; Faint carved hieroglyph stripes
            (doseq [gy (range (+ top 14) (- ground-y 8) 7)]
              (rect! ctx (+ sx 5) gy 4 2 "rgba(110, 74, 34, 0.35)"))))))))

(defn- draw-desert-street!
  "Draws a wide sunlit golden sand floor and sandy caravan track with wind ripples and footprints."
  [^js ctx vw cam-x]
  ;; Sunlit desert sand horizon & packed sandy caravan track
  (rect! ctx 0 ground-y vw 8 "#e8be72")
  (rect! ctx 0 (+ ground-y 1) vw 2 "#f5d38c")
  (rect! ctx 0 (+ ground-y 8) vw (- virtual-height ground-y 8) "#dba95c")
  (rect! ctx 0 (+ ground-y 10) vw 2 "#c99245")
  ;; Gentle wind-blown sand ripples across the desert track
  (let [off (js/Math.floor (mod cam-x 32))]
    (loop [x (- off)]
      (when (< x (+ vw 32))
        (rect! ctx (+ x 2)  (+ ground-y 5)  12 1 "#cfa054")
        (rect! ctx (+ x 14) (+ ground-y 15) 14 1 "#ebb96c")
        (rect! ctx (+ x 6)  (+ ground-y 26) 16 1 "#c78f42")
        (rect! ctx (+ x 20) (+ ground-y 32) 10 1 "#ebb96c")
        ;; Faint camel hoofprints / caravan trail along the sand road
        (rect! ctx (+ x 4)  (+ ground-y 20) 4 2 "rgba(145, 96, 38, 0.32)")
        (rect! ctx (+ x 18) (+ ground-y 23) 4 2 "rgba(145, 96, 38, 0.28)")
        (recur (+ x 32))))))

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

(defn- draw-dumpster-put-hint! [^js ctx x y t]
  (let [bob (if (> (js/Math.sin (* t 8)) 0) 1 0)
        hy  (+ y bob)]
    (rect! ctx (- x 4) (- hy 9) 9 9 "rgba(18, 22, 34, 0.85)")
    ;; Pixel down-arrow in bright lime
    (rect! ctx x       (- hy 8) 1 7 "#b8f26b")
    (rect! ctx (- x 2) (- hy 4) 5 1 "#b8f26b")
    (rect! ctx (- x 1) (- hy 3) 3 1 "#b8f26b")))

(defn- draw-dumpster-lift-hint! [^js ctx x y t]
  (let [bob (if (> (js/Math.sin (* t 8)) 0) -1 0)
        hy  (+ y bob)]
    (rect! ctx (- x 4) (- hy 9) 9 9 "rgba(18, 22, 34, 0.85)")
    ;; Pixel up-arrow in bright lime
    (rect! ctx x       (- hy 8) 1 7 "#b8f26b")
    (rect! ctx (- x 1) (- hy 7) 3 1 "#b8f26b")
    (rect! ctx (- x 2) (- hy 6) 5 1 "#b8f26b")))

(defn- draw-dumpster!
  "Draws a large wheeled steel dumpster anchored at bottom-center (bin.x, ground-y).
  When occupied, the lid flips open and the trapped citizen or police officer peeks comically out."
  [^js ctx ^js bin cam-x vw t put-hint? lift-hint?]
  (let [sx (js/Math.floor (- (.-x bin) cam-x))]
    (when (and (> sx -36) (< sx (+ vw 36)))
      (let [^js occ  (.-occupant bin)
            shk      (or (.-shake bin) 0)
            rattle?  (and occ (< (mod (+ t (* (.-id bin) 0.7)) 2.1) 0.34))
            jitter   (cond
                       (> shk 0) (js/Math.round (* (js/Math.sin (* t 48)) 1.5))
                       rattle?   (if (< (mod t 0.12) 0.06) -1 1)
                       :else     0)
            bx       (+ sx jitter)
            by       ground-y]
        ;; Ground shadow
        (rect! ctx (- sx 13) (+ by 1) 26 3 "rgba(10, 12, 18, 0.42)")
        ;; Caster wheels underneath
        (rect! ctx (- bx 10) (- by 3) 3 3 "#1a1e28")
        (rect! ctx (- bx 9)  (- by 2) 1 1 "#6e778c")
        (rect! ctx (+ bx 7)  (- by 3) 3 3 "#1a1e28")
        (rect! ctx (+ bx 8)  (- by 2) 1 1 "#6e778c")

        ;; When occupied: open lid tilted up behind + trapped person/officer peeking out
        (when occ
          (let [bob    (if rattle? -1 (if (> (js/Math.sin (+ (* t 3.2) (.-id bin))) 0.3) -1 0))
                wave   (if rattle? (if (< (mod t 0.16) 0.08) -2 0) 0)
                head-y (+ (- by 27) bob)]
            ;; Dark open bin interior + propped-open lid leaning back-left
            (rect! ctx (- bx 12) (- by 21) 24 4 "#15211e")
            (rect! ctx (- bx 14) (- by 28) 4  9 "#355e53")
            (rect! ctx (- bx 13) (- by 28) 2  8 "#4f8274")
            (if (= (.-kind occ) "officer")
              ;; Trapped police officer peeking over the rim
              (do
                ;; Shoulders inside rim
                (rect! ctx (- bx 4) (- by 21) 8 4 "#24437a")
                ;; Tiny hands gripping / waving above rim
                (rect! ctx (- bx 7) (+ (- by 22) wave) 3 3 "#f0c3a0")
                (rect! ctx (+ bx 4) (+ (- by 22) (- wave)) 3 3 "#f0c3a0")
                ;; Head + worried eyes + open mouth
                (rect! ctx (- bx 3) head-y 7 7 "#f0c3a0")
                (rect! ctx (- bx 3) head-y 2 7 "#cfa07e")
                (rect! ctx (- bx 1) (+ head-y 2) 1 2 "#1b1e26")
                (rect! ctx (+ bx 2) (+ head-y 2) 1 2 "#1b1e26")
                (rect! ctx bx       (+ head-y 5) 2 2 "#3a1e1e")
                ;; Police cap + gold badge
                (rect! ctx (- bx 4) (- head-y 2) 9 3 "#1b335e")
                (rect! ctx (- bx 3) (- head-y 3) 7 1 "#264780")
                (rect! ctx bx       (- head-y 2) 2 1 "#ffd54f"))
              ;; Trapped citizen peeking over the rim
              (let [{:keys [skin skin-d hair hat coat]} (.-outfit occ)]
                ;; Jacket shoulders inside rim
                (rect! ctx (- bx 4) (- by 21) 8 4 coat)
                ;; Hands gripping / waving above rim
                (rect! ctx (- bx 7) (+ (- by 22) wave) 3 3 skin)
                (rect! ctx (+ bx 4) (+ (- by 22) (- wave)) 3 3 skin)
                ;; Head + startled face
                (rect! ctx (- bx 3) head-y 7 7 skin)
                (rect! ctx (- bx 3) head-y 2 7 skin-d)
                (rect! ctx (- bx 1) (+ head-y 2) 1 2 "#1b1e26")
                (rect! ctx (+ bx 2) (+ head-y 2) 1 2 "#1b1e26")
                (rect! ctx bx       (+ head-y 5) 2 2 "#3a1e1e")
                ;; Hair or hat
                (if hat
                  (do (rect! ctx (- bx 4) (- head-y 2) 9 3 hat)
                      (rect! ctx (- bx 2) (- head-y 3) 5 1 hat))
                  (rect! ctx (- bx 4) (- head-y 1) 9 3 hair))))))

        ;; Main big steel dumpster front body (drawn IN FRONT of occupant so they sit inside!)
        (rect! ctx (- bx 12) (- by 19) 24 16 "#2e574c")
        (rect! ctx (- bx 12) (- by 19) 4  16 "#214038")
        (rect! ctx (+ bx 9)  (- by 19) 3  16 "#3b6e60")
        ;; Heavy steel top rim lip
        (rect! ctx (- bx 13) (- by 20) 26 2 "#4f8576")
        (rect! ctx (- bx 13) (- by 18) 26 1 "#1c332d")
        ;; Vertical steel reinforcement ribs
        (rect! ctx (- bx 7) (- by 17) 2 12 "#203b34")
        (rect! ctx (- bx 1) (- by 17) 2 12 "#203b34")
        (rect! ctx (+ bx 5) (- by 17) 2 12 "#203b34")
        ;; Side lift pockets & bright yellow warning stripe so big bins stand out clearly
        (rect! ctx (- bx 13) (- by 13) 2 4 "#1a2b27")
        (rect! ctx (+ bx 11) (- by 13) 2 4 "#1a2b27")
        (rect! ctx (- bx 11) (- by 6)  22 2 "#d4a83b")
        (rect! ctx (- bx 9)  (- by 6)  3  2 "#232a30")
        (rect! ctx (- bx 2)  (- by 6)  3  2 "#232a30")
        (rect! ctx (+ bx 5)  (- by 6)  3  2 "#232a30")

        ;; Closed lid when empty
        (when-not occ
          (rect! ctx (- bx 13) (- by 22) 26 2 "#3c695d")
          (rect! ctx (- bx 12) (- by 23) 24 1 "#589182")
          (rect! ctx (- bx 3)  (- by 23) 6  1 "#1d2d29"))))))

(defn- draw-snowpile!
  "Draws a big fluffy snowpile (winter equivalent of the big dumpster) anchored at (bin.x, ground-y).
  When occupied, the trapped citizen or police officer pokes comically out of the snowdrift."
  [^js ctx ^js bin cam-x vw t]
  (let [sx (js/Math.floor (- (.-x bin) cam-x))]
    (when (and (> sx -36) (< sx (+ vw 36)))
      (let [^js occ  (.-occupant bin)
            shk      (or (.-shake bin) 0)
            rattle?  (and occ (< (mod (+ t (* (.-id bin) 0.7)) 2.1) 0.34))
            jitter   (cond
                       (> shk 0) (js/Math.round (* (js/Math.sin (* t 48)) 1.5))
                       rattle?   (if (< (mod t 0.12) 0.06) -1 1)
                       :else     0)
            bx       (+ sx jitter)
            by       ground-y]
        ;; Soft cool winter shadow under the snowdrift
        (rect! ctx (- sx 15) (+ by 1) 30 3 "rgba(18, 34, 58, 0.35)")
        ;; Back snow ridge behind occupant
        (rect! ctx (- bx 12) (- by 16) 24 16 "#b9d4ec")
        (rect! ctx (- bx 9)  (- by 19) 18 5  "#d4e8f8")

        ;; When occupied: trapped citizen or police officer poking out of the snowpile!
        (when occ
          (let [bob    (if rattle? -1 (if (> (js/Math.sin (+ (* t 3.2) (.-id bin))) 0.3) -1 0))
                wave   (if rattle? (if (< (mod t 0.16) 0.08) -2 0) 0)
                head-y (+ (- by 26) bob)]
            (if (= (.-kind occ) "officer")
              (do
                ;; Winter police parka shoulders + fur collar + scarf + dark mittens
                (rect! ctx (- bx 4) (- by 20) 8 5 "#1b335e")
                (rect! ctx (- bx 4) (- by 20) 8 2 "#d6e2f0")
                (rect! ctx (- bx 2) (- by 19) 4 2 "#63b3ed")
                (rect! ctx (- bx 8) (+ (- by 21) wave) 3 3 "#1a2742")
                (rect! ctx (+ bx 5) (+ (- by 21) (- wave)) 3 3 "#1a2742")
                (rect! ctx (- bx 3) head-y 7 7 "#f0c3a0")
                (rect! ctx (- bx 3) head-y 2 7 "#cfa07e")
                (rect! ctx (- bx 1) (+ head-y 2) 1 2 "#1b1e26")
                (rect! ctx (+ bx 2) (+ head-y 2) 1 2 "#1b1e26")
                (rect! ctx bx       (+ head-y 5) 2 2 "#3a1e1e")
                ;; Police winter fur ushanka hat with earflaps + gold badge
                (rect! ctx (- bx 4) (- head-y 3) 9 4 "#1b335e")
                (rect! ctx (- bx 5) head-y       2 4 "#243f70")
                (rect! ctx (+ bx 4) head-y       2 4 "#243f70")
                (rect! ctx (- bx 3) (- head-y 2) 7 2 "#d6e2f0")
                (rect! ctx bx       (- head-y 2) 2 1 "#ffd54f")
                ;; Cute tuft of snow resting on top of their fur hat!
                (rect! ctx (- bx 2) (- head-y 4) 5 1 "#f5fbff"))
              (let [{:keys [skin skin-d hat coat coat-d]} (.-outfit occ)
                    scarf  (if (even? (or (.-id occ) 0)) "#e0485a" "#38b2ac")
                    beanie (or hat (if (even? (or (.-id occ) 0)) "#d94f5c" "#3b82b8"))]
                ;; Puffy winter parka + cozy scarf + warm mittens
                (rect! ctx (- bx 4) (- by 20) 8 5 coat)
                (rect! ctx (- bx 4) (- by 20) 8 2 scarf)
                (rect! ctx (- bx 8) (+ (- by 21) wave) 3 3 coat-d)
                (rect! ctx (+ bx 5) (+ (- by 21) (- wave)) 3 3 coat-d)
                (rect! ctx (- bx 3) head-y 7 7 skin)
                (rect! ctx (- bx 3) head-y 2 7 skin-d)
                (rect! ctx (- bx 1) (+ head-y 2) 1 2 "#1b1e26")
                (rect! ctx (+ bx 2) (+ head-y 2) 1 2 "#1b1e26")
                (rect! ctx bx       (+ head-y 5) 2 2 "#3a1e1e")
                ;; Warm knitted winter beanie + pom-pom
                (rect! ctx (- bx 4) (- head-y 2) 9 3 beanie)
                (rect! ctx (- bx 3) (- head-y 3) 7 1 beanie)
                (rect! ctx (- bx 1) (- head-y 5) 3 2 "#f5fbff")))))

        ;; Foreground chunky stepped snowpile body (drawn IN FRONT of occupant!)
        (rect! ctx (- bx 15) (- by 5)  30 5 "#b3cfe8")
        (rect! ctx (- bx 14) (- by 9)  28 7 "#cde2f5")
        (rect! ctx (- bx 12) (- by 14) 24 8 "#e2f1fc")
        (rect! ctx (- bx 9)  (- by 17) 18 5 "#eff8ff")
        (when-not occ
          (rect! ctx (- bx 6) (- by 20) 12 4 "#f5fbff")
          (rect! ctx (- bx 3) (- by 21) 6  2 "#ffffff"))
        ;; Crisp snow highlights & frost sparkles
        (rect! ctx (- bx 10) (- by 12) 6 2 "#f7fcff")
        (rect! ctx (+ bx 4)  (- by 10) 5 2 "#c1dbf0")
        (rect! ctx (- bx 6)  (- by 6)  8 2 "#c1dbf0")
        (rect! ctx (- bx 7)  (- by 16) 2 1 "#ffffff")
        (rect! ctx (+ bx 6)  (- by 13) 1 1 "#ffffff")))))

(defn- draw-sketch-box!
  "Draws a hand-drawn wobbly square box (neliö) for the Piirustus world, replacing dumpsters and snowpiles.
  When occupied, the trapped citizen or officer pokes comically out the top of the drawn square."
  [^js ctx ^js bin cam-x vw t]
  (let [sx (js/Math.floor (- (.-x bin) cam-x))]
    (when (and (> sx -36) (< sx (+ vw 36)))
      (let [^js occ  (.-occupant bin)
            bid      (or (.-id bin) 0)
            shk      (or (.-shake bin) 0)
            rattle?  (and occ (< (mod (+ t (* bid 0.7)) 2.1) 0.34))
            jitter   (cond
                       (> shk 0) (js/Math.round (* (js/Math.sin (* t 48)) 1.5))
                       rattle?   (if (< (mod t 0.12) 0.06) -1 1)
                       :else     0)
            boil     (mod (js/Math.floor (+ (* t 4.0) bid)) 2)
            bx       (+ sx jitter)
            by       ground-y
            sz       24
            left     (- bx 12)
            top      (- by sz)
            ink      "#222736"
            ink-soft "rgba(38, 44, 62, 0.45)"
            hatch    "rgba(66, 76, 98, 0.22)"]
        ;; Scribbled graphite ground shadow under the drawn square
        (sketch-hline! ctx (- sx 13) (+ by 1) 27 "rgba(38, 44, 62, 0.32)" (+ bid 900))
        (sketch-hline! ctx (- sx 11) (+ by 2) 23 "rgba(38, 44, 62, 0.18)" (+ bid 905))

        ;; Back interior rim when occupied (behind peeking person/officer)
        (when occ
          (rect! ctx (+ left 1) (+ top 1) (- sz 2) 6 "#e6decb")
          (sketch-hline! ctx (- left 1) (- top 1) (+ sz 2) ink-soft (+ bid 910 boil))
          (let [bob    (if rattle? -1 (if (> (js/Math.sin (+ (* t 3.2) bid)) 0.3) -1 0))
                wave   (if rattle? (if (< (mod t 0.16) 0.08) -2 0) 0)
                head-y (+ (- by 31) bob)]
            (if (= (.-kind occ) "officer")
              (do
                ;; Ink outline + officer shoulders, waving hands, head & peaked cap
                (rect! ctx (- bx 5) (- by 26) 10 4 ink)
                (rect! ctx (- bx 4) (- by 25) 8 3 "#233c69")
                (rect! ctx (- bx 9) (+ (- by 27) wave) 5 5 ink)
                (rect! ctx (- bx 8) (+ (- by 26) wave) 3 3 "#e8ba96")
                (rect! ctx (+ bx 4) (+ (- by 27) (- wave)) 5 5 ink)
                (rect! ctx (+ bx 5) (+ (- by 26) (- wave)) 3 3 "#e8ba96")
                (rect! ctx (- bx 4) (- head-y 1) 9 9 ink)
                (rect! ctx (- bx 3) head-y 7 7 "#f0c3a0")
                (rect! ctx (- bx 1) (+ head-y 2) 1 2 ink)
                (rect! ctx (+ bx 2) (+ head-y 2) 1 2 ink)
                (rect! ctx bx       (+ head-y 5) 2 2 "#3a1e1e")
                (rect! ctx (- bx 5) (- head-y 3) 11 4 ink)
                (rect! ctx (- bx 4) (- head-y 2) 9 2 "#1b335e")
                (rect! ctx bx       (- head-y 2) 2 1 "#ffd54f"))
              (let [{:keys [skin hair hat coat]} (.-outfit occ)]
                ;; Ink outline + citizen shoulders, waving hands, head & hair/hat
                (rect! ctx (- bx 5) (- by 26) 10 4 ink)
                (rect! ctx (- bx 4) (- by 25) 8 3 coat)
                (rect! ctx (- bx 9) (+ (- by 27) wave) 5 5 ink)
                (rect! ctx (- bx 8) (+ (- by 26) wave) 3 3 skin)
                (rect! ctx (+ bx 4) (+ (- by 27) (- wave)) 5 5 ink)
                (rect! ctx (+ bx 5) (+ (- by 26) (- wave)) 3 3 skin)
                (rect! ctx (- bx 4) (- head-y 1) 9 9 ink)
                (rect! ctx (- bx 3) head-y 7 7 skin)
                (rect! ctx (- bx 1) (+ head-y 2) 1 2 ink)
                (rect! ctx (+ bx 2) (+ head-y 2) 1 2 ink)
                (rect! ctx bx       (+ head-y 5) 2 2 "#3a1e1e")
                (rect! ctx (- bx 5) (- head-y 3) 11 4 ink)
                (rect! ctx (- bx 4) (- head-y 2) 9 2 (or hat hair))))
            ;; Hand-drawn panic/rattle accent ticks near the top corners when rattling!
            (when rattle?
              (sketch-line! ctx (- left 5) (- top 6) (- left 2) (- top 3) ink (+ bid 915))
              (sketch-line! ctx (+ left sz 5) (- top 6) (+ left sz 2) (- top 3) ink (+ bid 916)))))

        ;; Foreground drawn square body (warm bright sketchbook paper fill!)
        (rect! ctx left top sz sz "#fcf9f0")
        ;; Subtle diagonal pencil cross-hatching inside the square & shaded right/bottom border
        (sketch-hatch-rect! ctx (+ left 2) (+ top 2) (- sz 4) (- sz 4) 6 "rgba(116, 126, 148, 0.14)")
        (sketch-hatch-rect! ctx (+ left (- sz 7)) (+ top 2) 6 (- sz 3) 3 hatch)
        (sketch-hatch-rect! ctx (+ left 2) (+ top (- sz 6)) (- sz 4) 5 3 hatch)
        ;; Sketchy little doodle crease inside empty square
        (when-not occ
          (sketch-hline! ctx (+ left 3) (+ top 5) (- sz 6) ink-soft (+ bid 920))
          (sketch-line! ctx (+ left 4) (+ top 9) (+ left 9) (+ top 14) "rgba(72, 82, 104, 0.25)" (+ bid 921)))

        ;; Bold double-stroked hand-drawn square outline with slightly overshooting corners!
        (sketch-hline! ctx (- left 2) top (+ sz 4) ink (+ bid 930 boil))
        (sketch-hline! ctx (- left 1) (+ top sz) (+ sz 3) ink (+ bid 931 boil))
        (sketch-vline! ctx left (- top 2) (+ sz 4) ink (+ bid 932 boil))
        (sketch-vline! ctx (+ left sz) (- top 1) (+ sz 3) ink (+ bid 933 boil))
        ;; Loose secondary sketchy double-line stroke for authentic hand-drawn feel
        (sketch-hline! ctx (- left 1) (+ top 1) (+ sz 2) ink-soft (+ bid 940))
        (sketch-vline! ctx (+ left sz -1) top (+ sz 1) ink-soft (+ bid 941))
        (sketch-hline! ctx left (+ top sz -1) (+ sz 1) ink-soft (+ bid 942))))))

(defn- draw-sandpile!
  "Draws a big golden desert sandpile (hiekkakumpare) anchored at (bin.x, ground-y).
  When occupied, the trapped desert-dressed citizen or officer pokes comically out of the sand."
  [^js ctx ^js bin cam-x vw t]
  (let [sx (js/Math.floor (- (.-x bin) cam-x))]
    (when (and (> sx -36) (< sx (+ vw 36)))
      (let [^js occ (.-occupant bin)
            bid     (or (.-id bin) 0)
            shk     (or (.-shake bin) 0)
            rattle? (and occ (< (mod (+ t (* bid 0.7)) 2.1) 0.34))
            jitter  (cond
                      (> shk 0) (js/Math.round (* (js/Math.sin (* t 48)) 1.5))
                      rattle?   (if (< (mod t 0.12) 0.06) -1 1)
                      :else     0)
            bx      (+ sx jitter)
            by      ground-y]
        ;; Warm desert shadow under the sandpile
        (rect! ctx (- sx 15) (+ by 1) 30 3 "rgba(110, 72, 26, 0.36)")
        ;; Back sand ridge behind occupant
        (rect! ctx (- bx 12) (- by 16) 24 16 "#c28c40")
        (rect! ctx (- bx 9)  (- by 19) 18 5  "#d9a555")

        ;; When occupied: trapped desert-dressed citizen or police officer poking out of the sand!
        (when occ
          (let [bob    (if rattle? -1 (if (> (js/Math.sin (+ (* t 3.2) bid)) 0.3) -1 0))
                wave   (if rattle? (if (< (mod t 0.16) 0.08) -2 0) 0)
                head-y (+ (- by 26) bob)]
            (if (= (.-kind occ) "officer")
              (do
                ;; Khaki desert police tunic + blue stripe + waving arms
                (rect! ctx (- bx 4) (- by 20) 8 5 "#c9ad78")
                (rect! ctx (- bx 2) (- by 19) 4 2 "#4b90d9")
                (rect! ctx (- bx 8) (+ (- by 21) wave) 3 3 "#e8ba96")
                (rect! ctx (+ bx 5) (+ (- by 21) (- wave)) 3 3 "#e8ba96")
                (rect! ctx (- bx 3) head-y 7 7 "#f0c3a0")
                (rect! ctx (- bx 3) head-y 2 7 "#cfa07e")
                (rect! ctx (- bx 1) (+ head-y 2) 1 2 "#1b1e26")
                (rect! ctx (+ bx 2) (+ head-y 2) 1 2 "#1b1e26")
                (rect! ctx bx       (+ head-y 5) 2 2 "#3a1e1e")
                ;; Desert khaki police cap + sun-flap + gold badge + sprinkle of sand
                (rect! ctx (- bx 4) (- head-y 3) 9 3 "#b89c67")
                (rect! ctx (- bx 5) head-y       2 5 "#e8d6ad")
                (rect! ctx (+ bx 4) head-y       2 5 "#e8d6ad")
                (rect! ctx bx       (- head-y 2) 2 1 "#ffd54f")
                (rect! ctx (- bx 2) (- head-y 4) 5 1 "#f2cb7e"))
              (let [{:keys [skin skin-d]} (.-outfit occ)
                    oid   (or (.-id occ) 0)
                    robe  (nth ["#e8d4a2" "#d9b97e" "#e2c08d" "#cfa365"] (mod oid 4))
                    scarf (nth ["#f7eed2" "#e8c682" "#d96b43" "#f0dfc0"] (mod oid 4))]
                ;; Desert sand robe + waving hands
                (rect! ctx (- bx 4) (- by 20) 8 5 robe)
                (rect! ctx (- bx 8) (+ (- by 21) wave) 3 3 skin)
                (rect! ctx (+ bx 5) (+ (- by 21) (- wave)) 3 3 skin)
                (rect! ctx (- bx 3) head-y 7 7 skin)
                (rect! ctx (- bx 3) head-y 2 7 skin-d)
                (rect! ctx (- bx 1) (+ head-y 2) 1 2 "#1b1e26")
                (rect! ctx (+ bx 2) (+ head-y 2) 1 2 "#1b1e26")
                (rect! ctx bx       (+ head-y 5) 2 2 "#3a1e1e")
                ;; Wrapped desert headscarf/turban + headband
                (rect! ctx (- bx 4) (- head-y 3) 9 3 scarf)
                (rect! ctx (- bx 5) head-y       2 4 scarf)
                (rect! ctx (+ bx 4) head-y       2 4 scarf)
                (rect! ctx (- bx 3) (- head-y 2) 7 1 "#593d24")))))

        ;; Foreground chunky stepped golden sandpile body (drawn IN FRONT of occupant!)
        (rect! ctx (- bx 15) (- by 5)  30 5 "#bf893d")
        (rect! ctx (- bx 14) (- by 9)  28 7 "#d49f4f")
        (rect! ctx (- bx 12) (- by 14) 24 8 "#e6b465")
        (rect! ctx (- bx 9)  (- by 17) 18 5 "#f0c67a")
        (when-not occ
          (rect! ctx (- bx 6) (- by 20) 12 4 "#f5d38c")
          (rect! ctx (- bx 3) (- by 21) 6  2 "#fae1a5"))
        ;; Sunlit sand highlights & warm grain sparkles
        (rect! ctx (- bx 10) (- by 12) 6 2 "#fae1a5")
        (rect! ctx (+ bx 4)  (- by 10) 5 2 "#c99244")
        (rect! ctx (- bx 6)  (- by 6)  8 2 "#c99244")
        (rect! ctx (- bx 7)  (- by 16) 2 1 "#fff2cc")
        (rect! ctx (+ bx 6)  (- by 13) 1 1 "#fff2cc")))))

(defn- draw-dumpster-hint!
  "Draws the ↓ put-in or ↑ lift-out prompt above a dumpster in foreground order so monsters never cover it."
  [^js ctx ^js bin cam-x vw t put-hint? lift-hint?]
  (when (and bin (or put-hint? lift-hint?))
    (let [sx (js/Math.floor (- (.-x bin) cam-x))]
      (when (and (> sx -36) (< sx (+ vw 36)))
        (if put-hint?
          (draw-dumpster-put-hint! ctx sx (- ground-y 27) t)
          (draw-dumpster-lift-hint! ctx sx (- ground-y 35) t))))))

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
               :rescue_bin    nil
               :rescue_timer  0
               :rescue_cd     0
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

(defn- draw-suspicious-bubble!
  "Draws a comic pixel-art suspicious side-eyes + ? bubble above a police officer watching a punching citizen."
  [^js ctx x y facing t]
  (let [bob   (if (< (mod t 1.1) 0.55) 0 -1)
        w     21
        h     13
        bx    (- x 10)
        by    (+ (- y 15) bob)
        ;; Pupils look toward the punching citizen (facing), with an occasional skeptical micro-glance
        look  (if (< (mod t 2.2) 1.75) (if (pos? facing) 2 0) 1)]
    ;; Bubble border, fill, and pointer tail
    (rect! ctx bx by w h "#1b1c26")
    (rect! ctx (+ bx 1) (+ by 1) (- w 2) (- h 2) "#2e2a38")
    (rect! ctx (+ bx 1) (+ by 1) (- w 2) 1 "#464057")
    (rect! ctx (- x 1) (+ by h) 3 2 "#1b1c26")
    (rect! ctx x       (+ by h) 1 1 "#2e2a38")
    ;; Two squinting half-closed suspicious eyes (eyelid line + white sclera + sideways pupil)
    ;; Left eye
    (rect! ctx (+ bx 3) (+ by 4) 4 1 "#ffd56b")
    (rect! ctx (+ bx 3) (+ by 5) 4 3 "#f4f7ff")
    (rect! ctx (+ bx 3 look) (+ by 6) 2 2 "#141824")
    (rect! ctx (+ bx 3) (+ by 5) 4 1 "#2e2a38")
    ;; Right eye
    (rect! ctx (+ bx 9) (+ by 4) 4 1 "#ffd56b")
    (rect! ctx (+ bx 9) (+ by 5) 4 3 "#f4f7ff")
    (rect! ctx (+ bx 9 look) (+ by 6) 2 2 "#141824")
    (rect! ctx (+ bx 9) (+ by 5) 4 1 "#2e2a38")
    ;; Bright amber question mark next to the squinting eyes
    (rect! ctx (+ bx 15) (+ by 3) 3 1 "#ffd56b")
    (rect! ctx (+ bx 17) (+ by 4) 1 2 "#ffd56b")
    (rect! ctx (+ bx 16) (+ by 6) 1 2 "#ffd56b")
    (rect! ctx (+ bx 16) (+ by 9) 1 1 "#ffd56b")))

(defn- draw-rescue-bubble! [^js ctx x y progress t]
  (let [pulse (if (< (mod t 0.44) 0.22) "#6bff95" "#ffe066")
        w     15
        h     13
        bx    (- x 7)
        by    (- y 15)]
    ;; Bubble background + border
    (rect! ctx bx by w h "#141f1a")
    (rect! ctx (+ bx 1) (+ by 1) (- w 2) (- h 2) "#20382d")
    ;; Bright rescue up-arrow / helping hand icon
    (rect! ctx (+ bx 7) (+ by 3) 1 6 pulse)
    (rect! ctx (+ bx 6) (+ by 4) 3 1 pulse)
    (rect! ctx (+ bx 5) (+ by 5) 5 1 pulse)
    ;; Rescue progress bar at bottom
    (rect! ctx (+ bx 1) (+ by h -2) (- w 2) 1 "#101a15")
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
  [^js ctx ^js p cam-x vw t grabbable? winter? desert?]
  (let [px (js/Math.floor (- (.-x p) cam-x))
        py (js/Math.floor (.-y p))]
    (when (and (> px -30) (< px (+ vw 30)))
      (let [{:keys [skin skin-d hair hat coat coat-d pants pants-d shoe shoe-d]} (.-outfit p)
            pid       (or (.-id p) 0)
            w-scarf   (nth ["#e0485a" "#38b2ac" "#f0b429" "#9f7aea" "#48bb78"] (mod pid 5))
            w-beanie  (or hat (nth ["#d94f5c" "#3b82b8" "#2f855a" "#d69e2e" "#805ad5"] (mod pid 5)))
            d-robe    (nth ["#e8d4a2" "#d9b97e" "#e2c08d" "#cfa365" "#dfd0aa"] (mod pid 5))
            d-robe-d  (nth ["#c4ad7a" "#b39259" "#bd9a68" "#a87e45" "#baa880"] (mod pid 5))
            d-sash    (nth ["#c45039" "#2e8580" "#c98b2c" "#8c4260" "#4a7a42"] (mod pid 5))
            d-scarf   (nth ["#f7eed2" "#f0d79c" "#e8c488" "#f5e6c4" "#e0a96d"] (mod pid 5))
            coat      (if desert? d-robe coat)
            coat-d    (if desert? d-robe-d coat-d)
            pants     (if desert? d-robe-d pants)
            pants-d   (if desert? "#9c7e4e" pants-d)
            hand-col  (if winter? coat-d skin)
            hand-cold (if winter? "#232a38" skin-d)
            shoe-col  (cond winter? "#2b3342" desert? "#7a5330" :else shoe)
            shoe-cold (cond winter? "#1e2430" desert? "#5c3d22" :else shoe-d)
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
            (when winter?
              (rect! ctx 5 -6 2 6 w-scarf))
            ;; Tranquilizer dart sticking out of shoulder when asleep
            (when asleep?
              (rect! ctx 2 -9  2 4 "#4ef2ff")
              (rect! ctx 1 -10 4 2 "#ff5ea8"))
            ;; Arm flopped out
            (rect! ctx 2   -2 5 2 hand-cold)
            ;; Head resting on ground
            (rect! ctx 7   -7 7 7 skin)
            (rect! ctx 7   -7 3 2 skin-d)
            (cond
              winter?
              (do (rect! ctx 10 -8 5 4 w-beanie)
                  (rect! ctx 14 -7 2 2 "#f5fbff"))

              desert?
              (do (rect! ctx 9 -8 6 4 d-scarf)
                  (rect! ctx 11 -8 1 4 "#593d24"))

              :else
              (rect! ctx 10 -8 5 3 (or hat hair)))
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
            (when winter?
              (rect! ctx 4 -7 2 7 w-scarf))
            ;; Flailing arms
            (rect! ctx 1  (+ -9 (quot kick 2)) 3 4 hand-col)
            (rect! ctx -2 (- -9 (quot kick 2)) 3 4 hand-cold)
            ;; Head with panicked open mouth
            (rect! ctx 6 -7 7 7 skin)
            (cond
              winter?
              (do (rect! ctx 8 -9 6 4 w-beanie)
                  (rect! ctx 13 -8 2 2 "#f5fbff"))

              desert?
              (do (rect! ctx 8 -9 6 4 d-scarf)
                  (rect! ctx 10 -9 1 4 "#593d24"))

              :else
              (rect! ctx 8 -8 6 3 (or hat hair)))
            (rect! ctx 10 -4 1 1 "#1b1e26")
            (rect! ctx 10 -2 2 2 "#2b1c1c")
            (.restore ctx))

          ;; Default: "walk", "flee", "calling", "rescuing", or "angry"
          (let [fleeing   (= st "flee")
                angry?    (= st "angry")
                rescuing? (= st "rescuing")
                punching? (and angry? (> (or (.-punch-anim p) 0) 0))
                guard-bob (if angry? (js/Math.round (* (js/Math.sin (* t 13)) 1)) 0)
                tug-bob   (if rescuing? (if (< (mod t 0.32) 0.16) -2 0) 0)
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
            ;; Back arm (reaching toward dumpster when rescuing, boxing guard when angry, raised in panic when fleeing)
            (cond
              (and rescuing? (not moving))
              (do (rect! ctx 2 (+ -21 tug-bob) 5 3 coat-d)
                  (rect! ctx 7 (+ -22 tug-bob) 3 3 hand-cold))

              punching?
              (do (rect! ctx 0 -20 3 4 coat-d)
                  (rect! ctx 2 -22 3 3 hand-cold))

              angry?
              (do (rect! ctx 3 (+ -22 guard-bob) 3 4 coat-d)
                  (rect! ctx 5 (+ -24 guard-bob) 3 3 hand-cold))

              fleeing
              (do (rect! ctx 2 -25 2 6 coat-d)
                  (rect! ctx 3 -28 2 3 hand-cold))

              :else
              (do (rect! ctx (- 1 (quot swing 2)) -18 2 6 coat-d)
                  (rect! ctx (- 1 (quot swing 2)) -12 2 2 hand-cold)))
            ;; Back leg (darker trousers + boot/sneaker, swings opposite to front leg)
            (rect! ctx (js/Math.round (/ (+ -2 back-x) 2)) -10 3 5 pants-d)
            (rect! ctx back-x (+ -6 back-ly) 3 4 pants-d)
            (rect! ctx back-x (+ -2 back-ly) 4 2 shoe-cold)
            (rect! ctx back-x (+ -1 back-ly) 4 1 "#cbd2de")
            ;; Front leg (brighter trousers + boot/sneaker)
            (rect! ctx (js/Math.round (/ (+ 0 front-x) 2)) -10 3 5 pants)
            (rect! ctx front-x (+ -6 front-ly) 3 4 pants)
            (rect! ctx front-x (+ -2 front-ly) 4 2 shoe-col)
            (rect! ctx front-x (+ -1 front-ly) 4 1 "#f5f7fa")
            ;; Torso / puffy winter parka or jacket
            (rect! ctx -4 -20 8 11 coat)
            (rect! ctx -4 -20 2 11 coat-d)
            (when winter?
              ;; Puffy winter parka hem trim + cozy scarf & dangling scarf tail
              (rect! ctx -5 -11 10 2 "#e8f3fc")
              (rect! ctx -4 -21 9 2 w-scarf)
              (rect! ctx -3 -19 2 4 w-scarf))
            (when desert?
              ;; Breezy desert robe sash & flowing lower tunic trim
              (rect! ctx -4 -14 8 2 d-sash)
              (rect! ctx -4 -10 8 2 d-robe))
            ;; Neck + Head
            (rect! ctx -1 -22 3 2 skin-d)
            (rect! ctx -3 -29 7 7 skin)
            (rect! ctx -3 -29 2 7 skin-d)
            ;; Hair, winter beanie, or wrapped desert headscarf/turban
            (cond
              winter?
              (do (rect! ctx -4 -31 9 3 w-beanie)
                  (rect! ctx -3 -32 7 1 w-beanie)
                  (rect! ctx -4 -29 9 1 "#edf6ff")
                  (rect! ctx -1 -34 3 2 "#f5fbff"))

              desert?
              (do (rect! ctx -4 -31 9 3 d-scarf)
                  (rect! ctx -3 -32 7 1 d-scarf)
                  (rect! ctx -4 -30 9 1 "#593d24")
                  ;; Draped desert headcloth protecting the back of the neck
                  (rect! ctx -5 -28 3 6 d-scarf))

              hat
              (do (rect! ctx -4 -31 9 3 hat)
                  (rect! ctx -2 -32 5 1 hat))

              :else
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
            ;; Front arm (rescuing, punching, boxing guard, phone call, panic, or walk swing)
            (cond
              (= st "calling")
              (do (rect! ctx 0 -22 3 5 coat)
                  (rect! ctx 2 -25 2 3 hand-col)
                  (rect! ctx 3 -27 2 4 "#202736")
                  (rect! ctx 4 -26 1 2 "#66f2ff"))

              (and rescuing? (not moving))
              (do (rect! ctx 0 (+ -19 (- tug-bob)) 6 3 coat)
                  (rect! ctx 6 (+ -20 (- tug-bob)) 3 3 hand-col))

              punching?
              (do (rect! ctx 1  -20 7 3 coat)
                  (rect! ctx 8  -21 4 4 hand-col)
                  (rect! ctx 10 -20 2 2 hand-cold)
                  ;; Comic punch impact streaks
                  (rect! ctx 13 -21 3 1 "#fff5b8")
                  (rect! ctx 12 -18 2 1 "#ffe054"))

              angry?
              (do (rect! ctx -1 (+ -19 (- guard-bob)) 4 4 coat)
                  (rect! ctx 2  (+ -22 (- guard-bob)) 3 4 hand-col)
                  (rect! ctx 3  (+ -21 (- guard-bob)) 2 1 hand-cold))

              fleeing
              (do (rect! ctx -4 -26 2 6 coat)
                  (rect! ctx -5 -29 2 3 hand-col))

              :else
              (do (rect! ctx (+ -2 (quot swing 2)) -18 3 6 coat)
                  (rect! ctx (+ -2 (quot swing 2)) -12 2 2 hand-col)))
            (.restore ctx)
            ;; Calling phone bubble with progress
            (when (= st "calling")
              (let [prog (- 1 (/ (.-call-timer p) call-duration))]
                (draw-phone-bubble! ctx px (- py 34) prog t)))
            ;; Dumpster rescue bubble with progress
            (when rescuing?
              (let [prog (- 1 (/ (or (.-rescue-timer p) rescue-duration) rescue-duration))]
                (draw-rescue-bubble! ctx px (- py 34) prog t)))
            ;; Red comic anger mark above angry boxer
            (when angry?
              (draw-angry-mark! ctx px (- py 34) t))
            ;; Startled exclamation mark
            (when (and (not= st "calling") (not rescuing?) (not angry?) (> (.-startled p) 0))
              (draw-exclamation! ctx px (- py 35)))
            ;; Subtle grab prompt when zombie is right beside them
            (when grabbable?
              (draw-grab-hint! ctx px (- py (cond
                                              (or (= st "calling") rescuing?) 51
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

            "ghost"
            (do
              ;; Glowing pale cyan ghost driving the police car!
              (rect! ctx 2 -16 7 4 "#c2f7ff")
              (rect! ctx 3 -17 5 2 "#f5ffff")
              (rect! ctx 5 -15 1 2 "#132236")
              (rect! ctx 7 -15 1 2 "#132236")
              (rect! ctx 9 -14 2 2 "#d8fcff")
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

(defn- draw-santa-hat!
  "Draws a festive red-and-white pixel-art Santa hat anchored at bottom-left `(x, y)` with width `w`."
  [^js ctx x y w]
  ;; Fluffy white fur brim
  (rect! ctx (- x 1) (- y 2) (+ w 2) 3 "#f5f8ff")
  (rect! ctx (- x 1) y       (+ w 2) 1 "#cfdce8")
  ;; Tapered festive red cap leaning slightly back
  (rect! ctx x       (- y 5) (- w 1) 3 "#d92b3a")
  (rect! ctx (- x 1) (- y 7) (- w 2) 2 "#e83847")
  (rect! ctx (- x 2) (- y 9) (max 4 (- w 4)) 2 "#c21f2e")
  ;; Drooping tip + fluffy white pom-pom hanging off the back
  (rect! ctx (- x 4) (- y 8) 3 2 "#c21f2e")
  (rect! ctx (- x 5) (- y 7) 3 3 "#ffffff")
  (rect! ctx (- x 4) (- y 6) 1 1 "#dbe7f2"))

(defn- draw-police-sleigh!
  "Draws the winter Police Sleigh with curved runners, flashing red/blue siren arch, and driver
  (monster wearing Santa hat or winter police officer) sitting inside."
  [^js ctx ^js car cam-x vw t driver-monster enterable?]
  (let [cx (js/Math.floor (- (.-x car) cam-x))
        cy (+ ground-y 26)]
    (when (and (> cx -80) (< cx (+ vw 80)))
      (let [driven? (some? driver-monster)
            dir     (.-dir car)
            period  (if driven? 0.28 0.36)
            flash   (< (mod t period) (/ period 2))
            red?    flash
            hp      (or (.-hp car) car-max-hp)]
        ;; Ground shadow on the snow
        (rect! ctx (- cx 30) (+ cy -2) 60 4 "rgba(12, 22, 38, 0.45)")
        (.save ctx)
        (.translate ctx cx cy)
        (when (neg? dir) (.scale ctx -1 1))
        ;; Polished steel sleigh runners (jalakset) with classic front curl!
        (rect! ctx -26 -3 50 2 "#c5d8eb")
        (rect! ctx -26 -2 50 1 "#6d849e")
        ;; Front upturned sleigh runner curl
        (rect! ctx 23 -5 4 3 "#d9eaf9")
        (rect! ctx 26 -8 3 4 "#edf6ff")
        (rect! ctx 24 -9 3 2 "#c5d8eb")
        ;; Vertical struts holding sleigh cabin above runners
        (rect! ctx -18 -7 2 5 "#8aa2bd")
        (rect! ctx 0   -7 2 5 "#8aa2bd")
        (rect! ctx 14  -7 2 5 "#8aa2bd")
        ;; Sleigh rear seat back & cozy crimson interior cushion
        (rect! ctx -24 -19 10 13 "#1b2e52")
        (rect! ctx -21 -18 5  10 "#9e2436")
        ;; Driver sitting visibly in the open sleigh cockpit!
        (when driven?
          (case driver-monster
            "vampire"
            (do
              (rect! ctx -7 -18 4 6 "#261830")
              (rect! ctx -5 -17 3 5 "#a8203a")
              (rect! ctx -3 -20 7 7 "#e6dff0")
              (rect! ctx 2  -18 2 1 "#ff3b5c")
              (rect! ctx 4  -15 3 2 "#e6dff0")
              (draw-santa-hat! ctx -3 -20 8))

            "slime"
            (do
              (rect! ctx -5 -19 11 7 "#5ce65c")
              (rect! ctx -4 -20 9  2 "#98ff80")
              (rect! ctx -3 -18 1  1 "#e8ffea")
              (rect! ctx 0  -17 2  2 "#16291a")
              (rect! ctx 3  -17 2  2 "#16291a")
              (draw-santa-hat! ctx -4 -20 9))

            "ghost"
            (do
              (rect! ctx -5 -19 10 7 "#c2f7ff")
              (rect! ctx -4 -20 8  2 "#f5ffff")
              (rect! ctx 0  -17 2  2 "#132236")
              (rect! ctx 3  -17 2  2 "#132236")
              (draw-santa-hat! ctx -4 -20 8))

            "officer"
            (do
              (rect! ctx -5 -16 8 5 "#1b335e")
              (rect! ctx -4 -16 7 2 "#d6e2f0")
              (rect! ctx -2 -21 7 6 "#e8ba96")
              (rect! ctx 3  -19 1 1 "#1b1e26")
              ;; Winter police fur ushanka + gold badge
              (rect! ctx -3 -24 9 3 "#1b335e")
              (rect! ctx -2 -23 7 2 "#d6e2f0")
              (rect! ctx 1  -23 2 1 "#ffd54f")
              (rect! ctx 4  -15 3 2 "#1a2742"))

            ;; Default: "zombie"
            (do
              (rect! ctx -5 -16 8 5 "#39445c")
              (rect! ctx -3 -21 8 7 "#73ab59")
              (rect! ctx -3 -21 2 7 "#4f7d3c")
              (rect! ctx 2  -19 3 2 "#1b2419")
              (rect! ctx 3  -19 2 1 "#f5f27a")
              (rect! ctx 4  -15 3 2 "#73ab59")
              (draw-santa-hat! ctx -3 -21 8))))
        ;; Sleek navy & frosty-white police sleigh lower hull (in front of driver's lap)
        (rect! ctx -24 -13 46 7 "#1b2e52")
        (rect! ctx -22 -12 42 3 "#e4eef8")
        (rect! ctx -22 -10 42 2 "#2e64b8")
        ;; Gold trim stripe along top rail + curved wooden/navy front dash
        (rect! ctx -25 -14 48 1 "#ffd54f")
        (rect! ctx 14  -17 10 11 "#1b2e52")
        (rect! ctx 16  -16 7  3  "#e4eef8")
        (rect! ctx 20  -18 5  2  "#ffd54f")
        ;; Visible damage dents / scorch when sleigh is damaged
        (when (< hp 70)
          (rect! ctx 8 -13 6 3 "#232836")
          (rect! ctx 14 -12 4 2 "#14171f"))
        (when (< hp 35)
          (rect! ctx 6 -14 9 4 "#1b1f29")
          (rect! ctx 12 -15 3 3 "#ff6e24"))
        ;; Warm front lantern headlight + snow beam
        (rect! ctx 24 -15 3 4 "#fff2a6")
        (rect! ctx 27 -16 (if driven? 24 16) 7 (if driven? "rgba(255, 244, 178, 0.2)" "rgba(255, 244, 178, 0.12)"))
        ;; Flashing police siren mounted on a rear chrome post
        (rect! ctx -21 -25 2 7 "#9ab0c9")
        (rect! ctx -25 -27 10 3 "#232a38")
        (rect! ctx -24 -27 4  3 (if red? "#ff3b5c" "#6e1c2b"))
        (rect! ctx -19 -27 4  3 (if red? "#1d386e" "#3da6ff"))
        (if red?
          (rect! ctx -31 -34 18 14 "rgba(255, 59, 92, 0.2)")
          (rect! ctx -24 -34 18 14 "rgba(61, 166, 255, 0.22)"))
        (.restore ctx)
        ;; Mini damage bar above damaged sleigh
        (when (< hp car-max-hp)
          (let [pct (max 0 (min 1 (/ hp car-max-hp)))
                bw  28
                bx  (- cx 14)
                by  (- cy 31)
                col (cond (> pct 0.6) "#4ade80"
                          (> pct 0.3) "#facc15"
                          :else       "#fb7185")]
            (rect! ctx (- bx 1) (- by 1) (+ bw 2) 4 "rgba(12, 16, 26, 0.85)")
            (rect! ctx bx by (js/Math.round (* bw pct)) 2 col)))
        ;; Down-arrow prompt above parked police sleigh
        (when enterable?
          (draw-car-enter-hint! ctx cx (- cy 30) t))))))

(defn- draw-sketch-car!
  "Draws a hand-drawn sketchy police car for the Piirustus world with wobbly graphite outlines,
  colored-pencil blue stripes, scribbled wheels, flashing hand-drawn siren rays, and visible driver."
  [^js ctx ^js car cam-x vw t driver-monster enterable?]
  (let [cx (js/Math.floor (- (.-x car) cam-x))
        cy (+ ground-y 26)]
    (when (and (> cx -80) (< cx (+ vw 80)))
      (let [driven?  (some? driver-monster)
            dir      (.-dir car)
            period   (if driven? 0.28 0.36)
            flash    (< (mod t period) (/ period 2))
            red?     flash
            spin     (js/Math.floor (mod (.-wheel car) 2))
            boil     (mod (js/Math.floor (* t 4.5)) 2)
            hp       (or (.-hp car) car-max-hp)
            ink      "#222736"
            ink-soft "rgba(34, 39, 54, 0.45)"]
        ;; Scribbled graphite shadow underneath car
        (sketch-hline! ctx (- cx 29) (- cy 1) 58 "rgba(38, 44, 62, 0.32)" (+ 1100 boil))
        (sketch-hline! ctx (- cx 25) cy       50 "rgba(38, 44, 62, 0.20)" (+ 1105 boil))
        (.save ctx)
        (.translate ctx cx cy)
        (when (neg? dir) (.scale ctx -1 1))
        ;; Cream drawing-paper cruiser body + colored-pencil blue stripe & shaded sill
        (rect! ctx -28 -12 56 9 "#fcf9f0")
        (rect! ctx -28 -6  56 3 "#334d7a")
        (sketch-hatch-rect! ctx -28 -6 56 3 3 "rgba(252, 249, 240, 0.28)")
        (rect! ctx -26 -10 13 2 "#4a82d4")
        (rect! ctx -6  -10 17 2 "#4a82d4")
        (sketch-hatch-rect! ctx -26 -11 52 5 5 "rgba(56, 68, 96, 0.14)")
        ;; Cabin / roof + sketchy pale-blue hatched windows
        (rect! ctx -16 -20 30 9 "#fcf9f0")
        (rect! ctx -16 -20 30 2 "#334d7a")
        (rect! ctx -13 -17 10 5 "#a5cae6")
        (rect! ctx 0   -17 11 5 "#b9daf2")
        (sketch-hatch-rect! ctx -13 -17 10 5 3 "rgba(252, 249, 240, 0.35)")
        (sketch-hatch-rect! ctx 0   -17 11 5 3 "rgba(252, 249, 240, 0.35)")
        ;; Active monster or police officer visible in driver's window (with dark ink framing)
        (when driven?
          (rect! ctx 1 -17 9 5 "#d8e5f2")
          (case driver-monster
            "vampire"
            (do
              (rect! ctx 1 -16 8 4 ink)
              (rect! ctx 2 -15 1 3 "#b82a45")
              (rect! ctx 3 -16 5 4 "#eee8f7")
              (rect! ctx 2 -17 6 2 "#1b1e29")
              (rect! ctx 6 -15 2 1 "#ff3b5c")
              (rect! ctx 9 -14 2 2 "#eee8f7"))

            "slime"
            (do
              (rect! ctx 1 -17 9 5 ink)
              (rect! ctx 2 -16 7 4 "#5ce65c")
              (rect! ctx 3 -17 5 1 "#a3ff8a")
              (rect! ctx 5 -15 1 2 ink)
              (rect! ctx 7 -15 1 2 ink)
              (rect! ctx 9 -14 2 2 "#5ce65c"))

            "ghost"
            (do
              (rect! ctx 1 -17 9 5 ink)
              (rect! ctx 2 -16 7 4 "#c2f7ff")
              (rect! ctx 3 -17 5 1 "#f5ffff")
              (rect! ctx 5 -15 1 2 ink)
              (rect! ctx 7 -15 1 2 ink)
              (rect! ctx 9 -14 2 2 "#d8fcff"))

            "officer"
            (do
              (rect! ctx 1 -17 8 5 ink)
              (rect! ctx 2 -15 6 3 "#e8ba96")
              (rect! ctx 1 -17 7 2 "#20365e")
              (rect! ctx 6 -16 3 1 ink)
              (rect! ctx 4 -17 2 1 "#f5d259")
              (rect! ctx 6 -14 1 1 ink)
              (rect! ctx 9 -14 2 2 "#e8ba96"))

            ;; Default: "zombie"
            (do
              (rect! ctx 1 -17 8 5 ink)
              (rect! ctx 2 -16 6 4 "#73ab59")
              (rect! ctx 1 -17 7 2 "#24292e")
              (rect! ctx 6 -15 2 1 "#f5f27a")
              (rect! ctx 9 -14 2 2 "#73ab59"))))
        ;; Bold hand-drawn wobbly ink outline around body, cabin & windows
        (sketch-hline! ctx -29 -12 58 ink (+ 1110 boil))
        (sketch-hline! ctx -29 -3  58 ink (+ 1111 boil))
        (sketch-vline! ctx -28 -13 11 ink (+ 1112 boil))
        (sketch-vline! ctx 28  -13 11 ink (+ 1113 boil))
        ;; Secondary loose sketch line
        (sketch-hline! ctx -28 -11 56 ink-soft (+ 1114))
        ;; Cabin outline & window frames
        (sketch-hline! ctx -17 -20 32 ink (+ 1115 boil))
        (sketch-line! ctx -16 -20 -18 -12 ink (+ 1116 boil))
        (sketch-line! ctx 14  -20 17  -12 ink (+ 1117 boil))
        (sketch-vline! ctx -2  -18 6  ink (+ 1118))
        (sketch-hline! ctx -13 -17 10 ink-soft (+ 1119))
        (sketch-hline! ctx 0   -17 11 ink-soft (+ 1120))
        ;; Hand-drawn scribble dents / smoke scribbles when damaged
        (when (< hp 70)
          (sketch-line! ctx 14 -12 20 -9 ink 1125)
          (sketch-line! ctx 18 -12 15 -9 ink 1126))
        (when (< hp 35)
          (rect! ctx 15 -14 4 3 "#ff7b2e")
          (sketch-line! ctx 13 -14 21 -10 ink 1127))
        ;; Sketchy yellow-pencil headlight streaks & red taillight
        (rect! ctx 26  -11 2 4 "#f2ca38")
        (sketch-line! ctx 29 -11 (+ 29 (if driven? 18 12)) -13 "rgba(224, 178, 42, 0.52)" (+ 1130 boil))
        (sketch-line! ctx 29 -9  (+ 29 (if driven? 20 14)) -9  "rgba(224, 178, 42, 0.45)" (+ 1131 boil))
        (sketch-line! ctx 29 -7  (+ 29 (if driven? 16 10)) -5  "rgba(224, 178, 42, 0.42)" (+ 1132 boil))
        (rect! ctx -28 -11 2 3 "#e04848")
        ;; Scribbled flashing roof lightbar + hand-drawn burst lines (\ | /)
        (rect! ctx -6 -23 10 3 ink)
        (rect! ctx -5 -23 4  3 (if red? "#ff3b5c" "#9e4856"))
        (rect! ctx 0  -23 4  3 (if red? "#426399" "#2e96f5"))
        (let [ray-col (if red? "rgba(235, 52, 82, 0.68)" "rgba(46, 146, 240, 0.68)")
              rx      (if red? -3 2)]
          (sketch-line! ctx rx -25 rx -31 ray-col (+ 1135 boil))
          (sketch-line! ctx (- rx 3) -25 (- rx 7) -29 ray-col (+ 1136 boil))
          (sketch-line! ctx (+ rx 3) -25 (+ rx 7) -29 ray-col (+ 1137 boil)))
        ;; Hand-drawn wobbly wheels with spinning pencil spokes
        (doseq [wx [-18 16]]
          (rect! ctx (- wx 4) -6 8 6 "#fcf9f0")
          (sketch-hline! ctx (- wx 4) -7 9 ink (+ 1140 wx boil))
          (sketch-hline! ctx (- wx 4) -1 9 ink (+ 1141 wx boil))
          (sketch-vline! ctx (- wx 5) -6 6 ink (+ 1142 wx boil))
          (sketch-vline! ctx (+ wx 4) -6 6 ink (+ 1143 wx boil))
          (rect! ctx (- wx 3) -5 6 4 "#384154")
          (rect! ctx (- wx 2) -4 4 2 "#ebe4d4")
          (if (zero? spin)
            (rect! ctx (- wx 1) -4 2 2 ink)
            (do (rect! ctx (- wx 2) -4 1 1 ink)
                (rect! ctx (+ wx 1) -3 1 1 ink))))
        (.restore ctx)
        ;; Mini damage bar above damaged cars
        (when (< hp car-max-hp)
          (let [pct (max 0 (min 1 (/ hp car-max-hp)))
                bw  28
                bx  (- cx 14)
                by  (- cy 28)
                col (cond (> pct 0.6) "#4ade80"
                          (> pct 0.3) "#facc15"
                          :else       "#fb7185")]
            (rect! ctx (- bx 1) (- by 1) (+ bw 2) 4 "rgba(18, 22, 34, 0.88)")
            (rect! ctx bx by (js/Math.round (* bw pct)) 2 col)))
        ;; Down-arrow prompt above parked sketchy police car
        (when enterable?
          (draw-car-enter-hint! ctx cx (- cy 27) t))))))

(defn- draw-police-camel!
  "Draws a Police Camel (Poliisikameli) for the Aavikko world with animated striding legs,
  navy/gold police saddle, flashing red/blue siren, and visible desert officer or monster rider!"
  [^js ctx ^js car cam-x vw t driver-monster enterable?]
  (let [cx (js/Math.floor (- (.-x car) cam-x))
        cy (+ ground-y 26)]
    (when (and (> cx -80) (< cx (+ vw 80)))
      (let [driven? (some? driver-monster)
            dir     (.-dir car)
            period  (if driven? 0.28 0.36)
            flash   (< (mod t period) (/ period 2))
            red?    flash
            hp      (or (.-hp car) car-max-hp)
            moving? (or (not (.-parked car)) (> (js/Math.abs (or (.-vx car) 0)) 8))
            stride  (if moving? (js/Math.round (* (js/Math.sin (* (or (.-wheel car) 0) 2.2)) 4)) 0)
            bob     (if (and moving? (> (js/Math.abs stride) 2)) -1 0)
            fur     "#d9a456"
            fur-d   "#b58038"
            fur-hi  "#edd092"]
        ;; Warm sand shadow under camel
        (rect! ctx (- cx 24) (- cy 2) 48 4 "rgba(110, 72, 26, 0.38)")
        (.save ctx)
        (.translate ctx cx (+ cy bob))
        (when (neg? dir) (.scale ctx -1 1))
        ;; Back pair of long camel legs (striding opposite to front pair)
        (rect! ctx (+ -15 (- stride)) -14 3 12 fur-d)
        (rect! ctx (+ -16 (- stride)) -2  5 2  "#6e4b24")
        (rect! ctx (+ 9   stride)     -14 3 12 fur-d)
        (rect! ctx (+ 8   stride)     -2  5 2  "#6e4b24")
        ;; Tufted swishing camel tail at rear
        (rect! ctx -22 -21 4 2 fur-d)
        (rect! ctx -24 -19 3 6 fur-d)
        (rect! ctx -25 -14 3 3 "#7a5328")
        ;; Camel body & rounded hump
        (rect! ctx -18 -24 32 12 fur)
        (rect! ctx -16 -25 28 3  fur-hi)
        (rect! ctx -18 -15 32 3  fur-d)
        ;; Prominent camel hump
        (rect! ctx -10 -31 16 8  fur)
        (rect! ctx -7  -33 10 3  fur-hi)
        ;; Front pair of long camel legs
        (rect! ctx (+ -12 stride)     -14 3 12 fur)
        (rect! ctx (+ -13 stride)     -2  5 2  "#5c3d1c")
        (rect! ctx (+ 12 (- stride))  -14 3 12 fur)
        (rect! ctx (+ 11 (- stride))  -2  5 2  "#5c3d1c")
        ;; Navy-and-gold police saddle blanket draped over camel hump!
        (rect! ctx -12 -30 20 11 "#1b335e")
        (rect! ctx -12 -22 20 2  "#ffd54f")
        (rect! ctx -12 -25 20 2  "#4da3ff")
        (rect! ctx -10 -32 16 3  "#28477d")
        ;; Sweeping S-curved camel neck + proud head, snout & little ears
        (rect! ctx 11 -24 7 9  fur)
        (rect! ctx 15 -31 6 12 fur)
        (rect! ctx 16 -31 2 10 fur-hi)
        (rect! ctx 17 -37 11 7 fur)
        (rect! ctx 18 -38 8  2 fur-hi)
        (rect! ctx 26 -35 5  4 fur)
        (rect! ctx 27 -33 4  2 fur-d)
        ;; Little camel ears, dark eye & bridle reins!
        (rect! ctx 17 -40 3 3 fur-d)
        (rect! ctx 23 -36 2 2 "#1b1e26")
        (rect! ctx 19 -33 9 1 "#5c3317")
        (rect! ctx 4  -33 15 1 "#5c3317")
        ;; Rider sitting proudly on top of the camel's saddle!
        (when driven?
          (case driver-monster
            "vampire"
            (do
              (rect! ctx -6 -41 8 10 "#261830")
              (rect! ctx -4 -40 5 8  "#a8203a")
              (rect! ctx -4 -47 7 7  "#e6dff0")
              (rect! ctx -5 -49 8 3  "#181a24")
              (rect! ctx 0  -45 2 1  "#ff3b5c")
              (rect! ctx 3  -37 4 2  "#e6dff0"))

            "slime"
            (do
              (rect! ctx -7 -41 13 10 "#5ce65c")
              (rect! ctx -5 -43 9  3  "#a3ff8a")
              (rect! ctx -7 -33 13 2  "#2ea843")
              (rect! ctx -4 -40 2  2  "#e8ffea")
              (rect! ctx 0  -39 2  2  "#16291a")
              (rect! ctx 3  -39 2  2  "#16291a"))

            "ghost"
            (do
              (rect! ctx -6 -43 12 12 "#c2f7ff")
              (rect! ctx -4 -45 8  3  "#f5ffff")
              (rect! ctx 0  -41 2  3  "#132236")
              (rect! ctx 3  -41 2  3  "#132236")
              (rect! ctx 5  -36 3  2  "#e8feff"))

            "officer"
            (do
              ;; Desert police officer in khaki uniform & sun-flap cap riding camel!
              (rect! ctx -5 -41 8 10 "#c9ad78")
              (rect! ctx -5 -36 8 2  "#4b90d9")
              (rect! ctx 0  -39 2 2  "#ffd54f")
              (rect! ctx -4 -47 7 6  "#e8ba96")
              (rect! ctx -5 -50 9 3  "#b89c67")
              (rect! ctx -6 -47 2 5  "#e8d6ad")
              (rect! ctx 1  -48 4 1  "#6e552e")
              (rect! ctx 0  -50 2 1  "#ffd54f")
              (rect! ctx 1  -45 1 2  "#1b1e26")
              (rect! ctx 3  -37 4 2  "#e8ba96"))

            ;; Default: "zombie"
            (do
              (rect! ctx -5 -41 8 10 "#39445c")
              (rect! ctx -4 -47 7 6  "#73ab59")
              (rect! ctx -5 -49 8 3  "#24292e")
              (rect! ctx 0  -45 3 2  "#1b2419")
              (rect! ctx 1  -45 2 1  "#f5f27a")
              (rect! ctx 3  -37 4 2  "#73ab59"))))
        ;; Flashing red/blue police siren mounted on pole behind the camel saddle!
        (rect! ctx -12 -39 2 9 "#7c8ca3")
        (rect! ctx -16 -42 10 3 "#232a38")
        (rect! ctx -15 -42 4  3 (if red? "#ff3b5c" "#6e1c2b"))
        (rect! ctx -10 -42 4  3 (if red? "#1d386e" "#3da6ff"))
        (if red?
          (rect! ctx -22 -49 18 14 "rgba(255, 59, 92, 0.22)")
          (rect! ctx -15 -49 18 14 "rgba(61, 166, 255, 0.22)"))
        (.restore ctx)
        ;; Mini stamina/HP bar when damaged
        (when (< hp car-max-hp)
          (let [pct (max 0 (min 1 (/ hp car-max-hp)))
                bw  28
                bx  (- cx 14)
                by  (- cy 54)
                col (cond (> pct 0.6) "#4ade80"
                          (> pct 0.3) "#facc15"
                          :else       "#fb7185")]
            (rect! ctx (- bx 1) (- by 1) (+ bw 2) 4 "rgba(12, 16, 26, 0.85)")
            (rect! ctx bx by (js/Math.round (* bw pct)) 2 col)))
        ;; Down-arrow prompt above parked police camel
        (when enterable?
          (draw-car-enter-hint! ctx cx (- cy 48) t))))))

(defn- draw-officer! [^js ctx ^js o cam-x vw t grabbable? stealable? winter? desert?]
  (let [px (js/Math.floor (- (.-x o) cam-x))
        py (js/Math.floor (.-y o))]
    (when (and (> px -30) (< px (+ vw 30)))
      (let [st         (.-state o)
            facing     (.-facing o)
            has-rifle? (.-has-rifle o)
            j-col      (if desert? "#c9ad78" "#1f345c")
            j-dark     (if desert? "#a38754" "#142340")
            p-col      (if desert? "#b59660" "#5477b0")
            p-dark     (if desert? "#917545" "#385078")
            b-col      (if desert? "#6e4e2c" "#232836")
            b-dark     (if desert? "#52381e" "#1b1f29")
            cap-col    (if desert? "#b89c67" "#162542")
            cap-hi     (if desert? "#d6ba84" "#263f6e")
            visor-col  (if desert? "#6e552e" "#0f1829")]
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
            ;; Boots & uniform legs (steel-blue or desert khaki)
            (rect! ctx -13 -5 3 3 b-dark)
            (rect! ctx -10 -5 8 2 p-dark)
            (rect! ctx -13 -3 4 3 b-col)
            (rect! ctx -9  -3 7 3 p-col)
            ;; Jacket + light-blue stripe + gold badge (+ winter fur collar)
            (rect! ctx -2  -6 9 6 j-col)
            (rect! ctx 0   -6 3 6 "#63a4de")
            (rect! ctx 3   -5 2 2 "#f5d259")
            (when winter?
              (rect! ctx 5 -6 2 6 "#dce6f2"))
            ;; Tranquilizer dart sticking out of shoulder when asleep
            (when asleep?
              (rect! ctx 2 -10 2 4 "#4ef2ff")
              (rect! ctx 1 -11 4 2 "#ff5ea8"))
            ;; Arm flopped out
            (rect! ctx 2   -2 5 2 (if winter? "#1a2742" "#c99874"))
            ;; Tranquilizer rifle resting beside fallen officer if not yet stolen
            (when has-rifle?
              (rect! ctx -6 -2 12 2 "#262c38")
              (rect! ctx -2 -3 4  2 "#4ef2ff")
              (rect! ctx 6  -2 3  1 "#8d99ad"))
            ;; Head & peaked cap (or winter fur ushanka / desert cap with sun-flap) resting on ground
            (rect! ctx 7   -7 7 7 "#e8ba96")
            (rect! ctx 10  -9 5 4 cap-col)
            (when winter?
              (rect! ctx 10 -8 2 5 "#dce6f2"))
            (when desert?
              (rect! ctx 9 -8 2 5 "#e8d6ad"))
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
            (rect! ctx -11 (+ -5 kick) 7 3 p-dark)
            (rect! ctx -13 (+ -5 kick) 3 3 b-dark)
            (rect! ctx -10 (- -2 kick) 6 3 p-col)
            (rect! ctx -12 (- -2 kick) 3 3 b-col)
            ;; Uniform torso (+ winter fur collar)
            (rect! ctx -4 -6 10 6 j-col)
            (rect! ctx -1 -6 2  6 "#63a4de")
            (rect! ctx 2  -5 2  2 "#f5d259")
            (when winter?
              (rect! ctx 4 -7 2 7 "#dce6f2"))
            ;; Flailing arms
            (rect! ctx 1  (+ -9 (quot kick 2)) 3 4 (if winter? "#1a2742" "#e8ba96"))
            (rect! ctx -2 (- -9 (quot kick 2)) 3 4 (if winter? "#131e36" "#c99874"))
            ;; Head & peaked cap (or winter fur ushanka / desert cap) with panicked open mouth
            (rect! ctx 6  -7 7 7 "#e8ba96")
            (rect! ctx 8  -9 6 3 cap-col)
            (when winter?
              (rect! ctx 8 -8 2 5 "#dce6f2"))
            (when desert?
              (rect! ctx 7 -8 2 5 "#e8d6ad"))
            (rect! ctx 11 -8 2 1 "#f5d259")
            (rect! ctx 10 -4 1 1 "#1b1e26")
            (rect! ctx 10 -2 2 2 "#2b1c1c")
            (.restore ctx))

          ;; Default: "move", "aim", "cooldown", "walk", "flee", or "calling"
          (let [suspicious?  (and (some? (.-suspicious-target o))
                                  (> (or (.-suspicious-timer o) 0) 0))
                aiming?      (and (not suspicious?) has-rifle? (= st "aim"))
                fleeing?     (and (not suspicious?) (= st "flee"))
                calling?     (and (not suspicious?) (= st "calling"))
                nervous?     (and (not suspicious?) (not has-rifle?) (not fleeing?))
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
              (do (rect! ctx 2 -25 2 6 j-dark)
                  (rect! ctx 3 -28 2 3 "#c99874"))

              (and nervous? (not calling?))
              (do (rect! ctx 2 -19 3 4 j-dark)
                  (rect! ctx 4 -20 2 2 "#c99874"))

              :else nil)
            ;; Back leg (uniform trousers + boot)
            (rect! ctx (js/Math.round (/ (+ -2 back-x) 2)) -10 3 5 p-dark)
            (rect! ctx back-x (+ -6 back-ly) 3 4 p-dark)
            (rect! ctx back-x (+ -2 back-ly) 4 2 b-dark)
            (rect! ctx back-x (+ -1 back-ly) 4 1 "#9ca6b8")
            ;; Front leg
            (rect! ctx (js/Math.round (/ (+ 0 front-x) 2)) -10 3 5 p-col)
            (rect! ctx front-x (+ -6 front-ly) 3 4 p-col)
            (rect! ctx front-x (+ -2 front-ly) 4 2 b-col)
            (rect! ctx front-x (+ -1 front-ly) 4 1 "#cfd7e6")
            ;; Police jacket + light-blue stripe + gold badge (+ winter fur collar or desert belt)
            (rect! ctx -4 -21 9 12 j-col)
            (rect! ctx -4 -21 3 12 j-dark)
            (rect! ctx -4 -14 9 2  "#63a4de")
            (rect! ctx 2  -18 2 2  "#f5d259")
            (when winter?
              (rect! ctx -5 -22 10 2 "#dce6f2")
              (rect! ctx -3 -20 5  2 "#7cc2f5")
              (rect! ctx -5 -11 10 2 "#dce6f2"))
            (when desert?
              ;; Desert uniform belt & shoulder trim
              (rect! ctx -4 -12 9 2 "#7a5b32")
              (rect! ctx -4 -21 9 1 "#e8d6ad"))
            ;; Head & face
            (rect! ctx -1 -23 3 2 "#c99874")
            (rect! ctx -3 -30 7 7 "#e8ba96")
            (rect! ctx -3 -30 2 7 "#c99874")
            (cond
              suspicious?
              ;; Narrowed squinting suspicious eyes, furrowed skeptical brow & flat pursed mouth
              (do (rect! ctx 0 -29 4 1 "#1b1e26")
                  (rect! ctx 2 -28 2 1 "#1b1e26")
                  (rect! ctx 1 -27 3 1 "#f2f6ff")
                  (rect! ctx 3 -27 1 1 "#1b1e26")
                  (rect! ctx 1 -24 3 1 "#2e1f1f"))

              nervous?
              ;; Wide anxious eyes & tense mouth
              (do (rect! ctx 1 -28 2 2 "#eef4ff")
                  (rect! ctx 2 -28 1 1 "#1b1e26")
                  (rect! ctx 1 -24 3 1 "#2e1f1f"))

              :else
              (do (rect! ctx 2 -27 1 2 "#1b1e26")
                  (when fleeing?
                    (rect! ctx 2 -24 2 2 "#3a1e1e"))))
            ;; Peaked police cap, winter fur ushanka, or desert khaki cap with neck sun-flap
            (cond
              winter?
              (do (rect! ctx -4 -34 9 4 "#162542")
                  (rect! ctx -5 -30 2 4 "#243f70")
                  (rect! ctx -3 -32 7 2 "#dce6f2")
                  (rect! ctx 1  -32 2 1 "#f5d259"))

              desert?
              (do (rect! ctx -4 -33 9 3 cap-col)
                  (rect! ctx -3 -34 7 1 cap-hi)
                  (rect! ctx 2  -31 4 1 visor-col)
                  (rect! ctx 1  -33 2 1 "#f5d259")
                  ;; Flowing cream desert neck sun-flap behind cap!
                  (rect! ctx -5 -30 3 7 "#e8d6ad")
                  (rect! ctx -6 -27 2 4 "#d4be8e"))

              :else
              (do (rect! ctx -4 -33 9 3 cap-col)
                  (rect! ctx -3 -34 7 1 cap-hi)
                  (rect! ctx 2  -31 4 1 visor-col)
                  (rect! ctx 1  -33 2 1 "#f5d259")))
            ;; Nervous sweat drop sliding from temple when unarmed (not while staring suspiciously)
            (when (and (not has-rifle?) (not suspicious?))
              (let [drop-y (+ -30 (js/Math.floor (* (mod (* t 1.7) 1.0) 6)))]
                (rect! ctx -4 drop-y 1 2 "#8ee8ff")
                (when (< (mod t 0.9) 0.55)
                  (rect! ctx 4 (+ -30 (js/Math.floor (* (mod (+ (* t 1.7) 0.5) 1.0) 5))) 1 1 "#c9f7ff"))))
            ;; Arms (+ tranquilizer rifle if armed, phone if calling, skeptical pose if suspicious, tense/panicked if unarmed)
            (cond
              (and suspicious? has-rifle?)
              ;; Lowered rifle held skeptically at waist while staring at the punching citizen
              (let [ry -16]
                (rect! ctx -2 (+ ry 1) 6 3 j-col)
                (rect! ctx 3  (+ ry 1) 3 2 "#e8ba96")
                (rect! ctx 0  ry       12 2 "#262c38")
                (rect! ctx 4  (- ry 1) 4  2 "#4ef2ff")
                (rect! ctx 11 (+ ry 1) 3  1 "#8d99ad"))

              suspicious?
              ;; Unarmed officer with arms folded / hand rubbing chin skeptically
              (do (rect! ctx -2 -18 6 3 j-col)
                  (rect! ctx 2  -22 2 5 j-col)
                  (rect! ctx 2  -24 2 2 "#e8ba96"))

              has-rifle?
              (let [ry (if aiming? -27 -18)]
                (rect! ctx -2 (+ ry 1) 6 3 j-col)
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
              (do (rect! ctx 0 -22 3 5 j-col)
                  (rect! ctx 2 -25 2 3 "#e8ba96")
                  (rect! ctx 3 -27 2 4 "#202736")
                  (rect! ctx 4 -26 1 2 "#66f2ff"))

              fleeing?
              (do (rect! ctx -4 -26 2 6 j-col)
                  (rect! ctx -5 -29 2 3 "#e8ba96"))

              :else
              ;; Tense arms clutched nervously near chest
              (do (rect! ctx -2 -18 5 3 j-col)
                  (rect! ctx 1  -20 2 3 j-col)
                  (rect! ctx 2  -21 2 2 "#e8ba96")))
            (.restore ctx)
            ;; Suspicious eyes + ? bubble when watching a citizen punch a monster!
            (when suspicious?
              (draw-suspicious-bubble! ctx px (- py 38) facing t))
            ;; Calling phone bubble with progress
            (when calling?
              (let [prog (- 1 (/ (.-call-timer o) call-duration))]
                (draw-phone-bubble! ctx px (- py 37) prog t)))
            ;; Startled exclamation mark
            (when (and (not calling?) (not suspicious?) (> (or (.-startled o) 0) 0))
              (draw-exclamation! ctx px (- py 38)))
            (when grabbable?
              (draw-grab-hint! ctx px (- py (cond
                                              (or calling? suspicious?) 54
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

(defn- draw-stunned-stars!
  "Draws orbiting bright yellow dizzy stars above a stunned monster's head."
  [^js ctx x y t]
  (dotimes [i 3]
    (let [a  (+ (* t 5.4) (* i (/ (* 2 js/Math.PI) 3)))
          sx (+ x (js/Math.round (* 8 (js/Math.cos a))))
          sy (+ y (js/Math.round (* 3 (js/Math.sin a))))]
      (rect! ctx (- sx 1) (- sy 1) 4 4 "#1b1e26")
      (rect! ctx sx sy 2 2 "#ffe96b")
      (rect! ctx (+ sx 1) (- sy 1) 1 1 "#ffffff"))))

(defn- draw-sleeping-zombie! [^js ctx px py facing t winter? stunned?]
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
    ;; Tranquilizer dart sticking out of shoulder (omitted when boss-stunned)
    (when-not stunned?
      (rect! ctx 3 -11 2 4 "#4ef2ff")
      (rect! ctx 2 -12 4 2 "#ff5ea8"))
    ;; Arm flopped down
    (rect! ctx 1   -2 6 2 skin-dark)
    ;; Head resting on sidewalk with closed/dazed eye
    (rect! ctx 9   -9 9 9 skin)
    (rect! ctx 9   -9 3 3 skin-dark)
    (rect! ctx 14  -10 5 4 hair)
    (rect! ctx 13  -5 3 1 "#1b2419")
    (when winter?
      ;; Sideways festive Santa hat resting on sleeping zombie's head
      (rect! ctx 15 -10 2 9 "#f5f8ff")
      (rect! ctx 17 -9  4 6 "#d92b3a")
      (rect! ctx 21 -8  2 3 "#c21f2e")
      (rect! ctx 22 -8  3 3 "#ffffff"))
    (.restore ctx)
    (if stunned?
      (draw-stunned-stars! ctx (+ px (* facing 12)) (- py 14) t)
      (draw-floating-zzz! ctx (+ px (* facing 12)) (- py 15) t))))

(defn- draw-sleeping-vampire! [^js ctx px py facing t winter? stunned?]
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
  ;; Tranquilizer dart sticking out of shoulder (omitted when boss-stunned)
  (when-not stunned?
    (rect! ctx 3 -11 2 4 "#4ef2ff")
    (rect! ctx 2 -12 4 2 "#ff5ea8"))
  ;; Pale head resting on sidewalk with closed eye
  (rect! ctx 8  -9 9 9 "#e6dff0")
  (rect! ctx 8  -9 3 3 "#c4bad4")
  (rect! ctx 13 -10 5 4 "#181a24")
  (rect! ctx 12 -5 3 1 "#1b1e26")
  (when winter?
    (rect! ctx 14 -10 2 9 "#f5f8ff")
    (rect! ctx 16 -9  4 6 "#d92b3a")
    (rect! ctx 20 -8  2 3 "#c21f2e")
    (rect! ctx 21 -8  3 3 "#ffffff"))
  (.restore ctx)
  (if stunned?
    (draw-stunned-stars! ctx (+ px (* facing 12)) (- py 14) t)
    (draw-floating-zzz! ctx (+ px (* facing 12)) (- py 15) t)))

(defn- draw-sleeping-slime! [^js ctx px py facing t winter? stunned?]
  (rect! ctx (- px 17) (+ ground-y 1) 34 3 "rgba(10, 12, 18, 0.42)")
  (.save ctx)
  (.translate ctx (js/Math.floor px) (js/Math.floor py))
  (when (neg? facing) (.scale ctx -1 1))
  ;; Flat melted green slime puddle
  (rect! ctx -16 -4 32 4 "#2ea843")
  (rect! ctx -14 -8 28 5 "#5ce65c")
  (rect! ctx -10 -10 20 3 "#7ff576")
  (rect! ctx -7  -9 5 2 "#c8ffbe")
  ;; Tranquilizer dart sticking straight out of slime top (omitted when boss-stunned)
  (when-not stunned?
    (rect! ctx -1 -14 2 5 "#4ef2ff")
    (rect! ctx -2 -15 4 2 "#ff5ea8"))
  ;; Closed eyes
  (rect! ctx 3 -6 3 1 "#16291a")
  (rect! ctx 8 -6 3 1 "#16291a")
  (when winter?
    (draw-santa-hat! ctx -7 -10 11))
  (.restore ctx)
  (if stunned?
    (draw-stunned-stars! ctx (+ px (* facing 6)) (- py 15) t)
    (draw-floating-zzz! ctx (+ px (* facing 8)) (- py 16) t)))

(defn- draw-sleeping-ghost! [^js ctx px py facing t winter? stunned?]
  (rect! ctx (- px 15) (+ ground-y 1) 30 3 "rgba(120, 245, 255, 0.25)")
  (.save ctx)
  (.translate ctx (js/Math.floor px) (js/Math.floor py))
  (when (neg? facing) (.scale ctx -1 1))
  (set! (.-globalAlpha ctx) 0.78)
  ;; Flat snoozing translucent ghost wisp
  (rect! ctx -14 -5 28 5 "#9aeef9")
  (rect! ctx -12 -9 24 6 "#d8fcff")
  (rect! ctx -8  -11 16 3 "#f5ffff")
  (when-not stunned?
    (rect! ctx -1 -15 2 5 "#4ef2ff")
    (rect! ctx -2 -16 4 2 "#ff5ea8"))
  (rect! ctx 2 -7 3 1 "#132236")
  (rect! ctx 7 -7 3 1 "#132236")
  (when winter?
    (draw-santa-hat! ctx -6 -11 10))
  (.restore ctx)
  (if stunned?
    (draw-stunned-stars! ctx (+ px (* facing 6)) (- py 15) t)
    (draw-floating-zzz! ctx (+ px (* facing 8)) (- py 16) t)))

(defn- draw-sleeping-monster! [^js ctx monster px py facing t winter? stunned?]
  (case monster
    "vampire" (draw-sleeping-vampire! ctx px py facing t winter? stunned?)
    "slime"   (draw-sleeping-slime! ctx px py facing t winter? stunned?)
    "ghost"   (draw-sleeping-ghost! ctx px py facing t winter? stunned?)
    (draw-sleeping-zombie! ctx px py facing t winter? stunned?)))

;; ---------------------------------------------------------------------------
;; Zombie pixel sprite

(defn- draw-zombie!
  "Draws the pixel-art zombie anchored at bottom-center (px, py) on screen."
  [^js ctx px py {:keys [facing crouch carrying has-rifle rifle-aiming? on-ground vy walk-phase t squash tumble? winter?]}]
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
        (when winter?
          (draw-santa-hat! ctx -3 -23 11))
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
        (when winter?
          (draw-santa-hat! ctx -4 -34 11))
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
  [^js ctx px py {:keys [facing crouch carrying has-rifle rifle-aiming? on-ground vy walk-phase t squash tumble? winter?]}]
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
        (when winter?
          (draw-santa-hat! ctx -2 -23 10))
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
        (when winter?
          (draw-santa-hat! ctx -3 -35 10))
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
  [^js ctx px py {:keys [facing crouch carrying has-rifle rifle-aiming? on-ground vy walk-phase t squash tumble? winter?]}]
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
        (when winter?
          (draw-santa-hat! ctx -6 -12 12))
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
        (when winter?
          (draw-santa-hat! ctx (- 5 hw) (- -1 h) (max 10 (- w 10))))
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

(defn- draw-ghost!
  "Draws the playable floating Ghost monster anchored at bottom-center (px, py), matching Story Mode."
  [^js ctx px py {:keys [facing crouch carrying has-rifle rifle-aiming? on-ground t tumble? winter?]}]
  (let [hover (if on-ground (js/Math.round (* (js/Math.sin (* t 5.5)) 2)) 0)
        wisp  (if (< (mod t 0.28) 0.14) 0 1)]
    ;; Soft glowing cyan floor reflection underneath floating ghost
    (rect! ctx (- px 9) (+ ground-y 1) 18 2 "rgba(120, 245, 255, 0.35)")
    (.save ctx)
    (.translate ctx (js/Math.floor px) (js/Math.floor (+ py hover)))
    (when (neg? facing) (.scale ctx -1 1))
    (when tumble?
      (.translate ctx 0 -14)
      (.rotate ctx (* (js/Math.sin (* t 28)) 0.35))
      (.translate ctx 0 14))
    (set! (.-globalAlpha ctx) (if crouch 0.62 0.94))
    (if crouch
      ;; Translucent sleek low crouch-phase ghost!
      (do
        (rect! ctx -10 -12 20 9  "#a8f6ff")
        (rect! ctx -8  -14 16 10 "#e6feff")
        (rect! ctx -12 -6  5  3  "#7be8f7")
        (rect! ctx -4  -5  6  3  "#a8f6ff")
        (rect! ctx 4   -6  5  3  "#7be8f7")
        (rect! ctx 2 -11 2 3 "#132236")
        (rect! ctx 6 -11 2 3 "#132236")
        (rect! ctx 3 -11 1 1 "#ffffff")
        (rect! ctx 7 -11 1 1 "#ffffff")
        (when winter?
          (draw-santa-hat! ctx -6 -14 11))
        (when (and has-rifle (not carrying))
          (let [ry -10]
            (rect! ctx 4  (+ ry 1) 5 3 "#d8fcff")
            (rect! ctx 2  ry       13 2 "#262c38")
            (rect! ctx 6  (- ry 1) 4  2 "#4ef2ff")
            (rect! ctx 14 ry       3  1 "#8d99ad")
            (when rifle-aiming?
              (let [blink (< (mod t 0.2) 0.1)]
                (rect! ctx 17 (- ry 1) 3 3 (if blink "#ff4f7a" "#4ef2ff"))
                (rect! ctx 18 ry       1 1 "#ffffff"))))))
      ;; Floating tall glowing Ghost hero!
      (do
        ;; Ethereal outer aura glow
        (rect! ctx -10 -26 20 22 "rgba(125, 245, 255, 0.22)")
        ;; Raised ghostly arms holding someone overhead when carrying
        (when carrying
          (rect! ctx -6 -37 3 12 "#d8fcff")
          (rect! ctx 3  -37 3 12 "#e8feff"))
        ;; Rounded pixel ghost body
        (rect! ctx -7 -27 14 21 "#d8fcff")
        (rect! ctx -9 -24 18 17 "#c2f7ff")
        (rect! ctx -5 -29 10 3  "#f5ffff")
        (rect! ctx -6 -25 4  12 "#ffffff")
        ;; Animated wispy tail scallops
        (rect! ctx (- -9 wisp) -7 4 4 "#9aeef9")
        (rect! ctx -3          (+ -7 wisp) 6 5 "#b8f6ff")
        (rect! ctx (+ 4 wisp)  -7 4 4 "#9aeef9")
        ;; Cute floating hands
        (when-not carrying
          (rect! ctx 8 -18 4 3 "#e8feff")
          (rect! ctx -11 -17 3 3 "#b8f6ff"))
        ;; Big expressive dark eyes + white sparkle + mouth
        (rect! ctx 1 -22 3 4 "#132236")
        (rect! ctx 5 -22 3 4 "#132236")
        (rect! ctx 2 -22 1 1 "#ffffff")
        (rect! ctx 6 -22 1 1 "#ffffff")
        (rect! ctx 3 -16 3 2 "#2b425c")
        (when winter?
          (draw-santa-hat! ctx -6 -29 11))
        ;; Stolen tranquilizer rifle held forward!
        (when (and has-rifle (not carrying))
          (let [ry -18]
            (rect! ctx 4  (+ ry 1) 5 3 "#e8feff")
            (rect! ctx 2  ry       13 2 "#262c38")
            (rect! ctx 6  (- ry 1) 4  2 "#4ef2ff")
            (rect! ctx 14 ry       3  1 "#8d99ad")
            (when rifle-aiming?
              (let [blink (< (mod t 0.2) 0.1)]
                (rect! ctx 17 (- ry 1) 3 3 (if blink "#ff4f7a" "#4ef2ff"))
                (rect! ctx 18 ry       1 1 "#ffffff")))))))
    (.restore ctx)))

(defn- draw-monster!
  "Dispatches drawing for zombie, vampire, slime, or ghost."
  [^js ctx monster px py opts]
  (case monster
    "vampire" (draw-vampire! ctx px py opts)
    "slime"   (draw-slime! ctx px py opts)
    "ghost"   (draw-ghost! ctx px py opts)
    (draw-zombie! ctx px py opts)))

;; ---------------------------------------------------------------------------
;; World Bosses: Giant Excavator (Kaupunki), Giant Snowman (Talvi), Giant Stickman (Piirustus)

(defn- draw-boss-excavator!
  "Draws the giant City boss: Iso kauhakaivuri (yellow/black hydraulic excavator with swinging bucket).
  During \"summon\", blasts a brass horn with pulsing sound waves to call mini-excavators."
  [^js ctx bx by facing st vy squash flash? t]
  (let [air?    (or (= st "air") (= st "enter") (= st "leave"))
        windup? (= st "windup")
        summon? (= st "summon")
        def?    (= st "defeated")
        sq-y    (cond windup? 5 (> squash 0) (js/Math.round (* squash 18)) :else 0)
        vib-x   (if summon? (js/Math.round (* (js/Math.sin (* t 58)) 1)) 0)
        boom-up (cond air? -10 summon? -6 windup? 5 :else 0)
        beacon  (< (mod t 0.28) 0.14)
        y-main  (if flash? "#fff6b8" "#eab824")
        y-hi    (if flash? "#ffffff" "#ffe066")
        y-dark  (if flash? "#e6d27a" "#b88612")
        steel   (if flash? "#dce4f0" "#3d4654")
        steel-d (if flash? "#a6b3c7" "#232933")]
    (.save ctx)
    (.translate ctx (+ bx vib-x) by)
    (when def? (.rotate ctx (* facing 0.28)))
    (when (neg? facing) (.scale ctx -1 1))
    ;; Heavy steel caterpillar tracks (telaketjut)
    (rect! ctx -26 -11 52 11 steel-d)
    (rect! ctx -24 -10 48 9  steel)
    (rect! ctx -27 -8  2  6  steel-d)
    (rect! ctx 25  -8  2  6  steel-d)
    ;; Drive wheels & glowing yellow rollers inside track
    (doseq [wx [-20 -11 -2 7 16]]
      (rect! ctx wx -8 5 5 "#14171f")
      (rect! ctx (+ wx 1) -7 3 3 y-main))
    ;; Track tread teeth along bottom
    (let [t-off (if air? (mod (js/Math.floor (* t 14)) 4) 0)]
      (loop [tx (+ -24 t-off)]
        (when (< tx 23)
          (rect! ctx tx -1 2 1 "#10131a")
          (recur (+ tx 5)))))

    ;; Turntable pedestal + main excavator chassis (bobs down during crouch/windup)
    (let [cy (+ -11 sq-y)]
      (rect! ctx -16 (- cy 4) 32 4 steel-d)
      ;; Rear engine counterweight body with black/yellow hazard stripes
      (rect! ctx -25 (- cy 24) 24 20 y-main)
      (rect! ctx -25 (- cy 24) 24 3  y-hi)
      (rect! ctx -25 (- cy 8)  24 4  y-dark)
      ;; Black diagonal hazard stripes on rear
      (doseq [hx [-23 -17 -11]]
        (rect! ctx hx (- cy 14) 3 7 "#1a1d24")
        (rect! ctx (+ hx 1) (- cy 15) 2 2 "#1a1d24"))
      ;; Exhaust chimney stack at rear
      (rect! ctx -21 (- cy 34) 4 10 steel-d)
      (rect! ctx -22 (- cy 35) 5 2  steel)

      ;; Front operator cabin + menacing glowing eyes inside dark cab glass!
      (rect! ctx -2 (- cy 35) 21 31 y-main)
      (rect! ctx -2 (- cy 35) 21 3  y-hi)
      (rect! ctx 15 (- cy 32) 4  28 y-dark)
      ;; Tinted cab windshield
      (rect! ctx 1 (- cy 31) 14 14 "#1c2a3d")
      (rect! ctx 2 (- cy 30) 11 11 "#2e4666")
      (rect! ctx 3 (- cy 29) 3  9  "#4a6d96")
      ;; Glowing fierce amber/red boss eyes glaring out of the excavator cab
      (rect! ctx 6  (- cy 25) 3 2 (if def? "#94a3b8" "#ff3b5c"))
      (rect! ctx 11 (- cy 25) 3 2 (if def? "#94a3b8" "#ff3b5c"))
      (rect! ctx 7  (- cy 25) 1 1 "#fff2b2")
      (rect! ctx 12 (- cy 25) 1 1 "#fff2b2")
      ;; Flashing amber warning beacon on top of cab
      (rect! ctx 4 (- cy 39) 6 4 steel-d)
      (rect! ctx 5 (- cy 41) 4 3 (if beacon "#ff9f1c" "#9e5410"))
      (when beacon
        (rect! ctx 1 (- cy 45) 12 9 "rgba(255, 174, 38, 0.25)"))
      ;; Brass air horn + pulsing sound waves when honking to summon mini-excavators!
      (when summon?
        (let [hy (- cy 42)
              p  (mod (* t 3.6) 1.0)]
          ;; Gleaming brass trumpet horn on cab roof
          (rect! ctx 11 (+ hy 1) 8 3 "#f5b82e")
          (rect! ctx 12 (+ hy 1) 6 1 "#fff2a6")
          (rect! ctx 18 (- hy 1) 4 7 "#d99216")
          (rect! ctx 20 (- hy 2) 3 9 "#ffda59")
          (rect! ctx 22 (- hy 1) 1 7 "#5c3608")
          ;; Expanding sound wave arcs blasting out of horn!
          (let [w1 (+ 25 (js/Math.floor (* p 8)))
                w2 (+ 31 (js/Math.floor (* (mod (+ p 0.33) 1.0) 8)))
                w3 (+ 37 (js/Math.floor (* (mod (+ p 0.66) 1.0) 8)))]
            (rect! ctx w1 (- hy 2) 2 9 "#fff08a")
            (rect! ctx (- w1 1) (- hy 4) 2 2 "#fff08a")
            (rect! ctx (- w1 1) (+ hy 7) 2 2 "#fff08a")
            (rect! ctx w2 (- hy 5) 2 15 "#63f0ff")
            (rect! ctx (- w2 1) (- hy 7) 2 2 "#63f0ff")
            (rect! ctx (- w2 1) (+ hy 10) 2 2 "#63f0ff")
            (rect! ctx w3 (- hy 7) 2 19 "rgba(255, 240, 138, 0.75)"))))

      ;; Giant articulated hydraulic boom + stick arm + toothed scoop bucket (kauha)!
      (let [b-top (+ (- cy 46) boom-up)
            s-tip (+ (- cy 14) (quot boom-up 2))]
        ;; Primary angled boom rising up-right
        (rect! ctx 14 (- cy 24) 8 10 steel-d)
        (rect! ctx 16 (- cy 34) 7 15 y-main)
        (rect! ctx 19 (- cy 43) 7 13 y-main)
        (rect! ctx 20 (- cy 43) 2 13 y-hi)
        ;; Hydraulic cylinder piston gleaming silver
        (rect! ctx 18 (- cy 28) 2 12 "#c8d4e3")
        ;; Boom elbow joint + stick arm reaching down-right
        (rect! ctx 22 b-top 10 8 y-dark)
        (rect! ctx 25 (+ b-top 2) 4 4 steel-d)
        (rect! ctx 27 (+ b-top 6) 6 22 y-main)
        (rect! ctx 28 (+ b-top 6) 2 22 y-hi)
        ;; Giant heavy steel scoop bucket with sharp digging teeth!
        (rect! ctx 25 (+ s-tip -6) 13 13 steel-d)
        (rect! ctx 27 (+ s-tip -4) 10 9  steel)
        (rect! ctx 35 (+ s-tip -5) 5  12 steel-d)
        ;; Jagged bucket teeth gleaming bright silver
        (rect! ctx 38 (+ s-tip -5) 3 2 "#d4deeb")
        (rect! ctx 39 (+ s-tip -1) 3 2 "#d4deeb")
        (rect! ctx 38 (+ s-tip 3)  3 2 "#d4deeb")))
    (.restore ctx)))

(defn- draw-boss-snowman!
  "Draws the giant Winter boss: Iso lumiukko (towering 3-tier snowman with top hat, carrot nose, scarf & branch arms).
  During \"summon\", bends arms down to sculpt mini-snowmen out of swirling snow mounds."
  [^js ctx bx by facing st vy squash flash? t]
  (let [air?    (or (= st "air") (= st "enter") (= st "leave"))
        windup? (= st "windup")
        summon? (= st "summon")
        def?    (= st "defeated")
        sq-y    (cond windup? 6 summon? 3 (> squash 0) (js/Math.round (* squash 20)) :else 0)
        arm-y   (cond air? -12
                      summon? (+ 14 (js/Math.round (* (js/Math.sin (* t 20)) 3)))
                      windup? 6
                      :else (js/Math.round (* (js/Math.sin (* t 6)) 2)))
        s-base  (if flash? "#ffffff" "#d0e5f7")
        s-mid   (if flash? "#ffffff" "#e7f4fd")
        s-hi    (if flash? "#ffffff" "#ffffff")
        coal    "#1a1f2b"
        scarf   (if flash? "#ff99a8" "#d92b3a")
        scarf2  "#f7d154"]
    (.save ctx)
    (.translate ctx bx by)
    (when def? (.rotate ctx (* facing 0.32)))
    (when (neg? facing) (.scale ctx -1 1))
    ;; Huge bottom snowball
    (let [b-h (- 26 (quot sq-y 2))]
      (rect! ctx -22 (- b-h)       44 b-h       s-base)
      (rect! ctx -24 (+ (- b-h) 4) 48 (- b-h 7) s-base)
      (rect! ctx -19 (+ (- b-h) 2) 34 (- b-h 4) s-mid)
      (rect! ctx -14 (+ (- b-h) 3) 14 7         s-hi)

      ;; Huge middle snowball + 3 coal buttons + wooden branch arms
      (let [m-bot (- (- b-h) -3)
            m-top (- m-bot 22)]
        (rect! ctx -17 m-top       34 22 s-base)
        (rect! ctx -19 (+ m-top 3) 38 16 s-base)
        (rect! ctx -14 (+ m-top 2) 26 18 s-mid)
        (rect! ctx -10 (+ m-top 3) 11 6  s-hi)
        ;; Three chunky coal buttons
        (rect! ctx 2 (+ m-top 5)  4 4 coal)
        (rect! ctx 3 (+ m-top 11) 4 4 coal)
        (rect! ctx 2 (+ m-top 17) 4 3 coal)
        ;; Gnarled wooden branch arms (raised menacingly when jumping, reaching down to sculpt snow when summoning!)
        (rect! ctx -29 (+ m-top 6 arm-y) 12 4 "#6b472f")
        (rect! ctx -33 (+ m-top 2 arm-y) 5  4 "#543623")
        (rect! ctx -35 (+ m-top 7 arm-y) 6  3 "#543623")
        (rect! ctx 17  (+ m-top 6 arm-y) 13 4 "#7d5539")
        (rect! ctx 28  (+ m-top 2 arm-y) 6  3 "#6b472f")
        (rect! ctx 29  (+ m-top 7 arm-y) 6  3 "#6b472f")
        ;; Swirling sculpted snow mounds rising beside the snowman during summon!
        (when summon?
          (let [swirl (js/Math.round (* (js/Math.sin (* t 18)) 2))]
            (doseq [mx [-33 33]]
              (rect! ctx (- mx 8) -10 16 10 "#cfe5f8")
              (rect! ctx (- mx 6) -15 12 7  "#edf7ff")
              (rect! ctx (- mx 4) (+ -18 swirl) 8 4 "#ffffff")
              (rect! ctx (+ mx -9 swirl) -14 2 2 "#ffffff")
              (rect! ctx (+ mx 7 (- swirl)) -17 2 2 "#e0f2ff"))))

        ;; Thick red & gold winter scarf wrapping neck + fluttering tails!
        (let [flap (if air? (js/Math.round (* (js/Math.sin (* t 18)) 3)) 0)]
          (rect! ctx -15 (- m-top 3) 30 5 scarf)
          (rect! ctx -14 (- m-top 1) 28 2 scarf2)
          (rect! ctx -18 (+ m-top 1 flap) 7 12 scarf)
          (rect! ctx -18 (+ m-top 5 flap) 7 2  scarf2)
          (rect! ctx -18 (+ m-top 9 flap) 7 2  scarf2))

        ;; Giant head snowball + fierce eyebrows, glowing icy eyes & huge carrot nose!
        (let [h-top (- m-top 21)]
          (rect! ctx -13 h-top       26 19 s-base)
          (rect! ctx -15 (+ h-top 3) 30 13 s-base)
          (rect! ctx -11 (+ h-top 2) 20 15 s-mid)
          (rect! ctx -8  (+ h-top 3) 9  5  s-hi)
          ;; Angry slanted coal eyebrows
          (rect! ctx -4 (+ h-top 4) 6 2 coal)
          (rect! ctx 0  (+ h-top 6) 4 2 coal)
          (rect! ctx 6  (+ h-top 4) 6 2 coal)
          (rect! ctx 5  (+ h-top 6) 4 2 coal)
          ;; Glowing icy-cyan boss eyes
          (rect! ctx -2 (+ h-top 7) 4 3 coal)
          (rect! ctx -1 (+ h-top 8) 2 2 (if def? "#94a3b8" "#52f0ff"))
          (rect! ctx 7  (+ h-top 7) 4 3 coal)
          (rect! ctx 8  (+ h-top 8) 2 2 (if def? "#94a3b8" "#52f0ff"))
          ;; Big jagged orange carrot nose!
          (rect! ctx 4  (+ h-top 10) 11 4 "#ff7a24")
          (rect! ctx 13 (+ h-top 11) 6  2 "#ff943d")
          (rect! ctx 6  (+ h-top 10) 2  1 "#ffb366")
          ;; Wide grumpy jagged coal smile
          (rect! ctx -3 (+ h-top 15) 3 2 coal)
          (rect! ctx 1  (+ h-top 14) 3 2 coal)
          (rect! ctx 5  (+ h-top 15) 3 2 coal)
          (rect! ctx 9  (+ h-top 14) 3 2 coal)
          ;; Giant black top hat (silinteri) with red ribbon + fluffy snow cap!
          (rect! ctx -16 (- h-top 3)  32 4 "#1a1f2b")
          (rect! ctx -11 (- h-top 15) 22 12 "#1f2533")
          (rect! ctx -9  (- h-top 14) 6  10 "#313a4f")
          (rect! ctx -11 (- h-top 6)  22 3  scarf)
          (rect! ctx -10 (- h-top 17) 18 3  "#f0f8ff"))))
    (.restore ctx)))

(defn- draw-boss-stickman!
  "Draws the giant Piirustus boss: Iso tikku-ukko (giant hand-drawn sketchy stick figure in dark graphite ink).
  During \"summon\", pulls out a giant yellow pencil and rapidly sketches mini-stickmen into existence!"
  [^js ctx bx by facing st vy squash flash? t]
  (let [air?    (or (= st "air") (= st "enter") (= st "leave"))
        windup? (= st "windup")
        summon? (= st "summon")
        def?    (= st "defeated")
        boil    (mod (js/Math.floor (* t 5.0)) 2)
        sq-y    (cond windup? 11 (> squash 0) (js/Math.round (* squash 24)) :else 0)
        ink     (if flash? "#ff4d6d" "#1e2330")
        ink2    (if flash? "rgba(255, 77, 109, 0.55)" "rgba(34, 40, 58, 0.45)")
        thick-line! (fn [x0 y0 x1 y1 seed]
                      (sketch-line! ctx x0 y0 x1 y1 ink (+ seed boil))
                      (sketch-line! ctx (+ x0 1) y0 (+ x1 1) y1 ink (+ seed 3 boil))
                      (sketch-line! ctx x0 (+ y0 1) x1 (+ y1 1) ink2 (+ seed 7 boil)))]
    (.save ctx)
    (.translate ctx bx by)
    (when def? (.rotate ctx (* facing 0.36)))
    (when (neg? facing) (.scale ctx -1 1))
    ;; Hip / torso / shoulder / head vertical anchors (deep crouch during windup!)
    (let [hip-y      (+ -28 sq-y)
          shoulder-y (+ -54 sq-y)
          head-cy    (+ -66 sq-y)]
      ;; Long jointed stick legs (bent knees during crouch/air, wide stance when landing)
      (let [knee-x-l (if (or windup? air?) -14 -7)
            knee-x-r (if (or windup? air?) 15  8)
            knee-y   (if air? (+ hip-y 12) (+ hip-y (quot (- 0 hip-y) 2)))
            foot-y   (if air? -4 0)
            foot-xl  (if air? -18 -13)
            foot-xr  (if air? 19  13)]
        (thick-line! -1 hip-y knee-x-l knee-y 2001)
        (thick-line! knee-x-l knee-y foot-xl foot-y 2002)
        (thick-line! 1 hip-y knee-x-r knee-y 2003)
        (thick-line! knee-x-r knee-y foot-xr foot-y 2004)
        ;; Sketchy stick feet
        (thick-line! foot-xl foot-y (- foot-xl 6) foot-y 2005)
        (thick-line! foot-xr foot-y (+ foot-xr 6) foot-y 2006))

      ;; Thick hand-drawn stick torso
      (thick-line! 0 hip-y 0 shoulder-y 2010)
      (sketch-line! ctx -1 hip-y -1 shoulder-y ink2 (+ 2011 boil))

      ;; Long wild sketchy stick arms (flailing up overhead during leaps, sketching with giant pencil when summoning!)
      (let [arm-flail (if air? (js/Math.round (* (js/Math.sin (* t 14)) 4)) 0)
            sc-x      (if summon? (js/Math.round (* (js/Math.cos (* t 24)) 5)) 0)
            sc-y      (if summon? (js/Math.round (* (js/Math.sin (* t 20)) 6)) 0)
            el-lx     (if air? -16 -14)
            el-ly     (if air? (+ shoulder-y -8 arm-flail) (if windup? (+ shoulder-y 10) (+ shoulder-y 8)))
            ha-lx     (if air? -24 -22)
            ha-ly     (if air? (+ shoulder-y -20 (- arm-flail)) (if windup? (+ shoulder-y 16) (+ shoulder-y 15)))
            el-rx     (cond air? 16 summon? 15 :else 14)
            el-ry     (cond air? (+ shoulder-y -9 (- arm-flail))
                            summon? (+ shoulder-y 6 (quot sc-y 2))
                            windup? (+ shoulder-y 10)
                            :else (+ shoulder-y 7))
            ha-rx     (cond air? 25 summon? (+ 25 sc-x) :else 23)
            ha-ry     (cond air? (+ shoulder-y -21 arm-flail)
                            summon? (+ shoulder-y 14 sc-y)
                            windup? (+ shoulder-y 15)
                            :else (+ shoulder-y 14))]
        (thick-line! 0 (+ shoulder-y 2) el-lx el-ly 2020)
        (thick-line! el-lx el-ly ha-lx ha-ly 2021)
        (thick-line! 0 (+ shoulder-y 2) el-rx el-ry 2022)
        (thick-line! el-rx el-ry ha-rx ha-ry 2023)
        ;; Little scribbled stick fingers
        (sketch-line! ctx ha-lx ha-ly (- ha-lx 4) (- ha-ly 3) ink (+ 2024 boil))
        (sketch-line! ctx ha-lx ha-ly (- ha-lx 4) (+ ha-ly 2) ink (+ 2025 boil))
        (when-not summon?
          (sketch-line! ctx ha-rx ha-ry (+ ha-rx 4) (- ha-ry 3) ink (+ 2026 boil))
          (sketch-line! ctx ha-rx ha-ry (+ ha-rx 4) (+ ha-ry 2) ink (+ 2027 boil)))
        ;; Giant hand-drawn yellow pencil + fresh emerging scribbles when summoning mini-stickmen!
        (when summon?
          (let [tip-x (+ ha-rx 10)
                tip-y (+ ha-ry 14)
                top-x (- ha-rx 8)
                top-y (- ha-ry 14)]
            ;; Pink eraser + silver ferrule at top of pencil
            (rect! ctx (- top-x 3) (- top-y 3) 6 5 "#f2889b")
            (rect! ctx (- top-x 2) (+ top-y 2) 6 3 "#c7d0de")
            ;; Yellow pencil shaft (angled downward to drawing point)
            (dotimes [k 18]
              (let [u  (/ k 18.0)
                    px (js/Math.round (+ top-x (* (- tip-x top-x) u)))
                    py (js/Math.round (+ (+ top-y 4) (* (- tip-y (+ top-y 4)) u)))]
                (rect! ctx (- px 2) (- py 1) 5 3 (if (< u 0.78) "#f5c542" "#f0d4a0"))))
            ;; Pencil dark graphite outline + sharp lead point
            (sketch-line! ctx (- top-x 2) (- top-y 2) (- tip-x 1) tip-y ink (+ 2050 boil))
            (sketch-line! ctx (+ top-x 3) (- top-y 2) (+ tip-x 2) tip-y ink (+ 2051 boil))
            (rect! ctx (- tip-x 1) tip-y 3 3 ink)
            ;; Emerging scribbled mini-stickman sketch lines right where the pencil draws!
            (sketch-line! ctx (- tip-x 6) (+ tip-y 2) (+ tip-x 6) (+ tip-y 5) ink (+ 2052 boil))
            (sketch-line! ctx (+ tip-x 6) (+ tip-y 5) (- tip-x 4) (+ tip-y 11) ink (+ 2053 boil))
            (sketch-line! ctx (- tip-x 4) (+ tip-y 11) (+ tip-x 7) (+ tip-y 14) ink2 (+ 2054 boil)))))

      ;; Huge hand-drawn sketchy stick-figure circle head!
      (let [r 12]
        ;; Cream paper fill inside head so background doodles don't clutter its face
        (rect! ctx (- r) (- head-cy (- r 2)) (* r 2) (- (* r 2) 4) "#fcf9f0")
        (rect! ctx (- (- r 2)) (- head-cy r) (- (* r 2) 4) (* r 2) "#fcf9f0")
        ;; Subtle pencil cross-hatching along left cheek
        (sketch-hatch-rect! ctx (- (- r 1)) (- head-cy 8) 7 16 4 "rgba(62, 70, 92, 0.22)")
        ;; Bold double-stroked wobbly octagon/circle head outline
        (thick-line! -6 (- head-cy r) 6 (- head-cy r) 2030)
        (thick-line! 6 (- head-cy r) r (- head-cy 5) 2031)
        (thick-line! r (- head-cy 5) r (+ head-cy 5) 2032)
        (thick-line! r (+ head-cy 5) 6 (+ head-cy r) 2033)
        (thick-line! 6 (+ head-cy r) -6 (+ head-cy r) 2034)
        (thick-line! -6 (+ head-cy r) (- r) (+ head-cy 5) 2035)
        (thick-line! (- r) (+ head-cy 5) (- r) (- head-cy 5) 2036)
        (thick-line! (- r) (- head-cy 5) -6 (- head-cy r) 2037)
        ;; Fierce sketchy V-eyebrows, glaring dot eyes & zigzag scowl mouth!
        (thick-line! -4 (- head-cy 6) 2 (- head-cy 3) 2040)
        (thick-line! 9  (- head-cy 6) 4 (- head-cy 3) 2041)
        (rect! ctx -2 (- head-cy 2) 3 3 ink)
        (rect! ctx 6  (- head-cy 2) 3 3 ink)
        ;; Zigzag gritting mouth
        (sketch-line! ctx -4 (+ head-cy 5) -1 (+ head-cy 7) ink (+ 2042 boil))
        (sketch-line! ctx -1 (+ head-cy 7) 2  (+ head-cy 4) ink (+ 2043 boil))
        (sketch-line! ctx 2  (+ head-cy 4) 5  (+ head-cy 7) ink (+ 2044 boil))
        (sketch-line! ctx 5  (+ head-cy 7) 8  (+ head-cy 5) ink (+ 2045 boil))))
    (.restore ctx)))

(defn- draw-boss-mummy!
  "Draws the giant Desert boss: Suuri muumio (towering wrapped ancient Pharaoh Mummy with golden collar,
  glowing mystical emerald eyes, trailing bandages, and sand-raising summoning animation!)."
  [^js ctx bx by facing st vy squash flash? t]
  (let [air?    (or (= st "air") (= st "enter") (= st "leave"))
        windup? (= st "windup")
        summon? (= st "summon")
        def?    (= st "defeated")
        sq-y    (cond windup? 7 (> squash 0) (js/Math.round (* squash 20)) :else 0)
        wrap    (if flash? "#ffffff" "#e6dbc0")
        wrap-d  (if flash? "#f5eedc" "#c4b48e")
        wrap-hi (if flash? "#ffffff" "#f7f1df")
        seam    "#7d6d50"
        gold    "#f2c541"
        gem     "#2ec4b6"
        eye-col (if def? "#94a3b8" "#6bff7a")
        flutter (js/Math.round (* (js/Math.sin (* t 12)) 3))]
    (.save ctx)
    (.translate ctx bx by)
    (when def? (.rotate ctx (* facing 0.32)))
    (when (neg? facing) (.scale ctx -1 1))
    ;; Trailing loose bandage ribbons fluttering behind the mummy!
    (rect! ctx -24 (+ -46 flutter) 12 3 wrap)
    (rect! ctx -29 (+ -44 (- flutter)) 7 2 wrap-d)
    (rect! ctx -22 (+ -30 (- flutter)) 10 3 wrap-d)
    (rect! ctx -27 (+ -28 flutter) 6 2 wrap)
    ;; Heavy wrapped mummy legs & giant bandaged feet
    (let [leg-h (- 22 (quot sq-y 2))
          spread (if air? 3 0)]
      (rect! ctx (- -14 spread) (- leg-h) 11 leg-h wrap-d)
      (rect! ctx (- -14 spread) (+ (- leg-h) 4) 11 2 seam)
      (rect! ctx (- -14 spread) (+ (- leg-h) 10) 11 2 seam)
      (rect! ctx (- -14 spread) (+ (- leg-h) 16) 11 2 seam)
      (rect! ctx (- -15 spread) -4 14 4 wrap)
      (rect! ctx (+ 3 spread) (- leg-h) 11 leg-h wrap)
      (rect! ctx (+ 3 spread) (+ (- leg-h) 3) 11 2 seam)
      (rect! ctx (+ 3 spread) (+ (- leg-h) 9) 11 2 seam)
      (rect! ctx (+ 3 spread) (+ (- leg-h) 15) 11 2 seam)
      (rect! ctx (+ 3 spread) -4 15 4 wrap-hi)

      ;; Towering wrapped torso + ancient golden/turquoise Pharaoh chest collar!
      (let [t-top (- (- leg-h) 30)]
        (rect! ctx -16 t-top 32 31 wrap)
        (rect! ctx -16 t-top 10 31 wrap-d)
        (rect! ctx -6  (+ t-top 2) 10 27 wrap-hi)
        ;; Criss-crossing bandage seam lines
        (doseq [sy [4 10 16 22 27]]
          (rect! ctx -16 (+ t-top sy) 32 1 seam))
        (rect! ctx -14 (+ t-top 14) 28 2 "#66573e")
        ;; Ornate golden & turquoise Pharaoh collar across shoulders
        (rect! ctx -15 (+ t-top 1) 30 5 gold)
        (rect! ctx -13 (+ t-top 3) 26 2 gem)
        (rect! ctx -11 (+ t-top 6) 22 2 gold)
        ;; Golden belt buckle with turquoise gem
        (rect! ctx -5 (+ t-top 25) 10 5 gold)
        (rect! ctx -2 (+ t-top 26) 4  3 gem)

        ;; Outstretched wrapped mummy arms (raised skyward with glowing sand-magic during summon!)
        (if summon?
          (let [glow (if (< (mod t 0.24) 0.12) "#6bff7a" "#ffe066")]
            ;; Both arms raised high summoning mini-mummies from the sand!
            (rect! ctx -23 (- t-top 16) 8 22 wrap-d)
            (rect! ctx -23 (- t-top 12) 8 1 seam)
            (rect! ctx -23 (- t-top 5)  8 1 seam)
            (rect! ctx 15  (- t-top 16) 8 22 wrap)
            (rect! ctx 15  (- t-top 12) 8 1 seam)
            (rect! ctx 15  (- t-top 5)  8 1 seam)
            ;; Mystical glowing green/gold energy aura around raised hands!
            (rect! ctx -26 (- t-top 22) 14 7 "rgba(107, 255, 122, 0.35)")
            (rect! ctx -21 (- t-top 20) 4  4 glow)
            (rect! ctx 12  (- t-top 22) 14 7 "rgba(107, 255, 122, 0.35)")
            (rect! ctx 17  (- t-top 20) 4  4 glow)
            ;; Swirling rising sand vortex mounds + tiny bandaged hands bursting up from the sand!
            (let [rise (js/Math.round (* (js/Math.sin (* t 16)) 2))]
              (doseq [mx [-34 34]]
                (rect! ctx (- mx 9) -9  18 9 "#d49f4f")
                (rect! ctx (- mx 7) -13 14 6 "#ebb96a")
                (rect! ctx (- mx 3) (+ -19 rise) 6 8 wrap)
                (rect! ctx (- mx 3) (+ -16 rise) 6 1 seam)
                (rect! ctx (- mx 9) (+ -15 (- rise)) 2 2 glow)
                (rect! ctx (+ mx 7) (+ -18 rise) 2 2 "#fae1a5"))))
          (let [arm-y (cond air? -11 windup? 6 :else 0)]
            ;; Back arm reaching out
            (rect! ctx 12 (+ t-top 6 arm-y) 17 6 wrap-d)
            (rect! ctx 17 (+ t-top 6 arm-y) 2  6 seam)
            ;; Front outstretched wrapped arm + trailing loose cloth strip
            (rect! ctx 8  (+ t-top 9 arm-y) 22 6 wrap)
            (rect! ctx 14 (+ t-top 9 arm-y) 2  6 seam)
            (rect! ctx 22 (+ t-top 9 arm-y) 2  6 seam)
            (rect! ctx 26 (+ t-top 15 arm-y) 3 (+ 7 (quot flutter 2)) wrap-d)))

        ;; Giant wrapped mummy head + golden Pharaoh brow band + fierce glowing emerald eyes!
        (let [h-top (- t-top 21)]
          (rect! ctx -12 h-top 24 21 wrap)
          (rect! ctx -12 h-top 6  21 wrap-d)
          (rect! ctx -4  (+ h-top 1) 12 18 wrap-hi)
          ;; Bandage wrap seams across face & forehead
          (rect! ctx -12 (+ h-top 4)  24 1 seam)
          (rect! ctx -12 (+ h-top 15) 24 1 seam)
          (rect! ctx -12 (+ h-top 19) 24 1 seam)
          ;; Ancient golden Pharaoh headband + turquoise gem on brow
          (rect! ctx -13 (+ h-top 1) 26 4 gold)
          (rect! ctx 1   (+ h-top 1) 4  4 gem)
          ;; Deep shadowed eye slit + fierce glowing emerald boss eyes!
          (rect! ctx -3 (+ h-top 7) 14 6 "#1b1714")
          (rect! ctx -1 (+ h-top 8) 4  3 eye-col)
          (rect! ctx 6  (+ h-top 8) 4  3 eye-col)
          (rect! ctx 0  (+ h-top 8) 2  1 "#eaffcc")
          (rect! ctx 7  (+ h-top 8) 2  1 "#eaffcc")
          ;; Grim bandage mouth gap
          (rect! ctx 1 (+ h-top 16) 7 2 "#2e241b"))))
    (.restore ctx)))

(defn- draw-boss-apartment!
  "Draws the upgraded City boss (unlocked with Ghost): Iso kerrostalo — a towering living apartment
  building on heavy stomping legs with glowing angry window-eyes and a huge chomping toothed mouth!"
  [^js ctx bx by facing st vy squash flash? t]
  (let [air?    (or (= st "air") (= st "enter") (= st "leave"))
        windup? (= st "windup")
        summon? (= st "summon")
        def?    (= st "defeated")
        sq-y    (cond windup? 7 (> squash 0) (js/Math.round (* squash 20)) :else 0)
        wall    (if flash? "#ffffff" "#64748b")
        wall-d  (if flash? "#e2e8f0" "#475569")
        wall-hi (if flash? "#ffffff" "#94a3b8")
        roof    (if flash? "#ffffff" "#334155")
        win-on  (if def? "#475569" "#fde047")
        win-eye (if def? "#94a3b8" "#ffea55")
        chomp   (cond
                  def?    1
                  summon? 6
                  air?    5
                  :else   (js/Math.max 1 (js/Math.round (+ 2.5 (* (js/Math.sin (* t 9.0)) 2.5)))))]
    (.save ctx)
    (.translate ctx bx by)
    (when def? (.rotate ctx (* facing 0.30)))
    (when (neg? facing) (.scale ctx -1 1))
    ;; Chunky concrete stomping legs & big foundation feet
    (let [leg-h  (- 20 (quot sq-y 2))
          spread (if air? 4 0)]
      ;; Back leg
      (rect! ctx (- -15 spread) (- leg-h) 11 leg-h wall-d)
      (rect! ctx (- -17 spread) -5 15 5 "#1e293b")
      (rect! ctx (- -15 spread) -4 11 2 "#475569")
      ;; Front leg
      (rect! ctx (+ 4 spread) (- leg-h) 11 leg-h wall)
      (rect! ctx (+ 4 spread) -5 15 5 "#1e293b")
      (rect! ctx (+ 6 spread) -4 11 2 "#64748b")
      ;; Towering 4-story apartment building torso
      (let [b-top (- (- leg-h) 52)]
        ;; Main concrete tower + side shading
        (rect! ctx -21 b-top 42 53 wall)
        (rect! ctx -21 b-top 11 53 wall-d)
        (rect! ctx -9  (+ b-top 2) 10 49 wall-hi)
        ;; Roof cornice, chimney & blinking radio antenna
        (rect! ctx -23 (- b-top 4) 46 5 roof)
        (rect! ctx -22 (- b-top 5) 44 2 "#94a3b8")
        (rect! ctx -16 (- b-top 11) 7 7 "#475569")
        (rect! ctx 9   (- b-top 14) 2 10 "#cbd5e1")
        (rect! ctx 8   (- b-top 16) 4 3 (if (< (mod t 0.4) 0.2) "#ff3b5c" "#7f1d1d"))
        ;; Lower side windows + small balconies
        (rect! ctx -18 (+ b-top 20) 5 6 win-on)
        (rect! ctx -18 (+ b-top 38) 5 6 "#1e293b")
        (rect! ctx 14  (+ b-top 38) 5 6 win-on)
        (rect! ctx -23 (+ b-top 26) 8 2 "#1e293b")
        (rect! ctx 15  (+ b-top 26) 8 2 "#1e293b")
        ;; Top-floor fierce glowing window-EYES + heavy concrete scowling eyebrows!
        (rect! ctx -12 (+ b-top 6)  10 10 "#1e293b")
        (rect! ctx 4   (+ b-top 6)  10 10 "#1e293b")
        (rect! ctx -10 (+ b-top 8)  7  7  win-eye)
        (rect! ctx 6   (+ b-top 8)  7  7  win-eye)
        ;; Glowing angry pupils looking forward
        (rect! ctx -6  (+ b-top 10) 3  4  "#dc2626")
        (rect! ctx 9   (+ b-top 10) 3  4  "#dc2626")
        ;; Heavy angled concrete eyebrows
        (rect! ctx -13 (+ b-top 4) 6 3 "#0f172a")
        (rect! ctx -7  (+ b-top 6) 6 3 "#0f172a")
        (rect! ctx 9   (+ b-top 4) 6 3 "#0f172a")
        (rect! ctx 3   (+ b-top 6) 6 3 "#0f172a")
        ;; HUGE CHOMPING MOUTH across the middle facade with sharp white concrete teeth!
        (let [my (+ b-top 22)
              mh (+ 9 chomp)]
          (rect! ctx -12 (- my 1) 28 (+ mh 2) "#0f172a")
          (rect! ctx -10 my       24 mh       "#450a0a")
          ;; Red tongue inside the cavernous mouth
          (rect! ctx -4 (+ my (- mh 4)) 14 4 "#e11d48")
          ;; Sharp upper white teeth
          (doseq [tx [-9 -3 3 9]]
            (rect! ctx tx my 4 4 "#f8fafc"))
          ;; Sharp lower white teeth rising up
          (doseq [tx [-6 0 6 11]]
            (rect! ctx tx (+ my (- mh 3)) 3 3 "#e2e8f0"))
          ;; Dramatic roar soundwaves when summoning mini-houses!
          (when summon?
            (let [pulse (< (mod t 0.22) 0.11)
                  rc    (if pulse "#fde047" "#fb923c")]
              (rect! ctx 18 (+ my 1) 4 2 rc)
              (rect! ctx 24 (- my 2) 5 3 rc)
              (rect! ctx 24 (+ my 6) 5 3 rc)
              (rect! ctx 31 (- my 4) 4 14 "rgba(253, 224, 71, 0.5)"))))))
    (.restore ctx)))

(defn- draw-boss-yeti!
  "Draws the upgraded Winter boss (unlocked with Ghost): Jeti — a massive shaggy snow-white and
  ice-blue Abominable Snowman with curved horns, glowing cyan eyes, fangs, and huge clawed arms!"
  [^js ctx bx by facing st vy squash flash? t]
  (let [air?    (or (= st "air") (= st "enter") (= st "leave"))
        windup? (= st "windup")
        summon? (= st "summon")
        def?    (= st "defeated")
        sq-y    (cond windup? 8 (> squash 0) (js/Math.round (* squash 22)) :else 0)
        fur     (if flash? "#ffffff" "#eef8ff")
        fur-d   (if flash? "#e0f2fe" "#b8dcf2")
        fur-sh  (if flash? "#bae6fd" "#7cb7db")
        skin    (if flash? "#ffffff" "#6495c4")
        skin-d  (if flash? "#e0f2fe" "#436d99")
        eye-col (if def? "#94a3b8" "#38f6ff")]
    (.save ctx)
    (.translate ctx bx by)
    (when def? (.rotate ctx (* facing 0.32)))
    (when (neg? facing) (.scale ctx -1 1))
    ;; Thick shaggy Yeti legs & huge frost-blue clawed feet
    (let [leg-h  (- 20 (quot sq-y 2))
          spread (if air? 4 0)]
      (rect! ctx (- -16 spread) (- leg-h) 13 leg-h fur-d)
      (rect! ctx (- -18 spread) -6 16 6 skin-d)
      (rect! ctx (- -4 spread)  -4 3 4 "#e0f2fe")
      (rect! ctx (+ 3 spread) (- leg-h) 13 leg-h fur)
      (rect! ctx (+ 3 spread) -6 16 6 skin)
      (rect! ctx (+ 17 spread) -4 3 4 "#ffffff")
      ;; Broad towering shaggy fur torso
      (let [t-top (- (- leg-h) 34)]
        (rect! ctx -22 t-top 44 35 fur)
        (rect! ctx -22 t-top 14 35 fur-d)
        (rect! ctx -8  (+ t-top 2) 16 30 "#ffffff")
        ;; Jagged shaggy fur tufts around shoulders & waist
        (rect! ctx -25 (+ t-top 4)  5 16 fur-sh)
        (rect! ctx 20  (+ t-top 4)  5 16 fur-d)
        (rect! ctx -18 (+ t-top 32) 7 5 fur-d)
        (rect! ctx -5  (+ t-top 33) 8 4 fur)
        (rect! ctx 8   (+ t-top 32) 7 5 fur)
        ;; Shaggy pale-blue chest ridge
        (rect! ctx -10 (+ t-top 8) 22 10 fur-d)
        (rect! ctx -6  (+ t-top 11) 14 5 fur-sh)
        ;; Enormous shaggy clawed arms (pounding ice / raised roaring during summon!)
        (if summon?
          (let [pound (js/Math.round (* (js/Math.sin (* t 18.0)) 5))]
            (rect! ctx -30 (+ t-top -12 pound) 11 24 fur-d)
            (rect! ctx -31 (+ t-top -16 pound) 12 7 skin-d)
            (rect! ctx 19  (+ t-top -12 (- pound)) 11 24 fur)
            (rect! ctx 19  (+ t-top -16 (- pound)) 12 7 skin)
            ;; Icy frost shockwaves on the snow around Yeti!
            (doseq [mx [-34 34]]
              (rect! ctx (- mx 9) -8 18 8 "#bae6fd")
              (rect! ctx (- mx 6) -14 12 7 "#e0f2fe")
              (rect! ctx (- mx 3) -18 6 5 "#38f6ff")))
          (let [arm-y (cond air? -10 windup? 6 :else 0)]
            ;; Back shaggy arm
            (rect! ctx -28 (+ t-top 5 arm-y) 9 23 fur-sh)
            (rect! ctx -29 (+ t-top 24 arm-y) 10 6 skin-d)
            ;; Front mighty shaggy arm + 3 white claws
            (rect! ctx 17  (+ t-top 4 arm-y) 11 24 fur)
            (rect! ctx 18  (+ t-top 24 arm-y) 11 7 skin)
            (rect! ctx 27  (+ t-top 25 arm-y) 3 2 "#ffffff")
            (rect! ctx 27  (+ t-top 28 arm-y) 3 2 "#ffffff")))
        ;; Towering shaggy Yeti head, curved ivory horns, fierce frost face & roaring fangs!
        (let [h-top (- t-top 20)]
          ;; Curved horns on top of head
          (rect! ctx -14 (- h-top 6) 5 7 "#cbd5e1")
          (rect! ctx -16 (- h-top 9) 4 4 "#f8fafc")
          (rect! ctx 9   (- h-top 6) 5 7 "#e2e8f0")
          (rect! ctx 12  (- h-top 9) 4 4 "#ffffff")
          ;; Thick white fur mane head
          (rect! ctx -15 h-top 30 22 fur)
          (rect! ctx -15 h-top 8 22 fur-d)
          (rect! ctx -11 (- h-top 3) 22 5 "#ffffff")
          ;; Bare frost-blue face plate
          (rect! ctx -8 (+ h-top 4) 20 15 skin)
          (rect! ctx -8 (+ h-top 4) 5 15 skin-d)
          ;; Heavy white scowling fur eyebrows
          (rect! ctx -7 (+ h-top 4) 8 3 "#ffffff")
          (rect! ctx 4  (+ h-top 4) 8 3 "#ffffff")
          ;; Glowing icy cyan Yeti eyes!
          (rect! ctx -4 (+ h-top 7) 4 3 eye-col)
          (rect! ctx 5  (+ h-top 7) 4 3 eye-col)
          (rect! ctx -3 (+ h-top 7) 2 1 "#ffffff")
          (rect! ctx 6  (+ h-top 7) 2 1 "#ffffff")
          ;; Roaring open mouth with sharp white fangs
          (let [mh (if (or summon? air?) 7 5)]
            (rect! ctx -4 (+ h-top 12) 13 mh "#1e1b2e")
            (rect! ctx -3 (+ h-top 12) 2 3 "#ffffff")
            (rect! ctx 6  (+ h-top 12) 2 3 "#ffffff")
            (rect! ctx 1  (+ h-top (+ 10 mh)) 2 2 "#ffffff")))))
    (.restore ctx)))

(defn- draw-boss-blob!
  "Draws the upgraded Drawing-world boss (unlocked with Ghost): Iso pallurahahmo — a giant
  hand-drawn sketchy round ball creature with boiling ink outlines, crayon hatches, and big goofy-fierce eyes!"
  [^js ctx bx by facing st vy squash flash? t]
  (let [air?    (or (= st "air") (= st "enter") (= st "leave"))
        windup? (= st "windup")
        summon? (= st "summon")
        def?    (= st "defeated")
        sq-y    (cond windup? 8 (> squash 0) (js/Math.round (* squash 22)) :else 0)
        boil    (mod (js/Math.floor (* t 6.0)) 3)
        ink     (if flash? "#e11d48" "#1e2330")
        fill    (if flash? "#ffffff" "#fcf9f0")
        crayon1 (if flash? "#ffe4e6" "#60a5fa")
        crayon2 (if flash? "#ffe4e6" "#fb923c")
        thick-line! (fn [x1 y1 x2 y2 seed]
                      (sketch-line! ctx x1 y1 x2 y2 ink (+ seed boil))
                      (sketch-line! ctx (+ x1 1) y1 (+ x2 1) y2 ink (+ seed 50 boil))
                      (sketch-line! ctx x1 (+ y1 1) x2 (+ y2 1) ink (+ seed 100 boil)))]
    (.save ctx)
    (.translate ctx bx by)
    (when def? (.rotate ctx (* facing 0.34)))
    (when (neg? facing) (.scale ctx -1 1))
    ;; Bouncy sketchy doodle legs sticking out under the round ball!
    (let [leg-h  (- 15 (quot sq-y 2))
          spread (if air? 6 0)
          cy     (- (- leg-h) 25)
          rx     (+ 25 (quot sq-y 2))
          ry     (- 24 (quot sq-y 3))]
      (thick-line! -10 (- leg-h) (- -13 spread) 0 2601)
      (thick-line! (- -13 spread) 0 (- -4 spread) 0 2602)
      (thick-line! 10 (- leg-h) (+ 13 spread) 0 2603)
      (thick-line! (+ 13 spread) 0 (+ 22 spread) 0 2604)
      ;; Paper-cream round ball fill (octagonal pixelated circle)
      (rect! ctx (- (- rx 6)) (- cy ry) (* 2 (- rx 6)) (* 2 ry) fill)
      (rect! ctx (- rx) (- cy (- ry 6)) (* 2 rx) (* 2 (- ry 6)) fill)
      ;; Playful colored-pencil shading hatches inside the round ball!
      (doseq [hy [-16 -10 -4 2 8 14]]
        (let [hw (max 8 (- rx (js/Math.floor (* (js/Math.abs hy) 0.55))))]
          (sketch-hline! ctx (- hw) (+ cy hy) (quot hw 2) crayon1 (+ 2610 hy boil))
          (sketch-hline! ctx (+ 6 (quot hw 4)) (+ cy hy) (quot hw 2) crayon2 (+ 2620 hy boil))))
      ;; Heavy hand-drawn boiling ink circle outline!
      (let [x0 (- rx) x1 (- (- rx 7)) x2 (- rx 7) x3 rx
            y0 (- cy ry) y1 (- cy (- ry 7)) y2 (+ cy (- ry 7)) y3 (+ cy ry)]
        (thick-line! x1 y0 x2 y0 2630)
        (thick-line! x2 y0 x3 y1 2631)
        (thick-line! x3 y1 x3 y2 2632)
        (thick-line! x3 y2 x2 y3 2633)
        (thick-line! x2 y3 x1 y3 2634)
        (thick-line! x1 y3 x0 y2 2635)
        (thick-line! x0 y2 x0 y1 2636)
        (thick-line! x0 y1 x1 y0 2637))
      ;; Wiggly sketchy arms poking out from the sides of the round ball!
      (let [arm-y (cond summon? -14 air? -10 windup? 6 :else 0)]
        (thick-line! (- rx) (+ cy 2) (- (- rx) 11) (+ cy -4 arm-y) 2640)
        (thick-line! rx     (+ cy 2) (+ rx 12)     (+ cy -4 arm-y) 2641)
        ;; Giant colored pencil & doodle spirals when summoning mini-balls!
        (when summon?
          (let [wig (js/Math.round (* (js/Math.sin (* t 20.0)) 4))]
            (rect! ctx (+ rx 8) (+ cy -18 wig) 6 20 "#f59e0b")
            (rect! ctx (+ rx 8) (+ cy -22 wig) 6 4  "#fb7185")
            (rect! ctx (+ rx 9) (+ cy 2 wig)   4 4  "#fde68a")
            (rect! ctx (+ rx 10) (+ cy 6 wig)  2 3  ink)
            (sketch-hline! ctx (+ rx 16) (+ cy -8 wig) 10 crayon1 (+ 2645 boil))
            (sketch-hline! ctx (+ rx 18) (+ cy 2 (- wig)) 10 crayon2 (+ 2646 boil)))))
      ;; Huge expressive drawn cartoon eyes + fierce angled pencil eyebrows + zigzag grin!
      (rect! ctx -11 (- cy 11) 11 11 "#ffffff")
      (rect! ctx 5   (- cy 11) 11 11 "#ffffff")
      (sketch-hline! ctx -11 (- cy 11) 11 ink (+ 2650 boil))
      (sketch-hline! ctx -11 cy        11 ink (+ 2651 boil))
      (sketch-vline! ctx -11 (- cy 11) 11 ink (+ 2652 boil))
      (sketch-vline! ctx 0   (- cy 11) 11 ink (+ 2653 boil))
      (sketch-hline! ctx 5   (- cy 11) 11 ink (+ 2654 boil))
      (sketch-hline! ctx 5   cy        11 ink (+ 2655 boil))
      (sketch-vline! ctx 5   (- cy 11) 11 ink (+ 2656 boil))
      (sketch-vline! ctx 16  (- cy 11) 11 ink (+ 2657 boil))
      ;; Pupils
      (rect! ctx -5 (- cy 7) 4 4 ink)
      (rect! ctx 10 (- cy 7) 4 4 ink)
      ;; Fierce pencil V-brows
      (thick-line! -12 (- cy 15) 1  (- cy 10) 2660)
      (thick-line! 17  (- cy 15) 4  (- cy 10) 2661)
      ;; Big wobbly scribbled mouth with zigzag teeth
      (let [my (+ cy 8)]
        (rect! ctx -9 my 22 (if (or summon? air?) 8 5) ink)
        (rect! ctx -7 (+ my 1) 4 3 "#ffffff")
        (rect! ctx -1 (+ my 1) 4 3 "#ffffff")
        (rect! ctx 5  (+ my 1) 4 3 "#ffffff")
        (when (or summon? air?)
          (rect! ctx -4 (+ my 5) 12 2 "#fb7185"))))
    (.restore ctx)))

(defn- draw-boss-maharaja!
  "Draws the upgraded Desert boss (unlocked with Ghost): Mahtava maharadža — a towering royal
  desert ruler with a jeweled golden turban & feather plume, grand handlebar mustache, ornate
  purple-and-gold robe, fluttering crimson cape, and radiant golden scepter!"
  [^js ctx bx by facing st vy squash flash? t]
  (let [air?    (or (= st "air") (= st "enter") (= st "leave"))
        windup? (= st "windup")
        summon? (= st "summon")
        def?    (= st "defeated")
        sq-y    (cond windup? 7 (> squash 0) (js/Math.round (* squash 20)) :else 0)
        robe    (if flash? "#ffffff" "#6b21a8")
        robe-d  (if flash? "#f3e8ff" "#4c1d95")
        gold    (if flash? "#ffffff" "#f5b82e")
        gold-hi "#fef08a"
        crimson (if flash? "#ffffff" "#dc2626")
        skin    (if flash? "#ffffff" "#c68642")
        skin-d  (if flash? "#fde68a" "#9e632b")
        flutter (js/Math.round (* (js/Math.sin (* t 11.0)) 3))]
    (.save ctx)
    (.translate ctx bx by)
    (when def? (.rotate ctx (* facing 0.32)))
    (when (neg? facing) (.scale ctx -1 1))
    ;; Fluttering royal crimson & gold cape behind him!
    (rect! ctx -25 (+ -48 flutter) 14 34 crimson)
    (rect! ctx -28 (+ -44 (- flutter)) 6 24 "#991b1b")
    (rect! ctx -25 (+ -16 flutter) 14 3 gold)
    ;; Royal silken trousers & curled-toe golden slippers (babouche!)
    (let [leg-h  (- 20 (quot sq-y 2))
          spread (if air? 3 0)]
      (rect! ctx (- -13 spread) (- leg-h) 10 leg-h "#f8fafc")
      (rect! ctx (- -14 spread) -5 13 5 gold)
      (rect! ctx (- -2 spread)  -7 3 3 gold)
      (rect! ctx (+ 3 spread) (- leg-h) 10 leg-h "#e2e8f0")
      (rect! ctx (+ 3 spread) -5 14 5 gold)
      (rect! ctx (+ 16 spread) -7 3 4 gold-hi)
      ;; Ornate purple & gold royal sherwani torso
      (let [t-top (- (- leg-h) 31)]
        (rect! ctx -16 t-top 32 32 robe)
        (rect! ctx -16 t-top 10 32 robe-d)
        ;; Golden embroidered front trim + crimson royal sash + ruby/emerald jewel buckle
        (rect! ctx -3 t-top 6 31 gold)
        (rect! ctx -1 (+ t-top 2) 2 27 gold-hi)
        (rect! ctx -16 (+ t-top 20) 32 5 crimson)
        (rect! ctx -5  (+ t-top 19) 10 7 gold)
        (rect! ctx -2  (+ t-top 21) 4  3 "#2ec4b6")
        ;; Royal golden shoulder epaulets
        (rect! ctx -18 t-top 7 5 gold)
        (rect! ctx 11  t-top 7 5 gold)
        ;; Royal arms & gleaming golden scepter (raised skyward with magic aura during summon!)
        (let [arm-y (cond summon? -14 air? -8 windup? 5 :else 0)]
          ;; Front arm holding the tall golden royal scepter
          (rect! ctx 11 (+ t-top 6 arm-y) 11 6 robe)
          (rect! ctx 19 (+ t-top 6 arm-y) 5 6 skin)
          ;; Gleaming golden scepter shaft + glowing emerald & ruby jewel head!
          (rect! ctx 22 (+ t-top -20 arm-y) 3 40 gold)
          (rect! ctx 23 (+ t-top -18 arm-y) 1 36 gold-hi)
          (rect! ctx 19 (+ t-top -26 arm-y) 9 8 gold)
          (rect! ctx 21 (+ t-top -24 arm-y) 5 4 (if (and summon? (< (mod t 0.22) 0.11)) "#6bff7a" "#ef4444"))
          (when summon?
            (rect! ctx 14 (+ t-top -31 arm-y) 19 18 "rgba(253, 224, 71, 0.35)")
            (doseq [mx [-34 34]]
              (rect! ctx (- mx 7) -10 14 10 "rgba(253, 224, 71, 0.45)")
              (rect! ctx (- mx 4) -16 8 6 "#2ec4b6"))))
        ;; Distinguished Maharaja head, glorious curled handlebar mustache & magnificent jeweled turban!
        (let [h-top (- t-top 18)]
          (rect! ctx -10 h-top 20 18 skin)
          (rect! ctx -10 h-top 5 18 skin-d)
          ;; Neat dark royal beard & chin
          (rect! ctx -8 (+ h-top 13) 17 5 "#1e1b24")
          ;; Fierce brows & glowing golden-amber eyes
          (rect! ctx -5 (+ h-top 4) 6 2 "#1e1b24")
          (rect! ctx 3  (+ h-top 4) 6 2 "#1e1b24")
          (rect! ctx -3 (+ h-top 6) 3 3 (if def? "#94a3b8" "#fde047"))
          (rect! ctx 5  (+ h-top 6) 3 3 (if def? "#94a3b8" "#fde047"))
          ;; GLORIOUS giant curled handlebar mustache!
          (rect! ctx -10 (+ h-top 10) 24 3 "#18141c")
          (rect! ctx -12 (+ h-top 8)  3  3 "#18141c")
          (rect! ctx 13  (+ h-top 8)  3  3 "#18141c")
          ;; Towering layered golden & ivory ROYAL TURBAN!
          (rect! ctx -14 (- h-top 11) 28 13 gold)
          (rect! ctx -12 (- h-top 13) 24 10 "#fef3c7")
          (rect! ctx -14 (- h-top 7)  28 3  crimson)
          (rect! ctx -10 (- h-top 11) 20 2  gold)
          ;; Sparkling ruby brooch + tall bobbing white-and-gold royal feather plume!
          (rect! ctx 0 (- h-top 12) 6 6 gold)
          (rect! ctx 1 (- h-top 11) 4 4 "#ef4444")
          (rect! ctx 2 (- h-top 11) 2 2 "#fecaca")
          (rect! ctx 1 (- h-top 21) 4 9 "#ffffff")
          (rect! ctx 3 (- h-top 23) 4 6 gold-hi))))
    (.restore ctx)))

(defn- draw-boss-target-marker!
  "Draws a crisp flashing red/amber target reticle on the ground where a boss locked its stomp jump."
  [^js ctx ^js boss cam-x vw t]
  (when-let [aim-x (when (and boss (or (= (.-state boss) "windup") (= (.-state boss) "air")))
                     (.-aim-x boss))]
    (let [tx (js/Math.floor (- aim-x cam-x))]
      (when (and (> tx -40) (< tx (+ vw 40)))
        (let [rem    (or (.-timer boss) 0)
              urgent (or (= (.-state boss) "air") (<= rem 0.55))
              period (if urgent 0.18 0.36)
              blink? (< (mod t period) (/ period 2))
              c-main (if blink? "#ff3355" "#ffbe3b")
              c-hi   (if blink? "#fff0a8" "#ff526f")
              bob    (if blink? -1 0)]
          ;; Ground danger-zone strip with dark high-contrast border (reads clearly on dark street, snow & cream paper!)
          (rect! ctx (- tx 24) (- ground-y 2) 48 6 "rgba(22, 12, 22, 0.85)")
          (rect! ctx (- tx 22) (- ground-y 1) 44 4 (if blink? "rgba(255, 51, 85, 0.55)" "rgba(255, 190, 59, 0.42)"))
          ;; Crisp outer target brackets [    ]
          (rect! ctx (- tx 23) (- ground-y 4) 5 2 c-main)
          (rect! ctx (- tx 23) (- ground-y 4) 2 8 c-main)
          (rect! ctx (- tx 23) (+ ground-y 3) 5 2 c-main)
          (rect! ctx (+ tx 18) (- ground-y 4) 5 2 c-main)
          (rect! ctx (+ tx 21) (- ground-y 4) 2 8 c-main)
          (rect! ctx (+ tx 18) (+ ground-y 3) 5 2 c-main)
          ;; Center bullseye crosshair
          (rect! ctx (- tx 6) ground-y 13 2 c-hi)
          (rect! ctx (- tx 1) (- ground-y 4) 3 9 c-main)
          (rect! ctx tx       (- ground-y 2) 1 5 "#ffffff")
          ;; Hovering animated downward target arrow + ! badge above the locked spot
          (let [ay (+ (- ground-y 18) bob)]
            (rect! ctx (- tx 5) (- ay 10) 11 10 "#1b1420")
            (rect! ctx (- tx 4) (- ay 9)  9  8  c-main)
            (rect! ctx tx       (- ay 8)  1  4  "#1b1420")
            (rect! ctx tx       (- ay 3)  1  1  "#1b1420")
            ;; Down-pointing arrow tip below badge
            (rect! ctx (- tx 3) (+ ay 1) 7 2 "#1b1420")
            (rect! ctx (- tx 2) (+ ay 1) 5 1 c-hi)
            (rect! ctx (- tx 1) (+ ay 2) 3 1 c-hi)
            (rect! ctx tx       (+ ay 3) 1 1 c-hi)))))))

(defn- draw-boss!
  "Draws the active world boss, its locked stomp target reticle, dynamic shadow, and defeated stars."
  [^js ctx ^js boss cam-x vw t]
  (when boss
    (draw-boss-target-marker! ctx boss cam-x vw t)
    (let [bx      (js/Math.floor (- (.-x boss) cam-x))
          by      (js/Math.floor (.-y boss))
          kind    (.-kind boss)
          st      (.-state boss)
          vy      (or (.-vy boss) 0)
          facing  (or (.-facing boss) 1)
          squash  (or (.-squash boss) 0)
          flash?  (> (or (.-hit-flash boss) 0) 0)
          falling? (and (or (= st "air") (= st "enter")) (> vy 0))
          alt     (max 0 (- ground-y by))]
      (when (and (> bx -80) (< bx (+ vw 80)))
        ;; Dynamic landing shadow directly underneath boss on ground-y!
        (let [sw (max 22 (- 52 (js/Math.floor (* alt 0.22))))]
          (rect! ctx (- bx (quot sw 2)) (+ ground-y 1) sw 4
                 (if falling?
                   "rgba(220, 38, 68, 0.42)"
                   "rgba(12, 16, 26, 0.42)"))
          (when (and falling? (< (mod t 0.22) 0.11))
            (rect! ctx (- bx (quot sw 2) 3) (+ ground-y 2) (+ sw 6) 2 "rgba(255, 82, 82, 0.65)")))
        ;; Draw the boss sprite itself
        (case kind
          "snowman"   (draw-boss-snowman! ctx bx by facing st vy squash flash? t)
          "stickman"  (draw-boss-stickman! ctx bx by facing st vy squash flash? t)
          "mummy"     (draw-boss-mummy! ctx bx by facing st vy squash flash? t)
          "apartment" (draw-boss-apartment! ctx bx by facing st vy squash flash? t)
          "yeti"      (draw-boss-yeti! ctx bx by facing st vy squash flash? t)
          "blob"      (draw-boss-blob! ctx bx by facing st vy squash flash? t)
          "maharaja"  (draw-boss-maharaja! ctx bx by facing st vy squash flash? t)
          (draw-boss-excavator! ctx bx by facing st vy squash flash? t))
        ;; Orbiting yellow stars above a defeated boss while it collapses!
        (when (= st "defeated")
          (dotimes [i 4]
            (let [a  (+ (* t 6.0) (* i (/ (* 2 js/Math.PI) 4)))
                  sx (+ bx (js/Math.round (* 18 (js/Math.cos a))))
                  sy (+ (- by 58) (js/Math.round (* 5 (js/Math.sin a))))]
              (rect! ctx sx sy 3 3 "#ffe96b")
              (rect! ctx (+ sx 1) (- sy 1) 1 1 "#ffffff"))))))))

(defn- draw-boss-offscreen-hint!
  "Draws a pulsing directional arrow on the left or right screen edge when an active boss is off-screen."
  [^js ctx ^js boss cam-x vw t]
  (when (and boss (not= (.-state boss) "defeated") (not= (.-state boss) "leave"))
    (let [bx (- (.-x boss) cam-x)]
      (when (or (< bx -36) (> bx (+ vw 36)))
        (let [left? (< bx -36)
              ex    (if left? 8 (- vw 24))
              ey    62
              pulse (< (mod t 0.5) 0.25)]
          (rect! ctx ex ey 16 14 (if pulse "rgba(185, 28, 52, 0.92)" "rgba(30, 20, 32, 0.88)"))
          (rect! ctx (+ ex 1) (+ ey 1) 14 12 (if pulse "#dc2646" "#881337"))
          ;; Pixel arrow pointing left or right toward the boss
          (if left?
            (do (rect! ctx (+ ex 4) (+ ey 6) 8 2 "#fff3b0")
                (rect! ctx (+ ex 6) (+ ey 4) 2 6 "#fff3b0")
                (rect! ctx (+ ex 8) (+ ey 3) 2 8 "#fff3b0"))
            (do (rect! ctx (+ ex 4) (+ ey 6) 8 2 "#fff3b0")
                (rect! ctx (+ ex 8) (+ ey 4) 2 6 "#fff3b0")
                (rect! ctx (+ ex 6) (+ ey 3) 2 8 "#fff3b0"))))))))

(defn- draw-mini-excavator!
  "Draws a cute/fierce mini excavator boss minion (pikkukauhakaivuri)."
  [^js ctx mx my facing air? t]
  (let [boom (if air? -4 0)]
    (rect! ctx (- mx 11) (+ ground-y 1) 22 2 "rgba(10, 12, 18, 0.42)")
    (.save ctx)
    (.translate ctx mx my)
    (when (neg? facing) (.scale ctx -1 1))
    ;; Mini steel treads + 3 yellow rollers
    (rect! ctx -11 -5 22 5 "#232933")
    (rect! ctx -10 -4 20 3 "#3d4654")
    (doseq [wx [-8 -2 4]]
      (rect! ctx wx -4 3 3 "#eab824"))
    ;; Compact yellow cab + dark glass + glowing red eyes + mini roof beacon
    (rect! ctx -10 -15 10 10 "#eab824")
    (rect! ctx -9  -11 2  4  "#1a1d24")
    (rect! ctx -5  -11 2  4  "#1a1d24")
    (rect! ctx -1  -19 10 14 "#eab824")
    (rect! ctx -1  -19 10 2  "#ffe066")
    (rect! ctx 1   -17 7  7  "#1e2d42")
    (rect! ctx 3   -14 2  1  "#ff3b5c")
    (rect! ctx 6   -14 2  1  "#ff3b5c")
    (rect! ctx 2   -21 3  2  (if (< (mod t 0.3) 0.15) "#ff9f1c" "#9e5410"))
    ;; Mini articulated boom + toothed steel bucket
    (rect! ctx 8  (+ -18 boom) 4 9 "#eab824")
    (rect! ctx 10 (+ -21 boom) 5 4 "#b88612")
    (rect! ctx 13 (+ -18 boom) 3 9 "#eab824")
    (rect! ctx 12 (+ -11 boom) 6 6 "#232933")
    (rect! ctx 17 (+ -11 boom) 2 1 "#d4deeb")
    (rect! ctx 17 (+ -8  boom) 2 1 "#d4deeb")
    (.restore ctx)))

(defn- draw-mini-snowman!
  "Draws a cute/fierce mini snowman boss minion (pikkulumiukko)."
  [^js ctx mx my facing air? t]
  (let [arm (if air? -4 0)]
    (rect! ctx (- mx 9) (+ ground-y 1) 18 2 "rgba(18, 34, 58, 0.38)")
    (.save ctx)
    (.translate ctx mx my)
    (when (neg? facing) (.scale ctx -1 1))
    ;; Bottom snowball
    (rect! ctx -9  -12 18 12 "#d0e5f7")
    (rect! ctx -7  -11 13 9  "#eaf6ff")
    (rect! ctx 1   -9  2  2  "#1a1f2b")
    (rect! ctx 1   -5  2  2  "#1a1f2b")
    ;; Twig arms
    (rect! ctx -13 (+ -10 arm) 5 2 "#6b472f")
    (rect! ctx 8   (+ -10 arm) 5 2 "#7d5539")
    ;; Red scarf
    (rect! ctx -7 -14 14 3 "#d92b3a")
    (rect! ctx -8 -12 3  5 "#d92b3a")
    ;; Head snowball + fierce mini brows, icy eyes & carrot nose
    (rect! ctx -7 -23 14 10 "#d8eaf9")
    (rect! ctx -5 -22 10 8  "#f2faff")
    (rect! ctx -1 -21 3  1  "#1a1f2b")
    (rect! ctx 3  -21 3  1  "#1a1f2b")
    (rect! ctx 0  -20 2  2  "#52f0ff")
    (rect! ctx 4  -20 2  2  "#52f0ff")
    (rect! ctx 2  -18 6  2  "#ff7a24")
    (rect! ctx 0  -15 5  1  "#1a1f2b")
    ;; Mini black top hat + snow tuft
    (rect! ctx -8 -25 16 2 "#1a1f2b")
    (rect! ctx -5 -31 10 6 "#1f2533")
    (rect! ctx -5 -26 10 1 "#d92b3a")
    (rect! ctx -4 -32 7  1 "#ffffff")
    (.restore ctx)))

(defn- draw-mini-stickman!
  "Draws a cute/fierce mini hand-drawn stick figure boss minion (pikkutikku-ukko)."
  [^js ctx mx my facing air? t]
  (let [boil (mod (js/Math.floor (+ (* t 5.5) mx)) 2)
        ink  "#1e2330"]
    (sketch-hline! ctx (- mx 7) (+ ground-y 1) 14 "rgba(38, 44, 62, 0.32)" (+ 2400 boil))
    (.save ctx)
    (.translate ctx mx my)
    (when (neg? facing) (.scale ctx -1 1))
    ;; Bouncing mini stick legs
    (let [lx (if air? -7 -5)
          rx (if air? 7  5)
          fy (if air? -2 0)]
      (sketch-line! ctx 0 -11 lx fy ink (+ 2401 boil))
      (sketch-line! ctx 1 -11 (+ lx 1) fy ink (+ 2402 boil))
      (sketch-line! ctx 0 -11 rx fy ink (+ 2403 boil))
      (sketch-line! ctx 1 -11 (+ rx 1) fy ink (+ 2404 boil)))
    ;; Mini stick torso
    (sketch-line! ctx 0 -11 0 -21 ink (+ 2405 boil))
    (sketch-line! ctx 1 -11 1 -21 ink (+ 2406 boil))
    ;; Flailing mini stick arms
    (let [ay (if air? -26 -16)]
      (sketch-line! ctx 0 -19 -8 ay ink (+ 2407 boil))
      (sketch-line! ctx 0 -19 9  ay ink (+ 2408 boil)))
    ;; Sketchy mini circle head with fierce V-brows & dot eyes
    (rect! ctx -5 -30 11 9 "#fcf9f0")
    (sketch-hline! ctx -4 -31 9 ink (+ 2410 boil))
    (sketch-hline! ctx -4 -21 9 ink (+ 2411 boil))
    (sketch-vline! ctx -5 -30 9 ink (+ 2412 boil))
    (sketch-vline! ctx 5  -30 9 ink (+ 2413 boil))
    (rect! ctx -2 -28 3 1 ink)
    (rect! ctx 2  -28 3 1 ink)
    (rect! ctx -1 -27 2 2 ink)
    (rect! ctx 3  -27 2 2 ink)
    (rect! ctx -1 -23 5 1 ink)
    (.restore ctx)))

(defn- draw-mini-mummy!
  "Draws a cute/fierce mini mummy boss minion raised from the desert sand (apurimuumio)."
  [^js ctx mx my facing air? t]
  (let [wrap    "#e6dbc0"
        wrap-d  "#c4b48e"
        seam    "#7d6d50"
        arm-y   (if air? -4 0)
        flutter (if (< (mod t 0.3) 0.15) 0 1)]
    (rect! ctx (- mx 8) (+ ground-y 1) 16 2 "rgba(110, 72, 26, 0.38)")
    (.save ctx)
    (.translate ctx mx my)
    (when (neg? facing) (.scale ctx -1 1))
    ;; Trailing tiny bandage ribbon
    (rect! ctx -11 (+ -16 flutter) 5 2 wrap-d)
    ;; Mini wrapped legs
    (rect! ctx -6 -8 5 8 wrap-d)
    (rect! ctx 1  -8 5 8 wrap)
    (rect! ctx -6 -4 12 1 seam)
    ;; Mini wrapped torso + golden mini collar
    (rect! ctx -7 -18 14 11 wrap)
    (rect! ctx -7 -18 4  11 wrap-d)
    (rect! ctx -7 -14 14 1 seam)
    (rect! ctx -7 -10 14 1 seam)
    (rect! ctx -6 -18 12 2 "#f2c541")
    ;; Outstretched mini bandaged arms
    (rect! ctx 5 (+ -16 arm-y) 8 3 wrap)
    (rect! ctx 8 (+ -16 arm-y) 1 3 seam)
    ;; Mini wrapped head + golden brow + glowing emerald eyes!
    (rect! ctx -6 -28 12 10 wrap)
    (rect! ctx -6 -27 12 2 "#f2c541")
    (rect! ctx -2 -24 8  3 "#1b1714")
    (rect! ctx -1 -23 2  2 "#6bff7a")
    (rect! ctx 3  -23 2  2 "#6bff7a")
    (rect! ctx -6 -20 12 1 seam)
    (.restore ctx)))

(defn- draw-mini-apartment!
  "Draws a cute/fierce mini walking house boss minion (pikkutalo)."
  [^js ctx mx my facing air? t]
  (let [chomp (if (or air? (< (mod t 0.36) 0.18)) 2 0)]
    (rect! ctx (- mx 9) (+ ground-y 1) 18 2 "rgba(10, 14, 22, 0.42)")
    (.save ctx)
    (.translate ctx mx my)
    (when (neg? facing) (.scale ctx -1 1))
    ;; Tiny running legs
    (rect! ctx -6 -6 4 6 "#334155")
    (rect! ctx 2  -6 4 6 "#475569")
    ;; Mini house facade + pitched roof
    (rect! ctx -9 -22 18 17 "#64748b")
    (rect! ctx -9 -22 5  17 "#475569")
    (rect! ctx -11 -25 22 4 "#b91c1c")
    (rect! ctx -8  -28 16 3 "#dc2626")
    ;; Glowing yellow window-eyes
    (rect! ctx -5 -20 4 4 "#fde047")
    (rect! ctx 2  -20 4 4 "#fde047")
    (rect! ctx -3 -19 2 2 "#dc2626")
    (rect! ctx 4  -19 2 2 "#dc2626")
    ;; Little chomping toothed mouth!
    (rect! ctx -5 -13 11 (+ 4 chomp) "#450a0a")
    (rect! ctx -4 -13 2 2 "#ffffff")
    (rect! ctx 0  -13 2 2 "#ffffff")
    (rect! ctx 4  -13 2 2 "#ffffff")
    (.restore ctx)))

(defn- draw-mini-yeti!
  "Draws a fierce mini shaggy Yeti boss minion (pikkujeti)."
  [^js ctx mx my facing air? t]
  (let [arm (if air? -4 0)]
    (rect! ctx (- mx 9) (+ ground-y 1) 18 2 "rgba(18, 34, 58, 0.38)")
    (.save ctx)
    (.translate ctx mx my)
    (when (neg? facing) (.scale ctx -1 1))
    ;; Mini shaggy legs & blue feet
    (rect! ctx -7 -7 5 7 "#b8dcf2")
    (rect! ctx 2  -7 5 7 "#eef8ff")
    (rect! ctx -8 -3 6 3 "#436d99")
    (rect! ctx 2  -3 6 3 "#6495c4")
    ;; Shaggy round white-blue body & waving clawed arms
    (rect! ctx -9 -20 18 14 "#eef8ff")
    (rect! ctx -9 -20 5  14 "#b8dcf2")
    (rect! ctx -13 (+ -17 arm) 5 7 "#b8dcf2")
    (rect! ctx 8   (+ -17 arm) 5 7 "#eef8ff")
    ;; Head, tiny horns, frost-blue face & glowing cyan eyes!
    (rect! ctx -7 -29 14 10 "#eef8ff")
    (rect! ctx -7 -32 3  3  "#cbd5e1")
    (rect! ctx 4  -32 3  3  "#ffffff")
    (rect! ctx -4 -27 10 7  "#6495c4")
    (rect! ctx -2 -26 2  2  "#38f6ff")
    (rect! ctx 3  -26 2  2  "#38f6ff")
    (rect! ctx -1 -22 6  2  "#1e1b2e")
    (rect! ctx 0  -22 1  2  "#ffffff")
    (rect! ctx 3  -22 1  2  "#ffffff")
    (.restore ctx)))

(defn- draw-mini-blob!
  "Draws a bouncy hand-drawn sketchy mini ball-creature minion (pikkupallura)."
  [^js ctx mx my facing air? t]
  (let [boil (mod (js/Math.floor (+ (* t 5.5) mx)) 2)
        ink  "#1e2330"]
    (sketch-hline! ctx (- mx 8) (+ ground-y 1) 16 "rgba(38, 44, 62, 0.32)" (+ 2700 boil))
    (.save ctx)
    (.translate ctx mx my)
    (when (neg? facing) (.scale ctx -1 1))
    ;; Tiny sketchy legs
    (sketch-line! ctx -4 -7 (if air? -7 -5) 0 ink (+ 2701 boil))
    (sketch-line! ctx 4  -7 (if air? 7  5)  0 ink (+ 2702 boil))
    ;; Sketchy cream round ball body + crayon hatch
    (rect! ctx -9 -22 18 16 "#fcf9f0")
    (sketch-hline! ctx -6 -17 6 "#60a5fa" (+ 2703 boil))
    (sketch-hline! ctx 1  -12 6 "#fb923c" (+ 2704 boil))
    (sketch-hline! ctx -7 -23 14 ink (+ 2705 boil))
    (sketch-hline! ctx -7 -6  14 ink (+ 2706 boil))
    (sketch-vline! ctx -9 -21 14 ink (+ 2707 boil))
    (sketch-vline! ctx 9  -21 14 ink (+ 2708 boil))
    ;; Fierce little brows, eyes & zigzag grin
    (rect! ctx -4 -19 4 1 ink)
    (rect! ctx 2  -19 4 1 ink)
    (rect! ctx -3 -17 3 3 ink)
    (rect! ctx 3  -17 3 3 ink)
    (rect! ctx -3 -11 8 2 ink)
    (.restore ctx)))

(defn- draw-mini-maharaja!
  "Draws a fierce mini desert palace guard minion summoned by the Mighty Maharaja (pikkuaavikkovartija)."
  [^js ctx mx my facing air? t]
  (let [arm (if air? -4 0)]
    (rect! ctx (- mx 8) (+ ground-y 1) 16 2 "rgba(110, 72, 26, 0.38)")
    (.save ctx)
    (.translate ctx mx my)
    (when (neg? facing) (.scale ctx -1 1))
    ;; Trousers & mini golden slippers
    (rect! ctx -5 -7 4 7 "#f8fafc")
    (rect! ctx 1  -7 4 7 "#e2e8f0")
    (rect! ctx -6 -3 6 3 "#f5b82e")
    (rect! ctx 1  -3 6 3 "#f5b82e")
    ;; Purple & gold guard tunic + mini golden spear/scimitar
    (rect! ctx -7 -18 14 11 "#6b21a8")
    (rect! ctx -2 -18 4  11 "#f5b82e")
    (rect! ctx 6  (+ -16 arm) 5 3 "#c68642")
    (rect! ctx 9  (+ -26 arm) 2 18 "#f5b82e")
    (rect! ctx 8  (+ -29 arm) 4 4  "#e2e8f0")
    ;; Face, tiny handlebar mustache & mini golden turban with ruby!
    (rect! ctx -5 -25 10 8 "#c68642")
    (rect! ctx -2 -23 2 2 "#fde047")
    (rect! ctx 2  -23 2 2 "#fde047")
    (rect! ctx -6 -20 13 2 "#18141c")
    (rect! ctx -7 -31 14 7 "#f5b82e")
    (rect! ctx -6 -30 12 4 "#fef3c7")
    (rect! ctx 0  -30 3  3 "#ef4444")
    (.restore ctx)))

(defn- draw-minions!
  "Draws all active boss minions on the street."
  [^js ctx ^js minions cam-x vw t]
  (when minions
    (dotimes [i (.-length minions)]
      (let [^js m (aget minions i)
            mx    (js/Math.floor (- (.-x m) cam-x))
            my    (js/Math.floor (.-y m))]
        (when (and (> mx -32) (< mx (+ vw 32)))
          (let [air? (not (.-on-ground m))]
            (case (.-kind m)
              "snowman"   (draw-mini-snowman! ctx mx my (.-facing m) air? t)
              "stickman"  (draw-mini-stickman! ctx mx my (.-facing m) air? t)
              "mummy"     (draw-mini-mummy! ctx mx my (.-facing m) air? t)
              "apartment" (draw-mini-apartment! ctx mx my (.-facing m) air? t)
              "yeti"      (draw-mini-yeti! ctx mx my (.-facing m) air? t)
              "blob"      (draw-mini-blob! ctx mx my (.-facing m) air? t)
              "maharaja"  (draw-mini-maharaja! ctx mx my (.-facing m) air? t)
              (draw-mini-excavator! ctx mx my (.-facing m) air? t))))))))

;; ---------------------------------------------------------------------------
;; Dust & impact particles

(defn- spawn-dust! [^js state x y count]
  (let [lvl     (.-level state)
        winter? (= lvl "winter")
        draw?   (= lvl "drawing")
        desert? (= lvl "desert")
        rgb     (cond winter? "226, 242, 255"
                      draw?   "66, 72, 90"
                      desert? "228, 188, 114"
                      :else   "180, 185, 198")]
    (dotimes [_ count]
      (.push (.-particles state)
             #js {:x     (+ x (- (* (js/Math.random) 8) 4))
                  :y     (- y (* (js/Math.random) 2))
                  :vx    (- (* (js/Math.random) 28) 14)
                  :vy    (- -6 (* (js/Math.random) 18))
                  :life  (+ 0.25 (* (js/Math.random) 0.25))
                  :age   0
                  :rgb   rgb
                  :alpha (cond winter? 0.8 desert? 0.78 draw? 0.62 :else 0.55)
                  :size  2}))))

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
      (or (= st "walk") (= st "flee") (= st "angry") (= st "rescuing") (= st "dazed") (= st "sleeping") (= st "calling")))))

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
  "Returns the driver kind string driving `car` (player, ally, or officer — including while
  an arriving police car/sleigh is pulling in before officers step out), or nil if unoccupied."
  [^js state ^js car]
  (cond
    (identical? car (.-driving state))
    (.-monster state)

    (and (not (.-parked car)) (not (.-spawned car)))
    "officer"

    :else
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

(defn- nearest-empty-dumpster [^js dumpsters zx on-ground?]
  (when (and on-ground? dumpsters)
    (let [n (.-length dumpsters)]
      (loop [i 0 best nil best-d 1e9]
        (if (= i n)
          best
          (let [^js bin (aget dumpsters i)]
            (if (nil? (.-occupant bin))
              (let [dx (js/Math.abs (- (.-x bin) zx))]
                (if (and (<= dx dumpster-range) (< dx best-d))
                  (recur (inc i) bin dx)
                  (recur (inc i) best best-d)))
              (recur (inc i) best best-d))))))))

(defn- nearest-occupied-dumpster [^js dumpsters zx zy]
  (when (and dumpsters (<= (js/Math.abs (- zy ground-y)) grab-range-y))
    (let [n (.-length dumpsters)]
      (loop [i 0 best nil best-d 1e9]
        (if (= i n)
          best
          (let [^js bin (aget dumpsters i)]
            (if (some? (.-occupant bin))
              (let [dx (js/Math.abs (- (.-x bin) zx))]
                (if (and (<= dx dumpster-range) (< dx best-d))
                  (recur (inc i) bin dx)
                  (recur (inc i) best best-d)))
              (recur (inc i) best best-d))))))))

(defn- level-place-in [lvl]
  (case lvl
    "winter"  "Talvessa"
    "drawing" "Piirustus-maailmassa"
    "desert"  "Aavikolla"
    "kaupungilla"))

(defn- level-container-illative [lvl]
  (case lvl
    "winter"  "lumikasoihin"
    "drawing" "neliöihin"
    "desert"  "hiekkakasoihin"
    "roskiksiin"))

(defn- level-vehicle-acc [lvl]
  (case lvl
    "winter"  "poliisireen"
    "drawing" "piirretyn poliisiauton"
    "desert"  "poliisikamelin"
    "poliisiauton"))

(defn- level-vehicle-nom [lvl]
  (case lvl
    "winter"  "Poliisireki"
    "drawing" "Piirretty poliisiauto"
    "desert"  "Poliisikameli"
    "Poliisiauto"))

(defn- boss-display-name [kind]
  (case kind
    "snowman"   "Iso lumiukko"
    "stickman"  "Iso tikku-ukko"
    "mummy"     "Suuri muumio"
    "apartment" "Iso kerrostalo"
    "yeti"      "Jeti"
    "blob"      "Iso pallurahahmo"
    "maharaja"  "Mahtava maharadža"
    "Iso kauhakaivuri"))

(defn- occupied-bin-count [^js dumpsters]
  (if-not dumpsters
    0
    (let [n (.-length dumpsters)]
      (loop [i 0 c 0]
        (if (= i n)
          c
          (let [^js b (aget dumpsters i)]
            (recur (inc i) (if (some? (.-occupant b)) (inc c) c))))))))

(defn- push-news!
  "Triggers a live TV news broadcast in the top-right corner with a short jingle."
  [^js state tag text urgent?]
  (when (or urgent? (<= (or (.-news-cd state) 0) 0))
    (let [nid (inc (or (.-news-seq state) 0))]
      (set! (.-news-seq state) nid)
      (set! (.-news state) #js {:id      nid
                                :tag     tag
                                :text    text
                                :urgent? (boolean urgent?)
                                :timer   (if urgent? 6.2 5.4)})
      (set! (.-news-cd state) (if urgent? 3.8 8.0))
      (set! (.-news-idle-timer state) (+ 16.0 (* (js/Math.random) 8.0)))
      (sfx/play-news-jingle!))))

(defn- update-news!
  "Counts down active news display & triggers occasional havoc recap broadcasts."
  [^js state dt]
  (when (> (or (.-news-cd state) 0) 0)
    (set! (.-news-cd state) (max 0 (- (.-news-cd state) dt))))
  (if-let [^js n (.-news state)]
    (let [rem (- (.-timer n) dt)]
      (set! (.-timer n) rem)
      (when (<= rem 0)
        (set! (.-news state) nil)))
    (let [idle (- (or (.-news-idle-timer state) 12.0) dt)]
      (set! (.-news-idle-timer state) idle)
      (when (<= idle 0)
        (let [lvl    (.-level state)
              place  (level-place-in lvl)
              cont   (level-container-illative lvl)
              throws (or (.-stat-throws state) 0)
              binned (or (.-stat-binned state) 0)
              occ    (occupied-bin-count (.-dumpsters state))
              wrecks (or (.-stat-wrecks state) 0)
              pcnt   (if-let [^js os (.-officers state)] (.-length os) 0)
              mins   (or (.-stat-minions state) 0)
              bosses (or (.-stat-bosses state) 0)
              msg    (cond
                       (pos? bosses)
                       (str "Kaaosraportti " place ": hirviöt ovat kukistaneet jo " bosses
                            (if (= bosses 1) " pomon" " pomoa") " ja kylväneet tuhoa!")

                       (>= wrecks 2)
                       (str "Tuhoisaa menoa! Jo " wrecks " poliisiautoa on romuttunut " place "!")

                       (>= occ 2)
                       (str "Erikoisraportti: parhaillaan " occ " ihmistä jumissa " cont "!")

                       (>= throws 3)
                       (str "Hirviöt riehuvat " place " — jo " throws " ihmistä heitetty ilmaan!")

                       (>= mins 2)
                       (str "Jännittävää! Hirviöt ovat kukistaneet jo " mins " pomon apulaista!")

                       (>= pcnt 4)
                       (str "Suuroperaatio " place ": paikalla jo " pcnt " poliisia!")

                       (pos? binned)
                       (str "Outo ilmiö " place ": hirviöt tunkevat väkeä " cont "!")

                       :else
                       (str "Suora lähetys " place ": hirviökolmikko herättää kaaosta kadulla!"))]
          (push-news! state "UUTISET" msg false))))))

(defn- put-in-dumpster! [^js state ^js bin ^js actor]
  (set! (.-occupant bin) actor)
  (set! (.-shake bin) 0.35)
  (set! (.-state actor) "binned")
  (set! (.-x actor) (.-x bin))
  (set! (.-y actor) ground-y)
  (set! (.-vx actor) 0)
  (set! (.-vy actor) 0)
  (set! (.-walk-phase actor) 0)
  (set! (.-dazed-timer actor) 0)
  (set! (.-sleep-timer actor) 0)
  (set! (.-call-timer actor) 0)
  (set! (.-startled actor) 0)
  (when (= (.-kind actor) "person")
    (set! (.-punch-anim actor) 0)
    (set! (.-angry-timer actor) 0))
  (set! (.-stat-binned state) (inc (or (.-stat-binned state) 0)))
  (let [cnt  (.-stat-binned state)
        cont (level-container-illative (.-level state))]
    (when (or (= cnt 1) (zero? (mod cnt 3)))
      (push-news! state "UUTISET"
                  (if (= cnt 1)
                    (str "Hirviö tunki uhrin suoraan " cont "!")
                    (str "Hurjaa! Jo " cnt " ihmistä tungettu " cont "!"))
                  false)))
  (spawn-dust! state (.-x bin) (- ground-y 18) 6)
  (sfx/play-dumpster-put! (sound-vol state (.-x bin))))

(defn- lift-from-dumpster! [^js state ^js bin]
  (when-let [^js actor (.-occupant bin)]
    (set! (.-occupant bin) nil)
    (set! (.-shake bin) 0.25)
    (set! (.-carrying state) actor)
    (set! (.-state actor) "carried")
    (set! (.-dazed-timer actor) 0)
    (set! (.-sleep-timer actor) 0)
    (when (= (.-kind actor) "person")
      (set! (.-seen-monster actor) true)
      (set! (.-startled actor) 0))
    (set! (.-action-cooldown state) 0.25)
    (spawn-dust! state (.-x bin) (- ground-y 18) 5)
    (sfx/play-dumpster-lift! (sound-vol state (.-x bin)))))

(defn- update-dumpsters! [^js dumpsters dt]
  (when dumpsters
    (dotimes [i (.-length dumpsters)]
      (let [^js bin (aget dumpsters i)]
        (when (> (or (.-shake bin) 0) 0)
          (set! (.-shake bin) (max 0 (- (.-shake bin) dt))))))))

(defn- someone-rescuing-bin? [^js people ^js bin]
  (let [n (.-length people)]
    (loop [i 0]
      (if (= i n)
        false
        (let [^js q (aget people i)]
          (if (and (= (.-state q) "rescuing")
                   (identical? (.-rescue-bin q) bin))
            true
            (recur (inc i))))))))

(defn- release-from-dumpster!
  "Releases the trapped citizen or police officer from `bin` safely back onto the sidewalk."
  [^js state ^js bin]
  (when-let [^js actor (.-occupant bin)]
    (let [bx (.-x bin)]
      (set! (.-occupant bin) nil)
      (set! (.-shake bin) 0.3)
      (set! (.-x actor) bx)
      (set! (.-y actor) ground-y)
      (set! (.-vx actor) 0)
      (set! (.-vy actor) 0)
      (set! (.-walk-phase actor) 0)
      (if (= (.-kind actor) "officer")
        (if (.-has-rifle actor)
          (do
            (set! (.-state actor) "cooldown")
            (set! (.-timer actor) 1.2))
          (do
            (set! (.-state actor) "walk")
            (set! (.-patrol-lo actor) (max (+ min-x 8) (- bx 120)))
            (set! (.-patrol-hi actor) (min (- max-x 8) (+ bx 120)))
            (set! (.-pause-timer actor) 0.4)))
        (do
          (set! (.-state actor) "walk")
          (set! (.-patrol-lo actor) (max (+ min-x 8) (- bx 120)))
          (set! (.-patrol-hi actor) (min (- max-x 8) (+ bx 120)))
          (set! (.-vx actor) (* (.-facing actor) person-walk-speed))
          (set! (.-rescue-cd actor) 8.0)))
      (spawn-dust! state bx (- ground-y 16) 7)
      (sfx/play-rescue! (sound-vol state bx))
      (push-news! state "UUTISET" "Sankarityö! Rohkea ohikulkija pelasti jumiin jääneen!" false))))

(defn- maybe-start-rescue!
  "Roughly 1 in 3 calm passersby passing near an occupied dumpster decide to rescue the trapped
  citizen or police officer inside, as long as no monster is too close."
  [^js state ^js p adx]
  (when (and (<= (or (.-rescue-cd p) 0) 0)
             (>= adx 85))
    (when-let [^js dumpsters (.-dumpsters state)]
      (let [px (.-x p)
            n  (.-length dumpsters)]
        (loop [i 0]
          (when (< i n)
            (let [^js bin (aget dumpsters i)]
              (if (and (some? (.-occupant bin))
                       (<= (js/Math.abs (- (.-x bin) px)) rescue-detect-range)
                       (not (someone-rescuing-bin? (.-people state) bin)))
                (do
                  (set! (.-rescue-cd p) rescue-cooldown)
                  (when (< (js/Math.random) rescue-chance)
                    (set! (.-state p) "rescuing")
                    (set! (.-rescue-bin p) bin)
                    (set! (.-rescue-timer p) rescue-duration)
                    (set! (.-pause-timer p) 0)
                    true))
                (recur (inc i))))))))))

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
      (or (= st "walk") (= st "flee") (= st "angry") (= st "rescuing") (= st "calling")))))

(defn- defeat-minion!
  "Pops and removes boss minion at index `idx` in 1 hit with celebratory impact sparks."
  [^js state idx]
  (let [^js minions (.-minions state)]
    (when (and minions (>= idx 0) (< idx (.-length minions)))
      (let [^js m (aget minions idx)
            mx    (.-x m)
            my    (.-y m)]
        (.splice minions idx 1)
        (set! (.-stat-minions state) (inc (or (.-stat-minions state) 0)))
        (spawn-impact! state mx (- my 12))
        (spawn-dust! state mx ground-y 7)
        (sfx/play-minion-pop! (max 0.45 (sound-vol state mx)))))))

(def ^:private map-storage-key "monster-boss-map-pieces-v1")
(def ^:private valid-map-pieces #{"excavator" "snowman" "stickman" "mummy"})

(defn- load-map-pieces []
  (try
    (if-let [raw (.getItem js/localStorage map-storage-key)]
      (let [arr (.parse js/JSON raw)]
        (if (js/Array.isArray arr)
          (into #{} (filter valid-map-pieces) (array-seq arr))
          #{}))
      #{})
    (catch :default _ #{})))

(defn- save-map-pieces! [pieces]
  (try
    (.setItem js/localStorage map-storage-key
              (.stringify js/JSON (to-array (sort pieces))))
    (catch :default _ nil)))

(def ^:private story-storage-key "monster-boss-story-completed-v1")
(def ^:private valid-story-completed #{1 2 3 5 6 9 10})

(defn- load-story-completed []
  (try
    (if-let [raw (.getItem js/localStorage story-storage-key)]
      (let [arr (.parse js/JSON raw)]
        (if (js/Array.isArray arr)
          (into #{} (filter valid-story-completed) (array-seq arr))
          #{}))
      #{})
    (catch :default _ #{})))

(defn- save-story-completed! [done-set]
  (try
    (.setItem js/localStorage story-storage-key
              (.stringify js/JSON (to-array (sort done-set))))
    (catch :default _ nil)))

(def ^:private teleporter-storage-key "monster-boss-teleporter-pieces-v1")
(def ^:private valid-teleporter-pieces #{"apartment" "yeti" "blob" "maharaja"})

(defn- load-teleporter-pieces []
  (try
    (if-let [raw (.getItem js/localStorage teleporter-storage-key)]
      (let [arr (.parse js/JSON raw)]
        (if (js/Array.isArray arr)
          (into #{} (filter valid-teleporter-pieces) (array-seq arr))
          #{}))
      #{})
    (catch :default _ #{})))

(defn- save-teleporter-pieces! [pieces]
  (try
    (.setItem js/localStorage teleporter-storage-key
              (.stringify js/JSON (to-array (sort pieces))))
    (catch :default _ nil)))

(defn- story-chapter-unlocked?
  ([done-set ch] (story-chapter-unlocked? done-set ch #{}))
  ([done-set ch tp-pieces]
   (case ch
     1  true
     12 (contains? done-set 1)
     2  (contains? done-set 1)
     3  (contains? done-set 2)
     4  (contains? done-set 3)
     5  (contains? done-set 3)
     6  (contains? done-set 5)
     7  (contains? done-set 6)
     8  (>= (count tp-pieces) 4)
     9  (>= (count tp-pieces) 4)
     10 (and (>= (count tp-pieces) 4) (contains? done-set 9))
     11 (and (>= (count tp-pieces) 4) (contains? done-set 10))
     false)))

(defn- record-story-completion! [^js state ch]
  (when (valid-story-completed ch)
    (let [cur (or (.-story-completed state) #{})
          add (case ch
                1  #{1}
                2  #{1 2}
                3  #{1 2 3}
                5  #{1 2 3 5}
                6  #{1 2 3 5 6}
                9  #{1 2 3 5 6 9}
                10 #{1 2 3 5 6 9 10}
                #{})
          nxt (into cur add)]
      (when (not= nxt cur)
        (set! (.-story-completed state) nxt)
        (save-story-completed! nxt)))))

(defn- tick-map-toast! [^js state dt]
  (when-let [^js mt (.-map-toast state)]
    (let [rem (- (.-timer mt) dt)]
      (set! (.-timer mt) rem)
      (when (<= rem 0)
        (set! (.-map-toast state) nil))))
  (when-let [^js tt (.-teleporter-toast state)]
    (let [rem (- (.-timer tt) dt)]
      (set! (.-timer tt) rem)
      (when (<= rem 0)
        (set! (.-teleporter-toast state) nil)))))

(defn- award-teleporter-piece!
  "Grants the unique teleporter piece for defeated upgraded boss `kind` once Kummitus is unlocked."
  [^js state kind]
  (when (and (contains? (or (.-story-completed state) #{}) 6)
             (valid-teleporter-pieces kind))
    (let [cur (or (.-teleporter-pieces state) #{})]
      (when-not (contains? cur kind)
        (let [nxt       (conj cur kind)
              cnt       (count nxt)
              complete? (>= cnt 4)
              tid       (inc (or (.-teleporter-toast-seq state) 0))]
          (set! (.-teleporter-pieces state) nxt)
          (save-teleporter-pieces! nxt)
          (set! (.-teleporter-toast-seq state) tid)
          (set! (.-teleporter-toast state) #js {:id       tid
                                                :kind     kind
                                                :count    cnt
                                                :complete complete?
                                                :timer    5.8})
          (if complete?
            (sfx/play-map-complete!)
            (sfx/play-map-piece!))
          {:count cnt :complete? complete?})))))

(defn- award-map-piece!
  "Grants the unique map piece for defeated boss `kind` if not already collected.
  Returns {:count n :complete? bool} when a new piece was awarded, or nil if already owned."
  [^js state kind]
  (let [piece-kind (case kind
                     "apartment" "excavator"
                     "yeti"      "snowman"
                     "blob"      "stickman"
                     "maharaja"  "mummy"
                     kind)]
    (when (valid-map-pieces piece-kind)
      (let [cur (or (.-map-pieces state) #{})]
        (when-not (contains? cur piece-kind)
          (let [nxt       (conj cur piece-kind)
                cnt       (count nxt)
                complete? (>= cnt 4)
                tid       (inc (or (.-map-toast-seq state) 0))]
            (set! (.-map-pieces state) nxt)
            (save-map-pieces! nxt)
            (set! (.-map-toast-seq state) tid)
            (set! (.-map-toast state) #js {:id       tid
                                           :kind     kind
                                           :count    cnt
                                           :complete complete?
                                           :timer    5.8})
            (if complete?
              (sfx/play-map-complete!)
              (sfx/play-map-piece!))
            {:count cnt :complete? complete?}))))))

(defn- hit-boss!
  "Deals damage to the active world boss from a tranquilizer dart or thrown citizen/officer."
  [^js state ^js boss dmg hit-x hit-y]
  (when (and boss
             (not= (.-state boss) "defeated")
             (not= (.-state boss) "leave"))
    (let [nhp (max 0 (- (.-hp boss) dmg))]
      (set! (.-hp boss) nhp)
      (set! (.-hit-flash boss) 0.18)
      (spawn-impact! state hit-x hit-y)
      (sfx/play-thud! (max 0.55 (sound-vol state (.-x boss))))
      (when (<= nhp 0)
        (let [bkind    (.-kind boss)
              bname    (boss-display-name bkind)
              award    (award-map-piece! state bkind)
              tp-award (award-teleporter-piece! state bkind)]
          (set! (.-state boss) "defeated")
          (set! (.-aim-x boss) nil)
          (set! (.-defeat-timer boss) 1.55)
          (set! (.-vx boss) 0)
          (set! (.-vy boss) -95)
          (set! (.-shake-timer state) 0.35)
          (set! (.-stat-bosses state) (inc (or (.-stat-bosses state) 0)))
          (spawn-explosion! state (.-x boss) (- (.-y boss) 32))
          (sfx/play-boss-defeat!)
          (push-news! state "SUORA"
                      (cond
                        (:complete? tp-award)
                        (str "TELEPORTTI VALMIS! " bname " kukistettu (4/4) — Tarinamoodin jatko avautui!")

                        tp-award
                        (str "USKOMATONTA! " bname " kukistettu — uusi teleportin palanen saatu (" (:count tp-award) "/4)!")

                        (:complete? award)
                        (str "KARTTA VALMIS! " bname " kukistettu (4/4) — salainen Tarinamoodi avautui!")

                        award
                        (str "USKOMATONTA! " bname " kukistettu — uusi kartan palanen saatu (" (:count award) "/4)!")

                        :else
                        (str "USKOMATONTA! Hirviöt kukistivat pomon (" bname ")!"))
                      true)
          ;; Pop any remaining minions cleanly when their boss is defeated!
          (when-let [^js minions (.-minions state)]
            (loop [k (dec (.-length minions))]
              (when (>= k 0)
                (defeat-minion! state k)
                (recur (dec k))))))))))

(defn- check-throw-collision!
  "Checks if thrown actor `p` collides with any standing/moving citizen, police officer, boss minion, or active world boss."
  [^js state ^js p vx vy ny]
  (when (and (.-can-hit p)
             (>= ny (- ground-y 76))
             (<= ny (+ ground-y 4)))
    (let [^js minions (.-minions state)
          hit-minion?
          (when minions
            (loop [j (dec (.-length minions))]
              (when (>= j 0)
                (let [^js m (aget minions j)]
                  (if (and (<= (js/Math.abs (- (.-x p) (.-x m))) 18)
                           (>= ny (- (.-y m) 32))
                           (<= ny (+ (.-y m) 4)))
                    (do
                      (set! (.-can-hit p) false)
                      (set! (.-vx p) (* -0.25 vx))
                      (set! (.-vy p) (min vy -55))
                      (defeat-minion! state j)
                      true)
                    (recur (dec j)))))))
          ^js boss (.-boss state)
          hit-boss?
          (when (and (not hit-minion?)
                     boss
                     (not= (.-state boss) "defeated")
                     (not= (.-state boss) "leave")
                     (<= (js/Math.abs (- (.-x p) (.-x boss))) 32)
                     (>= ny (- (.-y boss) 72))
                     (<= ny (+ (.-y boss) 4)))
            (set! (.-can-hit p) false)
            (set! (.-vx p) (* -0.35 vx))
            (set! (.-vy p) (min vy -70))
            (hit-boss! state boss 1 (.-x p) ny)
            true)]
      (when (and (not hit-minion?) (not hit-boss?) (>= ny (- ground-y 44)))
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
                            (sfx/play-thud! (sound-vol state (.-x q)))
                            true)
                          (recur (inc j))))))))]
          (or (check-group (.-people state))
              (check-group (.-officers state))))))))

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
      (set! (.-police-alert state) "dispatched"))
    (sfx/play-siren! 0.72)))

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
        (sfx/play-phone-call! (sound-vol state (.-x p)))
        true)
      (do
        (set! (.-call-cooldown p) 9.0)
        false))))

(defn- generate-allies
  ([] (generate-allies false))
  ([ghost-unlocked?]
   (let [center (/ world-width 2)
         arr    #js [#js {:monster     "vampire"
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
                          :grab_cd      2.4
                          :jump_timer   3.6
                          :crouch_timer 0
                          :crouch_cd    3.8
                          :dodge_cd     0
                          :sleep_timer  0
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
                          :grab_cd      2.0
                          :jump_timer   1.5
                          :crouch_timer 0
                          :crouch_cd    6.2
                          :dodge_cd     0
                          :sleep_timer  0
                          :tumble_timer 0}]]
     (when ghost-unlocked?
       (.push arr
              #js {:monster     "ghost"
                   :x           (+ center 64)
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
                   :patrol_lo   (max (+ min-x 24) (- (+ center 64) 240))
                   :patrol_hi   (min (- max-x 24) (+ (+ center 64) 240))
                   :pause_timer 0.25
                   :grab_cd      2.2
                   :jump_timer   2.4
                   :crouch_timer 0
                   :crouch_cd    4.8
                   :dodge_cd     0
                   :sleep_timer  0
                   :tumble_timer 0}))
     arr)))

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
                  sc-d  (cond
                          (.-driving a) car-scare-dist
                          (.-crouch a)  scare-dist-crouch
                          :else         scare-dist-stand)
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

(defn- angry-person-count [^js people]
  (let [n (.-length people)]
    (loop [i 0 c 0]
      (if (= i n)
        c
        (let [^js q (aget people i)]
          (recur (inc i) (if (= (.-state q) "angry") (inc c) c)))))))

(defn- maybe-turn-angry!
  "Roughly 1 in 8 startled citizens decide to stand their ground and box the nearest on-foot monster,
  capped at `max-angry-people` active angry boxers on the street at once."
  [^js state ^js p]
  (when (and (< (angry-person-count (.-people state)) max-angry-people)
             (< (js/Math.random) angry-turn-chance))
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

(defn- incoming-police-dart?
  "Returns true if a police tranquilizer dart is heading toward ally `a` at standing head height."
  [^js darts ^js a]
  (let [ax (.-x a)
        ay (.-y a)
        n  (.-length darts)]
    (loop [i 0]
      (when (< i n)
        (let [^js d (aget darts i)
              dx    (- ax (.-x d))
              adx   (js/Math.abs dx)
              dy    (.-y d)]
          (if (and (not (.-from-zombie d))
                   (pos? (* (.-vx d) dx))
                   (>= adx 14)
                   (<= adx 92)
                   (>= dy (- ay 35))
                   (<= dy (- ay 22)))
            true
            (recur (inc i))))))))

(defn- update-allies! [^js state dt]
  (let [^js allies   (.-allies state)
        ^js people   (.-people state)
        ^js officers (.-officers state)
        ^js cars     (.-police-cars state)
        ^js darts    (.-darts state)
        n            (.-length allies)]
    (dotimes [i n]
      (let [^js a     (aget allies i)
            sleep-rem (or (.-sleep-timer a) 0)]
        (if (> sleep-rem 0)
          (do
            (let [nrem (max 0 (- sleep-rem dt))]
              (set! (.-sleep-timer a) nrem)
              (when (<= nrem 0)
                (set! (.-boss-stunned a) false)))
            (set! (.-crouch a) false)
            (set! (.-crouch-timer a) 0)
            (set! (.-vx a) 0)
            (set! (.-vy a) 0)
            (set! (.-y a) ground-y)
            (set! (.-on-ground a) true)
            (set! (.-walk-phase a) 0))
          (let [monster    (.-monster a)
                slime?     (= monster "slime")
                grab-cd    (max 0 (- (.-grab-cd a) dt))
                drive-cd   (max 0 (- (or (.-drive-cd a) 0) dt))
                dodge-cd   (max 0 (- (or (.-dodge-cd a) 0) dt))
                crouch-cd  (max 0 (- (or (.-crouch-cd a) 0) dt))
                crouch-rem (or (.-crouch-timer a) 0)
                jump-t     (- (.-jump-timer a) dt)]
            (set! (.-grab-cd a) grab-cd)
            (set! (.-drive-cd a) drive-cd)
            (set! (.-dodge-cd a) dodge-cd)
            (set! (.-crouch-cd a) crouch-cd)
            (when (> (.-squash a) 0)
              (set! (.-squash a) (max 0 (- (.-squash a) dt))))
            (when (> (or (.-tumble-timer a) 0) 0)
              (set! (.-tumble-timer a) (max 0 (- (.-tumble-timer a) dt))))

            ;; Manage ally crouch state: occasional spontaneous sneaking + rare (~1 in 4) dart duck
            (if (or (some? (.-driving a))
                    (not (.-on-ground a))
                    (> (or (.-tumble-timer a) 0) 0))
              (do
                (set! (.-crouch a) false)
                (set! (.-crouch-timer a) 0))
              (if (> crouch-rem 0)
                (let [next-c (- crouch-rem dt)]
                  (if (<= next-c 0)
                    (do
                      (set! (.-crouch-timer a) 0)
                      (set! (.-crouch a) false)
                      (set! (.-crouch-cd a) (+ 7.0 (* (js/Math.random) 6.0))))
                    (do
                      (set! (.-crouch-timer a) next-c)
                      (set! (.-crouch a) true))))
                (do
                  (set! (.-crouch a) false)
                  (cond
                    ;; Occasionally (roughly 1 in 4 shots) react in time to duck under an incoming police dart
                    (and (<= dodge-cd 0) (incoming-police-dart? darts a))
                    (do
                      (set! (.-dodge-cd a) 1.8)
                      (when (< (js/Math.random) 0.25)
                        (set! (.-crouch a) true)
                        (set! (.-crouch-timer a) (+ 0.9 (* (js/Math.random) 0.5)))))

                    ;; Occasional relaxed crouch-sneaking while roaming on foot
                    (and (nil? (.-carrying a)) (<= crouch-cd 0))
                    (do
                      (set! (.-crouch a) true)
                      (set! (.-crouch-timer a) (+ 1.8 (* (js/Math.random) 1.5))))))))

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
              (let [^js c   (.-carrying a)
                    rem     (- (.-carry-timer a) dt)
                    f       (.-facing a)
                    crouch? (.-crouch a)
                    spd     (if crouch? (* carry-crouch-speed 0.9) (* carry-walk-speed 0.8))
                    nx      (-> (+ (.-x a) (* f spd dt)) (max min-x) (min max-x))]
                (set! (.-carry-timer a) rem)
                (set! (.-x a) nx)
                (set! (.-walk-phase a) (+ (.-walk-phase a) (* dt (if crouch? 5.8 7.5))))
                (when (= (.-kind c) "person")
                  (set! (.-seen-monster c) true))
                (set! (.-x c) nx)
                (set! (.-y c) (- (.-y a) (if crouch? 26 36)))
                (set! (.-facing c) f)
                (when (<= rem 0)
                  (set! (.-carrying a) nil)
                  (set! (.-state c) "thrown")
                  (set! (.-x c) (+ nx (* f 6)))
                  (set! (.-y c) (- (.-y a) (if crouch? 22 32)))
                  (set! (.-vx c) (* f throw-vx))
                  (set! (.-vy c) throw-vy)
                  (set! (.-facing c) f)
                  (set! (.-can-hit c) true)
                  (set! (.-grab-cd a) (+ 4.5 (* (js/Math.random) 2.5)))
                  (set! (.-stat-throws state) (inc (or (.-stat-throws state) 0)))
                  (sfx/play-throw! (* 0.8 (sound-vol state nx)))))

              ;; --- FREE HANDS ON FOOT: STEAL RIFLE, ENTER CAR, GRAB/THROW, ROAM & FIRE ---
              :else
              (let [pause (.-pause-timer a)]
                ;; 1. Steal tranquilizer rifle from a nearby fallen armed officer
                (when (and (not (.-has-rifle a)) (.-on-ground a))
                  (when-let [^js o (nearest-stealable-officer officers (.-x a) true)]
                    (set! (.-has-rifle o) false)
                    (set! (.-has-rifle a) true)
                    (set! (.-rifle-timer a) 0.9)
                    (spawn-sleep-sparks! state (.-x o) (- ground-y 8))
                    (sfx/play-rifle-steal! (sound-vol state (.-x o)))))

                ;; 2. Hop into an unoccupied parked police car for a joyride
                (when (and (<= drive-cd 0) (.-on-ground a))
                  (when-let [^js car (nearest-enterable-car state cars (.-x a) true)]
                    (set! (.-driving a) car)
                    (set! (.-drive-timer a) (+ 6.5 (* (js/Math.random) 4.0)))
                    (set! (.-vx car) 0)
                    (set! (.-x a) (.-x car))
                    (set! (.-y a) ground-y)
                    (set! (.-facing a) (.-dir car))
                    (spawn-dust! state (.-x car) (+ ground-y 22) 6)
                    (sfx/play-car-enter! (* 0.85 (sound-vol state (.-x car))))))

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
                                               (sfx/play-grab! (* 0.75 (sound-vol state (.-x a))))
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
                    (let [crouch? (.-crouch a)
                          spd     (cond
                                    (and slime? crouch?) 24.0
                                    crouch?              26.0
                                    slime?               44.0
                                    :else                48.0)
                          f       (.-facing a)
                          nx      (+ (.-x a) (* f spd dt))]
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
                            (set! (.-walk-phase a) (+ (.-walk-phase a) (* dt (cond crouch? 5.8 slime? 8.5 :else 9.0))))))))

                  ;; Auto-fire stolen tranquilizer rifle at police pace (monster-team darts!)
                  (when (.-has-rifle a)
                    (let [rem (- (.-rifle-timer a) dt)]
                      (if (<= rem 0)
                        (let [f       (.-facing a)
                              crouch? (.-crouch a)
                              mx      (+ (.-x a) (* f (if crouch? 17 15)))
                              my      (- (.-y a) (cond
                                                   (and slime? crouch?) 10
                                                   slime?               18
                                                   crouch?              12
                                                   :else                21))]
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
                          (sfx/play-dart-shot! (sound-vol state mx))
                          (set! (.-rifle-timer a) zombie-fire-cooldown))
                        (set! (.-rifle-timer a) rem))))

                  ;; Playful hops (frequent for slime ball, occasional for others; skipped while crouching)
                  (if (and (.-on-ground a) (not (.-crouch a)) (<= jump-t 0))
                    (do
                      (set! (.-vy a) (if slime? -148.0 -168.0))
                      (set! (.-on-ground a) false)
                      (set! (.-jump-timer a) (if slime?
                                               (+ 1.5 (* (js/Math.random) 1.2))
                                               (+ 4.2 (* (js/Math.random) 2.8))))
                      (spawn-dust! state (.-x a) ground-y 3)
                      (sfx/play-jump! (* 0.42 (sound-vol state (.-x a))) slime?))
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
        (when (> (or (.-recent-punch p) 0) 0)
          (set! (.-recent-punch p) (max 0 (- (.-recent-punch p) dt))))
        (when (> (or (.-angry-timer p) 0) 0)
          (set! (.-angry-timer p) (max 0 (- (.-angry-timer p) dt))))
        (when (> (or (.-rescue-cd p) 0) 0)
          (set! (.-rescue-cd p) (max 0 (- (.-rescue-cd p) dt))))
        (case st
          "binned"
          nil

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

          "rescuing"
          (let [^js bin (.-rescue-bin p)]
            (cond
              ;; Monster approached during rescue -> panic and flee, leaving occupant in the dumpster!
              scared?
              (let [away (if (>= dx 0) 1 -1)]
                (set! (.-rescue-bin p) nil)
                (set! (.-rescue-cd p) 8.0)
                (set! (.-state p) "flee")
                (set! (.-seen-monster p) true)
                (set! (.-facing p) away)
                (set! (.-startled p) 0.7)
                (set! (.-flee-timer p) 1.6))

              ;; Dumpster already emptied by someone else -> resume walking
              (or (nil? bin) (nil? (.-occupant bin)))
              (let [cx (.-x p)]
                (set! (.-rescue-bin p) nil)
                (set! (.-state p) "walk")
                (set! (.-patrol-lo p) (max (+ min-x 8) (- cx 120)))
                (set! (.-patrol-hi p) (min (- max-x 8) (+ cx 120)))
                (set! (.-vx p) (* (.-facing p) person-walk-speed)))

              ;; Walk up beside the dumpster and pull the trapped person/officer out!
              :else
              (let [bx      (.-x bin)
                    px      (.-x p)
                    stand-x (+ bx (if (>= px bx) 16 -16))
                    bdx     (- stand-x px)
                    badx    (js/Math.abs bdx)]
                (set! (.-y p) ground-y)
                (if (> badx 3)
                  (let [step-dir (if (>= bdx 0) 1 -1)
                        nx       (-> (+ px (* step-dir 36.0 dt)) (max min-x) (min max-x))]
                    (set! (.-facing p) step-dir)
                    (set! (.-x p) nx)
                    (set! (.-walk-phase p) (+ (.-walk-phase p) (* dt 9.5))))
                  (let [rem (- (or (.-rescue-timer p) rescue-duration) dt)]
                    (set! (.-facing p) (if (>= (- bx px) 0) 1 -1))
                    (set! (.-walk-phase p) 0)
                    (set! (.-rescue-timer p) rem)
                    (set! (.-shake bin) 0.12)
                    (when (<= rem 0)
                      (release-from-dumpster! state bin)
                      (set! (.-rescue-bin p) nil)
                      (set! (.-rescue-cd p) rescue-cooldown)
                      (set! (.-state p) "walk")
                      (set! (.-patrol-lo p) (max (+ min-x 8) (- px 120)))
                      (set! (.-patrol-hi p) (min (- max-x 8) (+ px 120)))
                      (set! (.-vx p) (* (.-facing p) person-walk-speed))))))))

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
                (spawn-dust! state (.-x p) ground-y 9)
                (sfx/play-thud! (* 0.8 (sound-vol state (.-x p)))))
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
                      (set! (.-recent-punch p) 1.35)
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
                          (spawn-dust! state tx ground-y 6)
                          (sfx/play-punch! (sound-vol state tx)))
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
                            (spawn-dust! state tx ground-y 6)
                            (sfx/play-punch! (sound-vol state tx)))))))))))

          "flee"
          (if-not (or (maybe-start-call! state p adx)
                      (and (>= adx 115) (maybe-start-rescue! state p adx)))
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
            (when-not (or (maybe-start-call! state p adx)
                          (maybe-start-rescue! state p adx))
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
    (set! (.-police-alert state) "arrived")
    (sfx/play-siren! (max 0.55 (sound-vol state spot)))))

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
                :grab_cd      2.0
                :jump_timer   2.8
                :crouch_timer 0
                :crouch_cd    5.0
                :dodge_cd     0
                :sleep_timer  sleep-secs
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
    (sfx/play-explosion! (max 0.5 (sound-vol state cx)))
    (set! (.-stat-wrecks state) (inc (or (.-stat-wrecks state) 0)))
    (push-news! state "HÄLYTYS"
                (str "PAM! " (level-vehicle-nom (.-level state))
                     (if (= (.-level state) "desert") " kaatui keskellä hiekkaa!" " räjähti keskellä katua!"))
                true)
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

(defn- boss-kind-for-level
  "Returns the world's boss kind. Once Kummitus has been unlocked in Story Mode (chapter 5 / internal 6),
  all 4 normal worlds upgrade to brand-new bosses!"
  ([lvl] (boss-kind-for-level lvl false))
  ([lvl ghost-unlocked?]
   (if ghost-unlocked?
     (case lvl
       "winter"  "yeti"
       "drawing" "blob"
       "desert"  "maharaja"
       "apartment")
     (case lvl
       "winter"  "snowman"
       "drawing" "stickman"
       "desert"  "mummy"
       "excavator"))))

(defn- next-boss-delay [first?]
  (if first?
    (+ boss-first-min (* (js/Math.random) (- boss-first-max boss-first-min)))
    (+ boss-next-min (* (js/Math.random) (- boss-next-max boss-next-min)))))

(defn- spawn-boss!
  "Spawns the world-specific giant boss at a random place along the street relative to the player."
  [^js state]
  (let [ghost-unlocked? (contains? (or (.-story-completed state) #{}) 6)
        kind            (boss-kind-for-level (.-level state) ghost-unlocked?)
        px     (if-let [^js dc (.-driving state)] (.-x dc) (.-x state))
        side   (if (< (js/Math.random) 0.5) -1 1)
        dist   (+ 135 (* (js/Math.random) 95))
        cand1  (+ px (* side dist))
        cand2  (- px (* side dist))
        sx     (cond
                 (and (>= cand1 (+ min-x 60)) (<= cand1 (- max-x 60))) cand1
                 (and (>= cand2 (+ min-x 60)) (<= cand2 (- max-x 60))) cand2
                 :else (-> cand1 (max (+ min-x 60)) (min (- max-x 60))))
        facing (if (>= (- px sx) 0) 1 -1)
        jumps  (+ 7 (js/Math.floor (* (js/Math.random) 3)))]
    (set! (.-boss state)
          #js {:kind         kind
               :x            sx
               :y            -24
               :vx           0
               :vy           20
               :facing       facing
               :state        "enter"
               :timer        0
               :hp           boss-max-hp
               :max_hp       boss-max-hp
               :jumps_left     jumps
               :jump_mode      "stomp"
               :aim_x          nil
               :summon_cd      1
               :summon_spawned false
               :squash         0
               :hit_flash      0
               :defeat_timer   0})
    (sfx/play-boss-appear!)
    (push-news! state "HÄLYTYS"
                (str "VAROITUS! " (boss-display-name kind) " ilmestyi " (level-place-in (.-level state)) " — kaikki suojaan!")
                true)))

(defn- start-boss-summon!
  "Starts the boss's signature summoning animation (horn blast, snow sculpting, or giant pencil drawing)."
  [^js state ^js boss]
  (let [px (if-let [^js dc (.-driving state)] (.-x dc) (.-x state))
        bx (.-x boss)]
    (set! (.-state boss) "summon")
    (set! (.-aim-x boss) nil)
    (set! (.-timer boss) boss-summon-duration)
    (set! (.-summon-spawned boss) false)
    (set! (.-summon-cd boss) 3)
    (set! (.-facing boss) (if (>= (- px bx) 0) 1 -1))
    (case (.-kind boss)
      "snowman"   (do (sfx/play-boss-sculpt! (max 0.5 (sound-vol state bx)))
                      (push-news! state "SUORA" "Iso lumiukko muotoilee lumesta pieniä apureita!" false))
      "stickman"  (do (sfx/play-boss-sketch! (max 0.5 (sound-vol state bx)))
                      (push-news! state "SUORA" "Iso tikku-ukko piirtää kynällä pikkutikku-ukkoja!" false))
      "mummy"     (do (sfx/play-boss-mummy! (max 0.55 (sound-vol state bx)))
                      (push-news! state "SUORA" "Suuri muumio nostattaa hiekasta apurimuumioita!" false))
      "apartment" (do (sfx/play-boss-horn! (max 0.55 (sound-vol state bx)))
                      (push-news! state "SUORA" "Iso kerrostalo jyrähtää — käveleviä pikkutaloja syöksyy apuun!" false))
      "yeti"      (do (sfx/play-boss-sculpt! (max 0.55 (sound-vol state bx)))
                      (push-news! state "SUORA" "Jeti karjaisee ja takoo lunta — pikkujetejä ryntää paikalle!" false))
      "blob"      (do (sfx/play-boss-sketch! (max 0.55 (sound-vol state bx)))
                      (push-news! state "SUORA" "Iso pallurahahmo piirtää paperille pomppivia pikkupalluroita!" false))
      "maharaja"  (do (sfx/play-boss-mummy! (max 0.55 (sound-vol state bx)))
                      (push-news! state "SUORA" "Mahtava maharadža heilauttaa kultaista valtikkaa — aavikkovartijat saapuvat!" false))
      (do (sfx/play-boss-horn! (max 0.55 (sound-vol state bx)))
          (push-news! state "SUORA" "Iso kauhakaivuri tööttää torvea — pikkukauhakaivurit hyppäävät apuun!" false)))))

(defn- spawn-boss-minions!
  "Spawns up to 2 mini-boss minions matching the boss's theme & summoning style."
  [^js state ^js boss]
  (let [^js minions (.-minions state)
        kind        (.-kind boss)
        bx          (.-x boss)
        facing      (or (.-facing boss) 1)
        slots       (min 2 (- max-boss-minions (.-length minions)))]
    (dotimes [k slots]
      (let [side (if (zero? k) facing (- facing))]
        (case kind
          "excavator"
          ;; Mini-excavators leap in from high arcs on the sides to help!
          (let [sx (-> (+ bx (* side (+ 95 (* k 24)))) (max (+ min-x 20)) (min (- max-x 20)))
                tx (-> (+ bx (* side 46)) (max (+ min-x 24)) (min (- max-x 24)))]
            (.push minions #js {:kind      "excavator"
                                :x         sx
                                :y         (- ground-y 95)
                                :vx        (* (- tx sx) 1.4)
                                :vy        -75.0
                                :facing    (- side)
                                :on_ground false
                                :hop_timer (+ 0.4 (* k 0.3))
                                :hit_cd    0.25}))

          "snowman"
          ;; Mini-snowmen pop right out of the sculpted snow mounds beside the giant snowman!
          (let [sx (-> (+ bx (* side 34)) (max (+ min-x 20)) (min (- max-x 20)))]
            (spawn-dust! state sx (- ground-y 8) 9)
            (.push minions #js {:kind      "snowman"
                                :x         sx
                                :y         (- ground-y 4)
                                :vx        (* side 48.0)
                                :vy        -135.0
                                :facing    side
                                :on_ground false
                                :hop_timer (+ 0.45 (* k 0.25))
                                :hit_cd    0.25}))

          "mummy"
          ;; Mini-mummies burst straight up out of the desert sand beside the Giant Mummy!
          (let [sx (-> (+ bx (* side 34)) (max (+ min-x 20)) (min (- max-x 20)))]
            (spawn-dust! state sx (- ground-y 6) 11)
            (.push minions #js {:kind      "mummy"
                                :x         sx
                                :y         (- ground-y 4)
                                :vx        (* side 46.0)
                                :vy        -150.0
                                :facing    side
                                :on_ground false
                                :hop_timer (+ 0.42 (* k 0.26))
                                :hit_cd    0.25}))

          "apartment"
          ;; Mini walking houses leap out from the sides beside the Giant Apartment Building!
          (let [sx (-> (+ bx (* side (+ 54 (* k 18)))) (max (+ min-x 20)) (min (- max-x 20)))]
            (spawn-dust! state sx (- ground-y 8) 10)
            (.push minions #js {:kind      "apartment"
                                :x         sx
                                :y         (- ground-y 16)
                                :vx        (* side 52.0)
                                :vy        -155.0
                                :facing    side
                                :on_ground false
                                :hop_timer (+ 0.42 (* k 0.28))
                                :hit_cd    0.25}))

          "yeti"
          ;; Mini Yetis burst out of the snowdrifts around the Giant Yeti!
          (let [sx (-> (+ bx (* side 36)) (max (+ min-x 20)) (min (- max-x 20)))]
            (spawn-dust! state sx (- ground-y 8) 11)
            (.push minions #js {:kind      "yeti"
                                :x         sx
                                :y         (- ground-y 4)
                                :vx        (* side 52.0)
                                :vy        -145.0
                                :facing    side
                                :on_ground false
                                :hop_timer (+ 0.40 (* k 0.26))
                                :hit_cd    0.25}))

          "blob"
          ;; Mini sketchy ball-creatures bounce straight off the giant pencil sketch!
          (let [sx (-> (+ bx (* facing (+ 34 (* k 22)))) (max (+ min-x 20)) (min (- max-x 20)))]
            (spawn-dust! state sx (- ground-y 12) 9)
            (.push minions #js {:kind      "blob"
                                :x         sx
                                :y         (- ground-y 6)
                                :vx        (* facing (+ 46.0 (* k 24.0)))
                                :vy        -152.0
                                :facing    facing
                                :on_ground false
                                :hop_timer (+ 0.38 (* k 0.26))
                                :hit_cd    0.25}))

          "maharaja"
          ;; Mini desert palace guards materialize in golden sand puffs beside the Mighty Maharaja!
          (let [sx (-> (+ bx (* side 36)) (max (+ min-x 20)) (min (- max-x 20)))]
            (spawn-dust! state sx (- ground-y 6) 11)
            (.push minions #js {:kind      "maharaja"
                                :x         sx
                                :y         (- ground-y 4)
                                :vx        (* side 50.0)
                                :vy        -148.0
                                :facing    side
                                :on_ground false
                                :hop_timer (+ 0.40 (* k 0.26))
                                :hit_cd    0.25}))

          ;; "stickman": Mini-stickmen spring to life right where the giant pencil drew them!
          (let [sx (-> (+ bx (* facing (+ 34 (* k 22)))) (max (+ min-x 20)) (min (- max-x 20)))]
            (spawn-dust! state sx (- ground-y 12) 8)
            (.push minions #js {:kind      "stickman"
                                :x         sx
                                :y         (- ground-y 6)
                                :vx        (* facing (+ 42.0 (* k 26.0)))
                                :vy        -140.0
                                :facing    facing
                                :on_ground false
                                :hop_timer (+ 0.4 (* k 0.28))
                                :hit_cd    0.25})))))))

(defn- begin-boss-windup!
  "Starts the boss jump windup: EVERY boss jump (both vault-over and direct stomp) locks its exact
  landing spot, displays the flashing ground target reticle, and waits 1.5s before jumping!"
  [^js state ^js boss]
  (let [spectating? (or (> (.-sleeping state) 0)
                        (> (.-exploded state) 0)
                        (> (or (.-crushed state) 0) 0))
        bx          (.-x boss)
        px          (if-let [^js dc (.-driving state)] (.-x dc) (.-x state))
        dir         (if (>= (- px bx) 0) 1 -1)
        over?       (or spectating? (< (js/Math.random) 0.42))
        mode        (if over? "over" "stomp")
        jump-vy     (if over? -325.0 -300.0)
        flight-t    (/ (* -2.0 jump-vy) boss-gravity)
        max-reach   (* flight-t 245.0)
        raw-tx      (cond
                      spectating? (+ bx (* (if (< (js/Math.random) 0.5) -1 1) (+ 100 (* (js/Math.random) 80))))
                      over?       (+ px (* dir (+ 64 (* (js/Math.random) 44))))
                      :else       px)
        locked-x    (-> raw-tx
                        (max (- bx max-reach))
                        (min (+ bx max-reach))
                        (max (+ min-x 48))
                        (min (- max-x 48)))]
    (set! (.-state boss) "windup")
    (set! (.-jump-mode boss) mode)
    (set! (.-aim-x boss) locked-x)
    (set! (.-timer boss) boss-stomp-aim-duration)
    (set! (.-facing boss) (if (>= (- locked-x bx) 0) 1 -1))))

(defn- stun-ally-under-boss!
  "Stuns an ally monster caught under the boss's feet for 10 seconds, safely dropping any carried NPC."
  [^js state ^js a]
  (when-let [^js ac (.-carrying a)]
    (set! (.-carrying a) nil)
    (set! (.-y ac) ground-y)
    (if (= (.-kind ac) "officer")
      (do (set! (.-state ac) "cooldown")
          (set! (.-timer ac) 1.5))
      (do (set! (.-state ac) "flee")
          (set! (.-flee-timer ac) 2.0))))
  (set! (.-sleep-timer a) ally-boss-stun-duration)
  (set! (.-boss-stunned a) true)
  (set! (.-y a) ground-y)
  (set! (.-vx a) 0)
  (set! (.-vy a) 0)
  (set! (.-on-ground a) true)
  (set! (.-crouch a) false)
  (set! (.-tumble-timer a) 0)
  (spawn-impact! state (.-x a) (- ground-y 12)))

(defn- boss-stomp-effects!
  "Triggers seismic landing dust, screen shake, sound, shockwave knockback on NPCs, and 10s stun on crushed allies."
  [^js state ^js boss]
  (let [bx           (.-x boss)
        ^js people   (.-people state)
        ^js officers (.-officers state)
        ^js allies   (.-allies state)]
    (set! (.-shake-timer state) 0.24)
    (spawn-dust! state (- bx 18) ground-y 8)
    (spawn-dust! state (+ bx 18) ground-y 8)
    (spawn-dust! state bx ground-y 10)
    (sfx/play-boss-stomp! (max 0.45 (sound-vol state bx)))
    ;; Shockwave startles & bounces nearby standing citizens/officers
    (doseq [^js arr [people officers]]
      (dotimes [i (.-length arr)]
        (let [^js q (aget arr i)
              dx    (- (.-x q) bx)
              adx   (js/Math.abs dx)]
          (when (and (hittable-state? q) (<= adx 58))
            (let [dir (if (>= dx 0) 1 -1)]
              (set! (.-state q) "thrown")
              (set! (.-can-hit q) false)
              (set! (.-y q) (- ground-y 4))
              (set! (.-vx q) (* dir (+ 48 (* (js/Math.random) 35))))
              (set! (.-vy q) (- -85 (* (js/Math.random) 30)))
              (set! (.-facing q) (- dir)))))))
    ;; Ally monsters caught under the boss's feet get stunned for 10 seconds!
    (dotimes [i (.-length allies)]
      (let [^js a (aget allies i)]
        (if-let [^js acar (.-driving a)]
          (when (<= (js/Math.abs (- (.-x acar) bx)) 34)
            (explode-car! state acar)
            (stun-ally-under-boss! state a))
          (let [adx (js/Math.abs (- (.-x a) bx))]
            (when (<= adx 30)
              (stun-ally-under-boss! state a))))))))

(defn- crush-player!
  "Destroys/crushes the player monster (or their driven car) when a boss lands directly on top of them."
  [^js state ^js boss]
  (let [kind (.-kind boss)]
    (if-let [^js car (.-driving state)]
      (do
        (explode-car! state car)
        (set! (.-exploded state) 0)
        (set! (.-crushed state) 1)
        (set! (.-crushed-by state) kind))
      (do
        ;; Release any carried citizen/officer safely
        (when-let [^js carried (.-carrying state)]
          (set! (.-carrying state) nil)
          (set! (.-y carried) ground-y)
          (if (= (.-kind carried) "officer")
            (do (set! (.-state carried) "cooldown")
                (set! (.-timer carried) 1.5))
            (do (set! (.-state carried) "flee")
                (set! (.-flee-timer carried) 2.0))))
        (spawn-explosion! state (.-x state) (- (.-y state) 16))
        (sfx/play-boss-stomp! 1.0)
        (sfx/play-explosion! 0.85)
        (set! (.-shake-timer state) 0.38)
        (set! (.-crushed state) 1)
        (set! (.-crushed-by state) kind)
        (set! (.-restart-grace state) restart-grace-delay)
        (set! (.-vx state) 0)
        (set! (.-vy state) 0)
        (set! (.-y state) ground-y)
        (set! (.-crouch state) false)
        (handoff-player-to-allies! state dazed-duration)))))

(defn- update-boss!
  "Updates rare boss spawning, giant vault-over / stomp-on-player leaps, crush checks, and defeat/exit."
  [^js state dt]
  (when (> (or (.-shake-timer state) 0) 0)
    (set! (.-shake-timer state) (max 0 (- (.-shake-timer state) dt))))
  (let [spectating? (or (> (.-sleeping state) 0)
                        (> (.-exploded state) 0)
                        (> (or (.-crushed state) 0) 0))
        ^js boss    (.-boss state)]
    (if-not boss
      ;; Count down rare boss spawn timer while actively playing
      (when-not spectating?
        (let [rem (- (or (.-boss-timer state) (next-boss-delay true)) dt)]
          (set! (.-boss-timer state) rem)
          (when (<= rem 0)
            (spawn-boss! state))))
      ;; Update active boss
      (let [st (.-state boss)
            px (if-let [^js dc (.-driving state)] (.-x dc) (.-x state))
            py (if (.-driving state) ground-y (.-y state))]
        (when (> (or (.-hit-flash boss) 0) 0)
          (set! (.-hit-flash boss) (max 0 (- (.-hit-flash boss) dt))))
        (when (> (or (.-squash boss) 0) 0)
          (set! (.-squash boss) (max 0 (- (.-squash boss) (* dt 1.6)))))
        (case st
          "enter"
          (let [vy (+ (.-vy boss) (* boss-gravity dt))
                ny (+ (.-y boss) (* vy dt))]
            (set! (.-vy boss) vy)
            (if (>= ny ground-y)
              (do
                (set! (.-y boss) ground-y)
                (set! (.-vy boss) 0)
                (set! (.-squash boss) 0.45)
                (boss-stomp-effects! state boss)
                (begin-boss-windup! state boss))
              (set! (.-y boss) ny)))

          "windup"
          (let [rem      (- (.-timer boss) dt)
                over?    (= (.-jump-mode boss) "over")
                target-x (-> (or (.-aim-x boss) px) (max (+ min-x 48)) (min (- max-x 48)))
                dx       (- target-x (.-x boss))
                dir      (if (>= dx 0) 1 -1)]
            (set! (.-facing boss) dir)
            (set! (.-timer boss) rem)
            (when (<= rem 0)
              (let [jump-vy  (if over? -325.0 -300.0)
                    flight-t (/ (* -2.0 jump-vy) boss-gravity)
                    vx       (-> (/ dx flight-t) (max -245.0) (min 245.0))]
                (set! (.-facing boss) (if (>= vx 0) 1 -1))
                (set! (.-vx boss) vx)
                (set! (.-vy boss) jump-vy)
                (set! (.-state boss) "air")
                (spawn-dust! state (.-x boss) ground-y 10)
                (sfx/play-boss-jump! (max 0.45 (sound-vol state (.-x boss)))))))

          "air"
          (let [vy (+ (.-vy boss) (* boss-gravity dt))
                nx (-> (+ (.-x boss) (* (.-vx boss) dt)) (max (+ min-x 38)) (min (- max-x 38)))
                ny (+ (.-y boss) (* vy dt))]
            (set! (.-x boss) nx)
            (set! (.-vy boss) vy)
            ;; Check if descending boss lands on top of the active player monster (or their car)!
            (when (and (not spectating?)
                       (> vy 0)
                       (>= ny (- py 24))
                       (<= ny (+ ground-y 6)))
              (let [crush-rx (if (.-driving state) 34 25)]
                (when (<= (js/Math.abs (- nx px)) crush-rx)
                  (crush-player! state boss))))
            (if (>= ny ground-y)
              (let [left (dec (or (.-jumps-left boss) 1))]
                (set! (.-y boss) ground-y)
                (set! (.-vx boss) 0)
                (set! (.-vy boss) 0)
                (set! (.-aim-x boss) nil)
                (set! (.-squash boss) 0.45)
                (set! (.-jumps-left boss) left)
                (boss-stomp-effects! state boss)
                (if (<= left 0)
                  (let [exit-dir (if (< (.-x boss) (/ world-width 2)) -1 1)]
                    (set! (.-state boss) "leave")
                    (set! (.-facing boss) exit-dir)
                    (set! (.-vx boss) (* exit-dir 185.0))
                    (set! (.-vy boss) -380.0)
                    (sfx/play-boss-jump! (max 0.45 (sound-vol state (.-x boss)))))
                  (do
                    (set! (.-state boss) "recover")
                    (set! (.-timer boss) boss-recover-duration))))
              (set! (.-y boss) ny)))

          "recover"
          (let [rem (- (.-timer boss) dt)]
            (set! (.-timer boss) rem)
            (when (<= rem 0)
              (let [scd        (dec (or (.-summon-cd boss) 2))
                    ^js mins   (.-minions state)
                    can-summon (and (not spectating?)
                                    (<= scd 0)
                                    mins
                                    (< (.-length mins) max-boss-minions))]
                (set! (.-summon-cd boss) scd)
                (if can-summon
                  (start-boss-summon! state boss)
                  (begin-boss-windup! state boss)))))

          "summon"
          (let [rem (- (.-timer boss) dt)]
            (set! (.-timer boss) rem)
            ;; Periodic dust/snow/pencil/sand puffs during summoning animations
            (when (and (not= (.-kind boss) "excavator")
                       (< (js/Math.random) (* dt 9.0)))
              (spawn-dust! state (+ (.-x boss) (* (.-facing boss) 32)) (- ground-y 10) 2))
            (when (and (not (.-summon-spawned boss)) (<= rem 0.45))
              (set! (.-summon-spawned boss) true)
              (spawn-boss-minions! state boss))
            (when (<= rem 0)
              (begin-boss-windup! state boss)))

          "leave"
          (let [vy (+ (.-vy boss) (* (* boss-gravity 0.55) dt))
                nx (+ (.-x boss) (* (.-vx boss) dt))
                ny (+ (.-y boss) (* vy dt))]
            (set! (.-x boss) nx)
            (set! (.-y boss) ny)
            (set! (.-vy boss) vy)
            (when (or (< ny -95) (< nx -80) (> nx (+ world-width 80)))
              (set! (.-boss state) nil)
              (set! (.-boss-timer state) (next-boss-delay false))))

          "defeated"
          (let [rem (- (.-defeat-timer boss) dt)
                vy  (+ (.-vy boss) (* boss-gravity dt))
                ny  (min ground-y (+ (.-y boss) (* vy dt)))]
            (set! (.-defeat-timer boss) rem)
            (set! (.-vy boss) vy)
            (set! (.-y boss) ny)
            (when (<= rem 0)
              (spawn-dust! state (.-x boss) (- ground-y 20) 14)
              (set! (.-boss state) nil)
              (set! (.-boss-timer state) (next-boss-delay false))))

          nil)))))

(defn- update-minions!
  "Updates mini-boss minions: hopping chase toward monsters, 1-hit stomp/car defeat, and comic tumble bumps."
  [^js state dt]
  (when-let [^js minions (.-minions state)]
    (let [spectating? (or (> (.-sleeping state) 0)
                          (> (.-exploded state) 0)
                          (> (or (.-crushed state) 0) 0))
          ^js driven  (.-driving state)
          ^js cars    (.-police-cars state)
          ^js allies  (.-allies state)
          zx          (.-x state)
          zy          (.-y state)]
      (loop [i (dec (.-length minions))]
        (when (>= i 0)
          (let [^js m (aget minions i)
                hcd   (max 0 (- (or (.-hit-cd m) 0) dt))]
            (set! (.-hit-cd m) hcd)
            ;; Physics: gravity & hopping arcs
            (if (.-on-ground m)
              (let [ht (- (or (.-hop-timer m) 0.5) dt)]
                (set! (.-hop-timer m) ht)
                (set! (.-vx m) (* (.-vx m) (max 0 (- 1 (* 8.0 dt)))))
                (when (<= ht 0)
                  (let [tx  (if spectating?
                              (if (> (.-length allies) 0) (.-x (aget allies 0)) (/ world-width 2))
                              (if driven (.-x driven) zx))
                        dir (if (>= (- tx (.-x m)) 0) 1 -1)]
                    (set! (.-facing m) dir)
                    (set! (.-vx m) (* dir (+ 62.0 (* (js/Math.random) 24.0))))
                    (set! (.-vy m) (- -138.0 (* (js/Math.random) 28.0)))
                    (set! (.-on-ground m) false)
                    (set! (.-hop-timer m) (+ 0.55 (* (js/Math.random) 0.35)))
                    (spawn-dust! state (.-x m) ground-y 3))))
              (let [vy (+ (.-vy m) (* gravity dt))
                    nx (-> (+ (.-x m) (* (.-vx m) dt)) (max (+ min-x 10)) (min (- max-x 10)))
                    ny (+ (.-y m) (* vy dt))]
                (set! (.-x m) nx)
                (set! (.-vy m) vy)
                (if (>= ny ground-y)
                  (do
                    (set! (.-y m) ground-y)
                    (set! (.-vy m) 0)
                    (set! (.-on-ground m) true)
                    (spawn-dust! state nx ground-y 4))
                  (set! (.-y m) ny))))
            ;; Check 1-hit defeats (driven/moving car ram OR player jumping on top of minion!)
            (let [mx (.-x m)
                  my (.-y m)
                  hit-by-car?
                  (and cars
                       (loop [c 0]
                         (when (< c (.-length cars))
                           (let [^js car (aget cars c)]
                             (if (and (or (not (.-parked car))
                                          (identical? car driven)
                                          (> (js/Math.abs (or (.-vx car) 0)) 25))
                                      (<= (js/Math.abs (- mx (.-x car))) 30)
                                      (>= my (- ground-y 18)))
                               true
                               (recur (inc c)))))))
                  stomped-by-player?
                  (and (not spectating?)
                       (not driven)
                       (> (.-vy state) 0)
                       (<= (js/Math.abs (- zx mx)) 16)
                       (>= zy (- my 30))
                       (<= zy (- my 4)))]
              (cond
                hit-by-car?
                (defeat-minion! state i)

                stomped-by-player?
                (do
                  (set! (.-vy state) -172.0)
                  (set! (.-on-ground state) false)
                  (set! (.-squash state) 0.2)
                  (defeat-minion! state i))

                :else
                ;; Side bump: comically knocks on-foot player or ally tumbling back (never instant-kills!)
                (do
                  (when (and (not spectating?)
                             (not driven)
                             (<= hcd 0)
                             (<= (or (.-tumble-timer state) 0) 0)
                             (<= (js/Math.abs (- zx mx)) 15)
                             (<= (js/Math.abs (- zy my)) 18))
                    (let [dir (if (>= (- zx mx) 0) 1 -1)]
                      (set! (.-tumble-timer state) tumble-duration)
                      (set! (.-facing state) (- dir))
                      (set! (.-vx state) (* dir 108.0))
                      (set! (.-vy state) -72.0)
                      (set! (.-on-ground state) false)
                      (set! (.-crouch state) false)
                      (set! (.-squash state) 0.16)
                      (set! (.-hit-cd m) 0.95)
                      (set! (.-vx m) (* (- dir) 48.0))
                      (set! (.-vy m) -68.0)
                      (set! (.-on-ground m) false)
                      (spawn-impact! state (/ (+ zx mx) 2) (- zy 14))
                      (sfx/play-punch! (sound-vol state mx))))
                  (when (<= hcd 0)
                    (dotimes [ai (.-length allies)]
                      (let [^js a (aget allies ai)]
                        (when (and (nil? (.-driving a))
                                   (<= (or (.-sleep-timer a) 0) 0)
                                   (<= (or (.-tumble-timer a) 0) 0)
                                   (<= (js/Math.abs (- (.-x a) mx)) 15)
                                   (<= (js/Math.abs (- (.-y a) my)) 18))
                          (let [dir (if (>= (- (.-x a) mx) 0) 1 -1)]
                            (set! (.-tumble-timer a) tumble-duration)
                            (set! (.-vx a) (* dir 104.0))
                            (set! (.-vy a) -70.0)
                            (set! (.-on-ground a) false)
                            (set! (.-hit-cd m) 0.95)
                            (spawn-impact! state (/ (+ (.-x a) mx) 2) (- (.-y a) 14))
                            (sfx/play-punch! (sound-vol state mx)))))))))))
          (recur (dec i)))))))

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
                      (sfx/play-car-crash! (sound-vol state mid-x))
                      (when (<= hpa 0) (.push to-explode ca))
                      (when (<= hpb 0) (.push to-explode cb)))))
                (recur (inc j)))))))
      ;; Explode any cars whose HP reached 0
      (dotimes [k (.-length to-explode)]
        (let [^js dead-car (aget to-explode k)]
          (when (>= (.indexOf cars dead-car) 0)
            (explode-car! state dead-car)))))))

(defn- nearest-punching-citizen
  "Returns the closest active citizen who is currently punching (or just punched) a monster within max-dist."
  [^js people ox max-dist]
  (let [n (.-length people)]
    (loop [i 0 best nil best-d max-dist]
      (if (>= i n)
        best
        (let [^js p (aget people i)
              pst   (.-state p)]
          (if (and (> (or (.-recent-punch p) 0) 0)
                   (not= pst "carried")
                   (not= pst "thrown")
                   (not= pst "dazed")
                   (not= pst "sleeping")
                   (not= pst "binned"))
            (let [d (js/Math.abs (- (.-x p) ox))]
              (if (< d best-d)
                (recur (inc i) p d)
                (recur (inc i) best best-d)))
            (recur (inc i) best best-d)))))))

(defn- update-officer-suspicion!
  "Updates a standing officer's suspicious reaction to citizens punching monsters.
  Returns true while the officer is staring suspiciously at a punching citizen."
  [^js state ^js o tadx dt]
  (let [st       (.-state o)
        ^js prev (.-suspicious-target o)
        too-close? (< tadx suspicious-monster-break-dist)]
    (cond
      (or too-close? (= st "calling"))
      (do
        (when prev
          (set! (.-suspicious-target o) nil)
          (set! (.-suspicious-timer o) 0))
        false)

      prev
      (let [rem  (- (or (.-suspicious-timer o) 0) dt)
            pst  (.-state prev)
            sdx  (- (.-x prev) (.-x o))
            sadx (js/Math.abs sdx)
            ok?  (and (not= pst "carried")
                      (not= pst "thrown")
                      (not= pst "dazed")
                      (not= pst "sleeping")
                      (not= pst "binned")
                      (<= sadx (+ suspicious-sight-range 55)))]
        (if (and ok? (or (> rem 0) (> (or (.-recent-punch prev) 0) 0)))
          (let [next-rem (if (> (or (.-recent-punch prev) 0) 0) suspicious-duration rem)
                sdir     (if (>= sdx 0) 1 -1)]
            (set! (.-suspicious-timer o) next-rem)
            (set! (.-facing o) sdir)
            (set! (.-y o) ground-y)
            (if (< sadx 24)
              (let [nx (-> (- (.-x o) (* sdir 24.0 dt)) (max min-x) (min max-x))]
                (set! (.-x o) nx)
                (set! (.-walk-phase o) (+ (.-walk-phase o) (* dt 5.0))))
              (set! (.-walk-phase o) 0))
            true)
          (do
            (set! (.-suspicious-target o) nil)
            (set! (.-suspicious-timer o) 0)
            (when (.-has-rifle o)
              (set! (.-state o) "cooldown")
              (set! (.-timer o) 0.6))
            false)))

      :else
      (if-let [^js puncher (when-not (and (.-has-rifle o) (any-monster-driving-car state (.-x o)))
                             (nearest-punching-citizen (.-people state) (.-x o) suspicious-sight-range))]
        (let [sdir (if (>= (- (.-x puncher) (.-x o)) 0) 1 -1)]
          (set! (.-suspicious-target o) puncher)
          (set! (.-suspicious-timer o) suspicious-duration)
          (set! (.-facing o) sdir)
          (set! (.-walk-phase o) 0)
          (when (and (.-has-rifle o) (= st "aim"))
            (set! (.-state o) "move"))
          (push-news! state "UUTISET" "Kummallista! Poliisi jäi tuijottamaan epäluuloisesti lyövää kansalaista!" false)
          true)
        false))))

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
        (when (and (some? (.-suspicious-target o))
                   (or (= st "driving") (= st "carried") (= st "binned")
                       (= st "thrown") (= st "sleeping") (= st "dazed")))
          (set! (.-suspicious-target o) nil)
          (set! (.-suspicious-timer o) 0))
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

          "binned"
          nil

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
                (spawn-dust! state (.-x o) ground-y 9)
                (sfx/play-thud! (* 0.8 (sound-vol state (.-x o)))))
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
          (when-not (update-officer-suspicion! state o tadx dt)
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
                            (spawn-dust! state mx dart-y 3)
                            (sfx/play-dart-shot! (sound-vol state mx)))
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
                    (set! (.-walk-phase o) 0)))))))))))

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
                                          (>= dy (- (.-y a) (if (.-crouch a) 22 34)))
                                          (<= dy (- (.-y a) 2)))
                                   (do
                                     (spawn-sleep-sparks! state (.-x a) dy)
                                     (sfx/play-sleep-hit! (sound-vol state (.-x a)))
                                     (when-let [^js ac (.-carrying a)]
                                       (set! (.-carrying a) nil)
                                       (set! (.-y ac) ground-y)
                                       (if (and (= (.-kind ac) "officer") (.-has-rifle ac))
                                         (do (set! (.-state ac) "cooldown")
                                             (set! (.-timer ac) 1.5))
                                         (do (set! (.-state ac) "flee")
                                             (set! (.-flee-timer ac) 1.8))))
                                     (set! (.-sleep-timer a) npc-sleep-duration)
                                     (set! (.-boss-stunned a) false)
                                     (set! (.-crouch a) false)
                                     (set! (.-crouch-timer a) 0)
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
                                                        (sfx/play-sleep-hit! (sound-vol state (.-x a)))
                                                        (set! (.-state a) "sleeping")
                                                        (set! (.-sleep-timer a) npc-sleep-duration)
                                     (set! (.-boss-stunned a) false)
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
              (sfx/play-player-sleep!)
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

            (and (.-from-zombie d)
                 (when-let [^js mins (.-minions state)]
                   (loop [mi (dec (.-length mins))]
                     (when (>= mi 0)
                       (let [^js m (aget mins mi)]
                         (if (and (<= (js/Math.abs (- nx (.-x m))) 16)
                                  (>= (.-y d) (- (.-y m) 32))
                                  (<= (.-y d) (+ (.-y m) 2)))
                           (do
                             (defeat-minion! state mi)
                             true)
                           (recur (dec mi))))))))
            (.splice darts i 1)

            (and (.-from-zombie d)
                 (when-let [^js b (.-boss state)]
                   (and (not= (.-state b) "defeated")
                        (not= (.-state b) "leave")
                        (<= (js/Math.abs (- nx (.-x b))) 30)
                        (>= (.-y d) (- (.-y b) 70))
                        (<= (.-y d) (+ (.-y b) 2)))))
            (do
              (.splice darts i 1)
              (hit-boss! state (.-boss state) 1 nx (.-y d)))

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

(defonce ^:private active-keys-held (atom nil))
(defonce ^:private active-level-switcher (atom nil))
(defonce ^:private active-boss-spawner (atom nil))
(defonce ^:private active-boss-summoner (atom nil))
(defonce ^:private active-story-resetter (atom nil))
(defonce ^:private active-story-advancer (atom nil))
(defonce ^:private active-story-chapter-selector (atom nil))
(defonce ^:private active-story-pauser (atom nil))
(defonce ^:private active-boss-defeater (atom nil))
(defonce ^:private active-boss-leaver (atom nil))
(defonce ^:private active-story-mover (atom nil))
(defonce ^:private active-map-resetter (atom nil))

(defn spawn-boss-now!
  "Immediately spawns the current world's boss (useful for testing)."
  []
  (when-let [f @active-boss-spawner]
    (f)))

(defn trigger-boss-summon-now!
  "Triggers the active boss's minion summoning animation immediately (useful for testing)."
  []
  (when-let [f @active-boss-summoner]
    (f)))

(defn reset-story-now!
  "Restarts the current Story Mode chapter (or specific chapter 1..3 when provided)."
  ([] (reset-story-now! nil))
  ([chapter]
   (sfx/unlock!)
   (when-let [f @active-story-resetter]
     (f chapter))))

(defn advance-story-now!
  "Advances Story Mode to the next chapter (1 -> 2 -> 3)."
  []
  (sfx/unlock!)
  (when-let [f @active-story-advancer]
    (f)))

(defn select-story-chapter!
  "Enters Story Mode directly at the chosen unlocked chapter (1, 2, 3, 4 cutscene, or 5)."
  [chapter]
  (sfx/unlock!)
  (when-let [f @active-story-chapter-selector]
    (f chapter)))

(defn set-story-paused!
  "Pauses or resumes Story Mode physics (used while the Story Chapter Select menu is open)."
  [paused?]
  (when-let [f @active-story-pauser]
    (f (boolean paused?))))

(defn defeat-boss-now!
  "Defeats the active world boss via the real hit-boss! path (useful for testing)."
  []
  (when-let [f @active-boss-defeater]
    (f)))

(defn force-boss-leave-now!
  "Makes the active world boss depart without being defeated (useful for testing)."
  []
  (when-let [f @active-boss-leaver]
    (f)))

(defn set-story-x-now!
  "Moves the ghost hero to x in Story Mode (useful for testing)."
  [x]
  (when-let [f @active-story-mover]
    (f x)))

(defn clear-map-pieces-now!
  "Clears saved map pieces (useful for testing)."
  []
  (when-let [f @active-map-resetter]
    (f)))

(def ^:private valid-levels #{"city" "winter" "drawing" "desert" "story"})

(defn- next-level [lvl]
  (case lvl
    "city"    "winter"
    "winter"  "drawing"
    "drawing" "desert"
    "city"))

(defn select-level!
  "Switches directly to the chosen world (\"city\", \"winter\", or \"drawing\") and starts a fresh round there."
  [level-id]
  (sfx/unlock!)
  (when-let [switch-fn @active-level-switcher]
    (switch-fn level-id)))

(defn set-virtual-key!
  "Sets a virtual arrow key (:left, :right, :up, :down) from touchscreen controls,
  mirroring keyboard edge triggers and unlocking Web Audio."
  [k down?]
  (when down?
    (sfx/unlock!))
  (when-let [^js kh @active-keys-held]
    (let [d (boolean down?)]
      (case k
        :left  (set! (.-left kh) d)
        :right (set! (.-right kh) d)
        :up    (do
                 (when (and d (not (.-up kh)))
                   (set! (.-up-pressed kh) true))
                 (set! (.-up kh) d))
        :down  (do
                 (when (and d (not (.-down kh)))
                   (set! (.-down-pressed kh) true))
                 (set! (.-down kh) d)
                 (when-not d
                   (set! (.-suppress-crouch kh) false)))
        nil))))

(defn clear-virtual-keys! []
  (when-let [^js kh @active-keys-held]
    (set! (.-left kh) false)
    (set! (.-right kh) false)
    (set! (.-down kh) false)
    (set! (.-down-pressed kh) false)
    (set! (.-suppress-crouch kh) false)
    (set! (.-up kh) false)
    (set! (.-up-pressed kh) false)))

(defn start!
  "Mounts the canvas game inside container. Optional `on-hud!` receives {:police-alert :sleeping :driving}
  updates when status changes. Returns a cleanup function."
  ([^js container] (start! container nil))
  ([^js container on-hud!]
   (let [canvas       (js/document.createElement "canvas")
         ctx          (.getContext canvas "2d")
         actor-canvas (js/document.createElement "canvas")
         actor-ctx    (.getContext actor-canvas "2d")
         ink-canvas   (js/document.createElement "canvas")
         ink-ctx      (.getContext ink-canvas "2d")
         sketch-pat   (create-sketch-hatch-pattern)
         stars            (generate-stars)
         clouds           (generate-clouds)
         skyline          (generate-distant-skyline)
         buildings        (generate-buildings)
         props            (generate-props)
         winter-mountains (generate-winter-mountains)
         winter-scenery   (generate-winter-scenery)
         winter-props     (generate-winter-props)
         snowflakes       (generate-snowflakes)
         drawing-doodles  (generate-drawing-doodles)
         desert-dunes     (generate-desert-dunes)
         desert-scenery   (generate-desert-scenery)
         keys-held #js {:left false :right false :down false :down_pressed false :suppress_crouch false :up false :up_pressed false}
         state     #js {:level            "city"
                        :monster          "zombie"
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
                        :crushed          0
                        :crushed_by       nil
                        :boss             nil
                        :minions          #js []
                        :boss_timer       (next-boss-delay true)
                        :shake_timer      0
                        :news             nil
                        :news_seq         0
                        :news_cd          1.5
                        :news_idle_timer  9.0
                        :map_pieces       (load-map-pieces)
                        :map_toast        nil
                        :map_toast_seq    0
                        :teleporter_pieces    (load-teleporter-pieces)
                        :teleporter_toast     nil
                        :teleporter_toast_seq 0
                        :story_completed  (load-story-completed)
                        :story_paused     false
                        :story            (story/create-story-state)
                        :stat_throws      0
                        :stat_binned      0
                        :stat_wrecks      0
                        :stat_minions     0
                        :stat_bosses      0
                        :restart_grace    0
                        :allies           (generate-allies (contains? (load-story-completed) 6))
                        :people           (generate-people)
                        :dumpsters        (generate-dumpsters)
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
                        :last_hud_crushed     false
                        :last_hud_crushed_by  nil
                        :last_hud_boss_key    nil
                        :last_hud_news_id     nil
                        :last_hud_map_key     nil
                        :last_hud_map_toast_id nil
                        :last_hud_tp_key      nil
                        :last_hud_tp_toast_id nil
                        :last_hud_story_done_key nil
                        :last_hud_story_key   nil
                        :last_hud_driving     false
                        :last_hud_car_hp      nil
                        :last_hud_rifle       false
                        :last_hud_monster     "zombie"
                        :last_hud_level       "city"
                        :last_hud_police_cnt  0
                        :cam_x                (- (/ world-width 2) 200)
                        :vw                   426
                        :t                    0
                        :last                 nil
                        :raf                  nil
                        :particles            #js []}
         sync-hud! (fn []
                     (when on-hud!
                       (let [alert         (.-police-alert state)
                             sleep?        (> (.-sleeping state) 0)
                             exploded?     (> (.-exploded state) 0)
                             crushed?      (> (or (.-crushed state) 0) 0)
                             crushed-by    (.-crushed-by state)
                             ^js boss      (.-boss state)
                             boss-key      (when boss (str (.-kind boss) ":" (.-hp boss) ":" (= (.-state boss) "defeated")))
                             ^js news      (.-news state)
                             news-id       (when news (.-id news))
                             map-vec       (vec (sort (or (.-map-pieces state) #{})))
                             map-key       (apply str (interpose "," map-vec))
                             tp-vec        (vec (sort (or (.-teleporter-pieces state) #{})))
                             tp-key        (apply str (interpose "," tp-vec))
                             story-done    (vec (sort (or (.-story-completed state) #{})))
                             story-done-k  (apply str (interpose "," story-done))
                             ^js mtoast    (.-map-toast state)
                             mtoast-id     (when mtoast (.-id mtoast))
                             ^js tptoast   (.-teleporter-toast state)
                             tptoast-id    (when tptoast (.-id tptoast))
                             ^js dcar      (.-driving state)
                             driving?      (some? dcar)
                             car-hp        (when dcar (js/Math.max 0 (js/Math.round (or (.-hp dcar) car-max-hp))))
                             rifle?        (.-has-rifle state)
                             monster       (.-monster state)
                             level         (.-level state)
                             story-mode?   (= level "story")
                             ^js st        (.-story state)
                             story-ch      (if story-mode? (or (.-chapter st) 1) 1)
                             story-cut     (when story-mode? (story/story-cutscene-phase st))
                             story-caught? (and story-mode? (boolean (.-caught st)))
                             story-won?    (and story-mode? (boolean (.-won st)))
                             story-prog    (if story-mode? (story/story-progress st) 0)
                             story-key     (when story-mode? (str story-ch ":" story-cut ":" story-caught? ":" story-won? ":" story-prog))
                             police-cnt    (.-length (.-officers state))]
                         (when (or (not= alert (.-last-hud-alert state))
                                   (not= sleep? (.-last-hud-sleep state))
                                   (not= exploded? (.-last-hud-exploded state))
                                   (not= crushed? (.-last-hud-crushed state))
                                   (not= crushed-by (.-last-hud-crushed-by state))
                                   (not= boss-key (.-last-hud-boss-key state))
                                   (not= news-id (.-last-hud-news-id state))
                                   (not= map-key (.-last-hud-map-key state))
                                   (not= mtoast-id (.-last-hud-map-toast-id state))
                                   (not= tp-key (.-last-hud-tp-key state))
                                   (not= tptoast-id (.-last-hud-tp-toast-id state))
                                   (not= story-done-k (.-last-hud-story-done-key state))
                                   (not= story-key (.-last-hud-story-key state))
                                   (not= driving? (.-last-hud-driving state))
                                   (not= car-hp (.-last-hud-car-hp state))
                                   (not= rifle? (.-last-hud-rifle state))
                                   (not= monster (.-last-hud-monster state))
                                   (not= level (.-last-hud-level state))
                                   (not= police-cnt (.-last-hud-police-cnt state)))
                           (set! (.-last-hud-alert state) alert)
                           (set! (.-last-hud-sleep state) sleep?)
                           (set! (.-last-hud-exploded state) exploded?)
                           (set! (.-last-hud-crushed state) crushed?)
                           (set! (.-last-hud-crushed-by state) crushed-by)
                           (set! (.-last-hud-boss-key state) boss-key)
                           (set! (.-last-hud-news-id state) news-id)
                           (set! (.-last-hud-map-key state) map-key)
                           (set! (.-last-hud-map-toast-id state) mtoast-id)
                           (set! (.-last-hud-tp-key state) tp-key)
                           (set! (.-last-hud-tp-toast-id state) tptoast-id)
                           (set! (.-last-hud-story-done-key state) story-done-k)
                           (set! (.-last-hud-story-key state) story-key)
                           (set! (.-last-hud-driving state) driving?)
                           (set! (.-last-hud-car-hp state) car-hp)
                           (set! (.-last-hud-rifle state) rifle?)
                           (set! (.-last-hud-monster state) monster)
                           (set! (.-last-hud-level state) level)
                           (set! (.-last-hud-police-cnt state) police-cnt)
                           (on-hud! {:police-alert   alert
                                     :police-count   police-cnt
                                     :sleeping       sleep?
                                     :exploded       exploded?
                                     :crushed        crushed?
                                     :crushed-by     crushed-by
                                     :boss           (when boss
                                                       {:kind      (.-kind boss)
                                                        :hp        (.-hp boss)
                                                        :max-hp    (.-max-hp boss)
                                                        :defeated? (= (.-state boss) "defeated")})
                                     :news           (when news
                                                       {:id      (.-id news)
                                                        :tag     (.-tag news)
                                                        :text    (.-text news)
                                                        :urgent? (.-urgent? news)})
                                     :map-pieces     map-vec
                                     :map-toast      (when mtoast
                                                       {:id        (.-id mtoast)
                                                        :kind      (.-kind mtoast)
                                                        :count     (.-count mtoast)
                                                        :complete? (boolean (.-complete mtoast))})
                                     :teleporter-pieces tp-vec
                                     :teleporter-toast  (when tptoast
                                                          {:id        (.-id tptoast)
                                                           :kind      (.-kind tptoast)
                                                           :count     (.-count tptoast)
                                                           :complete? (boolean (.-complete tptoast))})
                                     :story-chapter        story-ch
                                     :story-cutscene-phase story-cut
                                     :story-caught         story-caught?
                                     :story-won            story-won?
                                     :story-progress       story-prog
                                     :story-completed      story-done
                                     :driving        driving?
                                     :car-hp         car-hp
                                     :has-rifle      rifle?
                                     :monster        monster
                                     :level          level})))))
         reset-game! (fn []
                       (set! (.-monster state) "zombie")
                       (set! (.-story state) (story/create-story-state))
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
                       (set! (.-crushed state) 0)
                       (set! (.-crushed-by state) nil)
                       (set! (.-boss state) nil)
                       (set! (.-minions state) #js [])
                       (set! (.-boss-timer state) (next-boss-delay true))
                       (set! (.-shake-timer state) 0)
                       (set! (.-news state) nil)
                       (when (= (.-level state) "story")
                         (set! (.-map-toast state) nil))
                       (set! (.-news-cd state) 1.5)
                       (set! (.-news-idle-timer state) 9.0)
                       (set! (.-stat-throws state) 0)
                       (set! (.-stat-binned state) 0)
                       (set! (.-stat-wrecks state) 0)
                       (set! (.-stat-minions state) 0)
                       (set! (.-stat-bosses state) 0)
                       (set! (.-restart-grace state) 0)
                       (set! (.-allies state) (generate-allies (contains? (or (.-story-completed state) #{}) 6)))
                       (set! (.-people state) (generate-people))
                       (set! (.-dumpsters state) (generate-dumpsters))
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
                       (set! (.-imageSmoothingEnabled ctx) false)
                       (set! (.-width actor-canvas) vw)
                       (set! (.-height actor-canvas) virtual-height)
                       (set! (.-imageSmoothingEnabled actor-ctx) false)
                       (set! (.-width ink-canvas) vw)
                       (set! (.-height ink-canvas) virtual-height)
                       (set! (.-imageSmoothingEnabled ink-ctx) false)))
         on-keydown (fn [^js e]
                      (when-not (typing-in-input? e)
                        (sfx/unlock!)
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
         on-pointerdown (fn [] (sfx/unlock!))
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
                        (tick-map-toast! state dt)
                        (if (= (.-level state) "story")
                          (let [^js st (.-story state)]
                            (when-not (.-story-paused state)
                              (story/update-story! st keys-held vw dt up-pressed down-pressed)
                              (when (.-won st)
                                (record-story-completion! state (or (.-chapter st) 1))))
                            (sync-hud!)
                            (story/render-story! ctx st vw t draw-monster!))
                          (do
                            (if (or (> (.-exploded state) 0) (> (.-sleeping state) 0) (> (or (.-crushed state) 0) 0))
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
                            (update-dumpsters! (.-dumpsters state) dt)
                            (update-allies! state dt)
                            (update-people! state people dt)
                            (update-police! state dt)
                            (update-boss! state dt)
                            (update-minions! state dt)
                            (update-news! state dt)
                            (when (<= (or (.-restart-grace state) 0) 0)
                              (cond
                                down-pressed
                                (do
                                  (set! (.-level state) (next-level (.-level state)))
                                  (set! (.-suppress-crouch keys-held) true)
                                  (sfx/play-switch!)
                                  (reset-game!))

                                up-pressed
                                (reset-game!))))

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
                                (spawn-dust! state (.-x state) ground-y 6)
                                (sfx/play-car-exit! 1.0))
                              (when down-pressed
                                (if-let [^js bin (when (some? (.-carrying state))
                                                   (nearest-empty-dumpster (.-dumpsters state)
                                                                           (.-x state)
                                                                           (.-on-ground state)))]
                                  ;; Stuff the carried citizen or police officer into the big dumpster!
                                  (let [^js carried (.-carrying state)]
                                    (set! (.-carrying state) nil)
                                    (put-in-dumpster! state bin carried)
                                    (set! (.-crouch state) false)
                                    (set! (.-suppress-crouch keys-held) true)
                                    (set! (.-action-cooldown state) 0.25))
                                  (if-let [^js o (when-not (.-has-rifle state)
                                                   (nearest-stealable-officer (.-officers state)
                                                                              (.-x state)
                                                                              (.-on-ground state)))]
                                    (do
                                      (set! (.-has-rifle o) false)
                                      (set! (.-has-rifle state) true)
                                      (set! (.-rifle-timer state) 0.9)
                                      (spawn-sleep-sparks! state (.-x o) (- ground-y 8))
                                      (sfx/play-rifle-steal! 1.0)
                                      (push-news! state "UUTISET" "Kääk! Hirviö nappasi poliisin nukutuskiväärin!" false))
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
                                      (spawn-dust! state (.-x car) (+ ground-y 22) 6)
                                      (sfx/play-car-enter! 1.0)
                                      (push-news! state "UUTISET"
                                                  (str "Hurja takaa-ajo! Hirviö kaappasi " (level-vehicle-acc (.-level state)) "!")
                                                  false))))))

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

                                ;; Up-arrow action: throw carried person/officer, switch to nearby monster, lift from dumpster, grab nearby, or jump
                                (let [^js carried      (.-carrying state)
                                      ^js switch-ally  (when-not carried
                                                         (nearest-switchable-ally (.-allies state) (.-x state) (.-y state)))
                                      ^js occupied-bin (when (and (not carried) (not switch-ally))
                                                         (nearest-occupied-dumpster (.-dumpsters state) (.-x state) (.-y state)))
                                      ^js target       (when (and (not carried) (not switch-ally) (not occupied-bin))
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
                                      (set! (.-action-cooldown state) 0.25)
                                      (set! (.-stat-throws state) (inc (or (.-stat-throws state) 0)))
                                      (sfx/play-throw! 1.0))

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
                                      (set! (.-crouch switch-ally) false)
                                      (set! (.-crouch-timer switch-ally) 0)
                                      (set! (.-tumble-timer switch-ally) 0)
                                      (set! (.-patrol-lo switch-ally) (max (+ min-x 24) (- old-x 240)))
                                      (set! (.-patrol-hi switch-ally) (min (- max-x 24) (+ old-x 240)))
                                      (set! (.-pause-timer switch-ally) 0.45)
                                      (set! (.-grab-cd switch-ally) 2.2)
                                      (spawn-switch-sparks! state new-x (- new-y 16))
                                      (spawn-switch-sparks! state old-x (- old-y 16))
                                      (sfx/play-switch!))

                                    ;; Lift trapped citizen or police officer back out of a big dumpster
                                    (and up-pressed occupied-bin)
                                    (lift-from-dumpster! state occupied-bin)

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
                                      (set! (.-action-cooldown state) 0.25)
                                      (sfx/play-grab! 1.0))

                                    ;; Normal jump when hands are free and nobody is within grab/switch/dumpster range
                                    (and (.-on-ground state)
                                         (not carried)
                                         (not switch-ally)
                                         (not occupied-bin)
                                         (not target)
                                         (<= (.-action-cooldown state) 0)
                                         (or up-pressed (.-up keys-held)))
                                    (do
                                      (set! (.-vy state) jump-velocity)
                                      (set! (.-on-ground state) false)
                                      (set! (.-crouch state) false)
                                      (spawn-dust! state (.-x state) ground-y 5)
                                      (sfx/play-jump! 1.0 (= (.-monster state) "slime")))))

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
                                        (sfx/play-dart-shot! 1.0)
                                        (set! (.-rifle-timer state) zombie-fire-cooldown))
                                      (set! (.-rifle-timer state) rem))))))

                            ;; Update dumpsters, ally monsters, pedestrians, police, tranquilizer darts & world boss
                            (update-dumpsters! (.-dumpsters state) dt)
                            (update-allies! state dt)
                            (update-people! state people dt)
                            (update-police! state dt)
                            (update-boss! state dt)
                            (update-minions! state dt)
                            (update-news! state dt)))

                        (sync-hud!)

                        ;; Smooth horizontal camera tracking the active monster (or manual pan in spectator mode)
                        (let [cur-people        (.-people state)
                              cur-officers      (.-officers state)
                              cur-allies        (.-allies state)
                              cur-cars          (.-police-cars state)
                              cur-dumpsters     (.-dumpsters state)
                              ^js driven        (.-driving state)
                              sleeping?         (> (.-sleeping state) 0)
                              exploded?         (> (.-exploded state) 0)
                              crushed?          (> (or (.-crushed state) 0) 0)
                              spectating?       (or sleeping? exploded? crushed?)
                              look-ahead        (if driven 52 26)
                              desired-cam       (-> (- (+ (.-x state) (* (.-facing state) look-ahead)) (* vw 0.5))
                                                    (max 0)
                                                    (min (max 0 (- world-width vw))))
                              cam-x             (if spectating?
                                                  (-> (.-cam-x state) (max 0) (min (max 0 (- world-width vw))))
                                                  (+ (.-cam-x state) (* (- desired-cam (.-cam-x state)) (min 1 (* 6 dt)))))
                              switch-ally       (when (and (not spectating?) (not driven) (not (.-carrying state)))
                                                  (nearest-switchable-ally cur-allies (.-x state) (.-y state)))
                              lift-dumpster     (when (and (not spectating?) (not driven) (not (.-carrying state)) (not switch-ally))
                                                  (nearest-occupied-dumpster cur-dumpsters (.-x state) (.-y state)))
                              grabbable         (when (and (not spectating?) (not driven) (not (.-carrying state)) (not switch-ally) (not lift-dumpster))
                                                  (nearest-grabbable cur-people cur-officers (.-x state) (.-y state)))
                              put-dumpster      (when (and (not spectating?) (not driven) (some? (.-carrying state)))
                                                  (nearest-empty-dumpster cur-dumpsters (.-x state) (.-on-ground state)))
                              stealable-officer (when (and (not spectating?) (not driven) (not put-dumpster) (not (.-has-rifle state)))
                                                  (nearest-stealable-officer cur-officers (.-x state) (.-on-ground state)))
                              enterable-car     (when (and (not spectating?) (not driven) (not put-dumpster) (not stealable-officer))
                                                  (nearest-enterable-car state cur-cars (.-x state) (.-on-ground state)))]
                          (set! (.-cam-x state) cam-x)
                          ;; Render scene (City, Winter, or Piirustus drawing world!)
                          (set! (.-imageSmoothingEnabled ctx) false)
                          (let [lvl      (.-level state)
                                winter?  (= lvl "winter")
                                drawing? (= lvl "drawing")
                                desert?  (= lvl "desert")
                                act-ctx  (if drawing? actor-ctx ctx)
                                shk      (or (.-shake-timer state) 0)
                                shk-x    (if (> shk 0) (js/Math.round (* (js/Math.sin (* t 68)) (min 3 (* shk 11)))) 0)
                                shk-y    (if (> shk 0) (js/Math.round (* (js/Math.cos (* t 75)) (min 2 (* shk 9)))) 0)]
                            (.save ctx)
                            (when (or (not (zero? shk-x)) (not (zero? shk-y)))
                              (.translate ctx shk-x shk-y))
                            (cond
                              winter?
                              (do
                                (draw-winter-sky! ctx vw t stars)
                                (draw-winter-mountains! ctx vw cam-x winter-mountains)
                                (draw-winter-scenery! ctx cam-x vw t winter-scenery)
                                (draw-winter-street! ctx vw cam-x)
                                (draw-winter-props! ctx vw cam-x winter-props)
                                ;; Big fluffy snowpiles in place of city dumpsters
                                (dotimes [i (.-length cur-dumpsters)]
                                  (let [^js bin (aget cur-dumpsters i)]
                                    (draw-snowpile! ctx bin cam-x vw t))))

                              drawing?
                              (do
                                (draw-drawing-paper! ctx vw)
                                (draw-drawing-doodles! ctx vw cam-x t drawing-doodles)
                                (draw-drawing-street! ctx vw cam-x drawing-doodles)
                                ;; Hand-drawn wobbly square boxes (neliöt) in place of dumpsters/snowpiles
                                (dotimes [i (.-length cur-dumpsters)]
                                  (let [^js bin (aget cur-dumpsters i)]
                                    (draw-sketch-box! ctx bin cam-x vw t)))
                                ;; Prepare offscreen actor layer for sketchy ink outline + colored-pencil texture
                                (.clearRect actor-ctx 0 0 vw virtual-height)
                                (set! (.-imageSmoothingEnabled actor-ctx) false))

                              desert?
                              (do
                                (draw-desert-sky! ctx vw t clouds)
                                (draw-desert-dunes! ctx vw cam-x desert-dunes)
                                (draw-desert-scenery! ctx cam-x vw t desert-scenery)
                                (draw-desert-street! ctx vw cam-x)
                                ;; Big golden desert sandpiles in place of dumpsters/snowpiles/squares
                                (dotimes [i (.-length cur-dumpsters)]
                                  (let [^js bin (aget cur-dumpsters i)]
                                    (draw-sandpile! ctx bin cam-x vw t))))

                              :else
                              (do
                                (draw-sky! ctx vw t stars clouds)
                                (draw-distant-skyline! ctx vw cam-x skyline)
                                (doseq [b buildings]
                                  (draw-building! ctx cam-x vw b))
                                (draw-street! ctx vw cam-x)
                                (draw-props! ctx vw cam-x props)
                                ;; Large wheeled steel dumpsters along the sidewalk
                                (dotimes [i (.-length cur-dumpsters)]
                                  (let [^js bin (aget cur-dumpsters i)]
                                    (draw-dumpster! ctx bin cam-x vw t false false)))))
                            ;; Citizens on sidewalk (hidden when carried or inside a dumpster/snowpile/square/sandpile)
                            (dotimes [i (.-length cur-people)]
                              (let [^js p  (aget cur-people i)
                                    pst    (.-state p)]
                                (when (and (not= pst "carried") (not= pst "binned"))
                                  (draw-person! act-ctx p cam-x vw t (identical? p grabbable) winter? desert?))))
                            ;; Police officers on sidewalk (hidden when carried, driving, or inside a container)
                            (dotimes [i (.-length cur-officers)]
                              (let [^js o (aget cur-officers i)
                                    ost   (.-state o)]
                                (when (and (not= ost "carried") (not= ost "driving") (not= ost "binned"))
                                  (draw-officer! act-ctx o cam-x vw t
                                                 (identical? o grabbable)
                                                 (identical? o stealable-officer)
                                                 winter?
                                                 desert?))))
                            ;; Ally monsters roaming the street (wearing Santa hats in Winter!)
                            (dotimes [i (.-length cur-allies)]
                              (let [^js a (aget cur-allies i)
                                    ax    (- (.-x a) cam-x)
                                    ay    (.-y a)]
                                (when (and (nil? (.-driving a)) (> ax -40) (< ax (+ vw 40)))
                                  (if (> (or (.-sleep-timer a) 0) 0)
                                    (draw-sleeping-monster! act-ctx (.-monster a) ax ay (.-facing a) t winter? (boolean (.-boss-stunned a)))
                                    (let [holding-rifle? (and (.-has-rifle a) (nil? (.-carrying a)))]
                                      (draw-monster! act-ctx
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
                                                      :tumble?       (> (or (.-tumble-timer a) 0) 0)
                                                      :winter?       winter?})
                                      (when-let [^js ac (.-carrying a)]
                                        (if (= (.-kind ac) "officer")
                                          (draw-officer! act-ctx ac cam-x vw t false false winter? desert?)
                                          (draw-person! act-ctx ac cam-x vw t false winter? desert?)))
                                      (when (identical? a switch-ally)
                                        (draw-switch-hint! act-ctx ax (- ay (cond
                                                                              (and (= (.-monster a) "slime") (.-crouch a)) 18
                                                                              (= (.-monster a) "slime")                    28
                                                                              (.-crouch a)                                 28
                                                                              :else                                        40)) t)))))))
                            ;; Active player monster (hidden when inside vehicle or handed off to allies in spectator mode)
                            (when (and (not driven) (not spectating?))
                              (let [holding-rifle? (and (.-has-rifle state) (nil? (.-carrying state)))]
                                (draw-monster! act-ctx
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
                                                :tumble?       (> (or (.-tumble-timer state) 0) 0)
                                                :winter?       winter?})))
                            ;; Carried person or officer drawn on top of active monster's raised hands
                            (when-let [^js carried (.-carrying state)]
                              (if (= (.-kind carried) "officer")
                                (draw-officer! act-ctx carried cam-x vw t false false winter? desert?)
                                (draw-person! act-ctx carried cam-x vw t false winter? desert?)))
                            ;; Tranquilizer darts (drawn on act-ctx so they also get crisp dark ink outlines on paper!)
                            (draw-darts! act-ctx (.-darts state) cam-x vw)
                            ;; Composite sketched actors onto drawing paper with hand-drawn ink outlines & colored-pencil hatch!
                            (when drawing?
                              (let [boil (mod (js/Math.floor (* t 4.5)) 2)
                                    bdx  (if (zero? boil) -1 1)
                                    bdy  (if (zero? boil) -1 1)]
                                ;; 1. Build dark-graphite ink silhouette of all actors
                                (.clearRect ink-ctx 0 0 vw virtual-height)
                                (set! (.-globalCompositeOperation ink-ctx) "source-over")
                                (.drawImage ink-ctx actor-canvas 0 0)
                                (set! (.-globalCompositeOperation ink-ctx) "source-in")
                                (set! (.-fillStyle ink-ctx) "#222736")
                                (.fillRect ink-ctx 0 0 vw virtual-height)
                                (set! (.-globalCompositeOperation ink-ctx) "source-over")
                                ;; 2. Apply subtle diagonal colored-pencil / paper-grain hatching inside actors
                                (when sketch-pat
                                  (.save actor-ctx)
                                  (set! (.-globalCompositeOperation actor-ctx) "source-atop")
                                  (.translate actor-ctx boil boil)
                                  (set! (.-fillStyle actor-ctx) sketch-pat)
                                  (.fillRect actor-ctx (- boil) (- boil) (+ vw 2) (+ virtual-height 2))
                                  (.restore actor-ctx))
                                ;; 3. Stamp hand-drawn dark-graphite ink outline + loose double-stroke boil onto main canvas
                                (.save ctx)
                                (set! (.-globalAlpha ctx) 0.84)
                                (.drawImage ctx ink-canvas -1 0)
                                (.drawImage ctx ink-canvas 1 0)
                                (.drawImage ctx ink-canvas 0 -1)
                                (.drawImage ctx ink-canvas 0 1)
                                (set! (.-globalAlpha ctx) 0.34)
                                (.drawImage ctx ink-canvas bdx bdy)
                                (set! (.-globalAlpha ctx) 1.0)
                                (.drawImage ctx actor-canvas 0 0)
                                (.restore ctx)))
                            ;; Foreground dumpster/snowpile/square prompts (drawn above monsters so ↓ / ↑ are always readable)
                            (when put-dumpster
                              (draw-dumpster-hint! ctx put-dumpster cam-x vw t true false))
                            (when lift-dumpster
                              (draw-dumpster-hint! ctx lift-dumpster cam-x vw t false true))
                            ;; Mini-boss minions & giant world boss towering over the street!
                            (draw-minions! ctx (.-minions state) cam-x vw t)
                            (draw-boss! ctx (.-boss state) cam-x vw t)
                            ;; Particles
                            (update-and-draw-particles! ctx state cam-x dt)
                            ;; Police cars (City), Police sleighs (Winter), or Sketchy drawn cars (Piirustus) on foreground lane
                            (dotimes [i (.-length cur-cars)]
                              (let [^js car (aget cur-cars i)]
                                (cond
                                  winter?
                                  (draw-police-sleigh! ctx car cam-x vw t
                                                       (car-driver-monster state car)
                                                       (identical? car enterable-car))

                                  drawing?
                                  (draw-sketch-car! ctx car cam-x vw t
                                                    (car-driver-monster state car)
                                                    (identical? car enterable-car))

                                  desert?
                                  (draw-police-camel! ctx car cam-x vw t
                                                      (car-driver-monster state car)
                                                      (identical? car enterable-car))

                                  :else
                                  (draw-police-car! ctx car cam-x vw t
                                                    (car-driver-monster state car)
                                                    (identical? car enterable-car)))))
                            ;; Gentle drifting snowflakes over the winter level
                            (when winter?
                              (draw-snowflakes! ctx vw cam-x t snowflakes))
                            (.restore ctx)
                            ;; Off-screen directional arrow when an active boss is outside viewport
                            (draw-boss-offscreen-hint! ctx (.-boss state) cam-x vw t)))))
                        (set! (.-raf state) (js/requestAnimationFrame frame))))]
     (set! (.-className canvas) "block h-full w-full")
     (set! (.. canvas -style -imageRendering) "pixelated")
     (.appendChild container canvas)
     (resize!)
     (set! (.-cam-x state) (-> (- (.-x state) (* (.-vw state) 0.5))
                               (max 0)
                               (min (max 0 (- world-width (.-vw state))))))
     (reset! active-keys-held keys-held)
     (reset! active-level-switcher
             (fn [level-id]
               (when (or (not= level-id "story")
                         (>= (count (or (.-map-pieces state) #{})) 4))
                 (set! (.-level state) (if (valid-levels level-id) level-id "city"))
                 (set! (.-suppress-crouch keys-held) false)
                 (sfx/play-switch!)
                 (reset-game!))))
     (reset! active-boss-spawner
             (fn []
               (spawn-boss! state)
               (sync-hud!)))
     (reset! active-boss-summoner
             (fn []
               (when-let [^js b (.-boss state)]
                 (set! (.-y b) ground-y)
                 (set! (.-vy b) 0)
                 (start-boss-summon! state b))))
     (reset! active-story-resetter
             (fn [chapter]
               (story/restart-chapter! (.-story state) chapter)
               (sync-hud!)))
     (reset! active-story-advancer
             (fn []
               (story/advance-chapter! (.-story state))
               (sync-hud!)))
     (reset! active-story-chapter-selector
             (fn [chapter]
               (let [ch (case chapter 12 12 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 1)]
                 (when (and (>= (count (or (.-map-pieces state) #{})) 4)
                            (story-chapter-unlocked? (or (.-story-completed state) #{}) ch (or (.-teleporter-pieces state) #{})))
                   (set! (.-level state) "story")
                   (set! (.-suppress-crouch keys-held) false)
                   (set! (.-story-paused state) false)
                   (set! (.-map-toast state) nil)
                   (set! (.-teleporter-toast state) nil)
                   (set! (.-story state) (story/create-story-state ch))
                   (sfx/play-switch!)
                   (sync-hud!)))))
     (reset! active-story-pauser
             (fn [paused?]
               (set! (.-story-paused state) (boolean paused?))))
     (reset! active-boss-defeater
             (fn []
               (when-let [^js b (.-boss state)]
                 (hit-boss! state b 99 (.-x b) (- (.-y b) 20))
                 (sync-hud!))))
     (reset! active-boss-leaver
             (fn []
               (when-let [^js b (.-boss state)]
                 (set! (.-state b) "leave")
                 (set! (.-aim-x b) nil)
                 (set! (.-x b) -200)
                 (update-boss! state 0.05)
                 (sync-hud!))))
     (reset! active-story-mover
             (fn [nx]
               (when-let [^js st (.-story state)]
                 (set! (.-x st) (max 42 (min 1826 nx)))
                 (set! (.-caught st) false)
                 (set! (.-won st) false)
                 (set! (.-cam-x st) (-> (- (.-x st) (* (.-vw state) 0.42))
                                        (max 0)
                                        (min (max 0 (- story/story-width (.-vw state))))))
                 (sync-hud!))))
     (reset! active-map-resetter
             (fn []
               (set! (.-map-pieces state) #{})
               (set! (.-map-toast state) nil)
               (save-map-pieces! #{})
               (sync-hud!)))
     (.addEventListener js/window "resize" resize!)
     (.addEventListener js/window "keydown" on-keydown)
     (.addEventListener js/window "keyup" on-keyup)
     (.addEventListener js/window "blur" on-blur)
     (.addEventListener js/window "pointerdown" on-pointerdown)
     (set! (.-raf state) (js/requestAnimationFrame frame))
     (fn stop! []
       (when (identical? @active-keys-held keys-held)
         (reset! active-keys-held nil))
       (reset! active-level-switcher nil)
       (reset! active-boss-spawner nil)
       (reset! active-boss-summoner nil)
       (reset! active-story-resetter nil)
       (reset! active-story-advancer nil)
       (reset! active-story-chapter-selector nil)
       (reset! active-story-pauser nil)
       (reset! active-boss-defeater nil)
       (reset! active-boss-leaver nil)
       (reset! active-story-mover nil)
       (reset! active-map-resetter nil)
       (js/cancelAnimationFrame (.-raf state))
       (sfx/stop-music!)
       (.removeEventListener js/window "resize" resize!)
       (.removeEventListener js/window "keydown" on-keydown)
       (.removeEventListener js/window "keyup" on-keyup)
       (.removeEventListener js/window "blur" on-blur)
       (.removeEventListener js/window "pointerdown" on-pointerdown)
       (.remove canvas)))))
