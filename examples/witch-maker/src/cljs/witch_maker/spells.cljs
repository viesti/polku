(ns witch-maker.spells
  "Drawn, animated spells for the powers used in the forest. Each power maps to a
  spell kind (a flying bolt, a jet of flame, a wall, rain, a lightning strike...)
  drawn in the power's own colours."
  (:require [uix.core :refer [$ defui]]
            [witch-maker.pet-art :refer [pet-figure]]))

;; --- Where things are on the stage -------------------------------------------
;; Horizontal positions are % of the stage width, vertical ones CSS lengths from
;; the bottom. They match where the adventure draws the wizard, pet and enemy.

(def staff     {:x 21 :y "calc(18% + 165px)"})
(def pet-spot  {:x 8  :y "calc(18% + 40px)"})
(def wizard-at {:x 17 :y "calc(18% + 110px)"})
(def target    {:x 76 :y "calc(20% + 64px)"})

(defn- sty
  "A style object; string keys such as \"--from\" become CSS custom properties."
  [m]
  (clj->js m))

(defn- pct [x] (str x "%"))

;; --- Colours -------------------------------------------------------------------

(def palettes
  ;; light, main, dark
  {:fire      ["#fde047" "#f97316" "#dc2626"]
   :lava      ["#fdba74" "#ea580c" "#7c2d12"]
   :ice       ["#ffffff" "#bae6fd" "#38bdf8"]
   :water     ["#e0f2fe" "#60a5fa" "#1d4ed8"]
   :light     ["#ffffff" "#fef08a" "#facc15"]
   :earth     ["#d6d3d1" "#a16207" "#57534e"]
   :crystal   ["#f5f3ff" "#a5f3fc" "#8b5cf6"]
   :air       ["#ffffff" "#e2e8f0" "#94a3b8"]
   :darkness  ["#e9d5ff" "#a855f7" "#3b0764"]
   :lightning ["#ffffff" "#c7d2fe" "#818cf8"]
   :nature    ["#bbf7d0" "#4ade80" "#15803d"]
   :web       ["#ffffff" "#e5e7eb" "#9ca3af"]
   :poison    ["#d9f99d" "#84cc16" "#3f6212"]
   :pink      ["#ffffff" "#f9a8d4" "#c084fc"]
   :sound     ["#ffffff" "#ddd6fe" "#a78bfa"]})

;; --- Spell kinds -----------------------------------------------------------------

(defui bolt
  "A glowing projectile flying from `from` to the enemy. :shard makes it a spike."
  [{:keys [colors from shape]}]
  (let [[light main dark] colors
        shard? (= shape :shard)]
    ($ :div {:style (sty {:position "absolute" :bottom (:y from) :left (pct (:x from))
                          "--from" (pct (:x from)) "--to" (pct (:x target))
                          :animation "bolt-fly 0.7s ease-in forwards"})}
       ;; trail
       ($ :div {:style (sty {:position "absolute" :right "50%" :top "50%" :width "120px" :height (if shard? "6px" "14px")
                             :transform "translateY(-50%)" :borderRadius "999px"
                             :background (str "linear-gradient(90deg, transparent, " main ")") :filter "blur(3px)"})})
       ($ :div {:style (sty (merge {:position "relative" :background (str "radial-gradient(circle at 35% 35%, " light ", " main " 55%, " dark ")")
                                    :boxShadow (str "0 0 24px 8px " main)}
                                   (if shard?
                                     {:width "64px" :height "18px" :clipPath "polygon(0 50%, 25% 0, 100% 50%, 25% 100%)" :boxShadow "none"
                                      :filter (str "drop-shadow(0 0 8px " main ")")}
                                     {:width "40px" :height "40px" :borderRadius "999px"})))}))))

(defui beam
  "A jet of flame, frost, wind or light streaming from `from` to the enemy."
  [{:keys [colors from style]}]
  (let [[light main dark] colors
        width (- (:x target) (:x from))
        thin? (= style :thin)
        streaks? (= style :streaks)]
    ($ :div {:style (sty {:position "absolute" :bottom (:y from) :left (pct (:x from)) :width (pct width)
                          :height (if thin? "18px" "70px") :transformOrigin "left center"
                          :animation "beam-grow 0.9s ease-out forwards"})}
       (if streaks?
         (for [i (range 6)]
           ($ :div {:key i
                    :style (sty {:position "absolute" :left (str (* i 6) "%") :right "0" :top (str (+ 10 (* i 14)) "%")
                                 :height "3px" :borderRadius "999px" :opacity 0.8
                                 :background (str "linear-gradient(90deg, transparent, " light ", " main ", transparent)")})}))
         ($ :<>
            ($ :div {:style (sty {:position "absolute" :inset "0"
                                  :clipPath (if thin? "none" "polygon(0 42%, 100% 0, 100% 100%, 0 58%)")
                                  :borderRadius (when thin? "999px")
                                  :background (str "linear-gradient(90deg, " light ", " main " 45%, " dark " 85%, transparent)")
                                  :filter "blur(2px)" :boxShadow (when thin? (str "0 0 20px 6px " main))})})
            (when-not thin?
              ;; flickering tongues inside the jet
              (for [i (range 5)]
                ($ :div {:key i
                         :style (sty {:position "absolute" :left (str (+ 15 (* i 16)) "%") :top (str (- 50 (* i 6)) "%")
                                      :width (str (+ 30 (* i 12)) "px") :height (str (+ 16 (* i 8)) "px")
                                      :borderRadius "50%" :background light :opacity 0.7 :filter "blur(4px)"
                                      :animation (str "flicker 0.15s " (* i 0.03) "s infinite")})}))))))))

(defui wall
  "A wall rising in front of the wizard: :flame, :stone, :ice or :wind."
  [{:keys [colors material]}]
  (let [[light main dark] colors]
    ($ :div {:style (sty {:position "absolute" :left "29%" :bottom "18%" :width "56px" :height "230px"
                          :transformOrigin "bottom center" :animation "wall-rise 1.1s ease-out forwards"
                          :borderRadius (case material :flame "40% 40% 8px 8px" :ice "6px" :wind "30px" "4px")
                          :boxShadow (str "0 0 24px " main)
                          :opacity (if (= material :wind) 0.75 1)
                          :background
                          (case material
                            :flame (str "linear-gradient(0deg, " dark ", " main " 45%, " light " 85%, transparent)")
                            :stone (str "repeating-linear-gradient(0deg, " main " 0 26px, " dark " 26px 30px), " main)
                            :ice   (str "linear-gradient(90deg, " light "cc, " main "aa 40%, " dark "cc)")
                            :wind  (str "repeating-linear-gradient(170deg, transparent 0 10px, " light " 10px 13px)")
                            main)})}
       (when (= material :flame)
         (for [i (range 3)]
           ($ :div {:key i
                    :style (sty {:position "absolute" :bottom "100%" :left (str (* i 30) "%") :width "22px" :height "40px"
                                 :borderRadius "50% 50% 20% 20%" :background main :filter "blur(2px)"
                                 :animation (str "flicker 0.2s " (* i 0.05) "s infinite")})}))))))

(defui rain
  "Snow, stars, embers, rocks or drops falling on the enemy."
  [{:keys [colors particle dense?]}]
  (let [[light main dark] colors
        n (if dense? 22 14)]
    ($ :div {:style (sty {:position "absolute" :left (pct (- (:x target) 9)) :width "18%" :bottom (:y target) :height "0"})}
       (for [i (range n)]
         (let [x     (mod (* i 37) 100)
               delay (* 0.04 (mod (* i 7) n))
               size  (case particle :rock (+ 14 (mod (* i 5) 12)) :star 14 :drop 6 (+ 6 (mod i 5)))]
           ($ :div {:key i
                    :style (sty (merge {:position "absolute" :left (str x "%") :bottom (str (- (mod (* i 13) 60) 30) "px")
                                        :width (str size "px") :height (str (if (= particle :drop) 16 size) "px")
                                        :opacity 0
                                        :animation (str "fall 0.8s " delay "s ease-in forwards")}
                                       (case particle
                                         :star {:background light :boxShadow (str "0 0 10px 3px " main)
                                                :clipPath "polygon(50% 0, 62% 38%, 100% 50%, 62% 62%, 50% 100%, 38% 62%, 0 50%, 38% 38%)"}
                                         :rock {:background (str "linear-gradient(135deg, " light ", " main " 50%, " dark ")")
                                                :clipPath "polygon(20% 0, 80% 10%, 100% 60%, 70% 100%, 10% 90%, 0 40%)"}
                                         :ember {:background main :borderRadius "999px" :boxShadow (str "0 0 10px 4px " light)}
                                         :drop {:background main :borderRadius "50% 50% 50% 50% / 60% 60% 40% 40%"}
                                         {:background light :borderRadius "999px" :boxShadow (str "0 0 6px 2px " main)})))}))))))

(defn- zigzag
  "Points of a jagged line from (x1,y1) to (x2,y2) in a 100x100 box."
  [x1 y1 x2 y2 steps seed]
  (let [pts (for [i (range (inc steps))
                  :let [t (/ i steps)
                        j (if (or (zero? i) (= i steps)) 0 (- (mod (* (+ i seed) 37) 14) 7))]]
              [(+ x1 (* t (- x2 x1)) (if (= x1 x2) j 0))
               (+ y1 (* t (- y2 y1)) (if (= x1 x2) 0 j))])]
    (apply str (interpose " " (map (fn [[x y]] (str x "," y)) pts)))))

(defui strike
  "Lightning, or a sword of light, hitting the enemy from the sky."
  [{:keys [colors count blade?]}]
  (let [[light main _] colors]
    ($ :<>
       ($ :div {:style (sty {:position "absolute" :inset "0" :background light :opacity 0
                             :animation "screen-flash 0.5s ease-out"})})
       (for [i (range (or count 1))]
         ($ :svg {:key i :viewBox "0 0 100 100" :preserveAspectRatio "none"
                  :style (sty {:position "absolute" :left (pct (+ (- (:x target) 6) (* i 4) (if (pos? i) -6 0)))
                               :width "12%" :top "0" :bottom (:y target) :overflow "visible"
                               :filter (str "drop-shadow(0 0 10px " main ") drop-shadow(0 0 4px " light ")")
                               :opacity 0
                               :animation (str "strike 0.8s " (* i 0.15) "s forwards")})}
            (if blade?
              ($ :polygon {:points "44,0 56,0 56,85 50,100 44,85" :fill light :stroke main :strokeWidth 1.5})
              ($ :polyline {:points (zigzag 50 0 50 100 8 i) :fill "none" :stroke light :strokeWidth 3
                            :vectorEffect "non-scaling-stroke"})))))))

(defui chain
  "A crackling chain of sparks from the wizard to the enemy."
  [{:keys [colors from]}]
  (let [[light main _] colors]
    ($ :svg {:viewBox "0 0 100 100" :preserveAspectRatio "none"
             :style (sty {:position "absolute" :left (pct (:x from)) :width (pct (- (:x target) (:x from)))
                          :bottom (:y target) :height "80px" :overflow "visible" :opacity 0
                          :filter (str "drop-shadow(0 0 8px " main ")")
                          :animation "strike 0.8s forwards"})}
       (for [i (range 2)]
         ($ :polyline {:key i :points (zigzag 0 (if (zero? i) 10 30) 100 50 12 (* 3 i)) :fill "none"
                       :stroke (if (zero? i) light main) :strokeWidth (if (zero? i) 3 2) :vectorEffect "non-scaling-stroke"})))))

(defui wave
  "A wave rolling along the ground to the enemy."
  [{:keys [colors]}]
  (let [[light main dark] colors]
    ($ :svg {:viewBox "0 0 200 120"
             :style (sty {:position "absolute" :bottom "18%" :height "170px" :width "260px"
                          "--from" (pct (:x wizard-at)) "--to" (pct (:x target))
                          :animation "wave-move 1s ease-in-out forwards"})}
       ($ :path {:d "M0 120 L0 70 Q30 40 60 60 Q80 10 130 20 Q170 30 160 60 Q150 40 130 50 Q150 80 200 90 L200 120 Z"
                 :fill main :opacity 0.9})
       ($ :path {:d "M0 120 L0 90 Q50 70 100 90 Q150 110 200 100 L200 120 Z" :fill dark :opacity 0.9})
       ($ :path {:d "M60 60 Q80 10 130 20 Q170 30 160 60" :stroke light :strokeWidth 5 :fill "none" :strokeLinecap "round"}))))

(defui vortex
  "A whirl spinning around the enemy: wind, water or a dark portal."
  [{:keys [colors big?]}]
  (let [[light main dark] colors
        size (if big? "260px" "190px")]
    ($ :svg {:viewBox "-50 -50 100 100"
             :style (sty {:position "absolute" :left (pct (:x target)) :bottom (:y target) :width size :height size
                          :animation "spin-fade 1.1s ease-in-out forwards"})}
       ($ :circle {:r 46 :fill dark :opacity 0.25})
       (for [i (range 4)]
         ($ :path {:key i :transform (str "rotate(" (* i 90) ")")
                   :d "M0 0 Q20 -10 22 -30 Q24 -44 40 -40"
                   :stroke (if (even? i) light main) :strokeWidth 4 :fill "none" :strokeLinecap "round" :opacity 0.9}))
       ($ :circle {:r 8 :fill light :opacity 0.8}))))

(defui spike
  "Something bursting up from the ground under the enemy: rock, crystal or thorns."
  [{:keys [colors material]}]
  (let [[light main dark] colors]
    ($ :svg {:viewBox "0 0 100 120"
             :style (sty {:position "absolute" :left (pct (:x target)) :bottom "18%" :width "170px" :height "220px"
                          :transformOrigin "bottom center" :animation "spike-rise 1.1s ease-out forwards"
                          :filter (str "drop-shadow(0 0 10px " main ")")})}
       (case material
         :thorns ($ :<>
                    ($ :path {:d "M10 120 Q20 60 40 50 Q30 80 50 40 Q55 80 62 46 Q70 80 90 52 Q84 90 92 120 Z" :fill dark})
                    (for [[i [x y r]] (map-indexed vector [[30 70 -40] [50 50 0] [70 66 35] [40 92 -60] [62 90 60]])]
                      ($ :path {:key i :d "M-4 0 L0 -14 L4 0 Z" :fill light
                                :transform (str "translate(" x " " y ") rotate(" r ")")}))
                    ($ :circle {:cx 45 :cy 75 :r 5 :fill "#f472b6"})
                    ($ :circle {:cx 68 :cy 85 :r 4 :fill "#f472b6"}))
         :crystal ($ :<>
                     ($ :polygon {:points "50,0 64,40 58,120 42,120 36,40" :fill main :stroke light :strokeWidth 2})
                     ($ :polygon {:points "24,40 34,70 30,120 18,120 14,70" :fill dark :stroke light :strokeWidth 1.5})
                     ($ :polygon {:points "78,34 88,66 84,120 70,120 68,66" :fill dark :stroke light :strokeWidth 1.5}))
         ($ :<>
            ($ :polygon {:points "50,0 72,60 86,120 14,120 30,58" :fill main})
            ($ :polygon {:points "50,0 72,60 60,120 50,64" :fill dark :opacity 0.6})
            ($ :polygon {:points "50,0 58,22 50,30 44,20" :fill light}))))))

(defui quake
  "Cracks and dust under the enemy; the scene itself shakes."
  [{:keys [colors]}]
  (let [[light main dark] colors]
    ($ :svg {:viewBox "0 0 200 60"
             :style (sty {:position "absolute" :left (pct (- (:x target) 30)) :width "40%" :bottom "12%" :height "90px"
                          :animation "fade-late 1.2s forwards"})}
       ($ :polyline {:points "0,40 30,34 45,44 70,30 90,42 120,28 140,40 170,32 200,38" :stroke dark :strokeWidth 5 :fill "none"})
       (for [i (range 8)]
         ($ :circle {:key i :cx (+ 20 (* i 23)) :cy (- 30 (mod (* i 11) 20)) :r (+ 6 (mod (* i 3) 8))
                     :fill (if (even? i) main light) :opacity 0.5
                     :style (sty {:animation (str "rise-up 1s " (* i 0.05) "s forwards")})})))))

(defui shield-burst
  "A glowing bubble flaring around the wizard."
  [{:keys [colors]}]
  (let [[light main dark] colors]
    ($ :div {:style (sty {:position "absolute" :left (pct (:x wizard-at)) :bottom (:y wizard-at)
                          :width "250px" :height "250px" :borderRadius "999px"
                          :border (str "4px solid " light)
                          :background (str "radial-gradient(circle, transparent 50%, " main "55 75%, " dark "88)")
                          :boxShadow (str "0 0 30px " main ", inset 0 0 30px " main)
                          :animation "bubble 1.1s ease-out forwards"})})))

(defui heal
  "Sparkles rising around the wizard, with a soft bubble."
  [{:keys [colors]}]
  (let [[light main _] colors]
    ($ :<>
       ($ shield-burst {:colors colors})
       (for [i (range 12)]
         ($ :div {:key i
                  :style (sty {:position "absolute" :left (pct (+ (- (:x wizard-at) 5) (mod (* i 7) 10)))
                               :bottom (str "calc(18% + " (mod (* i 37) 180) "px)")
                               :width "10px" :height "10px" :background light
                               :clipPath "polygon(50% 0, 62% 38%, 100% 50%, 62% 62%, 50% 100%, 38% 62%, 0 50%, 38% 38%)"
                               :filter (str "drop-shadow(0 0 6px " main ")") :opacity 0
                               :animation (str "rise-up 1s " (* i 0.06) "s ease-out forwards")})})))))

(defui entangle
  "Vines or a spider web wrapping around the enemy."
  [{:keys [colors web?]}]
  (let [[light main dark] colors]
    ($ :svg {:viewBox "-50 -60 100 120"
             :style (sty {:position "absolute" :left (pct (:x target)) :bottom (:y target) :width "180px" :height "220px"
                          :transform "translate(-50%, 50%)" :overflow "visible"
                          :animation "fade-late 1.4s forwards"})}
       (if web?
         ($ :g {:stroke light :strokeWidth 1.5 :fill "none" :opacity 0.9}
            (for [i (range 8)]
              ($ :line {:key i :x1 0 :y1 0 :x2 (* 50 (js/Math.cos (* i 0.785))) :y2 (* 55 (js/Math.sin (* i 0.785)))
                        :pathLength 1 :strokeDasharray 1
                        :style (sty {"--len" "1" :animation "draw-line 0.5s ease-out forwards"})}))
            (for [r [14 26 38 50]]
              ($ :circle {:key r :r r :pathLength 1 :strokeDasharray 1
                          :style (sty {"--len" "1" :animation (str "draw-line 0.6s " (/ r 100) "s ease-out both")})})))
         ($ :g {:fill "none" :strokeLinecap "round"}
            (for [[i d] (map-indexed vector
                                     ["M-40 60 C-60 20 40 10 30 -20 C20 -50 -30 -40 -20 -60"
                                      "M40 60 C60 20 -40 0 -30 -30 C-20 -55 30 -45 20 -60"
                                      "M-10 60 C-30 30 30 30 10 0 C-10 -20 20 -30 0 -50"])]
              ($ :path {:key i :d d :stroke (if (even? i) main dark) :strokeWidth 6 :pathLength 1 :strokeDasharray 1
                        :style (sty {"--len" "1" :animation (str "draw-line 0.6s " (* i 0.1) "s ease-out both")})}))
            (for [[i [x y]] (map-indexed vector [[-30 30] [25 -10] [-15 -35] [20 40] [0 10]])]
              ($ :ellipse {:key (str "leaf" i) :cx x :cy y :rx 7 :ry 4 :fill light
                           :transform (str "rotate(" (* i 40) " " x " " y ")")})))))))

(defui flash
  "A blinding flash with rays from the wizard."
  [{:keys [colors]}]
  (let [[light main _] colors]
    ($ :<>
       ($ :div {:style (sty {:position "absolute" :inset "0" :background light :opacity 0
                             :animation "screen-flash 0.8s ease-out"})})
       ($ :div {:style (sty {:position "absolute" :left (pct (:x staff)) :bottom (:y staff) :width "700px" :height "700px"
                             :background (str "repeating-conic-gradient(" main "aa 0 6deg, transparent 6deg 22deg)")
                             :borderRadius "999px" :maskImage "radial-gradient(circle, black, transparent 70%)"
                             :animation "bubble 0.9s ease-out forwards"})}))))

(defui curse
  "Dark mist and glowing eyes closing around the enemy."
  [{:keys [colors]}]
  (let [[light main dark] colors]
    ($ :div {:style (sty {:position "absolute" :left (pct (:x target)) :bottom (:y target)
                          :width "220px" :height "220px" :borderRadius "999px"
                          :background (str "radial-gradient(circle, " dark "ee 20%, " main "88 50%, transparent 70%)")
                          :animation "bubble 1.3s ease-in-out forwards"})}
       ($ :div {:style (sty {:position "absolute" :left "32%" :top "38%" :width "14px" :height "8px" :borderRadius "50%"
                             :background light :boxShadow (str "0 0 10px " light)})})
       ($ :div {:style (sty {:position "absolute" :right "32%" :top "38%" :width "14px" :height "8px" :borderRadius "50%"
                             :background light :boxShadow (str "0 0 10px " light)})}))))

(defui darken
  "The stars go out: the whole scene darkens, then a burst hits the enemy."
  [{:keys [colors]}]
  ($ :<>
     ($ :div {:style (sty {:position "absolute" :inset "0" :background "#020617" :opacity 0
                           :animation "darken 1.3s ease-in-out forwards"})})
     ($ curse {:colors colors})))

(defui summon
  "A spirit creature, or the pet itself, dashing at the enemy and back."
  [{:keys [colors creature pet from]}]
  (let [[light main _] colors]
    ($ :div {:style (sty {:position "absolute" :bottom (:y target) :width "110px" :height "110px"
                          :transform "translate(-50%, 50%)"
                          "--from" (pct (:x from)) "--to" (pct (- (:x target) 4))
                          :animation "dash-there-back 1s ease-in-out forwards"
                          :filter (if pet "none" (str "brightness(0) drop-shadow(0 0 0 " main ") drop-shadow(0 0 10px " light ")"))
                          :opacity (if pet 1 0.9)})}
       (if (= creature :hand)
         ($ :svg {:viewBox "0 0 100 100" :class "h-full w-full"}
            ($ :path {:d "M10 60 Q30 50 50 52 L80 30 Q88 28 86 36 L66 54 L92 46 Q98 46 94 54 L68 64 L90 66 Q96 70 88 74 L60 76 Q40 84 10 80 Z"
                      :fill "#000"}))
         ($ pet-figure {:pet (or pet {:id creature}) :class "h-full w-full"})))))

(defui tongue
  "A long sticky tongue snapping from the pet to the enemy."
  [{:keys [colors from]}]
  (let [[_ main dark] colors]
    ($ :div {:style (sty {:position "absolute" :left (pct (+ 3 (:x from))) :bottom (:y from)
                          :width (pct (- (:x target) (:x from) 3)) :height "10px" :borderRadius "999px"
                          :background (str "linear-gradient(90deg, " main ", " dark ")")
                          :transformOrigin "left center" :animation "beam-grow 0.6s ease-out forwards"})}
       ($ :div {:style (sty {:position "absolute" :right "-8px" :top "-7px" :width "24px" :height "24px"
                             :borderRadius "999px" :background main})}))))

(defui marks
  "Claw scratches or bite marks on the enemy, after the pet dashes in."
  [{:keys [colors pet bite?]}]
  (let [[light main _] colors]
    ($ :<>
       ($ summon {:colors colors :pet pet :from pet-spot})
       ($ :svg {:viewBox "0 0 100 100"
                :style (sty {:position "absolute" :left (pct (:x target)) :bottom (:y target) :width "120px" :height "120px"
                             :transform "translate(-50%, 50%)" :overflow "visible" :opacity 0
                             :filter (str "drop-shadow(0 0 6px " main ")")
                             :animation "fade-late 1.2s 0.4s forwards"})}
          (if bite?
            ($ :g {:fill "none" :stroke light :strokeWidth 5 :strokeLinecap "round"}
               ($ :path {:d "M20 30 Q50 55 80 30"})
               ($ :path {:d "M20 70 Q50 45 80 70"}))
            ($ :g {:stroke light :strokeWidth 6 :strokeLinecap "round"}
               (for [i (range 3)]
                 ($ :line {:key i :x1 (+ 20 (* i 22)) :y1 10 :x2 (+ 5 (* i 22)) :y2 90
                           :pathLength 1 :strokeDasharray 1
                           :style (sty {"--len" "1" :animation (str "draw-line 0.25s " (+ 0.4 (* i 0.06)) "s ease-out both")})}))))))))

(defui rings
  "Sound rings rippling from the pet to the enemy."
  [{:keys [colors from]}]
  (let [[light main _] colors]
    ($ :<>
       (for [i (range 4)]
         ($ :div {:key i
                  :style (sty {:position "absolute" :bottom (:y target) :width "90px" :height "90px" :borderRadius "999px"
                               :border (str "4px solid " light) :boxShadow (str "0 0 12px " main) :opacity 0
                               "--from" (pct (:x from)) "--to" (pct (:x target))
                               :animation (str "bolt-fly 0.8s " (* i 0.12) "s ease-out forwards")})})))))

(defui poison
  "Green bubbles and drips over the enemy."
  [{:keys [colors]}]
  (let [[light main dark] colors]
    ($ :<>
       ($ bolt {:colors colors :from pet-spot})
       (for [i (range 10)]
         ($ :div {:key i
                  :style (sty {:position "absolute" :left (pct (+ (- (:x target) 4) (mod (* i 9) 9)))
                               :bottom (str "calc(20% + " (mod (* i 23) 110) "px)")
                               :width (str (+ 8 (mod (* i 5) 10)) "px") :height (str (+ 8 (mod (* i 5) 10)) "px")
                               :borderRadius "999px" :border (str "2px solid " light) :background (str main "99")
                               :opacity 0 :animation (str "rise-up 1s " (+ 0.5 (* i 0.05)) "s ease-out forwards")})})))))

;; --- Which spell each power casts ---------------------------------------------------

(def spells
  ;; power name -> [kind palette options]
  {"Jääpiikki"           [:bolt :ice {:shape :shard}]
   "Huurrekilpi"         [:shield :ice]
   "Lumimyrsky"          [:rain :ice {:particle :snow}]
   "Jäätävä tuuli"       [:beam :ice {:style :streaks}]
   "Jääpalatsi"          [:wall :ice {:material :ice}]
   "Ikuinen talvi"       [:rain :ice {:particle :snow :dense? true}]
   "Tulipallo"           [:bolt :fire]
   "Liekkimuuri"         [:wall :fire {:material :flame}]
   "Hehkuva hiillos"     [:rain :fire {:particle :ember}]
   "Laavavirta"          [:beam :lava]
   "Feeniksin siivet"    [:shield :fire]
   "Tulimyrsky"          [:rain :fire {:particle :ember :dense? true}]
   "Hyökyaalto"          [:wave :water]
   "Vesipiiska"          [:chain :water]
   "Parantava lähde"     [:heal :water]
   "Kuplasuoja"          [:shield :water]
   "Vesipyörre"          [:vortex :water]
   "Merikäärme"          [:summon :water {:creature "snake"}]
   "Valokipinä"          [:bolt :light]
   "Häikäisevä välähdys" [:flash :light]
   "Pyhä kehä"           [:shield :light]
   "Auringonsäde"        [:beam :light {:style :thin}]
   "Valon miekka"        [:strike :light {:blade? true}]
   "Tähtisade"           [:rain :light {:particle :star}]
   "Kivivyöry"           [:rain :earth {:particle :rock}]
   "Maanjäristys"        [:quake :earth]
   "Kivihaarniska"       [:shield :earth]
   "Kalliomuuri"         [:wall :earth {:material :stone}]
   "Kristallikeihäs"     [:spike :crystal {:material :crystal}]
   "Vuoren voima"        [:spike :earth {:material :rock}]
   "Tuulenpuuska"        [:beam :air {:style :streaks}]
   "Pyörremyrsky"        [:vortex :air]
   "Leijuminen"          [:shield :air]
   "Ukkospilvi"          [:strike :lightning]
   "Tuulimuuri"          [:wall :air {:material :wind}]
   "Hurrikaani"          [:vortex :air {:big? true}]
   "Varjoviitta"         [:shield :darkness]
   "Yön kirous"          [:curse :darkness]
   "Pimeyden portti"     [:vortex :darkness {:big? true}]
   "Varjokäsi"           [:summon :darkness {:creature :hand}]
   "Yön sumu"            [:shield :darkness]
   "Tähtien sammutus"    [:darken :darkness]
   "Salamanisku"         [:strike :lightning]
   "Ukkosmyrsky"         [:strike :lightning {:count 3}]
   "Kipinäketju"         [:chain :lightning]
   "Pallosalama"         [:bolt :lightning]
   "Sähkökilpi"          [:shield :lightning]
   "Taivaan vasara"      [:strike :lightning {:count 2}]
   "Köynnösansa"         [:entangle :nature]
   "Parantava yrtti"     [:heal :nature]
   "Eläinystävä"         [:summon :fire {:creature "cat"}]
   "Piikkipensas"        [:spike :nature {:material :thorns}]
   "Puuhaarniska"        [:shield :earth]
   "Metsän henki"        [:summon :nature {:creature "unicorn"}]
   ;; pet powers, cast from where the pet stands
   "Tulenhenkäys"        [:beam :fire {:from :pet}]
   "Kielisieppaus"       [:tongue :pink {:from :pet}]
   "Hiljainen syöksy"    [:summon :earth {:own-pet? true}]
   "Seittiansa"          [:entangle :web {:web? true}]
   "Näykkäisy"           [:marks :web {:bite? true}]
   "Kynsiraapaisu"       [:marks :web]
   "Kaikuhuuto"          [:rings :sound {:from :pet}]
   "Myrkkypurema"        [:poison :poison]
   "Sarven valo"         [:heal :pink]})

(def kinds
  {:bolt bolt :beam beam :wall wall :rain rain :strike strike :chain chain :wave wave
   :vortex vortex :spike spike :quake quake :shield shield-burst :heal heal
   :entangle entangle :flash flash :curse curse :darken darken :summon summon
   :tongue tongue :marks marks :rings rings :poison poison})

(defn spell-kind [power-name] (first (get spells power-name)))

(defui spell
  "The spell for the power named `power-name`. `pet` is the wizard's pet, for pet powers."
  [{:keys [power-name pet]}]
  (let [[kind palette opts] (get spells power-name [:bolt :light])
        view (get kinds kind bolt)]
    ($ :div {:class "pointer-events-none absolute inset-0 z-[5] overflow-hidden"}
       ($ view (merge {:colors (get palettes palette)
                       :from   (if (or (= :pet (:from opts)) (:own-pet? opts)) pet-spot staff)
                       :pet    (when (or (:own-pet? opts) (= kind :marks)) pet)}
                      (dissoc opts :from :own-pet?))))))
