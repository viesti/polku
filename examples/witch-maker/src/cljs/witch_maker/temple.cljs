(ns witch-maker.temple
  "The moonlit temple where the wizard trains against other wizards."
  (:require [uix.core :refer [$ defui]]
            [witch-maker.elements :refer [elements wizard-colors accent element-powers]]
            [witch-maker.wizard :refer [wizard]]))

;; --- The temple hall ------------------------------------------------------------

(defn- pillar [x]
  ($ :g {:key x}
     ($ :rect {:x (- x 34) :y 70 :width 68 :height 16 :fill "#a8a29e"})
     ($ :rect {:x (- x 26) :y 86 :width 52 :height 330 :fill "#d6d3d1"})
     (for [i (range 4)]
       ($ :path {:key i :d (str "M" (+ x -18 (* i 12)) " 90 V412") :stroke "#a8a29e" :strokeWidth 3}))
     ($ :rect {:x (- x 34) :y 412 :width 68 :height 18 :fill "#a8a29e"})))

(defn- torch [x]
  ($ :g {:key x}
     ($ :rect {:x (- x 5) :y 250 :width 10 :height 50 :fill "#78350f"})
     ($ :path {:d (str "M" (- x 14) " 252 h28 l-4 -10 h-20 Z") :fill "#57534e"})
     ($ :ellipse {:cx x :cy 228 :rx 14 :ry 22 :fill "#f97316"
                  :style {:filter "drop-shadow(0 0 18px #f97316)" :animation "flicker 0.35s infinite"}})
     ($ :ellipse {:cx x :cy 234 :rx 7 :ry 12 :fill "#fde047"})))

(defui temple-hall
  "The hall behind the duel: pillars, torches, banners and the moon through an arch."
  []
  ($ :div {:class "absolute inset-0 overflow-hidden bg-gradient-to-b from-indigo-950 via-slate-900 to-slate-950"}
     ($ :svg {:viewBox "0 0 1200 600" :preserveAspectRatio "xMidYMax slice" :class "absolute inset-0 h-full w-full"}
        ;; back wall and arch with the moon
        ($ :rect {:x 0 :y 0 :width 1200 :height 440 :fill "#1e1b2e"})
        (for [row (range 11) col (range 16)]
          ($ :rect {:key (str row "-" col) :x (+ (* col 78) (if (odd? row) 39 0) -39) :y (* row 40)
                    :width 74 :height 36 :rx 3 :fill "#272338"}))
        ($ :path {:d "M480 440 V200 Q600 60 720 200 V440 Z" :fill "#0b1026"})
        ($ :circle {:cx 600 :cy 210 :r 46 :fill "#fef3c7" :style {:filter "drop-shadow(0 0 30px #fde68a)"}})
        (for [[i [sx sy]] (map-indexed vector [[520 300] [680 280] [560 380] [650 360] [610 320]])]
          ($ :circle {:key i :cx sx :cy sy :r 1.8 :fill "#ffffff" :style {:animation (str "flicker 2s " (* i 0.4) "s infinite")}}))
        ($ :path {:d "M470 440 V196 Q600 46 730 196 V440" :stroke "#a8a29e" :strokeWidth 14 :fill "none"})
        ;; banners with stars
        (for [x [330 870]]
          ($ :g {:key x}
             ($ :path {:d (str "M" (- x 40) " 60 h80 v190 l-40 -26 l-40 26 Z") :fill "#4c1d95"})
             ($ :path {:d (str "M" x " 120 l6 13 14 1 -11 9 4 14 -13 -8 -13 8 4 -14 -11 -9 14 -1 Z") :fill "#fde047"})))
        (map pillar [120 1080])
        (map torch [230 970])
        ;; the stone floor
        ($ :rect {:x 0 :y 430 :width 1200 :height 170 :fill "#44403c"})
        (for [i (range 13)]
          ($ :path {:key i :d (str "M" (* i 100) " 430 L" (- (* i 140) 240) " 600") :stroke "#292524" :strokeWidth 3}))
        ($ :path {:d "M0 480 H1200 M0 540 H1200" :stroke "#292524" :strokeWidth 3})
        ;; a glowing circle where the duels are fought
        ($ :ellipse {:cx 600 :cy 510 :rx 420 :ry 50 :fill "none" :stroke "#a78bfa" :strokeWidth 3 :opacity 0.5
                     :style {:filter "drop-shadow(0 0 8px #a78bfa)"}}))))

;; --- Opponents ----------------------------------------------------------------------

(defui opponent
  "A training wizard facing left, in the colours of `element`."
  [{:keys [element]}]
  ($ :div {:class "h-full" :style {:transform "scaleX(-1)"}}
     ($ wizard (wizard-colors element))))

(def ranks
  ;; one after another: novice, journeyman, master, then round again.
  ;; :powers is how many of their element's powers they know.
  [{:rank "Noviisi" :powers 1 :xp 25 :height "h-40"}
   {:rank "Kisälli" :powers 3 :xp 40 :height "h-44"}
   {:rank "Mestari" :powers 6 :xp 60 :height "h-48"}])

(defn opponent-for
  "The `n`th opponent: ranks go round, each with a random element."
  [n]
  (let [{:keys [rank powers xp height]} (ranks (mod n (count ranks)))
        element (rand-nth elements)
        name    (str rank " (" (:name element) ")")]
    {:id         :opponent
     :name       name
     :genitive   (str rank "velhon")
     :xp         xp
     ;; a training wizard has energy like the player's wizard: :hp is its
     ;; energy, it wears out once and casts its own element's powers
     :wizard?    true
     :hp         100
     :damage     0
     :tired?     false
     :powers     (vec (take powers (element-powers element)))
     :view       opponent
     :view-props {:element element}
     :height     height
     :width      110
     :attack     {:spell true :dur 0.8 :hit-at 0.6 :color (accent element)}}))
