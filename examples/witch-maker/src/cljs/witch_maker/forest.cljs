(ns witch-maker.forest
  "The forest the wizard walks through, and the enemies met on the path."
  (:require [uix.core :refer [$ defui]]
            [witch-maker.thorns :refer [corner]]))

;; --- Trees -------------------------------------------------------------------

(def trunk-path
  (str "M-34 0 C-22 -60 -48 -120 -16 -180 C4 -222 -32 -262 -12 -300 L16 -300 "
       "C0 -256 36 -214 20 -174 C-4 -118 26 -60 38 0 Z"))

(def branch-paths
  ["M-6 -196 C-50 -228 -84 -216 -116 -262"
   "M6 -238 C50 -268 74 -256 104 -300"
   "M-8 -282 C-32 -322 -8 -344 -30 -378"
   "M-20 -150 C-56 -160 -70 -150 -92 -178"])

(def root-paths
  ["M-30 -4 C-50 2 -72 0 -92 12" "M32 -4 C54 2 70 0 90 12" "M-6 -2 C-10 6 -20 10 -26 16"])

(def canopy
  ;; x y r shade
  [[-116 -280 58 0] [-40 -318 66 1] [40 -372 60 0] [104 -318 62 2] [0 -260 48 2]
   [-150 -230 40 1] [150 -264 44 0] [-70 -384 46 2] [70 -270 40 1]])

(defui twisted-tree [{:keys [x y scale far?]}]
  (let [trunk   (if far? "#0f1f1a" "#3b2a1f")
        line    (if far? "#0a1612" "#1f140d")
        leaves  (if far? ["#0d2a1f" "#0b241b" "#10301f"] ["#14532d" "#166534" "#1a3d2b"])]
    ($ :g {:transform (str "translate(" x " " y ") scale(" scale ")")}
       (for [[i d] (map-indexed vector root-paths)]
         ($ :path {:key i :d d :stroke trunk :strokeWidth 10 :fill "none" :strokeLinecap "round"}))
       ($ :path {:d trunk-path :fill trunk :stroke line :strokeWidth 3})
       ;; bark lines
       ($ :path {:d "M-8 -20 C-14 -70 4 -110 -6 -160 M10 -30 C16 -80 0 -120 8 -170"
                 :stroke line :strokeWidth 2 :fill "none"})
       (for [[i d] (map-indexed vector branch-paths)]
         ($ :path {:key i :d d :stroke trunk :strokeWidth 12 :fill "none" :strokeLinecap "round"}))
       (for [[i [cx cy r shade]] (map-indexed vector canopy)]
         ($ :circle {:key i :cx cx :cy cy :r r :fill (nth leaves shade)}))
       (when-not far?
         ;; hanging vines
         ($ :path {:d "M-116 -230 C-110 -190 -124 -160 -114 -120 M104 -262 C112 -220 98 -190 108 -150"
                   :stroke "#166534" :strokeWidth 3 :fill "none"})))))

(defui tree-tile
  "One repeatable strip of trees, 1200 wide."
  [{:keys [far?]}]
  ($ :svg {:viewBox "0 0 1200 600" :class "h-full w-auto shrink-0" :preserveAspectRatio "xMidYMax meet"}
     (if far?
       ($ :<>
          ($ twisted-tree {:x 160 :y 520 :scale 0.8 :far? true})
          ($ twisted-tree {:x 470 :y 500 :scale 0.95 :far? true})
          ($ twisted-tree {:x 760 :y 520 :scale 0.75 :far? true})
          ($ twisted-tree {:x 1040 :y 505 :scale 0.9 :far? true}))
       ($ :<>
          ($ twisted-tree {:x 230 :y 560 :scale 1.25})
          ($ twisted-tree {:x 640 :y 575 :scale 1.05})
          ($ twisted-tree {:x 980 :y 560 :scale 1.3})))))

;; --- Stone path --------------------------------------------------------------

(def stones
  (for [i (range 18)
        :let [row (mod i 3)]]
    {:x  (+ 30 (* i 66) (* row 14))
     :y  (+ 70 (* row 42))
     :rx (+ 26 (mod (* i 7) 12))
     :ry (+ 12 (mod (* i 5) 6))}))

(defui path-tile []
  ($ :svg {:viewBox "0 0 1200 200" :class "h-full w-auto shrink-0" :preserveAspectRatio "none"}
     ($ :rect {:x 0 :y 0 :width 1200 :height 200 :fill "#1c2a1c"})
     ($ :rect {:x 0 :y 40 :width 1200 :height 150 :fill "#2a2a22"})
     (for [[i {:keys [x y rx ry]}] (map-indexed vector stones)]
       ($ :g {:key i}
          ($ :ellipse {:cx x :cy (+ y 4) :rx rx :ry ry :fill "#151510"})
          ($ :ellipse {:cx x :cy y :rx rx :ry ry :fill "#6b6a60"})
          ($ :ellipse {:cx (- x 6) :cy (- y 3) :rx (* rx 0.55) :ry (* ry 0.45) :fill "#8a897d"})))
     ;; grass tufts on the edges
     (for [i (range 24)]
       ($ :path {:key (str "g" i)
                 :d (let [x (+ 10 (* i 50))]
                      (str "M" x " 44 l-6 -18 M" x " 44 l2 -22 M" x " 44 l8 -16"))
                 :stroke "#2f5d34" :strokeWidth 3 :strokeLinecap "round"}))))

;; --- Scrolling layers --------------------------------------------------------

(defui scrolling
  "Four copies of `tile` in a row that slide left by one tile per `seconds`."
  [{:keys [seconds moving? class tile]}]
  ($ :div {:class (str "absolute left-0 flex w-max " class)
           :style {:animation          (str "scroll-left " seconds "s linear infinite")
                   :animationPlayState (if moving? "running" "paused")}}
     (for [i (range 4)]
       ($ :div {:key i :class "h-full"} tile))))

(def fireflies
  (for [i (range 16)]
    {:left  (str (mod (+ 7 (* i 23)) 96) "%")
     :top   (str (+ 14 (mod (* i 17) 52)) "%")
     :delay (str (* 0.37 i) "s")
     :dur   (str (+ 3 (mod i 4)) "s")}))

(defui forest
  "The forest background. Trees and the path slide by while `walking?`."
  [{:keys [walking?]}]
  ($ :div {:class "absolute inset-0 overflow-hidden bg-gradient-to-b from-indigo-950 via-slate-900 to-emerald-950"}
     ;; moon
     ($ :div {:class "absolute right-[12%] top-[8%] h-20 w-20 rounded-full bg-amber-50"
              :style {:boxShadow "0 0 60px 20px rgba(254, 243, 199, 0.25)"}})
     ($ scrolling {:seconds 60 :moving? walking? :class "bottom-[26%] h-[62%] opacity-80"
                   :tile ($ tree-tile {:far? true})})
     ($ scrolling {:seconds 24 :moving? walking? :class "bottom-[22%] h-[80%]"
                   :tile ($ tree-tile)})
     ($ scrolling {:seconds 9 :moving? walking? :class "bottom-0 h-[30%]"
                   :tile ($ path-tile)})
     (for [[i {:keys [left top delay dur]}] (map-indexed vector fireflies)]
       ($ :span {:key   i
                 :class "absolute h-1.5 w-1.5 rounded-full bg-lime-200"
                 :style {:left left :top top :boxShadow "0 0 8px 3px rgba(217, 249, 157, 0.7)"
                         :animation (str "firefly " dur " ease-in-out " delay " infinite")}}))
     ;; vines hanging from the top corners
     ($ :div {:class "pointer-events-none absolute inset-0"}
        ($ corner {:class "left-0 top-0"})
        ($ corner {:class "right-0 top-0 -scale-x-100"}))))

;; --- Enemies -----------------------------------------------------------------

(defui goblin []
  ($ :svg {:viewBox "0 0 140 160" :class "h-full w-auto"}
     ;; club
     ($ :path {:d "M30 96 L10 40" :stroke "#5b3a1e" :strokeWidth 8 :strokeLinecap "round"})
     ($ :ellipse {:cx 10 :cy 36 :rx 12 :ry 16 :fill "#6b4423"})
     ;; legs
     ($ :rect {:x 54 :y 120 :width 12 :height 32 :rx 4 :fill "#3f6212"})
     ($ :rect {:x 76 :y 120 :width 12 :height 32 :rx 4 :fill "#3f6212"})
     ;; body
     ($ :path {:d "M44 74 Q72 64 98 74 L104 128 Q72 136 40 128 Z" :fill "#78350f"})
     ($ :path {:d "M44 110 L104 110" :stroke "#451a03" :strokeWidth 5})
     ;; arm with the club
     ($ :path {:d "M50 84 Q36 92 30 98" :stroke "#4d7c0f" :strokeWidth 10 :strokeLinecap "round"})
     ;; head and ears
     ($ :path {:d "M40 46 L8 30 L42 60 Z" :fill "#65a30d"})
     ($ :path {:d "M100 46 L134 28 L98 60 Z" :fill "#65a30d"})
     ($ :circle {:cx 70 :cy 50 :r 30 :fill "#84cc16"})
     ($ :ellipse {:cx 58 :cy 46 :rx 6 :ry 7 :fill "#fef08a"})
     ($ :ellipse {:cx 82 :cy 46 :rx 6 :ry 7 :fill "#fef08a"})
     ($ :circle {:cx 57 :cy 47 :r 3 :fill "#7f1d1d"})
     ($ :circle {:cx 81 :cy 47 :r 3 :fill "#7f1d1d"})
     ($ :path {:d "M50 36 L64 40 M90 36 L76 40" :stroke "#365314" :strokeWidth 3 :strokeLinecap "round"})
     ($ :path {:d "M56 64 Q70 72 84 64" :stroke "#1a2e05" :strokeWidth 3 :fill "none"})
     ($ :path {:d "M60 65 l3 6 3 -5 M76 65 l-3 6 -3 -5" :fill "#fefce8"})))

(defui wolf []
  ($ :svg {:viewBox "0 0 200 130" :class "h-full w-auto"}
     ;; tail
     ($ :path {:d "M160 60 Q196 40 192 14 Q182 44 156 52 Z" :fill "#6b7280"})
     ;; legs
     (for [[i x] (map-indexed vector [62 80 136 152])]
       ($ :rect {:key i :x x :y 84 :width 11 :height 40 :rx 4 :fill "#4b5563"}))
     ;; body
     ($ :ellipse {:cx 112 :cy 72 :rx 56 :ry 28 :fill "#6b7280"})
     ($ :path {:d "M70 60 Q100 50 150 58" :stroke "#9ca3af" :strokeWidth 6 :fill "none" :opacity 0.6})
     ;; head
     ($ :path {:d "M78 52 Q60 30 40 40 L8 58 Q10 66 22 68 L44 70 Q64 80 84 76 Z" :fill "#6b7280"})
     ($ :path {:d "M54 38 L60 12 L72 40 Z" :fill "#4b5563"})
     ($ :path {:d "M66 40 L78 18 L82 46 Z" :fill "#4b5563"})
     ($ :circle {:cx 10 :cy 58 :r 5 :fill "#111827"})
     ($ :ellipse {:cx 46 :cy 48 :rx 5 :ry 3.5 :fill "#fca5a5"})
     ($ :circle {:cx 46 :cy 48 :r 2 :fill "#7f1d1d"})
     ($ :path {:d "M16 68 l4 6 4 -6 6 6 4 -6" :stroke "#f9fafb" :strokeWidth 2 :fill "none"})))

(defui ghost []
  ($ :svg {:viewBox "0 0 130 170" :class "h-full w-auto"
           :style {:animation "ghost-float 2.4s ease-in-out infinite"}}
     ($ :defs
        ($ :radialGradient {:id "ghost-body" :cx "50%" :cy "35%" :r "65%"}
           ($ :stop {:offset "0%" :stopColor "#6d28d9" :stopOpacity "0.9"})
           ($ :stop {:offset "100%" :stopColor "#0f0a1e" :stopOpacity "0.85"})))
     ($ :path {:d "M20 150 Q10 90 22 60 Q40 10 70 12 Q104 14 114 64 Q122 100 112 150 Q100 136 92 154 Q82 136 70 156 Q58 136 48 154 Q36 136 20 150 Z"
               :fill "url(#ghost-body)"})
     ($ :path {:d "M24 84 Q4 96 2 118 M110 84 Q128 92 126 116" :stroke "#4c1d95" :strokeWidth 8
               :strokeLinecap "round" :fill "none" :opacity 0.8})
     ($ :ellipse {:cx 52 :cy 64 :rx 9 :ry 12 :fill "#e9d5ff" :style {:filter "drop-shadow(0 0 6px #c084fc)"}})
     ($ :ellipse {:cx 84 :cy 64 :rx 9 :ry 12 :fill "#e9d5ff" :style {:filter "drop-shadow(0 0 6px #c084fc)"}})
     ($ :path {:d "M54 98 Q68 90 82 98 Q68 112 54 98 Z" :fill "#05030a"})))

(defui golem
  "A big lump of mossy stone with huge fists."
  []
  ($ :svg {:viewBox "0 0 190 200" :class "h-full w-auto"}
     ;; legs
     ($ :path {:d "M58 150 L52 196 L86 196 L84 150 Z" :fill "#57534e"})
     ($ :path {:d "M110 150 L108 196 L142 196 L134 150 Z" :fill "#57534e"})
     ;; back arm
     ($ :path {:d "M140 78 Q170 100 166 140" :stroke "#6b7280" :strokeWidth 26 :strokeLinecap "round" :fill "none"})
     ($ :circle {:cx 166 :cy 150 :r 20 :fill "#4b5563"})
     ;; body: a heap of boulders
     ($ :path {:d "M44 90 Q40 50 80 44 L124 42 Q156 50 150 96 L144 156 Q96 170 52 158 Z" :fill "#78716c"})
     ($ :path {:d "M60 100 L96 92 L92 128 Z M108 104 L138 98 L134 132 L112 136 Z" :fill "#57534e" :opacity 0.7})
     ($ :path {:d "M56 132 Q76 142 98 138 M100 70 L112 90" :stroke "#44403c" :strokeWidth 3 :fill "none"})
     ;; moss
     ($ :path {:d "M50 72 Q64 58 84 62 Q74 72 60 76 Z M118 46 Q140 44 148 64 Q134 58 120 58 Z M60 156 Q74 150 88 158 Z"
               :fill "#4d7c0f"})
     ;; head sunk between the shoulders
     ($ :path {:d "M70 46 Q70 18 98 16 Q124 18 124 46 Z" :fill "#a8a29e"})
     ($ :path {:d "M78 34 L92 38 M118 34 L104 38" :stroke "#292524" :strokeWidth 4 :strokeLinecap "round"})
     ($ :circle {:cx 86 :cy 40 :r 4 :fill "#fb923c" :style {:filter "drop-shadow(0 0 5px #f97316)"}})
     ($ :circle {:cx 110 :cy 40 :r 4 :fill "#fb923c" :style {:filter "drop-shadow(0 0 5px #f97316)"}})
     ;; front arm with the big fist, reaching forward
     ($ :path {:d "M56 76 Q20 96 22 134" :stroke "#8a8580" :strokeWidth 28 :strokeLinecap "round" :fill "none"})
     ($ :path {:d "M2 130 Q0 112 20 110 L38 112 Q50 120 46 142 Q40 160 20 158 Q4 154 2 130 Z" :fill "#6b6560"})
     ($ :path {:d "M12 128 L36 126 M10 140 L36 140" :stroke "#44403c" :strokeWidth 3})))

(defui skeleton
  "A skeleton warrior with a sword and a dented medieval helmet."
  []
  ($ :svg {:viewBox "0 0 150 190" :class "h-full w-auto"}
     ;; legs
     ($ :path {:d "M66 122 L58 184 M86 122 L94 184" :stroke "#e7e5e4" :strokeWidth 7 :strokeLinecap "round"})
     ($ :path {:d "M50 186 L66 186 M88 186 L104 186" :stroke "#e7e5e4" :strokeWidth 6 :strokeLinecap "round"})
     ;; pelvis and spine
     ($ :path {:d "M58 116 Q76 128 94 116 L90 126 Q76 132 62 126 Z" :fill "#d6d3d1"})
     ($ :path {:d "M76 58 L76 118" :stroke "#d6d3d1" :strokeWidth 6})
     ;; ribs
     (for [[i y] (map-indexed vector [68 80 92 104])]
       ($ :path {:key i :d (str "M" (+ 58 (* i 2)) " " y " Q76 " (- y 7) " " (- 94 (* i 2)) " " y)
                 :stroke "#f5f5f4" :strokeWidth 4 :fill "none" :strokeLinecap "round"}))
     ;; back arm
     ($ :path {:d "M92 62 L108 90 L104 116" :stroke "#d6d3d1" :strokeWidth 5 :strokeLinecap "round" :fill "none"})
     ;; skull
     ($ :path {:d "M58 34 Q58 12 76 12 Q94 12 94 34 Q94 46 86 48 L84 56 L68 56 L66 48 Q58 46 58 34 Z" :fill "#f5f5f4"})
     ($ :ellipse {:cx 69 :cy 34 :rx 5 :ry 6 :fill "#1c1917"})
     ($ :ellipse {:cx 84 :cy 34 :rx 5 :ry 6 :fill "#1c1917"})
     ($ :circle {:cx 69 :cy 35 :r 1.8 :fill "#f87171"})
     ($ :circle {:cx 84 :cy 35 :r 1.8 :fill "#f87171"})
     ($ :path {:d "M70 50 L70 55 M75 50 L75 56 M80 50 L80 55" :stroke "#57534e" :strokeWidth 1.5})
     ;; helmet with a nose guard
     ($ :path {:d "M54 30 Q54 2 76 2 Q98 2 98 30 L92 30 Q90 14 76 13 Q62 14 60 30 Z" :fill "#71717a"})
     ($ :path {:d "M54 28 L98 28" :stroke "#52525b" :strokeWidth 5})
     ($ :path {:d "M74 28 L74 44 L78 44 L78 28 Z" :fill "#52525b"})
     ($ :circle {:cx 62 :cy 20 :r 1.6 :fill "#a1a1aa"})
     ($ :circle {:cx 90 :cy 20 :r 1.6 :fill "#a1a1aa"})
     ;; front arm raising the sword
     ($ :path {:d "M60 62 L40 82 L28 70" :stroke "#e7e5e4" :strokeWidth 5 :strokeLinecap "round" :fill "none"})
     ($ :g {:transform "rotate(-35 28 70)"}
        ($ :path {:d "M24 66 L24 8 L28 0 L32 8 L32 66 Z" :fill "#cbd5e1"})
        ($ :path {:d "M28 8 L28 62" :stroke "#94a3b8" :strokeWidth 1.5})
        ($ :rect {:x 14 :y 64 :width 28 :height 6 :rx 2 :fill "#78350f"})
        ($ :rect {:x 25 :y 70 :width 6 :height 14 :fill "#451a03"}))))

(defui highwayman
  "A highwayman in ragged clothes, with an eye patch, a wide-brimmed hat and a sabre."
  []
  ($ :svg {:viewBox "0 0 150 190" :class "h-full w-auto"}
     ;; torn cloak behind
     ($ :path {:d "M86 62 Q112 70 116 120 L112 150 L104 140 L98 156 L90 142 L84 150 Z" :fill "#44403c"})
     ;; legs in patched trousers and worn boots
     ($ :path {:d "M62 118 L58 170 L72 170 L76 124 L80 170 L94 170 L90 118 Z" :fill "#57534e"})
     ($ :rect {:x 60 :y 140 :width 9 :height 8 :fill "#78716c" :transform "rotate(-6 64 144)"})
     ($ :path {:d "M54 168 h20 v16 h-26 q0 -8 6 -8 Z M78 168 h18 v16 h-24 q0 -8 6 -8 Z" :fill "#292524"})
     ;; ragged tunic with a frayed hem and a patch
     ($ :path {:d "M56 62 Q76 54 96 62 L98 118 L92 126 L86 118 L80 128 L74 118 L68 126 L62 118 L56 124 Z" :fill "#92400e"})
     ($ :rect {:x 82 :y 80 :width 11 :height 10 :fill "#a16207" :transform "rotate(8 87 85)"})
     ($ :path {:d "M83 81 l9 8 M84 88 l7 -6" :stroke "#451a03" :strokeWidth 1})
     ($ :path {:d "M58 104 L96 104" :stroke "#451a03" :strokeWidth 5})
     ($ :rect {:x 72 :y 101 :width 8 :height 7 :fill "#ca8a04"})
     ;; back arm
     ($ :path {:d "M94 66 L108 92 L102 112" :stroke "#92400e" :strokeWidth 9 :strokeLinecap "round" :fill "none"})
     ($ :circle {:cx 102 :cy 113 :r 5 :fill "#d6a77a"})
     ;; head with stubble, a scowl and an eye patch
     ($ :circle {:cx 76 :cy 42 :r 15 :fill "#d6a77a"})
     ($ :path {:d "M63 48 Q76 60 89 48 Q86 57 76 58 Q66 57 63 48 Z" :fill "#57534e" :opacity 0.7})
     ($ :path {:d "M70 51 Q74 49 78 51" :stroke "#451a03" :strokeWidth 1.5 :fill "none"})
     ($ :circle {:cx 69 :cy 40 :r 2 :fill "#1c1917"})
     ($ :path {:d "M65 35 L72 37" :stroke "#451a03" :strokeWidth 2})
     ($ :path {:d "M62 30 L92 44" :stroke "#1c1917" :strokeWidth 2})
     ($ :ellipse {:cx 82 :cy 40 :rx 5 :ry 4.5 :fill "#1c1917"})
     ;; a wide-brimmed hat
     ($ :ellipse {:cx 76 :cy 30 :rx 34 :ry 6 :fill "#3f2a14"})
     ($ :path {:d "M60 30 Q60 10 76 10 Q92 10 92 30 Z" :fill "#4a3219"})
     ($ :path {:d "M60 26 L92 26" :stroke "#7f1d1d" :strokeWidth 3})
     ;; front arm raising the curved sabre
     ($ :path {:d "M58 66 L40 84 L30 72" :stroke "#92400e" :strokeWidth 9 :strokeLinecap "round" :fill "none"})
     ($ :circle {:cx 30 :cy 72 :r 5 :fill "#d6a77a"})
     ($ :g {:transform "rotate(-30 30 72)"}
        ($ :path {:d "M27 66 Q20 30 34 2 Q30 34 34 66 Z" :fill "#e2e8f0" :stroke "#94a3b8" :strokeWidth 1})
        ($ :path {:d "M22 76 Q30 84 38 76 L38 68 L22 68 Z" :fill "none" :stroke "#ca8a04" :strokeWidth 3})
        ($ :rect {:x 18 :y 64 :width 24 :height 5 :rx 2 :fill "#ca8a04"})
        ($ :rect {:x 27 :y 69 :width 6 :height 12 :fill "#451a03"}))))

(defui zombie
  "A ragged, greenish zombie with its arms stretched out."
  []
  ($ :svg {:viewBox "0 0 140 180" :class "h-full w-auto"}
     ;; legs, one dragging
     ($ :path {:d "M60 120 L56 174 L70 174 L72 120 Z" :fill "#365314"})
     ($ :path {:d "M80 120 L90 170 L104 172 L92 120 Z" :fill "#1e3a8a" :opacity 0.8})
     ;; torn trousers and shirt
     ($ :path {:d "M54 112 L98 112 L96 136 L88 130 L80 140 L72 130 L64 138 L56 132 Z" :fill "#1e3a8a"})
     ($ :path {:d "M50 60 Q76 52 102 60 L100 116 L92 108 L84 118 L74 108 L64 118 L52 110 Z" :fill "#7c2d12"})
     ($ :path {:d "M66 70 L70 92 M88 66 L82 86" :stroke "#4a1d0a" :strokeWidth 3})
     ;; back arm
     ($ :path {:d "M96 66 Q80 80 46 80" :stroke "#4d7c0f" :strokeWidth 11 :strokeLinecap "round" :fill "none"})
     ;; head, tilted
     ($ :g {:transform "rotate(-12 76 38)"}
        ($ :ellipse {:cx 76 :cy 36 :rx 22 :ry 24 :fill "#84a33a"})
        ($ :path {:d "M56 26 Q66 8 90 14 L84 22 L76 16 L70 24 Z" :fill "#292524"})
        ($ :circle {:cx 68 :cy 36 :r 6 :fill "#fefce8"})
        ($ :circle {:cx 67 :cy 37 :r 2.5 :fill "#1c1917"})
        ($ :circle {:cx 86 :cy 34 :r 4 :fill "#3f6212"})
        ($ :path {:d "M64 50 Q74 56 86 50" :stroke "#1a2e05" :strokeWidth 3 :fill "none"})
        ($ :path {:d "M70 52 l2 4 2 -3 M78 53 l2 4 2 -4" :fill "#fefce8"})
        ($ :path {:d "M88 44 L94 48" :stroke "#7f1d1d" :strokeWidth 2}))
     ;; front arm reaching out with clawed fingers
     ($ :path {:d "M58 66 Q40 72 14 70" :stroke "#65a30d" :strokeWidth 12 :strokeLinecap "round" :fill "none"})
     ($ :path {:d "M12 64 L2 60 M10 70 L0 70 M12 76 L2 80" :stroke "#4d7c0f" :strokeWidth 4 :strokeLinecap "round"})))

;; :attack says how an enemy strikes: :move names its approach animation, :dur
;; how long the whole attack takes and :hit-at when the blow lands (seconds).
;; :width is roughly the drawn width in pixels, so it stops right at the wizard.
(def enemies
  [{:id :goblin   :name "Hiisi"      :genitive "Hiiden"       :xp 10 :hp 40  :damage 8  :interval 2200 :view goblin   :height "h-32"
    :width 112 :attack {:move "scurry" :dur 1.0 :hit-at 0.45}}
   {:id :wolf     :name "Susi"       :genitive "Suden"        :xp 15 :hp 55  :damage 10 :interval 2000 :view wolf     :height "h-32"
    :width 196 :attack {:move "leap" :dur 0.9 :hit-at 0.4}}
   {:id :skeleton :name "Luuranko"   :genitive "Luurangon"    :xp 20 :hp 60  :damage 12 :interval 2200 :view skeleton :height "h-40"
    :width 126 :attack {:move "run" :dur 1.0 :hit-at 0.45}}
   {:id :highwayman :name "Maantierosvo" :genitive "Maantierosvon" :xp 20 :hp 55 :damage 11 :interval 2200 :view highwayman :height "h-40"
    :width 126 :attack {:move "run" :dur 1.0 :hit-at 0.45}}
   {:id :zombie   :name "Zombi"      :genitive "Zombin"       :xp 20 :hp 70  :damage 11 :interval 2400 :view zombie   :height "h-40"
    :width 125 :attack {:move "shamble" :dur 1.5 :hit-at 0.7}}
   {:id :ghost    :name "Varjoaave"  :genitive "Varjoaaveen"  :xp 25 :hp 75  :damage 14 :interval 2600 :view ghost    :height "h-40"
    :width 122 :attack {:spell true :dur 0.8 :hit-at 0.6}}
   {:id :golem    :name "Kivigolemi" :genitive "Kivigolemin"  :xp 40 :hp 110 :damage 20:interval 2800 :view golem    :height "h-52"
    :width 198 :attack {:move "stomp" :dur 1.6 :hit-at 0.8 :quake true}}])
