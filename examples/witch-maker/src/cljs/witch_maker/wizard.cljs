(ns witch-maker.wizard
  (:require [uix.core :refer [$ defui]]))

(def skin "#f5d0b0")
(def hair "#d6d3d1")
(def hair-shade "#a8a29e")

(defn- leather-vest []
  ($ :g
     ($ :path {:d "M84 132 Q100 126 116 132 L124 214 Q100 222 76 214 Z" :fill "#7c4a1e" :stroke "#3f220b" :strokeWidth 2})
     ($ :path {:d "M86 140 L114 140 M80 176 L120 176" :stroke "#5c3412" :strokeWidth 2})
     ($ :path {:d "M100 130 L100 218" :stroke "#3f220b" :strokeWidth 2.5})
     (for [[x y] [[92 150] [108 150] [90 190] [110 190] [96 166] [104 166] [92 206] [108 206]]]
       ($ :circle {:key (str x "-" y) :cx x :cy y :r 1.8 :fill "#d4a373"}))))

(defn- chain-mail []
  ($ :g
     ($ :defs
        ($ :pattern {:id "mail-rings" :width 6 :height 5 :patternUnits "userSpaceOnUse"}
           ($ :rect {:width 6 :height 5 :fill "#6b7280"})
           ($ :circle {:cx 3 :cy 2.5 :r 2 :fill "none" :stroke "#d1d5db" :strokeWidth 0.9})))
     ($ :path {:d "M82 130 Q100 124 118 130 L128 222 Q100 232 72 222 Z" :fill "url(#mail-rings)" :stroke "#374151" :strokeWidth 2})
     ($ :path {:d "M72 222 Q100 232 128 222 L128 228 Q100 238 72 228 Z" :fill "#4b5563"})
     ;; shoulder guards
     ($ :path {:d "M70 140 Q72 124 92 126 L94 144 Q80 140 70 150 Z" :fill "#9ca3af" :stroke "#374151" :strokeWidth 2})
     ($ :path {:d "M130 140 Q128 124 108 126 L106 144 Q120 140 130 150 Z" :fill "#9ca3af" :stroke "#374151" :strokeWidth 2})
     ($ :circle {:cx 80 :cy 134 :r 1.8 :fill "#e5e7eb"})
     ($ :circle {:cx 120 :cy 134 :r 1.8 :fill "#e5e7eb"})))

(defn- sword []
  ;; held in the free hand, blade pointing down and out
  ($ :g {:transform "rotate(28 71 216)"}
     ($ :path {:d "M67 226 L67 290 L71 298 L75 290 L75 226 Z" :fill "#e2e8f0" :stroke "#64748b" :strokeWidth 1.5})
     ($ :path {:d "M71 228 L71 288" :stroke "#94a3b8" :strokeWidth 1.2})
     ($ :rect {:x 58 :y 221 :width 26 :height 6 :rx 2 :fill "#b45309" :stroke "#451a03" :strokeWidth 1})
     ($ :rect {:x 68 :y 204 :width 6 :height 18 :fill "#451a03"})
     ($ :circle {:cx 71 :cy 202 :r 4 :fill "#fbbf24"})))

(defn- crystal-tip []
  ($ :g
     ($ :circle {:cx 160 :cy 70 :r 24 :fill "#a5f3fc" :filter "url(#staff-glow)" :class "animate-pulse"})
     ($ :path {:d "M160 40 L172 66 L160 98 L148 66 Z" :fill "#cffafe" :stroke "#22d3ee" :strokeWidth 2})
     ($ :path {:d "M160 40 L164 66 L160 98 M148 66 L172 66" :stroke "#67e8f9" :strokeWidth 1.2 :fill "none"})
     ($ :path {:d "M154 60 L158 50" :stroke "#ffffff" :strokeWidth 2 :strokeLinecap "round"})))

(defui wizard
  "A wizard drawn in SVG. `robe` and `robe-dark` colour the robe and hat,
  `glow` colours the tip of the staff. `gear` is the set of item ids worn:
  \"leather\" or \"chain\" armour, a \"sword\" in the free hand and the
  \"staff\" of crystal in place of the wooden one."
  [{:keys [robe robe-dark glow gear motion]}]
  (let [beat (case motion :walk "0.6s" :tired "1.2s" nil)
        anim (fn [kf] (when beat {:animation (str kf " " beat " ease-in-out infinite")}))]
  ($ :svg {:viewBox "0 0 200 300" :class "h-full w-auto overflow-visible drop-shadow-2xl"}
     ($ :defs
        ($ :filter {:id "staff-glow" :x "-150%" :y "-150%" :width "400%" :height "400%"}
           ($ :feGaussianBlur {:stdDeviation "6"}))
        ($ :radialGradient {:id "orb-shine" :cx "35%" :cy "35%" :r "70%"}
           ($ :stop {:offset "0%" :stopColor "#ffffff"})
           ($ :stop {:offset "45%" :stopColor glow})
           ($ :stop {:offset "100%" :stopColor glow :stopOpacity "0.8"})))

     ;; shoes peeking out under the hem, stepping in turn while walking
     ($ :ellipse {:cx 84 :cy 290 :rx 13 :ry 6 :fill "#3f2a14"
                  :style (merge {:transformBox "fill-box" :transformOrigin "center"} (anim "foot-step"))})
     ($ :ellipse {:cx 118 :cy 290 :rx 13 :ry 6 :fill "#3f2a14"
                  :style (merge {:transformBox "fill-box" :transformOrigin "center"}
                                (anim "foot-step") (when beat {:animationDelay (str "calc(" beat " / -2)")}))})

     ;; hair behind the head
     ($ :path {:d "M78 104 Q72 150 84 168 L116 168 Q128 150 122 104 Z" :fill hair-shade})

     ;; staff
     ($ :g {:style (merge {:transformBox "view-box" :transformOrigin "160px 292px"} (anim "staff-step"))}
     (if (contains? gear "staff")
       ($ :<>
          ($ :line {:x1 160 :y1 96 :x2 160 :y2 292 :stroke "#cbd5e1" :strokeWidth 6 :strokeLinecap "round"})
          ($ :path {:d "M154 120 h12 M154 200 h12" :stroke "#64748b" :strokeWidth 3})
          ($ :path {:d "M160 100 Q148 92 150 80 M160 100 Q172 92 170 80" :stroke "#94a3b8" :strokeWidth 3 :fill "none"})
          (crystal-tip))
       ($ :<>
          ($ :line {:x1 160 :y1 92 :x2 160 :y2 292 :stroke "#78350f" :strokeWidth 6 :strokeLinecap "round"})
          ($ :path {:d "M160 96 Q150 84 154 72 M160 96 Q170 84 166 72" :stroke "#78350f" :strokeWidth 4
                    :fill "none" :strokeLinecap "round"})
          ($ :circle {:cx 160 :cy 76 :r 20 :fill glow :filter "url(#staff-glow)" :class "animate-pulse"})
          ($ :circle {:cx 160 :cy 76 :r 10 :fill "url(#orb-shine)"}))))

     ;; robe, swinging with the steps
     ($ :g {:style (merge {:transformBox "view-box" :transformOrigin "100px 128px"} (anim "robe-swing"))}
     ($ :path {:d "M82 128 Q100 122 118 128 L152 286 Q100 296 48 286 Z" :fill robe})
     ($ :path {:d "M100 128 L100 290" :stroke robe-dark :strokeWidth 3 :opacity 0.6})
     ($ :path {:d "M48 286 Q100 296 152 286 L150 276 Q100 286 50 276 Z" :fill robe-dark}))
     ;; belt
     ($ :path {:d "M74 196 Q100 202 126 196 L127 206 Q100 212 73 206 Z" :fill robe-dark})
     ($ :circle {:cx 100 :cy 204 :r 5 :fill "#fbbf24"})
     ;; armour over the robe
     (cond
       (contains? gear "chain")   (chain-mail)
       (contains? gear "leather") (leather-vest))

     ;; left sleeve hanging down, maybe with a sword in the hand
     ($ :path {:d "M84 134 Q60 170 62 214 L80 210 Q78 176 92 146 Z" :fill robe-dark})
     (when (contains? gear "sword") (sword))
     ($ :circle {:cx 71 :cy 216 :r 7 :fill skin})
     ;; right sleeve reaching to the staff
     ($ :path {:d "M114 134 Q140 150 156 168 L148 180 Q130 164 110 152 Z" :fill robe-dark})
     ($ :circle {:cx 158 :cy 174 :r 8 :fill skin})

     ;; head
     ($ :circle {:cx 100 :cy 108 :r 18 :fill skin})
     ($ :circle {:cx 93 :cy 106 :r 2 :fill "#1c1917"})
     ($ :circle {:cx 107 :cy 106 :r 2 :fill "#1c1917"})
     ($ :path {:d "M88 101 Q93 98 97 101 M103 101 Q107 98 112 101" :stroke hair :strokeWidth 2.5
               :fill "none" :strokeLinecap "round"})
     ($ :ellipse {:cx 100 :cy 112 :rx 3 :ry 4 :fill "#e8b48f"})

     ;; long beard, swaying gently
     ($ :g {:style {:transformBox "view-box" :transformOrigin "100px 114px"
                    :animation (str "beard-sway " (or beat "3.2s") " ease-in-out infinite")}}
     ($ :path {:d "M82 110 Q84 124 92 120 Q100 124 108 120 Q116 124 118 110 Q122 150 100 196 Q78 150 82 110 Z"
               :fill hair})
     ($ :path {:d "M92 132 Q96 160 100 186 M108 132 Q104 160 100 186" :stroke hair-shade :strokeWidth 1.5
               :fill "none"}))
     ;; moustache
     ($ :path {:d "M100 117 Q90 114 84 122 Q92 120 100 121 Q108 120 116 122 Q110 114 100 117 Z" :fill "#e7e5e4"})

     ;; big pointy hat
     ($ :path {:d "M70 94 Q92 60 104 34 Q112 18 132 12 Q118 26 116 44 Q118 70 130 94 Z" :fill robe})
     ($ :path {:d "M74 90 Q100 96 126 90 L128 96 Q100 102 72 96 Z" :fill robe-dark})
     ($ :ellipse {:cx 100 :cy 96 :rx 42 :ry 8 :fill robe-dark})
     ;; stars on the hat
     ($ :path {:d "M100 62 l2.4 5 5.4 .6 -4 3.7 1.1 5.3 -4.9 -2.7 -4.9 2.7 1.1 -5.3 -4 -3.7 5.4 -.6 Z"
               :fill "#fde047"})
     ($ :circle {:cx 112 :cy 78 :r 2 :fill "#fde047"})
     ($ :circle {:cx 108 :cy 46 :r 1.5 :fill "#fde047"}))))
