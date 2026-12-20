(ns witch-maker.thorns
  "Thorny branches and leaves that creep in from the corners of the page."
  (:require [uix.core :refer [$ defui]]))

(defn- bezier
  "Point and tangent angle (degrees) at `t` on the cubic curve p0..p3."
  [[[x0 y0] [x1 y1] [x2 y2] [x3 y3]] t]
  (let [u  (- 1 t)
        pt (fn [a b c d] (+ (* u u u a) (* 3 u u t b) (* 3 u t t c) (* t t t d)))
        dt (fn [a b c d] (+ (* 3 u u (- b a)) (* 6 u t (- c b)) (* 3 t t (- d c))))]
    {:x     (pt x0 x1 x2 x3)
     :y     (pt y0 y1 y2 y3)
     :angle (* (/ 180 js/Math.PI) (js/Math.atan2 (dt y0 y1 y2 y3) (dt x0 x1 x2 x3)))}))

(defn- curve-path [[[x0 y0] [x1 y1] [x2 y2] [x3 y3]]]
  (str "M" x0 " " y0 " C" x1 " " y1 " " x2 " " y2 " " x3 " " y3))

;; Branches of one corner, drawn for the top-left corner in a 320x320 box.
;; Each is a cubic curve and a stroke width.
(def branches
  [{:curve [[-10 34] [70 44] [130 14] [210 58]] :width 6}
   {:curve [[34 -10] [44 70] [14 130] [58 210]] :width 6}
   {:curve [[-6 -6] [50 40] [70 70] [140 130]] :width 5}
   {:curve [[120 30] [160 20] [220 90] [300 70]] :width 3.5}
   {:curve [[30 120] [20 160] [90 220] [70 300]] :width 3.5}
   {:curve [[60 60] [90 120] [60 160] [100 190]] :width 3}
   {:curve [[60 60] [120 90] [160 60] [190 100]] :width 3}])

(def leaf-path "M0 0 C7 -9 20 -9 28 0 C20 9 7 9 0 0 Z")
(def thorn-path "M-3 0 L0 -11 L3 0 Z")

(defn- leaves [{:keys [curve]} i]
  (for [[j t] (map-indexed vector [0.18 0.42 0.66 0.9])
        :let [{:keys [x y angle]} (bezier curve t)
              side (if (even? (+ i j)) 1 -1)]]
    ($ :g {:key (str "leaf" i "-" j)
           :transform (str "translate(" x " " y ") rotate(" (+ angle (* side 55)) ") scale(" (- 1.1 (* t 0.4)) ")")}
       ($ :path {:d leaf-path :fill (if (even? j) "#166534" "#14532d")})
       ($ :path {:d "M2 0 L24 0" :stroke "#052e16" :strokeWidth 1}))))

(defn- thorns [{:keys [curve]} i]
  (for [[j t] (map-indexed vector [0.08 0.3 0.54 0.78])
        :let [{:keys [x y angle]} (bezier curve t)
              side (if (odd? (+ i j)) 1 -1)]]
    ($ :path {:key (str "thorn" i "-" j)
              :d thorn-path
              :fill "#3f2a1d"
              :transform (str "translate(" x " " y ") rotate(" (+ angle (* side 70)) ")")})))

(def berries [[96 52 4] [104 60 3.5] [52 98 4] [60 106 3.5] [150 128 3.5] [128 150 3]])

(defui corner [{:keys [class]}]
  ($ :svg {:viewBox "0 0 320 320" :class (str "absolute h-44 w-44 md:h-72 md:w-72 opacity-90 " class)}
     (for [[i b] (map-indexed vector branches)]
       ($ :path {:key (str "branch" i) :d (curve-path (:curve b)) :stroke "#2b1d14" :strokeWidth (:width b)
                 :fill "none" :strokeLinecap "round"}))
     (for [[i b] (map-indexed vector branches)]
       ($ :g {:key (str "deco" i)}
          (thorns b i)
          (leaves b i)))
     (for [[i [x y r]] (map-indexed vector berries)]
       ($ :circle {:key (str "berry" i) :cx x :cy y :r r :fill "#7f1d1d" :stroke "#450a0a" :strokeWidth 1}))))

(defui thorn-frame []
  ($ :div {:class "pointer-events-none absolute inset-0" :aria-hidden true}
     ($ corner {:class "left-0 top-0"})
     ($ corner {:class "right-0 top-0 -scale-x-100"})
     ($ corner {:class "bottom-0 left-0 -scale-y-100"})
     ($ corner {:class "bottom-0 right-0 -scale-100"})))
