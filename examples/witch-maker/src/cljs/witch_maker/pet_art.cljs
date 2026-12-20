(ns witch-maker.pet-art
  "The pets drawn in the same flat style as the wizard. Each drawing sits in a
  100x100 box with its feet on the ground line at y=98, facing right."
  (:require [uix.core :refer [$ defui]]))

(defn- eye [cx cy r]
  ($ :g {:key (str cx "-" cy)}
     ($ :circle {:cx cx :cy cy :r r :fill "#1c1917"})
     ($ :circle {:cx (+ cx (* r 0.35)) :cy (- cy (* r 0.35)) :r (* r 0.35) :fill "#ffffff"})))

(defn- wing
  "A wing that flaps from its shoulder `pivot` between the angles `up` and
  `down` when the pet is drawn inside a .flying box; elsewhere it keeps still.
  :kind \"glide\" flaps a few times and then glides with the wings spread."
  [{:keys [pivot up down delay kind]} drawing]
  ($ :g {:class (str "wing " (when (= kind "glide") "wing-glide"))
         :style {:transformBox    "view-box"
                 :transformOrigin pivot
                 "--up"           up
                 "--down"         down
                 :animationDelay  delay}}
     drawing))

(defui dragon []
  ($ :<>
     ;; far wing, behind the body
     (wing {:pivot "44px 54px" :up "8deg" :down "-48deg" :delay "-0.06s"}
           ($ :path {:d "M44 54 Q40 26 24 22 Q32 32 30 40 Q38 40 38 50 Q42 48 44 54 Z" :fill "#7f1d1d"}))
     ;; tail, curling in flight
     ($ :g {:class "tail" :style {:transformBox "view-box" :transformOrigin "32px 86px"}}
        ($ :path {:d "M30 90 Q6 92 8 72 Q10 60 20 64 Q14 72 20 80 Q26 84 34 82 Z" :fill "#b91c1c"})
        ($ :path {:d "M8 62 l-6 -6 8 1 Z" :fill "#7f1d1d"}))
     ;; near wing
     (wing {:pivot "40px 52px" :up "12deg" :down "-55deg"}
           ($ :path {:d "M40 52 Q30 24 14 26 Q24 34 22 42 Q30 40 32 50 Q36 46 40 52 Z" :fill "#9f1239"}))
     ;; body and belly
     ($ :ellipse {:cx 46 :cy 76 :rx 22 :ry 20 :fill "#dc2626"})
     ($ :ellipse {:cx 54 :cy 80 :rx 11 :ry 14 :fill "#fca5a5"})
     ;; legs
     ($ :ellipse {:cx 38 :cy 94 :rx 9 :ry 5 :fill "#b91c1c"})
     ($ :ellipse {:cx 58 :cy 95 :rx 8 :ry 4 :fill "#b91c1c"})
     ;; neck and head
     ($ :path {:d "M50 62 Q56 48 62 44 L70 52 Q62 58 60 70 Z" :fill "#dc2626"})
     ($ :ellipse {:cx 68 :cy 42 :rx 15 :ry 12 :fill "#dc2626"})
     ($ :ellipse {:cx 80 :cy 46 :rx 9 :ry 7 :fill "#ef4444"})
     ($ :circle {:cx 85 :cy 44 :r 1.5 :fill "#7f1d1d"})
     ;; horns and spikes
     ($ :path {:d "M60 33 L54 20 L64 30 Z M68 31 L68 18 L73 31 Z" :fill "#fde68a"})
     ($ :path {:d "M40 57 l2 -7 4 6 Z M32 62 l1 -7 4 5 Z" :fill "#7f1d1d"})
     (eye 70 39 3.2)
     ;; a little puff of smoke
     ($ :circle {:cx 94 :cy 40 :r 3 :fill "#d6d3d1" :opacity 0.7})))

(defui frog []
  ($ :<>
     ;; back leg
     ($ :ellipse {:cx 30 :cy 86 :rx 18 :ry 11 :fill "#15803d"})
     ($ :ellipse {:cx 24 :cy 96 :rx 12 :ry 3 :fill "#166534"})
     ;; body
     ($ :ellipse {:cx 50 :cy 76 :rx 28 :ry 20 :fill "#22c55e"})
     ($ :ellipse {:cx 58 :cy 82 :rx 16 :ry 12 :fill "#bbf7d0"})
     ;; front legs
     ($ :path {:d "M62 86 L66 97 L76 97" :stroke "#15803d" :strokeWidth 5 :fill "none" :strokeLinecap "round"})
     ;; eyes on top of the head
     ($ :circle {:cx 50 :cy 54 :r 10 :fill "#22c55e"})
     ($ :circle {:cx 70 :cy 56 :r 10 :fill "#22c55e"})
     ($ :circle {:cx 50 :cy 53 :r 6.5 :fill "#fef9c3"})
     ($ :circle {:cx 70 :cy 55 :r 6.5 :fill "#fef9c3"})
     (eye 51 53 3.5)
     (eye 71 55 3.5)
     ;; smile and spots
     ($ :path {:d "M58 70 Q70 76 80 68" :stroke "#14532d" :strokeWidth 2 :fill "none" :strokeLinecap "round"})
     ($ :circle {:cx 34 :cy 70 :r 3 :fill "#15803d"})
     ($ :circle {:cx 42 :cy 64 :r 2 :fill "#15803d"})))

(defui owl []
  ($ :<>
     ;; body
     ($ :ellipse {:cx 50 :cy 66 :rx 26 :ry 30 :fill "#92400e"})
     ($ :ellipse {:cx 50 :cy 74 :rx 16 :ry 20 :fill "#fde68a"})
     ($ :path {:d "M42 66 l4 4 4 -4 4 4 4 -4 M42 76 l4 4 4 -4 4 4 4 -4 M44 86 l3 3 3 -3 3 3 3 -3"
               :stroke "#b45309" :strokeWidth 1.5 :fill "none"})
     ;; wings folded at rest, spread wide in flight
     ($ :g {:class "folded-wings"}
        ($ :path {:d "M24 58 Q16 76 26 92 Q32 78 30 60 Z" :fill "#78350f"})
        ($ :path {:d "M76 58 Q84 76 74 92 Q68 78 70 60 Z" :fill "#78350f"}))
     ($ :g {:class "spread-wings"}
        (wing {:pivot "30px 62px" :up "34deg" :down "-26deg" :kind "glide"}
              ($ :<>
              ($ :path {:d "M30 60 Q14 44 -6 50 Q0 56 -2 62 Q6 62 6 68 Q14 66 14 74 Q22 70 30 76 Z" :fill "#78350f"})
              ($ :path {:d "M4 58 Q16 58 26 66 M8 66 Q18 66 26 72" :stroke "#451a03" :strokeWidth 1.5 :fill "none"})))
        (wing {:pivot "70px 62px" :up "-34deg" :down "26deg" :kind "glide"}
              ($ :<>
              ($ :path {:d "M70 60 Q86 44 106 50 Q100 56 102 62 Q94 62 94 68 Q86 66 86 74 Q78 70 70 76 Z" :fill "#78350f"})
              ($ :path {:d "M96 58 Q84 58 74 66 M92 66 Q82 66 74 72" :stroke "#451a03" :strokeWidth 1.5 :fill "none"}))))
     ;; ear tufts
     ($ :path {:d "M28 40 L26 24 L38 36 Z M72 40 L74 24 L62 36 Z" :fill "#78350f"})
     ;; face disc and eyes
     ($ :ellipse {:cx 40 :cy 46 :rx 11 :ry 10 :fill "#fef3c7"})
     ($ :ellipse {:cx 60 :cy 46 :rx 11 :ry 10 :fill "#fef3c7"})
     ($ :circle {:cx 40 :cy 46 :r 6.5 :fill "#f59e0b"})
     ($ :circle {:cx 60 :cy 46 :r 6.5 :fill "#f59e0b"})
     (eye 41 46 3.8)
     (eye 61 46 3.8)
     ($ :path {:d "M46 53 L54 53 L50 61 Z" :fill "#ea580c"})
     ;; feet
     ($ :path {:d "M40 95 l-3 4 M42 95 l0 4 M44 95 l3 4 M56 95 l-3 4 M58 95 l0 4 M60 95 l3 4"
               :stroke "#ea580c" :strokeWidth 2.5 :strokeLinecap "round"})))

(defui spider []
  ($ :<>
     ;; legs, four on each side
     (for [[i d] (map-indexed vector
                              ["M44 74 Q30 56 14 62 L6 98" "M44 78 Q26 66 12 76 L4 98"
                               "M46 82 Q32 80 20 88 L14 98" "M48 86 Q40 90 30 94 L26 98"
                               "M58 74 Q72 56 86 60 L94 98" "M58 78 Q76 66 90 74 L98 98"
                               "M56 82 Q70 80 82 88 L88 98" "M54 86 Q62 90 72 94 L76 98"])]
       ($ :path {:key i :d d :stroke "#3b0764" :strokeWidth 3.5 :fill "none" :strokeLinecap "round" :strokeLinejoin "round"}))
     ;; abdomen and head
     ($ :ellipse {:cx 40 :cy 70 :rx 20 :ry 17 :fill "#4c1d95"})
     ($ :path {:d "M32 64 Q40 58 48 64 Q40 72 32 64 Z" :fill "#a78bfa" :opacity 0.7})
     ($ :circle {:cx 62 :cy 76 :r 12 :fill "#5b21b6"})
     ;; many eyes
     ($ :circle {:cx 64 :cy 72 :r 2.6 :fill "#f87171"})
     ($ :circle {:cx 70 :cy 73 :r 2.6 :fill "#f87171"})
     ($ :circle {:cx 66 :cy 78 :r 1.6 :fill "#f87171"})
     ($ :circle {:cx 71 :cy 79 :r 1.6 :fill "#f87171"})
     ;; fangs
     ($ :path {:d "M68 86 l-1 5 M72 85 l1 5" :stroke "#e9d5ff" :strokeWidth 2 :strokeLinecap "round"})))

(defui mouse []
  ($ :<>
     ;; tail
     ($ :path {:d "M26 90 Q4 92 8 74 Q12 62 4 56" :stroke "#f9a8d4" :strokeWidth 3 :fill "none" :strokeLinecap "round"})
     ;; body
     ($ :path {:d "M24 96 Q18 66 44 58 Q66 54 70 76 Q72 96 58 98 Z" :fill "#9ca3af"})
     ($ :ellipse {:cx 54 :cy 84 :rx 10 :ry 11 :fill "#e5e7eb"})
     ;; ears
     ($ :circle {:cx 58 :cy 44 :r 12 :fill "#9ca3af"})
     ($ :circle {:cx 58 :cy 44 :r 7.5 :fill "#fbcfe8"})
     ;; head
     ($ :path {:d "M54 52 Q70 46 86 62 Q76 70 60 70 Q50 64 54 52 Z" :fill "#9ca3af"})
     ($ :circle {:cx 87 :cy 62 :r 3.5 :fill "#f472b6"})
     (eye 70 57 3)
     ;; whiskers and paws
     ($ :path {:d "M80 64 L96 60 M80 66 L96 68 M78 67 L92 74" :stroke "#4b5563" :strokeWidth 1})
     ($ :ellipse {:cx 44 :cy 97 :rx 7 :ry 3 :fill "#f9a8d4"})
     ($ :ellipse {:cx 62 :cy 97 :rx 6 :ry 3 :fill "#f9a8d4"})))

(defui black-cat []
  ($ :<>
     ;; tail curling round the front
     ($ :path {:d "M34 92 Q10 90 14 70 Q18 56 28 60" :stroke "#1f2937" :strokeWidth 7 :fill "none" :strokeLinecap "round"})
     ;; sitting body
     ($ :path {:d "M30 98 Q26 66 46 56 L62 56 Q76 70 72 98 Z" :fill "#1f2937"})
     ($ :path {:d "M48 98 Q46 80 52 70 Q58 80 56 98 Z" :fill "#374151"})
     ;; head and ears
     ($ :circle {:cx 56 :cy 44 :r 17 :fill "#1f2937"})
     ($ :path {:d "M42 36 L40 18 L54 30 Z M70 36 L74 18 L60 30 Z" :fill "#1f2937"})
     ($ :path {:d "M44 33 L43 23 L51 30 Z M68 33 L70 23 L63 30 Z" :fill "#fda4af"})
     ;; eyes
     ($ :ellipse {:cx 50 :cy 43 :rx 4.5 :ry 5 :fill "#fde047"})
     ($ :ellipse {:cx 64 :cy 43 :rx 4.5 :ry 5 :fill "#fde047"})
     ($ :ellipse {:cx 50 :cy 43 :rx 1.4 :ry 4 :fill "#111827"})
     ($ :ellipse {:cx 64 :cy 43 :rx 1.4 :ry 4 :fill "#111827"})
     ($ :path {:d "M55 50 L59 50 L57 53 Z" :fill "#fda4af"})
     ($ :path {:d "M48 52 L34 50 M48 54 L34 57 M66 52 L80 50 M66 54 L80 57" :stroke "#9ca3af" :strokeWidth 0.8})
     ;; paws
     ($ :ellipse {:cx 44 :cy 97 :rx 7 :ry 3.5 :fill "#374151"})
     ($ :ellipse {:cx 62 :cy 97 :rx 7 :ry 3.5 :fill "#374151"})))

(defui bat []
  ($ :<>
     ;; wings, half open
     (wing {:pivot "40px 64px" :up "32deg" :down "-30deg"}
           ($ :path {:d "M40 62 Q22 46 4 54 Q10 60 8 66 Q16 64 18 72 Q24 68 28 76 Q32 70 40 74 Z" :fill "#4c1d95"}))
     (wing {:pivot "60px 64px" :up "-32deg" :down "30deg"}
           ($ :path {:d "M60 62 Q78 46 96 54 Q90 60 92 66 Q84 64 82 72 Q76 68 72 76 Q68 70 60 74 Z" :fill "#4c1d95"}))
     ;; body
     ($ :ellipse {:cx 50 :cy 74 :rx 13 :ry 18 :fill "#3b0764"})
     ($ :ellipse {:cx 50 :cy 78 :rx 7 :ry 11 :fill "#6d28d9"})
     ;; head and ears
     ($ :circle {:cx 50 :cy 52 :r 11 :fill "#3b0764"})
     ($ :path {:d "M41 48 L38 32 L48 44 Z M59 48 L62 32 L52 44 Z" :fill "#3b0764"})
     ($ :circle {:cx 46 :cy 51 :r 2.6 :fill "#fde68a"})
     ($ :circle {:cx 54 :cy 51 :r 2.6 :fill "#fde68a"})
     ($ :path {:d "M47 58 l1 3 1 -3 M51 58 l1 3 1 -3" :stroke "#f9fafb" :strokeWidth 1.2 :fill "none"})
     ;; feet
     ($ :path {:d "M45 91 l-2 7 M55 91 l2 7" :stroke "#3b0764" :strokeWidth 3 :strokeLinecap "round"})))

(defui snake []
  ($ :<>
     ;; coils, bottom to top
     ($ :ellipse {:cx 46 :cy 90 :rx 32 :ry 9 :fill "#15803d"})
     ($ :ellipse {:cx 46 :cy 88 :rx 28 :ry 6 :fill "#22c55e"})
     ($ :ellipse {:cx 48 :cy 78 :rx 24 :ry 8 :fill "#15803d"})
     ($ :ellipse {:cx 48 :cy 76 :rx 20 :ry 5 :fill "#22c55e"})
     ($ :ellipse {:cx 50 :cy 67 :rx 16 :ry 7 :fill "#15803d"})
     ($ :ellipse {:cx 50 :cy 65 :rx 12 :ry 4 :fill "#22c55e"})
     ;; neck rising to the head
     ($ :path {:d "M56 64 Q64 50 60 40 L70 38 Q74 52 64 66 Z" :fill "#16a34a"})
     ($ :ellipse {:cx 70 :cy 36 :rx 13 :ry 9 :fill "#22c55e"})
     ($ :path {:d "M58 36 Q70 30 82 36" :stroke "#15803d" :strokeWidth 2 :fill "none"})
     ($ :circle {:cx 72 :cy 33 :r 3 :fill "#fde047"})
     ($ :ellipse {:cx 72 :cy 33 :rx 0.9 :ry 2.6 :fill "#111827"})
     ;; tongue
     ($ :path {:d "M82 38 L92 40 L96 37 M92 40 L96 43" :stroke "#ef4444" :strokeWidth 1.6 :fill "none" :strokeLinecap "round"})
     ;; markings
     ($ :circle {:cx 32 :cy 88 :r 2 :fill "#166534"})
     ($ :circle {:cx 58 :cy 88 :r 2 :fill "#166534"})
     ($ :circle {:cx 40 :cy 76 :r 2 :fill "#166534"})))

(defui unicorn []
  ($ :<>
     ;; tail
     ($ :path {:d "M18 58 Q2 66 6 86 Q12 74 20 70 Q14 82 18 92 Q24 76 24 64 Z" :fill "#c084fc"})
     ;; legs
     (for [[i x] (map-indexed vector [24 34 58 68])]
       ($ :g {:key i}
          ($ :rect {:x x :y 70 :width 7 :height 24 :rx 3 :fill "#f5f5f4"})
          ($ :rect {:x x :y 92 :width 7 :height 6 :rx 2 :fill "#d6d3d1"})))
     ;; body
     ($ :ellipse {:cx 46 :cy 66 :rx 28 :ry 15 :fill "#fafaf9"})
     ;; neck and head
     ($ :path {:d "M60 60 Q64 40 70 32 L82 38 Q74 48 74 64 Z" :fill "#fafaf9"})
     ($ :ellipse {:cx 80 :cy 34 :rx 9 :ry 8 :fill "#fafaf9"})
     ($ :ellipse {:cx 88 :cy 40 :rx 7 :ry 6 :fill "#fafaf9"})
     ($ :circle {:cx 91 :cy 40 :r 1.2 :fill "#a8a29e"})
     ($ :path {:d "M74 28 L76 20 L80 27 Z" :fill "#fafaf9"})
     ;; horn
     ($ :path {:d "M82 27 L90 8 L86 29 Z" :fill "#fbbf24"})
     ($ :path {:d "M84 22 L88 21 M83 25 L87 24 M85 18 L88 17" :stroke "#d97706" :strokeWidth 1})
     ;; mane
     ($ :path {:d "M72 28 Q62 34 64 46 Q58 40 60 54 Q66 44 70 46 Q68 36 76 32 Z" :fill "#f472b6"})
     ($ :path {:d "M74 26 Q66 26 66 34" :stroke "#a78bfa" :strokeWidth 4 :fill "none" :strokeLinecap "round"})
     (eye 82 33 2.4)))

(def drawings
  {"dragon" dragon "frog" frog "owl" owl "spider" spider "mouse" mouse
   "cat" black-cat "bat" bat "snake" snake "unicorn" unicorn})

(defui pet-figure
  "The drawing of `pet`. Size and position come from `class`."
  [{:keys [pet class]}]
  (when-let [drawing (get drawings (:id pet))]
    ($ :svg {:viewBox "0 0 100 100" :class class :overflow "visible" :role "img" :aria-label (:name pet)}
       ($ drawing))))
