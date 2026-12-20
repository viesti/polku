(ns witch-maker.villagers
  "The people of the village: how they look, and how they wander the cobbled
  paths, stop to rest and now and then go into their own homes."
  (:require [uix.core :refer [$ defui]]))

;; --- Who lives here -------------------------------------------------------------

;; :home is the id of the building they live in (see witch-maker.village).
(def folk
  [{:id :smith     :name "Seppä"      :home :smithy :look :smith     :greeting "Tuo varusteet korjattavaksi!"}
   {:id :merchant  :name "Kauppias"   :home :shop   :look :merchant  :greeting "Tuoreita sieniä tänään!"}
   {:id :miller    :name "Mylläri"    :home :home1  :look :miller    :greeting "Mylly jauhaa, leipä paistuu."}
   {:id :fisher    :name "Kalastaja"  :home :home2  :look :fisher    :greeting "Hauki nappasi aamulla!"}
   {:id :weaver    :name "Kutoja"     :home :home3  :look :weaver    :greeting "Kudon sinulle vielä viitan."}
   {:id :shepherd  :name "Paimen"     :home :home5  :look :shepherd  :greeting "Oletko nähnyt lampaitani?"}
   {:id :herbwitch :name "Yrttinoita" :home :home6  :look :herbwitch :greeting "Metsässä kasvaa voimayrttejä."}])

;; --- Where they can walk ----------------------------------------------------------
;; Points on the paths and the doors, and which of them are joined by a path.
;; Going round the well takes the top or the bottom of the square.

(def nodes
  {:m0 [80 680] :m1 [295 680] :m2 [640 680] :ml [760 690] :mr [1040 690]
   :m3 [1210 680] :m4 [1565 680] :m5 [1720 680]
   :pt [900 575] :pb [900 790] :n0 [900 130] :s0 [900 1045]
   :l0 [315 1045] :l1 [675 1045] :l2 [1215 1045] :l3 [1545 1045]
   ;; doors
   :shop [640 572] :smithy [1210 572] :home1 [295 482] :home2 [1565 492]
   :home3 [315 972] :home5 [1215 972] :home6 [1545 962]})

(def edges
  [[:m0 :m1] [:m1 :m2] [:m2 :ml] [:ml :pt] [:ml :pb] [:pt :mr] [:pb :mr] [:mr :m3] [:m3 :m4] [:m4 :m5]
   [:pt :n0] [:pb :s0] [:l0 :l1] [:l1 :s0] [:s0 :l2] [:l2 :l3]
   [:shop :m2] [:smithy :m3] [:home1 :m1] [:home2 :m4] [:home3 :l0] [:home5 :l2] [:home6 :l3]])

(def neighbours
  (reduce (fn [m [a b]] (-> m (update a (fnil conj []) b) (update b (fnil conj []) a))) {} edges))

(def street-nodes [:m0 :m1 :m2 :ml :mr :m3 :m4 :m5 :pt :pb :n0 :s0 :l0 :l1 :l2 :l3])

(defn- route
  "The nodes to walk through from `from` to `to`, breadth first."
  [from to]
  (loop [queue #queue [[from]] seen #{from}]
    (when-let [path (peek queue)]
      (let [here (peek path)]
        (if (= here to)
          (vec (rest path))
          (let [nexts (remove seen (neighbours here))]
            (recur (into (pop queue) (map #(conj path %)) nexts)
                   (into seen nexts))))))))

;; --- Wandering ----------------------------------------------------------------------

(def walk-speed 70) ; pixels per second

(defn start
  "Everyone starts at home, some of them still indoors for a moment."
  []
  (vec (for [{:keys [id home] :as v} folk]
         (assoc v :node home :pos (nodes home) :route [] :facing 1
                  :inside? (< (rand) 0.8) :wait (+ 300 (rand-int 15000))))))

(defn- plan-next
  "Either head home and go in, or wander to some spot on the streets."
  [{:keys [node home] :as v}]
  (if (and (< (rand) 0.67) (not= node home))
    (assoc v :route (route node home) :enter? true)
    (let [to (rand-nth (remove #{node} street-nodes))]
      (assoc v :route (route node to) :enter? false))))

(defn- arrive [{:keys [enter?] :as v}]
  (if enter?
    (assoc v :inside? true :enter? false :wait (+ 12000 (rand-int 13000)))
    (assoc v :wait (+ 600 (rand-int 2600)))))

(defn step
  "Moves one villager on by `dt` seconds."
  [{:keys [wait inside? route pos] :as v} dt]
  (cond
    (pos? wait)
    (assoc v :wait (- wait (* 1000 dt)) :walking? false)

    inside?
    (assoc v :inside? false :wait 400)

    (empty? route)
    (plan-next v)

    :else
    (let [[x y]   pos
          [tx ty] (nodes (first route))
          dx (- tx x) dy (- ty y)
          dist (js/Math.hypot dx dy)
          d    (* walk-speed dt)]
      (if (<= dist d)
        (let [v (assoc v :pos [tx ty] :node (first route) :route (subvec route 1))]
          (if (empty? (:route v)) (arrive v) v))
        (assoc v
               :pos [(+ x (* d (/ dx dist))) (+ y (* d (/ dy dist)))]
               :facing (cond (> dx 1) 1 (< dx -1) -1 :else (:facing v))
               :walking? true)))))

;; --- Looks ---------------------------------------------------------------------------
;; In a 100x150 box with the feet at the bottom, facing right like the wizard.

(def skin "#f1c6a0")

(def looks
  {:smith     {:tunic "#57534e" :dark "#292524" :hair "#1c1917"}
   :merchant  {:tunic "#15803d" :dark "#14532d" :hair "#78350f"}
   :miller    {:tunic "#f5f5f4" :dark "#a8a29e" :hair "#a16207"}
   :fisher    {:tunic "#1d4ed8" :dark "#1e3a8a" :hair "#713f12"}
   :weaver    {:tunic "#be123c" :dark "#881337" :hair "#facc15"}
   :shepherd  {:tunic "#92400e" :dark "#451a03" :hair "#d6d3d1"}
   :herbwitch {:tunic "#166534" :dark "#052e16" :hair "#e5e7eb"}
   ;; only met in cages on the forest path
   :baker     {:tunic "#fde68a" :dark "#b45309" :hair "#7c2d12"}
   :farmer    {:tunic "#e0f2fe" :dark "#0c4a6e" :hair "#a16207"}
   :noble     {:tunic "#6b21a8" :dark "#3b0764" :hair "#fef3c7"}})

(defn- outfit
  "Clothes drawn over the tunic, different for everyone."
  [look]
  (case look
    ;; short sleeves and trousers
    :smith     ($ :g
                  ($ :path {:d "M36 56 L64 56 L66 64 L34 64 Z" :fill "#78716c"})
                  ($ :path {:d "M40 118 L49 118 L49 124 L40 124 Z M51 118 L60 118 L60 124 L51 124 Z" :fill "#1c1917"}))
    ;; a buttoned waistcoat and a cape
    :merchant  ($ :g
                  ($ :path {:d "M36 56 Q24 90 30 122 L34 122 L38 60 Z M64 56 Q76 90 70 122 L66 122 L62 60 Z" :fill "#7f1d1d"})
                  ($ :path {:d "M42 58 L58 58 L60 100 L40 100 Z" :fill "#a16207"})
                  (for [y [66 76 86 96]] ($ :circle {:key y :cx 50 :cy y :r 1.8 :fill "#fde047"})))
    ;; a floury apron
    :miller    ($ :g
                  ($ :path {:d "M38 62 L62 62 L66 120 L34 120 Z" :fill "#fafaf9" :stroke "#d6d3d1" :strokeWidth 1.5})
                  (for [[x y] [[42 80] [56 92] [47 108] [60 74]]] ($ :circle {:key x :cx x :cy y :r 2.5 :fill "#e7e5e4"})))
    ;; a striped woollen jumper
    :fisher    ($ :g (for [y [62 72 82 98 108]]
                       ($ :path {:key y :d (str "M" (- 37 (/ (- y 56) 9)) " " y " H" (+ 63 (/ (- y 56) 9))) :stroke "#f8fafc" :strokeWidth 4})))
    ;; a polka-dot dress
    :weaver    ($ :g (for [[x y] [[42 66] [56 70] [48 82] [38 100] [60 96] [50 112] [34 126] [66 124] [44 132] [58 134]]]
                       ($ :circle {:key (str x y) :cx x :cy y :r 2.6 :fill "#fde68a"})))
    ;; a woolly cloak
    :shepherd  ($ :g
                  ($ :path {:d "M34 56 Q22 92 28 124 L72 124 Q78 92 66 56 Q50 64 34 56 Z" :fill "#e7e5e4" :opacity 0.9})
                  (for [[x y] [[32 80] [68 82] [30 104] [70 106] [36 120] [64 120]]]
                    ($ :circle {:key (str x y) :cx x :cy y :r 5 :fill "#f5f5f4"})))
    ;; patches and a belt pouch
    :herbwitch ($ :g
                  ($ :rect {:x 40 :y 104 :width 10 :height 9 :fill "#a16207" :transform "rotate(-8 45 108)"})
                  ($ :rect {:x 56 :y 120 :width 9 :height 8 :fill "#7c3aed" :transform "rotate(6 60 124)"})
                  ($ :path {:d "M58 92 h10 v10 q-5 4 -10 0 Z" :fill "#78350f"}))
    ;; a white apron and a chef's hat
    :baker     ($ :g
                  ($ :path {:d "M38 60 L62 60 L66 122 L34 122 Z" :fill "#ffffff" :stroke "#e5e7eb" :strokeWidth 1.5})
                  ($ :path {:d "M38 30 Q34 12 44 14 Q50 4 56 14 Q66 12 62 30 Z" :fill "#ffffff" :stroke "#e5e7eb" :strokeWidth 1.5}))
    ;; dungarees and a straw hat
    :farmer    ($ :g
                  ($ :path {:d "M40 66 L60 66 L62 92 L72 124 L28 124 L38 92 Z" :fill "#1d4ed8"})
                  ($ :path {:d "M40 66 L38 56 M60 66 L62 56" :stroke "#1d4ed8" :strokeWidth 4})
                  ($ :ellipse {:cx 50 :cy 28 :rx 24 :ry 6 :fill "#facc15" :stroke "#ca8a04" :strokeWidth 1.5})
                  ($ :path {:d "M38 28 Q50 12 62 28 Z" :fill "#fde047" :stroke "#ca8a04" :strokeWidth 1.5}))
    ;; a purple cloak with gold trim and a feathered hat
    :noble     ($ :g
                  ($ :path {:d "M34 56 Q20 96 26 126 L32 126 L40 60 Z M66 56 Q80 96 74 126 L68 126 L60 60 Z" :fill "#4c1d95" :stroke "#facc15" :strokeWidth 1.5})
                  ($ :path {:d "M44 58 L56 58 L50 70 Z" :fill "#ffffff"})
                  ($ :ellipse {:cx 50 :cy 26 :rx 18 :ry 5 :fill "#3b0764"})
                  ($ :path {:d "M38 26 Q50 12 62 26 Z" :fill "#581c87"})
                  ($ :path {:d "M58 20 Q74 2 82 8 Q72 12 62 24 Z" :fill "#f87171"}))
    nil))

(defn- prop [look]
  (case look
    :smith     ($ :g
                  ;; leather apron and a hammer
                  ($ :path {:d "M38 70 L62 70 L66 122 L34 122 Z" :fill "#7c4a1e"})
                  ($ :rect {:x 72 :y 74 :width 4 :height 30 :fill "#78350f"})
                  ($ :rect {:x 66 :y 68 :width 16 :height 10 :rx 2 :fill "#71717a"})
                  ($ :circle {:cx 44 :cy 40 :r 1.6 :fill "#44403c" :opacity 0.6})
                  ($ :circle {:cx 56 :cy 46 :r 1.4 :fill "#44403c" :opacity 0.6}))
    :merchant  ($ :g
                  ($ :ellipse {:cx 50 :cy 26 :rx 15 :ry 6 :fill "#ca8a04"})
                  ($ :circle {:cx 70 :cy 100 :r 7 :fill "#a16207"})
                  ($ :path {:d "M66 96 h8" :stroke "#fde047" :strokeWidth 2}))
    :miller    ($ :g
                  ($ :path {:d "M34 28 Q50 14 66 28 L64 34 L36 34 Z" :fill "#ffffff"})
                  ;; a flour sack on the shoulder
                  ($ :ellipse {:cx 28 :cy 62 :rx 13 :ry 16 :fill "#e7e5e4" :stroke "#a8a29e" :strokeWidth 2})
                  ($ :path {:d "M22 52 Q28 48 34 52" :stroke "#a8a29e" :strokeWidth 2 :fill "none"}))
    :fisher    ($ :g
                  ($ :ellipse {:cx 50 :cy 30 :rx 22 :ry 6 :fill "#ca8a04"})
                  ($ :path {:d "M40 30 Q50 16 60 30 Z" :fill "#a16207"})
                  ;; fishing rod
                  ($ :path {:d "M70 104 L96 20" :stroke "#78350f" :strokeWidth 3})
                  ($ :path {:d "M96 20 Q99 50 92 66" :stroke "#e5e7eb" :strokeWidth 1 :fill "none"}))
    :weaver    ($ :g
                  ($ :circle {:cx 50 :cy 24 :r 8 :fill "#facc15"})
                  ;; shawl
                  ($ :path {:d "M32 62 Q50 82 68 62 L64 58 Q50 70 36 58 Z" :fill "#7c3aed"})
                  ($ :path {:d "M50 76 l-4 10 M50 76 l4 10" :stroke "#7c3aed" :strokeWidth 2}))
    :shepherd  ($ :g
                  ;; hood and crook
                  ($ :path {:d "M32 46 Q32 20 50 20 Q68 20 68 46 L62 40 Q50 30 38 40 Z" :fill "#78350f"})
                  ($ :path {:d "M76 146 L76 34 Q76 22 86 24 Q94 28 88 38" :stroke "#a16207" :strokeWidth 4 :fill "none"}))
    :herbwitch ($ :g
                  ($ :path {:d "M32 30 L58 6 L68 30 Z" :fill "#052e16"})
                  ($ :ellipse {:cx 50 :cy 30 :rx 22 :ry 5 :fill "#052e16"})
                  ;; basket of herbs
                  ($ :path {:d "M62 98 h20 l-3 14 h-14 Z" :fill "#a16207" :stroke "#713f12" :strokeWidth 1.5})
                  ($ :path {:d "M66 98 Q72 84 78 98" :stroke "#713f12" :strokeWidth 2 :fill "none"})
                  ($ :circle {:cx 68 :cy 96 :r 3 :fill "#4ade80"})
                  ($ :circle {:cx 75 :cy 95 :r 3 :fill "#a3e635"}))
    nil))

(defui villager
  "One villager; `walking?` makes the legs step."
  [{:keys [look walking?]}]
  (let [{:keys [tunic dark hair]} (looks look)
        long? (#{:weaver :herbwitch :noble} look)
        leg   (fn [x delay]
                ($ :rect {:x x :y 118 :width 9 :height 28 :rx 3 :fill "#3f2a14"
                          :style {:transformBox "fill-box" :transformOrigin "top center"
                                  :animation (when walking? (str "villager-leg 0.5s ease-in-out " delay "s infinite"))}}))]
    ($ :svg {:viewBox "0 0 100 150" :class "h-full w-auto overflow-visible"}
       (leg 38 0)
       (leg 53 -0.25)
       ;; tunic or long dress
       ($ :path {:d (if long? "M36 56 L64 56 L76 140 L24 140 Z" "M36 56 L64 56 L72 124 L28 124 Z") :fill tunic})
       ($ :path {:d (if long? "M24 140 L76 140 L74 134 L26 134 Z" "M28 124 L72 124 L71 118 L29 118 Z") :fill dark})
       ($ :rect {:x 33 :y 88 :width 34 :height 5 :fill dark})
       (outfit look)
       ;; arms
       ($ :path {:d "M38 58 Q26 76 30 100" :stroke dark :strokeWidth 9 :strokeLinecap "round" :fill "none"})
       ($ :path {:d "M62 58 Q74 76 70 100" :stroke dark :strokeWidth 9 :strokeLinecap "round" :fill "none"})
       ($ :circle {:cx 30 :cy 102 :r 5 :fill skin})
       ($ :circle {:cx 70 :cy 102 :r 5 :fill skin})
       ;; head
       ($ :circle {:cx 50 :cy 40 :r 15 :fill skin})
       ($ :path {:d "M35 38 Q36 22 50 22 Q64 22 65 38 Q58 30 50 31 Q42 30 35 38 Z" :fill hair})
       ($ :circle {:cx 55 :cy 39 :r 1.8 :fill "#1c1917"})
       ($ :circle {:cx 62 :cy 39 :r 1.8 :fill "#1c1917"})
       ($ :path {:d "M54 47 Q58 50 62 47" :stroke "#7c2d12" :strokeWidth 1.5 :fill "none"})
       (when (#{:smith :shepherd} look)
         ($ :path {:d "M38 44 Q50 66 62 44 Q56 50 50 50 Q44 50 38 44 Z" :fill hair}))
       (prop look))))
