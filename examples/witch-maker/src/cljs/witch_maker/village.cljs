(ns witch-maker.village
  "The village, seen from above: the wizard walks its cobbled paths with an
  arrow pad or the arrow keys, and buys things in the shop and the smithy."
  (:require [uix.core :as uix :refer [$ defui use-state use-effect use-ref use-memo]]
            [witch-maker.elements :refer [gold wizard-colors]]
            [witch-maker.items :as items]
            [witch-maker.audio :as audio]
            [witch-maker.pet-art :refer [pet-figure]]
            [witch-maker.ui :refer [flight gold-button pet-motion sound-toggle]]
            [witch-maker.villagers :as villagers]
            [witch-maker.wizard :refer [wizard]]))

;; --- The map -------------------------------------------------------------------

(def world-w 1800)
(def world-h 1300)
(def speed 260)       ; pixels per second
(def near-distance 120)

;; [x y w h] of the cobbled paths
(def paths
  [[0 640 1800 80]      ; main street
   [120 1010 1560 70]   ; lower lane
   [860 0 80 1300]      ; north-south street
   [600 560 80 90] [1170 560 80 90]                      ; to the shop and the smithy
   [260 470 70 180] [1530 480 70 170]                    ; to the upper houses
   [280 960 70 60] [640 940 70 80] [1180 960 70 60] [1510 950 70 70]]) ; lower houses

;; Buildings in a three-quarter view. :x :y :w :h is the whole drawing and is
;; also what the wizard cannot walk through; the door is at the bottom middle.
(def buildings
  [{:id :shop   :kind :shop   :name "Kauppa"      :x 500  :y 360 :w 280 :h 200 :roof "#1e3a8a"}
   {:id :smithy :kind :smithy :name "Sepänpaja"   :x 1080 :y 360 :w 260 :h 200 :roof "#3f3f46"}
   {:id :home1  :kind :home   :name "Myllärin talo"   :x 190  :y 310 :w 210 :h 160 :roof "#7f1d1d"}
   {:id :home2  :kind :home   :name "Kalastajan mökki" :x 1460 :y 320 :w 210 :h 160 :roof "#14532d"}
   {:id :home3  :kind :home   :name "Kutojan talo"    :x 210  :y 800 :w 210 :h 160 :roof "#9a3412"}
   {:id :wizard :kind :wizard :name "Velhon talo"     :x 570  :y 780 :w 210 :h 160 :roof "#7f1d1d"}
   {:id :home5  :kind :home   :name "Paimenen mökki"  :x 1110 :y 800 :w 210 :h 160 :roof "#4c1d95"}
   {:id :home6  :kind :home   :name "Yrttinoidan maja" :x 1440 :y 790 :w 210 :h 160 :roof "#166534"}])

(def well {:x 900 :y 680 :r 46})

;; Signposts to the forest at both ends of the north-south street. :at is
;; where the wizard has to stand to see the way out.
(def signposts
  [{:id :north :x 985 :y 30 :at [900 90] :to :forest}
   {:id :south :x 985 :y 1190 :at [900 1255] :to :forest}
   ;; at the west end of the main street, pointing the way to the temple
   {:id :west :x 120 :y 568 :at [70 680] :to :temple}])

(defn- signpost-near [[px py]]
  (some (fn [{[sx sy] :at :as sign}] (when (< (js/Math.hypot (- px sx) (- py sy)) 110) sign)) signposts))

;; The wizard steps out of the wizard's house on coming to the village.
(def start-pos [675 985])

(defn- door [{:keys [x y w h]}] [(+ x (/ w 2)) (+ y h 10)])

(defn- blocked? [[px py]]
  (or (< px 20) (> px (- world-w 20)) (< py 60) (> py (- world-h 10))
      (some (fn [{:keys [x y w h]}] (and (< (- x 18) px (+ x w 18)) (< (+ y 30) py (+ y h 8)))) buildings)
      (let [dx (- px (:x well)) dy (- py (:y well))] (< (+ (* dx dx) (* dy dy)) (* 60 60)))))

(defn- nearest-building [[px py]]
  (->> buildings
       (map (fn [b] (let [[dx dy] (door b)
                          d (js/Math.hypot (- px dx) (- py dy))]
                      [d b])))
       (filter (fn [[d]] (< d near-distance)))
       (sort-by first)
       first
       second))

;; --- Drawings --------------------------------------------------------------------

(defn- rng
  "A small repeatable random generator, so the scenery stays put."
  [seed]
  (let [s (volatile! seed)]
    (fn [] (vswap! s #(mod (+ (* % 9301) 49297) 233280)) (/ @s 233280))))

(defui grass []
  (let [r (rng 7)]
    ($ :g
       ($ :rect {:width world-w :height world-h :fill "#1f3d1f"})
       (for [i (range 260)]
         (let [x (* (r) world-w) y (* (r) world-h)]
           ($ :path {:key i :d (str "M" x " " y " l-3 -9 M" x " " y " l2 -11 M" x " " y " l6 -8")
                     :stroke (if (even? i) "#2f5d2f" "#3a6b33") :strokeWidth 2 :strokeLinecap "round"})))
       (for [i (range 40)]
         (let [x (* (r) world-w) y (* (r) world-h)]
           ($ :circle {:key (str "f" i) :cx x :cy y :r 3.5 :fill (["#fde68a" "#f9a8d4" "#c4b5fd" "#fca5a5"] (mod i 4))}))))))

(defui cobbles []
  ($ :g
     ($ :defs
        ($ :pattern {:id "cobble" :width 34 :height 26 :patternUnits "userSpaceOnUse"}
           ($ :rect {:width 34 :height 26 :fill "#3b3b44"})
           ($ :ellipse {:cx 9 :cy 7 :rx 8 :ry 6 :fill "#6b6b78"})
           ($ :ellipse {:cx 26 :cy 8 :rx 7 :ry 6 :fill "#5b5b66"})
           ($ :ellipse {:cx 17 :cy 19 :rx 9 :ry 6 :fill "#71717a"})
           ($ :ellipse {:cx 2 :cy 20 :rx 5 :ry 5 :fill "#5b5b66"})
           ($ :ellipse {:cx 33 :cy 20 :rx 5 :ry 5 :fill "#5b5b66"})))
     (for [[i [x y w h]] (map-indexed vector paths)]
       ($ :rect {:key i :x x :y y :width w :height h :rx 14 :fill "url(#cobble)" :stroke "#2a2a30" :strokeWidth 3}))
     ;; the square round the well
     ($ :circle {:cx (:x well) :cy (:y well) :r 140 :fill "url(#cobble)" :stroke "#2a2a30" :strokeWidth 3})))

(defui well-view []
  (let [{:keys [x y r]} well]
    ($ :g
       ($ :ellipse {:cx x :cy (+ y 14) :rx (+ r 6) :ry (* r 0.6) :fill "#000" :opacity 0.3})
       ($ :circle {:cx x :cy y :r r :fill "#57534e" :stroke "#292524" :strokeWidth 4})
       ($ :circle {:cx x :cy y :r (- r 12) :fill "#0c4a6e"})
       ($ :circle {:cx (- x 8) :cy (- y 8) :r 8 :fill "#38bdf8" :opacity 0.4})
       ($ :path {:d (str "M" (- x r) " " (- y 4) " L" (+ x r) " " (- y 4)) :stroke "#78350f" :strokeWidth 6}))))

(defui tree [{:keys [x y s]}]
  ($ :g {:transform (str "translate(" x " " y ") scale(" s ")")}
     ($ :ellipse {:cx 8 :cy 18 :rx 46 :ry 36 :fill "#000" :opacity 0.3})
     ($ :circle {:cx 0 :cy 0 :r 44 :fill "#14532d"})
     ($ :circle {:cx -16 :cy -10 :r 26 :fill "#166534"})
     ($ :circle {:cx 14 :cy -14 :r 22 :fill "#15803d"})
     ($ :circle {:cx 4 :cy 14 :r 20 :fill "#166534"})))

(defui trees []
  (let [r (rng 3)
        spots (concat
               (for [i (range 22)] [(* i 86) (+ 20 (* (r) 30))])
               (for [i (range 22)] [(* i 86) (- world-h 20 (* (r) 20))])
               (for [i (range 12)] [(+ 10 (* (r) 30)) (+ 120 (* i 100))])
               (for [i (range 12)] [(- world-w 10 (* (r) 30)) (+ 120 (* i 100))])
               [[440 200] [760 210] [1060 190] [1340 220] [470 560] [1400 600] [1000 1180] [500 1170]])]
    ($ :g
       (for [[i [x y]] (map-indexed vector spots)
             :when (not (or (< 820 x 1050) (< 620 y 740) (< 990 y 1100)))]
         ($ tree {:key i :x x :y y :s (+ 0.7 (* 0.5 (r)))})))))

(defn- windows [{:keys [x y w h kind]}]
  (let [wy (+ y (* h 0.6))
        [glass glow] (if (= kind :wizard) ["#e9d5ff" "#a855f7"] ["#fde68a" "#f59e0b"])]
    (for [wx [(+ x (* w 0.18)) (+ x (* w 0.7))]]
      ($ :g {:key wx}
         ($ :rect {:x wx :y wy :width (* w 0.13) :height (* h 0.17) :rx 3 :fill glass
                   :style {:filter (str "drop-shadow(0 0 8px " glow ")")}})
         ($ :path {:d (str "M" (+ wx (* w 0.065)) " " wy " v" (* h 0.17) " M" wx " " (+ wy (* h 0.085)) " h" (* w 0.13))
                   :stroke "#78350f" :strokeWidth 2})))))

(defui building [{:keys [x y w h roof kind] :as b}]
  (let [wall-top (+ y (* h 0.45))
        [dx _]   (door b)
        stone?   (= kind :smithy)]
    ($ :g
       ;; shadow
       ($ :ellipse {:cx (+ x (/ w 2) 14) :cy (+ y h 4) :rx (* w 0.55) :ry 22 :fill "#000" :opacity 0.35})
       ;; front wall
       ($ :rect {:x x :y wall-top :width w :height (- (+ y h) wall-top) :fill (if stone? "#57534e" "#a16207")
                 :stroke "#292524" :strokeWidth 3})
       (if stone?
         (for [row (range 4) col (range 7)]
           ($ :rect {:key (str row "-" col) :x (+ x 4 (* col (/ w 7)) (if (odd? row) 14 0)) :y (+ wall-top 6 (* row 26))
                     :width (- (/ w 7) 8) :height 20 :rx 3 :fill "#6b6560" :opacity 0.7}))
         (for [i (range 1 6)]
           ($ :path {:key i :d (str "M" x " " (+ wall-top (* i 20)) " h" w) :stroke "#854d0e" :strokeWidth 2})))
       ;; roof, seen from above at a slant
       ($ :path {:d (str "M" (- x 16) " " (+ wall-top 6) " L" (+ x 24) " " y " L" (+ x w -24) " " y " L" (+ x w 16) " " (+ wall-top 6) " Z")
                 :fill roof :stroke "#1c1917" :strokeWidth 3})
       ($ :path {:d (str "M" (+ x 24) " " (+ y (* h 0.15)) " L" (+ x w -24) " " (+ y (* h 0.15)))
                 :stroke "#000" :strokeWidth 2 :opacity 0.3})
       (for [i (range 1 4)]
         ($ :path {:key i :d (str "M" (- x (* 4 i) -10) " " (+ y (* i (* h 0.11))) " L" (+ x w (* 4 i) -10) " " (+ y (* i (* h 0.11))))
                   :stroke "#000" :strokeWidth 1.5 :opacity 0.25}))
       ;; chimney
       ($ :rect {:x (+ x (* w 0.72)) :y (- y 18) :width 22 :height 34 :fill "#44403c" :stroke "#1c1917" :strokeWidth 2})
       ;; windows and door
       (windows b)
       ($ :path {:d (str "M" (- dx 18) " " (+ y h) " v-42 q18 -16 36 0 v42 Z") :fill "#451a03" :stroke "#1c1917" :strokeWidth 2})
       ($ :circle {:cx (+ dx 10) :cy (+ y h -20) :r 2.5 :fill "#fbbf24"})
       (case kind
         :shop ($ :g
                  ;; striped awning and a crate of mushrooms
                  (for [i (range 8)]
                    ($ :path {:key i :d (let [sx (+ x 20 (* i (/ (- w 40) 8)))]
                                          (str "M" sx " " (+ wall-top 2) " h" (/ (- w 40) 8) " l-4 22 h" (- (- (/ (- w 40) 8) 8)) " Z"))
                              :fill (if (even? i) "#fef3c7" "#b91c1c")}))
                  ($ :rect {:x (+ x w -58) :y (+ y h -26) :width 44 :height 24 :fill "#92400e" :stroke "#451a03" :strokeWidth 2})
                  ($ :circle {:cx (+ x w -46) :cy (+ y h -28) :r 7 :fill "#dc2626"})
                  ($ :circle {:cx (+ x w -28) :cy (+ y h -28) :r 7 :fill "#dc2626"}))
         :smithy ($ :g
                    ;; forge glow and an anvil by the door
                    ($ :rect {:x (+ x 16) :y (+ y h -46) :width 40 :height 30 :rx 4 :fill "#f97316"
                              :style {:filter "drop-shadow(0 0 12px #f97316)" :animation "flicker 0.4s infinite"}})
                    ($ :path {:d (str "M" (+ x w -70) " " (+ y h -8) " h34 l-6 -10 h10 l4 -10 h-46 l6 10 h4 Z") :fill "#27272a"}))
         :wizard ($ :g
                    ;; a pennant with a star on the roof, and stars round the door
                    ($ :path {:d (str "M" (+ x 50) " " (+ y 4) " v-46") :stroke "#78350f" :strokeWidth 4})
                    ($ :path {:d (str "M" (+ x 52) " " (- y 42) " q22 6 40 2 q-14 8 -6 18 q-16 -4 -34 2 Z") :fill "#6d28d9"
                              :style {:transformBox "fill-box" :transformOrigin "left center" :animation "pennant-wave 1.6s ease-in-out infinite alternate"}})
                    ($ :path {:d (str "M" (+ x 70) " " (- y 38) " l2 5 5 .5 -4 3.5 1 5 -4 -2.5 -4 2.5 1 -5 -4 -3.5 5 -.5 Z") :fill "#fde047"})
                    (for [[i [sx sy]] (map-indexed vector [[-30 -50] [26 -54] [-34 -20] [30 -24]])]
                      ($ :circle {:key i :cx (+ dx sx) :cy (+ y h sy) :r 2.5 :fill "#fde047"
                                  :style {:animation (str "flicker 1.4s " (* i 0.3) "s infinite")}})))
         nil)
       ;; smoke from the chimney
       (for [i (range 3)]
         ($ :circle {:key (str "smoke" i) :cx (+ x (* w 0.72) 11) :cy (- y 26) :r (+ 8 (* i 3)) :fill "#a8a29e" :opacity 0.35
                     :style {:animation (str "rise-up 3s " i "s ease-out infinite")}})))))

(defui signpost [{:keys [x y to]}]
  (let [temple? (= to :temple)]
    ($ :g
       ($ :ellipse {:cx (+ x 6) :cy (+ y 66) :rx 20 :ry 6 :fill "#000" :opacity 0.3})
       ($ :rect {:x (- x 4) :y y :width 8 :height 66 :fill "#78350f" :stroke "#3f220b" :strokeWidth 2})
       ;; the board points right to the forest, left to the temple
       ($ :path {:d (if temple?
                      (str "M" (+ x 46) " " (+ y 6) " h-82 l-14 14 14 14 h82 Z")
                      (str "M" (- x 46) " " (+ y 6) " h82 l14 14 -14 14 h-82 Z"))
                 :fill (if temple? "#6d28d9" "#a16207") :stroke "#3f220b" :strokeWidth 3})
       ($ :text {:x (if temple? (+ x 6) (- x 4)) :y (+ y 26) :textAnchor "middle" :fill "#fef3c7" :fontSize 15 :fontWeight "bold"
                 :fontFamily "Cinzel Decorative, serif"} (if temple? "Temppeli" "Metsään"))
       (if temple?
         ;; a little star burnt into the board
         ($ :path {:d (str "M" (+ x 38) " " (+ y 12) " l2 4 4 .4 -3 2.8 1 4 -4 -2 -4 2 1 -4 -3 -2.8 4 -.4 Z") :fill "#fde047"})
         ;; a little tree burnt into the board
         ($ :<>
            ($ :circle {:cx (- x 38) :cy (+ y 18) :r 5 :fill "#14532d"})
            ($ :rect {:x (- x 39) :y (+ y 22) :width 2 :height 6 :fill "#3f220b"}))))))

(defui world-map []
  ($ :svg {:width world-w :height world-h :class "absolute left-0 top-0"}
     ($ grass)
     ($ cobbles)
     ($ well-view)
     (for [b buildings] ($ building (assoc b :key (name (:id b)))))
     (for [{:keys [id x y to]} signposts] ($ signpost {:key (name id) :x x :y y :to to}))
     ($ trees)))

;; --- Controls ------------------------------------------------------------------------

(def key-dirs {"ArrowUp" :up "ArrowDown" :down "ArrowLeft" :left "ArrowRight" :right
               "w" :up "s" :down "a" :left "d" :right})

(def dir-vec {:up [0 -1] :down [0 1] :left [-1 0] :right [1 0]})

(defui pad-button [{:keys [dir label class held]}]
  (let [press   #(do (.preventDefault %) (swap! held conj dir))
        release #(swap! held disj dir)]
    ($ :button {:class (str "flex h-14 w-14 select-none items-center justify-center rounded-lg border-4 border-double bg-slate-900/90 text-2xl text-amber-200 active:bg-amber-900/60 " class)
                :style {:borderColor gold :boxShadow "inset 0 0 12px rgba(217, 169, 56, 0.3)" :touchAction "none"}
                :aria-label label
                :on-pointer-down press
                :on-pointer-up release
                :on-pointer-leave release
                :on-pointer-cancel release}
       label)))

(defui arrow-pad
  "An old-fashioned gilded arrow pad; holding an arrow walks that way."
  [{:keys [held]}]
  ($ :div {:class "absolute bottom-6 left-6 z-20 grid grid-cols-3 gap-1 rounded-full p-3"
           :style {:background "radial-gradient(circle, rgba(69,26,3,0.85), rgba(15,23,42,0.85))"
                   :border (str "3px solid " gold) :boxShadow "0 0 24px rgba(0,0,0,0.6)"}}
     ($ :span)
     ($ pad-button {:dir :up :label "▲" :held held})
     ($ :span)
     ($ pad-button {:dir :left :label "◀" :held held})
     ($ :span {:class "flex items-center justify-center font-display text-2xl text-amber-300"} "✦")
     ($ pad-button {:dir :right :label "▶" :held held})
     ($ :span)
     ($ pad-button {:dir :down :label "▼" :held held})
     ($ :span)))

;; --- Panels ------------------------------------------------------------------------------

(defui panel [{:keys [class children]}]
  ($ :div {:class (str "rounded-xl border-4 border-double bg-slate-950/85 p-3 " class)
           :style {:borderColor gold :boxShadow "0 0 24px rgba(0,0,0,0.6)"}}
     children))

(defui condition-bar
  "How worn a piece of gear is: green when good, amber when worn, red text when broken."
  [{:keys [inventory id]}]
  (let [c (items/condition inventory id)]
    ($ :div {:class "mt-0.5 flex items-center gap-1.5 text-xs"}
       ($ :div {:class "h-1.5 w-20 overflow-hidden rounded-full bg-slate-800"}
          ($ :div {:class "h-full rounded-full"
                   :style {:width (str c "%")
                           :background (cond (items/worn-out? inventory id) "#f59e0b" :else "#4ade80")}}))
       ($ :span {:class (cond (items/broken? inventory id) "font-bold text-red-400"
                              (items/worn-out? inventory id) "text-amber-300"
                              :else "text-amber-100/60")}
          (cond (items/broken? inventory id) "Rikki – korjauta sepällä"
                (items/worn-out? inventory id) (str "Kulunut " (js/Math.round c) "%")
                :else (str "Kunto " (js/Math.round c) "%"))))))

(defui inventory-panel
  "Coins and items. With a companion along, tabs choose whose are shown:
  `owners` is a list of {:name :inventory :set-inventory!}."
  [{:keys [owners]}]
  (let [[tab set-tab!] (use-state 0)
        tab (min tab (dec (count owners)))
        {:keys [inventory set-inventory!]} (nth owners tab)
        owned (filter #(pos? (items/owned inventory (:id %))) items/items)]
    ($ panel {:class "absolute right-4 top-4 z-20 w-64"}
       ($ :h2 {:class "font-display text-xl font-bold tracking-wider text-amber-200"} "Tavarat")
       (when (> (count owners) 1)
         ($ :div {:class "mb-2 flex gap-1"}
            (for [[i {:keys [name]}] (map-indexed vector owners)]
              ($ :button {:key      i
                          :class    (str "min-w-0 flex-1 truncate rounded-md border px-2 py-0.5 font-display text-sm font-bold "
                                         (if (= i tab)
                                           "border-amber-300 bg-amber-900/50 text-amber-100"
                                           "border-amber-500/30 bg-slate-900/60 text-amber-100/60 hover:text-amber-100"))
                          :on-click #(set-tab! i)}
                 name))))
       ($ :p {:class "mb-2 font-display text-lg text-yellow-300"} (str "🪙 " (:coins inventory) " kolikkoa"))
       (if (seq owned)
         ($ :ul {:class "flex flex-col gap-1.5"}
            (for [{:keys [id icon name about] :as item} owned
                  :let [gear? (not (items/consumable? item))
                        on?   (items/worn? inventory id)]]
              ($ :li {:key id :class "flex items-center gap-2 text-amber-50"}
                 ($ :div {:class (str "flex-1 " (when (and gear? (not on?)) "opacity-50"))}
                    ($ :span {:class "text-lg"} icon) " " name
                    (when-not gear? ($ :span {:class "text-amber-200"} (str " ×" (items/owned inventory id))))
                    ($ :div {:class "text-xs italic text-amber-100/60"} (if (and gear? (not on?)) "Pois päältä" about))
                    (when gear? ($ condition-bar {:inventory inventory :id id})))
                 (when gear?
                   ($ gold-button {:on-click #(set-inventory! (fn [inv] (if on? (items/take-off inv id) (items/put-on inv id))))
                                   :sound    (if on? :click :chime)
                                   :class    "shrink-0 px-2 py-0.5 text-xs"}
                      (if on? "Pois" "Päälle"))))))
         ($ :p {:class "text-sm italic text-amber-100/60"} "Ei vielä tavaroita. Voita vihollisia metsässä ja osta kaupasta.")))))

(defn- shop-button
  "One wizard's buy or repair button for `item`; `label` names the wizard when two shop."
  [{:keys [inventory set-inventory!]} item label]
  (let [bought? (and (not (items/consumable? item)) (pos? (items/owned inventory (:id item))))]
    (if bought?
      ;; the smith mends worn gear; the more worn, the dearer
      (let [cost (items/repair-cost inventory item)]
        ($ gold-button {:disabled? (not (items/can-repair? inventory item))
                        :sound     :chime
                        :title     (when (zero? cost) "Tavara on hyvässä kunnossa")
                        :on-click  #(set-inventory! (fn [inv] (items/repair inv item)))
                        :class     "whitespace-nowrap px-3 py-1 text-sm"}
           (str label (if (zero? cost) "Ehjä" (str "Korjaa 🪙 " cost)))))
      ($ gold-button {:disabled? (not (items/can-buy? inventory item))
                      :sound     :chime
                      :on-click  #(set-inventory! (fn [inv] (items/buy inv item)))
                      :class     "whitespace-nowrap px-3 py-1 text-sm"}
         (str label "🪙 " (:price item))))))

(defui shop-panel
  "A shop's wares. `owners` are the wizards who can buy, each with its own coins."
  [{:keys [building owners]}]
  (let [two? (> (count owners) 1)]
    ($ panel {:class (str "absolute bottom-6 left-1/2 z-20 max-w-[70vw] -translate-x-1/2 " (if two? "w-[40rem]" "w-[30rem]"))}
       ($ :h2 {:class "mb-2 text-center font-display text-2xl font-bold tracking-wider text-amber-200"} (:name building))
       ($ :ul {:class "flex flex-col gap-1.5"}
          (for [{:keys [id icon name about] :as item} items/items
                :when (= (:shop item) (:kind building))]
            ($ :li {:key id :class "flex items-center gap-3"}
               ($ :span {:class "text-2xl"} icon)
               ($ :div {:class "min-w-0 flex-1"}
                  ($ :div {:class "text-amber-50"} name)
                  ($ :div {:class "text-xs italic text-amber-100/60"} about)
                  (when-not two?
                    (let [inv (:inventory (first owners))]
                      (when (and (not (items/consumable? item)) (pos? (items/owned inv id)))
                        ($ condition-bar {:inventory inv :id id})))))
               ($ :div {:class "flex flex-col items-stretch gap-1"}
                  (for [[i owner] (map-indexed vector owners)]
                    ($ :div {:key i}
                       (shop-button owner item (when two? (str (:name owner) ": "))))))))))))

;; The village moves 60 times a second. These are redrawn only when their own
;; props change, so the figures and panels do not slow the walking down.
(def ^:private inventory-panel* (uix/memo inventory-panel))
(def ^:private shop-panel*      (uix/memo shop-panel))
(def ^:private villager*        (uix/memo villagers/villager))
(def ^:private wizard*          (uix/memo wizard))
(def ^:private pet-figure*      (uix/memo pet-figure))

;; --- The village ---------------------------------------------------------------------------

(defn- use-viewport []
  (let [[size set-size!] (use-state #(do [js/innerWidth js/innerHeight]))]
    (use-effect
     (fn []
       (let [f #(set-size! [js/innerWidth js/innerHeight])]
         (js/addEventListener "resize" f)
         #(js/removeEventListener "resize" f)))
     [])
    size))

(defui village [{:keys [element pet inventory set-inventory! on-back on-forest on-temple ally set-ally-inventory! wizard-name]}]
  (let [held (use-ref #{})   ; directions held down right now
        [pos set-pos!] (use-state start-pos)
        pos-ref (use-ref start-pos)
        ;; the invited companion follows a little behind: [x y facing moving?]
        [buddy set-buddy!] (use-state [(- (first start-pos) 50) (+ (second start-pos) 20) 1 false])
        [folk set-folk!] (use-state villagers/start)
        ;; whether each villager nearby feels like talking: decided once per meeting
        chatty (use-ref {})
        [facing set-facing!] (use-state 1)
        [moving? set-moving!] (use-state false)
        [vw vh] (use-viewport)
        [px py] pos
        near (nearest-building pos)
        way-out (signpost-near pos)
        tx (min 0 (max (- vw world-w) (- (/ vw 2) px)))
        ty (min 0 (max (- vh world-h) (- (/ vh 2) py)))
        world (use-memo #($ world-map) [])]
    ;; arrow keys
    (use-effect
     (fn []
       (let [down (fn [e] (when-let [d (key-dirs (.-key e))] (.preventDefault e) (swap! held conj d)))
             up   (fn [e] (when-let [d (key-dirs (.-key e))] (swap! held disj d)))]
         (js/addEventListener "keydown" down)
         (js/addEventListener "keyup" up)
         #(do (js/removeEventListener "keydown" down) (js/removeEventListener "keyup" up))))
     [])
    ;; walking
    (use-effect
     (fn []
       (let [last  (volatile! (js/performance.now))
             frame (volatile! nil)
             step  (fn step [now]
                     (let [dt (min 0.05 (/ (- now @last) 1000))
                           [vx vy] (reduce (fn [[ax ay] d] (let [[x y] (dir-vec d)] [(+ ax x) (+ ay y)])) [0 0] @held)]
                       (vreset! last now)
                       (set-folk! (fn [fs] (mapv #(villagers/step % dt) fs)))
                       (set-buddy! (fn [[bx by bf :as b]]
                                     (let [[wx wy] @pos-ref
                                           dx (- wx bx) dy (- wy by)
                                           dist (js/Math.hypot dx dy)]
                                       (if (> dist 70)
                                         (let [d (min (- dist 60) (* speed 1.05 dt))]
                                           [(+ bx (* d (/ dx dist))) (+ by (* d (/ dy dist)))
                                            (if (> (js/Math.abs dx) 4) (if (pos? dx) 1 -1) bf) true])
                                         (if (nth b 3) [bx by bf false] b)))))
                       (set-moving! (not (and (zero? vx) (zero? vy))))
                       (when-not (and (zero? vx) (zero? vy))
                         (when-not (zero? vx) (set-facing! (if (pos? vx) 1 -1)))
                         (let [len (js/Math.hypot vx vy)
                               d   (* speed dt)]
                           (set-pos! (fn [[x y]]
                                       (let [nx (+ x (* d (/ vx len)))
                                             ny (+ y (* d (/ vy len)))]
                                         (cond
                                           (not (blocked? [nx ny])) [nx ny]
                                           (not (blocked? [nx y]))  [nx y]
                                           (not (blocked? [x ny]))  [x ny]
                                           :else [x y]))))))
                       (vreset! frame (js/requestAnimationFrame step))))]
         (vreset! frame (js/requestAnimationFrame step))
         #(js/cancelAnimationFrame @frame)))
     [])
    (use-effect (fn [] (reset! pos-ref pos)) [pos])
    ;; a chime when coming to a building
    (use-effect
     (fn [] (when near (audio/play! :click)))
     [near])
    ($ :main {:class "fixed inset-0 overflow-hidden bg-[#1f3d1f] font-fell text-white"}
       ($ :div {:class "absolute left-0 top-0"
                :style {:width world-w :height world-h :transform (str "translate(" tx "px, " ty "px)")}}
          world
          ;; the name of the building the wizard is at
          (when near
            ($ :div {:key   (name (:id near))
                     :class "absolute z-10 -translate-x-1/2 rounded-lg border-2 bg-slate-950/85 px-3 py-0.5 font-display text-lg font-bold tracking-wider text-amber-200"
                     :style {:left (+ (:x near) (/ (:w near) 2)) :top (- (:y near) 52) :borderColor gold
                             :animation "unlock-pop 0.4s ease-out"}}
               (:name near)))
          ;; doors stand open while their villager goes in or comes out
          (for [{:keys [id home inside? pos]} folk
                :let [{:keys [x y w h] :as b} (some #(when (= home (:id %)) %) buildings)
                      [dx dy] (door b)
                      at-door? (< (js/Math.hypot (- (first pos) dx) (- (second pos) dy)) 30)]
                :when (or inside? at-door?)]
            ($ :div {:key   (str "door" (name id))
                     :class "absolute rounded-t-full"
                     :style {:left (- (+ x (/ w 2)) 17) :top (+ y h -41) :width 34 :height 41
                             :background "linear-gradient(180deg, #1c1007, #451a03)"
                             :boxShadow "inset 0 -10px 14px rgba(251, 191, 36, 0.45)"}}))
          ;; the villagers
          (for [{:keys [id look name greeting inside? walking? facing pos]} folk
                :let [[vx vy] pos
                      dist   (js/Math.hypot (- vx px) (- vy py))
                      _      (cond
                               (and (< dist 90) (not inside?) (not (contains? @chatty id)))
                               (swap! chatty assoc id (< (rand) 0.5))
                               ;; walked well away again: next time is a new chance
                               (or inside? (> dist 140))
                               (swap! chatty dissoc id))
                      close? (and (not inside?) (< dist 90) (get @chatty id))]]
            ($ :div {:key   (str "villager" (cljs.core/name id))
                     :class "absolute transition-opacity duration-300"
                     :style {:left (- vx 24) :top (- vy 72) :width 48 :height 72
                             :zIndex (if (> vy py) 11 9)
                             :opacity (if inside? 0 1)}}
               ($ :div {:class "absolute -bottom-1 left-1/2 h-2.5 w-9 -translate-x-1/2 rounded-full bg-black/35"})
               ($ :div {:class "h-full" :style {:transform (str "scaleX(" facing ")")}}
                  ($ :div {:class "h-full"
                           :style {:transformOrigin "bottom center"
                                   :animation (when walking? "wizard-walk 0.5s ease-in-out infinite")}}
                     ($ villager* {:look look :walking? walking?})))
               (when close?
                 ($ :div {:class "absolute bottom-full left-1/2 mb-1 w-max max-w-[14rem] -translate-x-1/2 rounded-xl border-2 bg-amber-50 px-3 py-1 text-center text-slate-900 shadow-lg"
                          :style {:borderColor gold :animation "unlock-pop 0.4s ease-out"}}
                    ($ :div {:class "font-display text-sm font-bold text-amber-800"} name)
                    ($ :div {:class "text-sm italic"} greeting)))))
          ;; the pet tagging along behind
          (when pet
            ($ :div {:class "absolute z-10"
                     :style {:left (- px (* facing 52) 22) :top (- py 40) :width 44 :height 44
                             :transform (str "scaleX(" facing ")")}}
               (let [{:keys [class style]} (flight pet moving?)]
                 ($ :div {:class (str "h-full w-full " class)
                          :style (merge {:transformOrigin "bottom center" :animation (pet-motion pet moving?)} style)}
                    ($ pet-figure* {:pet pet :class "h-full w-full"})))))
          ;; the invited companion and its pet walking behind
          (when ally
            (let [[bx by bf bmoving?] buddy
                  bpet (:pet ally)]
              ($ :<>
                 (when bpet
                   ($ :div {:class "absolute z-10"
                            :style {:left (- bx (* bf 46) 20) :top (- by 36) :width 40 :height 40
                                    :transform (str "scaleX(" bf ")")}}
                      (let [{:keys [class style]} (flight bpet bmoving?)]
                        ($ :div {:class (str "h-full w-full " class)
                                 :style (merge {:transformOrigin "bottom center" :animation (pet-motion bpet bmoving?)} style)}
                           ($ pet-figure* {:pet bpet :class "h-full w-full"})))))
                 ($ :div {:class "absolute z-10"
                          :style {:left (- bx 30) :top (- by 90) :height 90 :width 60}}
                    ($ :div {:class "absolute -bottom-1 left-1/2 h-3 w-11 -translate-x-1/2 rounded-full bg-black/40"})
                    ($ :div {:class "h-full" :style {:transform (str "scaleX(" bf ")")}}
                       ($ :div {:class "h-full"
                                :style {:transformOrigin "bottom center"
                                        :animation (if bmoving?
                                                     "wizard-walk 0.6s ease-in-out infinite"
                                                     "wizard-breathe 3.4s ease-in-out infinite")}}
                          ($ wizard* (assoc (wizard-colors (:element ally))
                                           :gear   (items/wearing (:inventory ally))
                                           :motion (when bmoving? :walk)))))))))
          ;; the wizard
          ($ :div {:class "absolute z-10"
                   :style {:left (- px 32) :top (- py 96) :height 96 :width 64}}
             ($ :div {:class "absolute -bottom-1 left-1/2 h-3 w-12 -translate-x-1/2 rounded-full bg-black/40"})
             ($ :div {:class "h-full" :style {:transform (str "scaleX(" facing ")")}}
                ($ :div {:class "h-full"
                         :style {:transformOrigin "bottom center"
                                 :animation (if moving?
                                              "wizard-walk 0.6s ease-in-out infinite"
                                              "wizard-breathe 3.2s ease-in-out infinite")}}
                   ($ wizard* (assoc (wizard-colors element)
                                    :gear   (items/wearing inventory)
                                    :motion (when moving? :walk)))))))

       ;; controls and panels
       ($ :header {:class "absolute left-4 top-4 z-20 flex items-start gap-2"}
          ($ sound-toggle)
          ($ gold-button {:on-click on-back :class "text-lg"} "← Palaa"))
       ($ :div {:class "pointer-events-none absolute inset-x-0 top-4 z-10 text-center font-display text-3xl font-bold tracking-widest text-amber-200 drop-shadow-[0_2px_6px_#000]"}
          "Kylä")
       (let [owners (cond-> [{:name (or (not-empty wizard-name) "Velho") :inventory inventory :set-inventory! set-inventory!}]
                      ally (conj {:name           (or (not-empty (:name ally)) "Kaveri")
                                  :inventory      (:inventory ally)
                                  :set-inventory! set-ally-inventory!}))]
         ($ :<>
            ($ inventory-panel* {:owners owners})
            (when (and near (#{:shop :smithy} (:kind near)))
              ($ shop-panel* {:building near :owners owners}))))
       ;; at a signpost: the way out to the forest or to the temple
       (when way-out
         (let [temple? (= :temple (:to way-out))]
           ($ panel {:class "absolute bottom-6 left-1/2 z-20 -translate-x-1/2 text-center"}
              ($ :p {:class "mb-2 font-display text-lg text-amber-200"}
                 (if temple? "✦ Tie temppeliin ✦" "🌲 Tie metsään 🌲"))
              (when temple?
                ($ :p {:class "mb-2 text-sm italic text-amber-100/70"}
                   "Harjoittele velhoasi otteluissa toisia velhoja vastaan."))
              ($ gold-button {:on-click  (if temple? on-temple on-forest)
                              :disabled? (nil? element)
                              :title     (when-not element "Valitse ensin velholle elementti")
                              :class     "text-xl"}
                 (cond (nil? element) "Valitse ensin elementti"
                       temple?        "Mene temppeliin"
                       :else          "Lähde metsälle")))))
       ($ arrow-pad {:held held}))))
