(ns roboland.house
  "Houses that the player's rock piles turn into. The floor plan is a set of one-unit grid
  cells covering where the rocks lay, so a row of rocks becomes a long house and an L of
  rocks an L-shaped one. Taller rock piles make taller parts."
  (:require ["three" :as THREE]))

(def ^:private floor-height 1.5)
(def ^:private roof-height 0.75)

(defn- lambert [color] (THREE/MeshLambertMaterial. #js {:color color :flatShading true}))

(def ^:private wall-mat (delay (lambert 0xe6dccb)))
(def ^:private roof-mat (delay (lambert 0xb8402e)))
(def ^:private stone-mat (delay (lambert 0x8f8a84)))
(def ^:private window-mat (delay (THREE/MeshLambertMaterial. #js {:color 0x2a4a6a})))
(def ^:private door-mat (delay (lambert 0x6b4426)))

(defn- shadowed [^js mesh]
  (set! (.-castShadow mesh) true)
  (set! (.-receiveShadow mesh) true)
  mesh)

(def ^:private roof-geom
  ;; a gable roof section one cell long, ridge along z
  (delay
    (let [shape (doto (THREE/Shape.)
                  (.moveTo -0.6 0) (.lineTo 0.6 0) (.lineTo 0 roof-height) (.lineTo -0.6 0))]
      (doto (THREE/ExtrudeGeometry. shape #js {:depth 1 :bevelEnabled false})
        (.translate 0 0 -0.5)))))

(defn- floors-of [n] (cond (>= n 5) 3 (>= n 3) 2 :else 1))

(defn- cell-key [i j] (str i "," j))

(defn- plan-cells
  "Grid cells (#js [i j floors]) covering the piles and the gaps between touching piles.
  `piles` are #js {:x :z :r :count}, `links` pairs of touching piles."
  [piles links]
  (let [cells (js/Map.)
        add! (fn [x z floors]
               (let [i (js/Math.floor x) j (js/Math.floor z) k (cell-key i j)
                     ^js c (.get cells k)]
                 (if c
                   (aset c 2 (max (aget c 2) floors))
                   (.set cells k #js [i j floors]))))]
    (doseq [^js p piles]
      (let [x (.-x p) z (.-z p) floors (floors-of (.-count p))
            reach (if (>= (.-count p) 3) (max 0.75 (+ (.-r p) 0.2)) (+ (.-r p) 0.2))]
        (add! x z floors)
        (doseq [i (range (js/Math.floor (- x reach)) (inc (js/Math.floor (+ x reach))))
                j (range (js/Math.floor (- z reach)) (inc (js/Math.floor (+ z reach))))
                :when (<= (js/Math.hypot (- (+ i 0.5) x) (- (+ j 0.5) z)) reach)]
          (add! (+ i 0.5) (+ j 0.5) floors))))
    ;; fill the cells between touching piles so the house is in one piece
    (doseq [[^js a ^js b] links]
      (let [len (js/Math.hypot (- (.-x b) (.-x a)) (- (.-z b) (.-z a)))
            steps (js/Math.ceil (/ len 0.25))]
        (dotimes [s (inc steps)]
          (let [f (/ s (max steps 1))]
            (add! (+ (.-x a) (* f (- (.-x b) (.-x a))))
                  (+ (.-z a) (* f (- (.-z b) (.-z a))))
                  1)))))
    (into-array (.values cells))))

(defn build
  "Builds the house for the piles. `door-towards` is #js [x z], the side the front door
  faces. Returns #js {:group :cells}, the cells as #js [center-x center-z]."
  [height-at piles links door-towards]
  (let [cells (plan-cells piles links)
        by-key (js/Map.)
        _ (doseq [^js c cells] (.set by-key (cell-key (aget c 0) (aget c 1)) c))
        has? (fn [i j] (.has by-key (cell-key i j)))
        group (THREE/Group.)
        ;; one eave level for the whole house, above its highest ground
        ground (fn [i j] (for [dx [0 1] dz [0 1]] (height-at (+ i dx) (+ j dz))))
        top (apply max (mapcat (fn [^js c] (ground (aget c 0) (aget c 1))) cells))
        sides [[1 0] [-1 0] [0 1] [0 -1]]
        ;; the front door goes on the outer wall facing the robot most directly
        [dx0 dz0] door-towards
        door (apply max-key
                    (fn [[^js c [sx sz]]]
                      (let [cx (+ (aget c 0) 0.5) cz (+ (aget c 1) 0.5)
                            vx (- dx0 cx) vz (- dz0 cz) d (max 0.001 (js/Math.hypot vx vz))]
                        (- (/ (+ (* sx vx) (* sz vz)) d) (* 0.02 d))))
                    (for [^js c cells [sx sz] sides
                          :when (not (has? (+ (aget c 0) sx) (+ (aget c 1) sz)))]
                      [c [sx sz]]))]
    (doseq [^js c cells]
      (let [i (aget c 0) j (aget c 1) floors (aget c 2)
            cx (+ i 0.5) cz (+ j 0.5)
            bottom (- (apply min (ground i j)) 0.3)
            eave (+ top (* floors floor-height))
            wall (shadowed (THREE/Mesh. (THREE/BoxGeometry. 1 (- eave top) 1) @wall-mat))
            ;; on sloping ground a stone foundation fills the space under the floor
            base (shadowed (THREE/Mesh. (THREE/BoxGeometry. 1.04 (- top bottom) 1.04) @stone-mat))
            ;; the ridge runs along the row the cell is part of
            along-x (let [x-row (or (has? (inc i) j) (has? (dec i) j))
                          z-row (or (has? i (inc j)) (has? i (dec j)))]
                      (if (= x-row z-row)
                        (>= (count (filter #(= j (aget % 1)) cells))
                            (count (filter #(= i (aget % 0)) cells)))
                        x-row))
            roof (shadowed (THREE/Mesh. @roof-geom @roof-mat))]
        (.set (.-position wall) cx (/ (+ eave top) 2) cz)
        (.set (.-position base) cx (/ (+ top bottom) 2) cz)
        (.set (.-position roof) cx eave cz)
        (when along-x (set! (.. roof -rotation -y) (/ js/Math.PI 2)))
        (.add group wall base roof)
        ;; windows on every outer wall, one per floor, and the door on the ground floor
        (doseq [[sx sz] sides
                :when (not (has? (+ i sx) (+ j sz)))
                fl (range floors)]
          (let [door? (and (zero? fl) (identical? c (first door)) (= [sx sz] (second door)))
                [w h y] (if door?
                          [0.42 0.8 (+ top 0.4)]
                          [0.32 0.42 (+ top (* fl floor-height) 0.85)])
                m (THREE/Mesh. (THREE/BoxGeometry. (if (zero? sx) w 0.04) h (if (zero? sz) w 0.04))
                               (if door? @door-mat @window-mat))]
            (.set (.-position m) (+ cx (* sx 0.5)) y (+ cz (* sz 0.5)))
            (.add group m)))))
    #js {:group group
         :cells (into-array (map (fn [^js c] #js [(+ (aget c 0) 0.5) (+ (aget c 1) 0.5)]) cells))}))

(defn make-dust
  "A puff of dust at x, y, z. Returns an update function that answers false when the puff
  has faded and been removed from the scene."
  [^js scene x y z]
  (let [puffs (for [k (range 14)]
                (let [a (* k 2.4)
                      m (THREE/Mesh. (THREE/IcosahedronGeometry. 0.5 0)
                                     (THREE/MeshLambertMaterial. #js {:color 0xd8d0c0 :transparent true
                                                                      :opacity 0.8 :flatShading true}))]
                  (.set (.-position m) x (+ y 0.3) z)
                  (.add scene m)
                  {:m m :vx (* 1.6 (js/Math.sin a)) :vz (* 1.6 (js/Math.cos a)) :vy (+ 0.6 (* 0.15 (mod k 4)))}))
        age (atom 0)]
    (doall puffs)
    (fn [dt]
      (swap! age + dt)
      (let [t @age]
        (doseq [{:keys [^js m vx vy vz]} puffs]
          (.set (.-position m) (+ (.. m -position -x) (* vx dt)) (+ (.. m -position -y) (* vy dt))
                (+ (.. m -position -z) (* vz dt)))
          (.setScalar (.-scale m) (+ 1 (* 1.8 t)))
          (set! (.. m -material -opacity) (max 0 (* 0.8 (- 1 (/ t 1.4))))))
        (if (< t 1.4)
          true
          (do (doseq [{:keys [^js m]} puffs]
                (.removeFromParent m)
                (.dispose (.-geometry m))
                (.dispose (.-material m)))
              false))))))
