(ns roboland.path
  "Route finding for the ground robots on a grid over the island. A grid cell is blocked by
  water, the island's edge, trees, rocks and other robots. A search from the robot's cell
  finds every place it can reach, so it only ever picks destinations it can get to, and the
  route there is straightened where nothing is in the way.")

(def ^:private cell 0.5)
(def ^:private max-search 16)

(defn make-planner
  "Precomputes which cells are water or off the island."
  [height-at world-size]
  (let [n (js/Math.round (/ world-size cell))
        half (/ world-size 2)
        terrain (js/Uint8Array. (* n n))]
    (dotimes [j n]
      (dotimes [i n]
        (let [x (+ (- half) (* cell (+ i 0.5)))
              z (+ (- half) (* cell (+ j 0.5)))]
          ;; 1: water or off the island; 3: a margin above the waterline, as the ground
          ;; varies within a cell (a robot already standing there may leave it)
          (cond (or (> (js/Math.abs x) (- half 1.5))
                    (> (js/Math.abs z) (- half 1.5))
                    (<= (height-at x z) 0.15))
                (aset terrain (+ i (* j n)) 1)
                (<= (height-at x z) 0.35)
                (aset terrain (+ i (* j n)) 3)))))
    #js {:n n :half half :terrain terrain
         :grid (js/Uint8Array. (* n n))
         :parent (js/Int32Array. (* n n))
         :queue (js/Int32Array. (* n n))}))

(defn- cell-of [^js pl v] (js/Math.floor (/ (+ v (.-half pl)) cell)))
(defn- center [^js pl c] (+ (- (.-half pl)) (* cell (+ c 0.5))))

(defn- stamp!
  "Marks the cells within r of x, z as blocked (2), or frees them when `v` is 0 (except
  water and the island's edge)."
  [^js pl x z r v]
  (let [n (.-n pl) grid (.-grid pl) terrain (.-terrain pl)
        i0 (max 0 (cell-of pl (- x r))) i1 (min (dec n) (cell-of pl (+ x r)))
        j0 (max 0 (cell-of pl (- z r))) j1 (min (dec n) (cell-of pl (+ z r)))]
    (loop [j j0]
      (when (<= j j1)
        (loop [i i0]
          (when (<= i i1)
            (let [dx (- (center pl i) x) dz (- (center pl j) z)
                  k (+ i (* j n))]
              (when (and (<= (+ (* dx dx) (* dz dz)) (* r r))
                         (if (zero? v) (not= 1 (aget terrain k)) (zero? (aget terrain k))))
                (aset grid k v)))
            (recur (inc i))))
        (recur (inc j))))))

(defn- build-grid!
  "Fills the grid for a robot that needs `clearance` around obstacles. `self` is the
  robot's own obstacle entry, which does not block it."
  [^js pl obstacles self clearance sx sz]
  (.set (.-grid pl) (.-terrain pl))
  (doseq [o obstacles]
    (when-not (identical? o self)
      (stamp! pl (aget o 0) (aget o 1) (+ (aget o 2) clearance) 2)))
  ;; the robot may stand closer to something than the clearance; let it walk away from there
  (stamp! pl sx sz 0.8 0))

(defn- free-cell? [^js pl i j]
  (let [n (.-n pl)]
    (and (< -1 i n) (< -1 j n) (zero? (aget (.-grid pl) (+ i (* j n)))))))

(defn- clear-line?
  "True when the straight line between two points crosses only free cells."
  [^js pl ax az bx bz]
  (let [len (js/Math.hypot (- bx ax) (- bz az))
        steps (js/Math.ceil (/ len 0.2))]
    (loop [s 1]
      (or (> s steps)
          (let [f (/ s steps)]
            (and (free-cell? pl (cell-of pl (+ ax (* f (- bx ax)))) (cell-of pl (+ az (* f (- bz az)))))
                 (recur (inc s))))))))

(def ^:private dirs #js [1 0  -1 0  0 1  0 -1  1 1  1 -1  -1 1  -1 -1])

(defn wander-route
  "Picks a reachable destination 4 to 14 units from x, z (or closer if the robot is
  penned in) and returns the route there as an array of #js [x z], or nil if the robot
  cannot move at all."
  [^js pl obstacles self clearance x z]
  (build-grid! pl obstacles self clearance x z)
  (let [n (.-n pl)
        parent (.-parent pl)
        queue (.-queue pl)
        si (cell-of pl x) sj (cell-of pl z)
        start (+ si (* sj n))
        near (array) far (array)]
    (.fill parent -1)
    (aset parent start start)
    (aset queue 0 start)
    ;; breadth-first search over the free cells within reach
    (loop [head 0 tail 1]
      (when (< head tail)
        (let [k (aget queue head)
              i (mod k n) j (js/Math.floor (/ k n))
              d (js/Math.hypot (- (center pl i) x) (- (center pl j) z))]
          (cond (<= 4 d 14) (.push far k)
                (> d 1.5) (.push near k))
          (recur (inc head)
                 (if (> d max-search)
                   tail
                   (loop [q 0 tail tail]
                     (if (= q 8)
                       tail
                       (let [di (aget dirs (* 2 q)) dj (aget dirs (inc (* 2 q)))
                             ni (+ i di) nj (+ j dj)
                             nk (+ ni (* nj n))]
                         (if (and (free-cell? pl ni nj)
                                  (= -1 (aget parent nk))
                                  ;; no squeezing diagonally between two blocked cells
                                  (or (zero? di) (zero? dj)
                                      (and (free-cell? pl ni j) (free-cell? pl i nj))))
                           (do (aset parent nk k)
                               (aset queue tail nk)
                               (recur (inc q) (inc tail)))
                           (recur (inc q) tail))))))))))
    (let [pool (if (pos? (.-length far)) far near)]
      (when (pos? (.-length pool))
        (let [goal (aget pool (js/Math.floor (* (js/Math.random) (.-length pool))))
              cells (loop [k goal acc (list)]
                      (if (= k start) acc (recur (aget parent k) (conj acc k))))
              points (into-array (map (fn [k] #js [(center pl (mod k n)) (center pl (js/Math.floor (/ k n)))])
                                      cells))
              route (array)]
          ;; keep only the corners: skip waypoints that can be seen past
          (loop [ax x az z i 0]
            (when (< i (.-length points))
              (let [j (loop [j (dec (.-length points))]
                        (if (or (= j i)
                                (clear-line? pl ax az (aget (aget points j) 0) (aget (aget points j) 1)))
                          j
                          (recur (dec j))))
                    p (aget points j)]
                (.push route p)
                (recur (aget p 0) (aget p 1) (inc j)))))
          route)))))
