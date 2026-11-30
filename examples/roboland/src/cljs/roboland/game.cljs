(ns roboland.game
  "Isometric 3D world rendered with three.js: terrain, trees, rocks and a robot that walks
  towards the pointer while the mouse button is held down."
  (:require ["three" :as THREE]
            [roboland.bots :as bots]
            [roboland.house :as house]
            [roboland.path :as path]))

;; ---------------------------------------------------------------------------
;; Terrain height

(def world-size 80)
(def segments 96)
(def water-level 0.0)

(defn- hash2 [x y]
  (let [s (* (js/Math.sin (+ (* x 127.1) (* y 311.7))) 43758.5453)]
    (- s (js/Math.floor s))))

(defn- smooth [t] (* t t (- 3 (* 2 t))))

(defn- value-noise [x y]
  (let [xi (js/Math.floor x) yi (js/Math.floor y)
        xf (- x xi) yf (- y yi)
        a (hash2 xi yi) b (hash2 (inc xi) yi)
        c (hash2 xi (inc yi)) d (hash2 (inc xi) (inc yi))
        u (smooth xf) v (smooth yf)]
    (+ a (* (- b a) u) (* (- c a) v) (* (+ (- a b c) d) u v))))

(defn- fbm [x y]
  (loop [i 0 amp 1.0 freq 1.0 sum 0.0]
    (if (= i 4)
      sum
      (recur (inc i) (* amp 0.5) (* freq 2.0)
             (+ sum (* amp (value-noise (* x freq) (* y freq))))))))

(defn- clamp01 [t] (max 0 (min 1 t)))

(defn- island-height
  "Height of the starting island, `n` being the noise at x, z."
  [x z n]
  (let [r (/ (js/Math.sqrt (+ (* x x) (* z z))) (* 0.5 world-size))
        ;; lower the edges so the island is surrounded by water
        edge (* 6 (js/Math.pow (max 0 (- r 0.6)) 1.5))
        ;; near the old map's edge the island slopes gently into the sea
        rim (* 20 (js/Math.pow (max 0 (- r 0.95)) 1.5))]
    (max -8 (- (* (- n 0.75) 9) edge -1.2 rim))))

;; Land that rises from the sea as the player builds houses, in the order it rose:
;; #js {:cx :cz :r :biome :rise}, `rise` going from 0 (under the sea) to 1.
(def ^:private lands (array))
(def ^:private cell-step (/ world-size segments))
;; the starting terrain reaches past the island's shores, so they slope into the sea
(def ^:private start-half (* 67 cell-step))
;; half the width of the square the terrain covers
(def ^:private extent #js {:half start-half})
(def ^:private land-radius 28)

(defn- land-weight
  "How much the land `l` shapes the ground at x, z, 0..1. Its weight fades towards the
  land's rim and towards the starting island, so that the biomes blend into each other."
  [^js l x z]
  (let [d (/ (js/Math.hypot (- x (.-cx l)) (- z (.-cz l))) (.-r l))]
    (if (>= d 1)
      0
      (* (smooth (clamp01 (/ (- 1 d) 0.45)))
         (smooth (clamp01 (/ (- (js/Math.hypot x z) 24) 12)))))))

(defn- biome-height [^js l x z n]
  (let [d (/ (js/Math.hypot (- x (.-cx l)) (- z (.-cz l))) (.-r l))
        edge (* 9 (js/Math.pow (max 0 (- d 0.6)) 1.5))]
    (- (case (.-biome l)
         ;; ridges of high peaks that grow taller away from the old island
         "mountains"
         (let [ridge (fn [s o]
                       (let [v (- 1 (js/Math.abs (- (* 2 (value-noise (+ (* x s) o) (- (* z s) o))) 1)))]
                         (* v v)))
               peaks (+ (* 0.7 (ridge 0.08 17.3)) (* 0.3 (ridge 0.17 5.1)))
               core (* (smooth (clamp01 (/ (- 0.75 d) 0.45)))
                       (smooth (clamp01 (/ (- (js/Math.hypot x z) 28) 12))))]
           (+ 1.2 (* (- n 0.6) 4) (* 18 peaks core)))
         ;; jungle: low, rolling and green
         (+ 1.3 (* (- n 0.6) 3.5)))
       edge)))

(defn- weight-sum [x z k]
  (loop [i 0 s 0]
    (if (< i k) (recur (inc i) (+ s (land-weight (aget lands i) x z))) s)))

(defn- height-with
  "Terrain height at x, z with the first `k` lands risen from the sea."
  [x z k]
  (let [n (fbm (* x 0.06) (* z 0.06))
        h0 (island-height x z n)
        wsum (if (pos? k) (weight-sum x z k) 0)]
    (if (zero? wsum)
      h0
      (let [norm (/ 1 (max 1 wsum))]
        (loop [i 0 acc h0]
          (if (< i k)
            (let [^js l (aget lands i) w (land-weight l x z)]
              (recur (inc i) (if (pos? w) (+ acc (* w norm (- (biome-height l x z n) h0))) acc)))
            ;; new land only rises, it never sinks the island
            (max h0 acc)))))))

(defn height-at
  "Terrain height at world position x, z."
  [x z]
  (let [k (.-length lands)]
    (if (zero? k)
      (height-with x z 0)
      (let [^js l (aget lands (dec k))
            e (.-rise l)]
        (if (>= e 1)
          (height-with x z k)
          (let [a (height-with x z (dec k))]
            (if (<= e 0) a (+ a (* e (- (height-with x z k) a))))))))))

(def ^:private deep-water (THREE/Color. 0x0f3a66))

(defn- terrain-color [h ^js out]
  (cond
    ;; under water the bottom fades from sand to deep blue, so the surface reads as flat
    (< h water-level) (do (.setHex out 0xc9b98a)
                          (.lerp out deep-water (min 1 (+ 0.35 (* 0.45 (- water-level h))))))
    (< h 0.25) (.setHex out 0xd9c78f) ; sand
    (< h 2.6)  (.setHex out 0x5fae4a) ; grass
    (< h 4.2)  (.setHex out 0x3f8a3a) ; dark grass
    (< h 5.6)  (.setHex out 0x8a8580) ; rock
    :else      (.setHex out 0xf2f2f2)) ; snow
  out)

(defn- biome-color [biome h ^js out]
  (if (< h water-level)
    (terrain-color h out)
    (case biome
      "mountains"
      (cond (< h 0.25) (.setHex out 0xb9ae94) ; gravel
            (< h 1.6)  (.setHex out 0x6f9a4a) ; alpine meadow
            (< h 3.0)  (.setHex out 0x6b7f52) ; scrub
            (< h 6.5)  (.setHex out 0x86817c) ; rock
            (< h 8.5)  (.setHex out 0x9d9893) ; pale rock
            :else      (.setHex out 0xf4f6f8)) ; snow
      (cond (< h 0.3)  (.setHex out 0xcfbf86) ; sand
            (< h 1.6)  (.setHex out 0x3e9c3c) ; lush grass
            (< h 3.2)  (.setHex out 0x2f8034) ; jungle floor
            (< h 5.0)  (.setHex out 0x22662a) ; deep jungle
            :else      (.setHex out 0x5b6b4a)))) ; mossy rock
  out)

(def ^:private biome-tint (THREE/Color.))

(defn- ground-color
  "Colour of ground of height h at x, z, with the first k lands risen."
  [x z h k ^js out]
  (terrain-color h out)
  (let [wsum (if (and (pos? k) (>= h water-level)) (weight-sum x z k) 0)]
    (when (pos? wsum)
      (let [norm (/ 1 (max 1 wsum))
            keep (- 1 (* wsum norm))]
        (loop [i 0 r (* keep (.-r out)) g (* keep (.-g out)) b (* keep (.-b out))]
          (if (< i k)
            (let [^js l (aget lands i) w (* norm (land-weight l x z))]
              (if (pos? w)
                (do (biome-color (.-biome l) h biome-tint)
                    (recur (inc i) (+ r (* w (.-r biome-tint))) (+ g (* w (.-g biome-tint)))
                           (+ b (* w (.-b biome-tint)))))
                (recur (inc i) r g b)))
            (.setRGB out r g b))))))
  out)

(defn- triangle-color!
  "Colours triangle t (whose vertices have heights ha hb hc) into `colors`."
  [^js pos colors t ha hb hc k ^js c]
  (let [i (* 3 t)
        x (/ (+ (.getX pos i) (.getX pos (+ i 1)) (.getX pos (+ i 2))) 3)
        z (/ (+ (.getZ pos i) (.getZ pos (+ i 1)) (.getZ pos (+ i 2))) 3)
        h (/ (+ ha hb hc) 3)
        jitter (if (< h water-level) 0 (* 0.06 (- (hash2 (js/Math.round (* 3 x)) (+ 7 (js/Math.round (* 3 z)))) 0.5)))]
    (ground-color x z h k c)
    (.offsetHSL c 0 0 jitter)
    (dotimes [v 3]
      (aset colors (+ (* 3 (+ i v)) 0) (.-r c))
      (aset colors (+ (* 3 (+ i v)) 1) (.-g c))
      (aset colors (+ (* 3 (+ i v)) 2) (.-b c)))))

(defn- make-terrain-geometry
  "Low-poly ground covering the current extent, with the first k lands risen."
  [k]
  (let [half (.-half extent)
        segs (js/Math.round (/ (* 2 half) cell-step))
        size (* segs cell-step)
        geom (.toNonIndexed (THREE/PlaneGeometry. size size segs segs))
        _ (.rotateX geom (- (/ js/Math.PI 2)))
        pos (.. geom -attributes -position)
        n (.-count pos)
        cols (inc segs)
        grid-of (fn [v] (js/Math.round (/ (+ v half) cell-step)))
        heights (js/Float32Array. (* cols cols))
        colors (js/Float32Array. (* 3 n))
        c (THREE/Color.)]
    (dotimes [j cols]
      (dotimes [i cols]
        (aset heights (+ i (* j cols))
              (height-with (- (* i cell-step) half) (- (* j cell-step) half) k))))
    (dotimes [v n]
      (.setY pos v (aget heights (+ (grid-of (.getX pos v)) (* cols (grid-of (.getZ pos v)))))))
    ;; one colour per triangle for a low-poly look
    (dotimes [t (/ n 3)]
      (let [i (* 3 t)]
        (triangle-color! pos colors t (.getY pos i) (.getY pos (+ i 1)) (.getY pos (+ i 2)) k c)))
    (.setAttribute geom "color" (THREE/BufferAttribute. colors 3))
    (.computeVertexNormals geom)
    geom))

(defn- make-terrain []
  (doto (THREE/Mesh. (make-terrain-geometry 0)
                     (THREE/MeshLambertMaterial. #js {:vertexColors true :flatShading true}))
    (set! -receiveShadow true)))

(defn- prepare-rise
  "Start and end heights and colours of the triangles that land `l` (the k-th) changes."
  [^js geom ^js l k]
  (let [pos (.. geom -attributes -position)
        colors (.. geom -attributes -color -array)
        reach (+ (.-r l) 1)
        tris (array)]
    (dotimes [t (/ (.-count pos) 3)]
      (let [i (* 3 t)]
        (when (and (< (js/Math.abs (- (.getX pos i) (.-cx l))) reach)
                   (< (js/Math.abs (- (.getZ pos i) (.-cz l))) reach))
          (.push tris t))))
    (let [m (.-length tris)
          from (js/Float32Array. (* 3 m)) to (js/Float32Array. (* 3 m))
          cfrom (js/Float32Array. (* 9 m)) cto (js/Float32Array. (* 9 m))
          scratch (js/Float32Array. (.-length colors))
          c (THREE/Color.)]
      (dotimes [q m]
        (let [t (aget tris q) i (* 3 t)]
          (dotimes [v 3]
            (aset from (+ (* 3 q) v) (.getY pos (+ i v)))
            (aset to (+ (* 3 q) v) (height-with (.getX pos (+ i v)) (.getZ pos (+ i v)) (inc k))))
          (triangle-color! pos scratch t (aget to (* 3 q)) (aget to (+ (* 3 q) 1)) (aget to (+ (* 3 q) 2))
                           (inc k) c)
          (dotimes [o 9]
            (aset cfrom (+ (* 9 q) o) (aget colors (+ (* 9 t) o)))
            (aset cto (+ (* 9 q) o) (aget scratch (+ (* 9 t) o))))))
      #js {:tris tris :from from :to to :cfrom cfrom :cto cto})))

(defn- apply-rise!
  "Moves the changed triangles `e` (0..1) of the way from their start to their end."
  [^js geom ^js rise e]
  (let [pos (.. geom -attributes -position)
        parr (.-array pos)
        col (.. geom -attributes -color)
        carr (.-array col)
        tris (.-tris rise) from (.-from rise) to (.-to rise)
        cfrom (.-cfrom rise) cto (.-cto rise)]
    (dotimes [q (.-length tris)]
      (let [t (aget tris q)]
        (dotimes [v 3]
          (let [a (aget from (+ (* 3 q) v))]
            (aset parr (+ (* 3 (+ (* 3 t) v)) 1) (+ a (* e (- (aget to (+ (* 3 q) v)) a))))))
        (dotimes [o 9]
          (let [a (aget cfrom (+ (* 9 q) o))]
            (aset carr (+ (* 9 t) o) (+ a (* e (- (aget cto (+ (* 9 q) o)) a))))))))
    (set! (.-needsUpdate pos) true)
    (set! (.-needsUpdate col) true)))

(defn- make-water []
  (let [geom (doto (THREE/PlaneGeometry. 400 400) (.rotateX (- (/ js/Math.PI 2))))
        mat (THREE/MeshPhongMaterial. #js {:color 0x2f86d0 :transparent true :opacity 0.6
                                           :depthWrite false :shininess 80 :specular 0x335577})]
    (doto (THREE/Mesh. geom mat)
      (-> .-position (.set 0 water-level 0))
      (set! -receiveShadow true))))

(defn- make-sea-floor
  "Deep blue floor under the open sea beyond the island."
  []
  (let [geom (doto (THREE/PlaneGeometry. 400 400) (.rotateX (- (/ js/Math.PI 2))))]
    (doto (THREE/Mesh. geom (THREE/MeshBasicMaterial. #js {:color 0x0f3a66}))
      (-> .-position (.set 0 -8 0)))))

;; ---------------------------------------------------------------------------
;; Decorations

(defn- lambert [color] (THREE/MeshLambertMaterial. #js {:color color :flatShading true}))

(defn- shadowed [^js mesh]
  (set! (.-castShadow mesh) true)
  mesh)

(defn- make-tree [x z s]
  (let [g (THREE/Group.)
        trunk (shadowed (THREE/Mesh. (THREE/CylinderGeometry. (* 0.15 s) (* 0.2 s) (* 0.8 s) 6)
                                     (lambert 0x7a4f2a)))
        crown (shadowed (THREE/Mesh. (THREE/ConeGeometry. (* 0.8 s) (* 1.8 s) 7)
                                     (lambert 0x2f7d32)))]
    (.set (.-position trunk) 0 (* 0.4 s) 0)
    (.set (.-position crown) 0 (* 1.6 s) 0)
    (.add g trunk crown)
    (.set (.-position g) x (height-at x z) z)
    g))

(defn- make-jungle-tree
  "A broadleaf tree with a crown of three green blobs."
  [x z s seed]
  (let [g (THREE/Group.)
        trunk (shadowed (THREE/Mesh. (THREE/CylinderGeometry. (* 0.14 s) (* 0.22 s) (* 1.6 s) 6)
                                     (lambert 0x6b4a2b)))
        greens [0x2e8b3a 0x3d9a40 0x23702c]]
    (.set (.-position trunk) 0 (* 0.8 s) 0)
    (.add g trunk)
    (dotimes [i 3]
      (let [c (shadowed (THREE/Mesh. (THREE/IcosahedronGeometry. (* s (+ 0.6 (* 0.25 (hash2 seed i)))) 0)
                                     (lambert (nth greens i))))
            a (+ (* i 2.1) seed)]
        (.set (.-position c) (* 0.35 s (js/Math.cos a)) (* s (+ 1.7 (* 0.3 i))) (* 0.35 s (js/Math.sin a)))
        (.set (.-rotation c) a (* 2 a) 0)
        (.add g c)))
    (.set (.-position g) x (height-at x z) z)
    g))

(defn- make-palm
  "A leaning palm with drooping leaves."
  [x z s seed]
  (let [g (THREE/Group.)
        lean (THREE/Group.)
        trunk (shadowed (THREE/Mesh. (THREE/CylinderGeometry. (* 0.1 s) (* 0.16 s) (* 2.2 s) 6)
                                     (lambert 0x8a6a42)))
        leaf-mat (lambert 0x3fa34d)]
    (.set (.-position trunk) 0 (* 1.1 s) 0)
    (.add lean trunk)
    (dotimes [i 6]
      (let [pivot (THREE/Group.)
            leaf (shadowed (THREE/Mesh. (THREE/BoxGeometry. (* 0.32 s) (* 0.05 s) (* 1.3 s)) leaf-mat))]
        (.set (.-position leaf) 0 0 (* 0.6 s))
        (.add pivot leaf)
        (.set (.-position pivot) 0 (* 2.2 s) 0)
        (set! (.. pivot -rotation -order) "YXZ")
        (.set (.-rotation pivot) 0.45 (* i 1.047) 0)
        (.add lean pivot)))
    (set! (.. lean -rotation -x) (+ 0.1 (* 0.15 (hash2 seed 3))))
    (.add g lean)
    (set! (.. g -rotation -y) (* 6.28 (hash2 seed 8)))
    (.set (.-position g) x (height-at x z) z)
    g))

(defn- make-rock [x z s]
  (let [m (shadowed (THREE/Mesh. (THREE/DodecahedronGeometry. (* 0.5 s) 0) (lambert 0x9a958f)))]
    (.set (.-position m) x (+ (height-at x z) (* 0.15 s)) z)
    (.set (.-rotation m) (* 3 (hash2 x z)) (* 3 (hash2 z x)) 0)
    (.set (.-scale m) 1 (+ 0.6 (* 0.4 (hash2 x 1))) 1)
    m))

(defn- rock-radius [^js rock] (* 0.45 (.. rock -userData -size)))

(defn- rock-obstacle
  "Obstacle entry for a rock lying on the ground: #js [x z radius rock]."
  [^js rock]
  (let [p (.-position rock)]
    #js [(.-x p) (.-z p) (rock-radius rock) rock]))

(defn- ground-rock-y [x z s] (+ (height-at x z) (* 0.15 s)))

(defn- separate-rocks!
  "Pushes apart rocks that were scattered inside each other, so that they just touch."
  [rocks]
  (dotimes [_ 8]
    (doseq [^js a rocks ^js b rocks
            :when (< (.-id a) (.-id b))]
      (let [pa (.-position a) pb (.-position b)
            dx (- (.-x pb) (.-x pa)) dz (- (.-z pb) (.-z pa))
            d (max 0.001 (js/Math.hypot dx dz))
            gap (- (+ (rock-radius a) (rock-radius b)) d)]
        (when (pos? gap)
          (let [ux (/ dx d) uz (/ dz d) h (/ gap 2)]
            (set! (.-x pa) (- (.-x pa) (* ux h))) (set! (.-z pa) (- (.-z pa) (* uz h)))
            (set! (.-x pb) (+ (.-x pb) (* ux h))) (set! (.-z pb) (+ (.-z pb) (* uz h))))))))
  (doseq [^js r rocks]
    (let [p (.-position r)]
      (set! (.-y p) (ground-rock-y (.-x p) (.-z p) (.. r -userData -size))))))

(defn- scatter
  "Adds trees and rocks to the scene. Returns [obstacles rocks trees]."
  [scene]
  (let [obstacles (array)
        rocks (array)
        trees (array)]
    (dotimes [i 900]
      (let [x (* world-size (- (hash2 i 1.3) 0.5) 0.9)
            z (* world-size (- (hash2 i 2.7) 0.5) 0.9)
            h (height-at x z)
            roll (hash2 i 5.1)]
        (cond
          (and (< 0.4 h 4.0) (< roll 0.16))
          (let [s (+ 0.7 (* 0.6 (hash2 i 9.9)))
                tree (make-tree x z s)]
            (.add scene tree)
            (.push trees tree)
            (.push obstacles #js [x z (* 0.45 s)]))

          (and (> h 0.2) (< roll 0.21))
          (let [s (+ 0.5 (* 0.9 (hash2 i 4.4)))
                rock (make-rock x z s)]
            (set! (.. rock -userData -size) s)
            (.add scene rock)
            (.push rocks rock)))))
    (separate-rocks! rocks)
    (doseq [^js rock rocks]
      (let [o (rock-obstacle rock)]
        (set! (.. rock -userData -obstacle) o)
        (.push obstacles o)))
    [obstacles rocks trees]))

(defn- decorate-land!
  "Scatters the trees and rocks of the k-th land, which is just starting to rise, onto the
  part of it that was sea. Adds them to `obstacles`, `rocks` and `trees`."
  [scene ^js l k obstacles rocks trees]
  (let [new-rocks (array)
        jungle? (= "jungle" (.-biome l))
        r (.-r l)]
    (dotimes [i 420]
      (let [seed (+ 5000 (* 1000 k) i)
            x (+ (.-cx l) (* 2 r (- (hash2 seed 1.3) 0.5)))
            z (+ (.-cz l) (* 2 r (- (hash2 seed 2.7) 0.5)))
            roll (hash2 seed 5.1)]
        (when (and (> (land-weight l x z) 0.5)
                   (< (height-with x z k) 0.2)
                   (< (js/Math.max (js/Math.abs x) (js/Math.abs z)) (- (.-half extent) 2)))
          (let [h (height-with x z (inc k))]
            (cond
              (and jungle? (< 0.4 h 4.5) (< roll 0.42))
              (let [s (+ 0.8 (* 0.6 (hash2 seed 9.9)))
                    tree (if (< h 1.2) (make-palm x z s seed) (make-jungle-tree x z s seed))]
                (.add scene tree) (.push trees tree)
                (.push obstacles #js [x z (* 0.4 s)]))

              (and (not jungle?) (< 0.4 h 4.5) (< roll 0.14))
              (let [s (+ 0.7 (* 0.7 (hash2 seed 9.9)))
                    tree (make-tree x z s)]
                (.add scene tree) (.push trees tree)
                (.push obstacles #js [x z (* 0.45 s)]))

              (and (> h 0.3) (< roll (if jungle? 0.5 0.34)))
              (let [s (+ 0.5 (* (if jungle? 0.9 1.3) (hash2 seed 4.4)))
                    rock (make-rock x z s)]
                (set! (.. rock -userData -size) s)
                (.add scene rock)
                (.push rocks rock)
                (.push new-rocks rock)))))))
    (separate-rocks! new-rocks)
    (doseq [^js rock new-rocks]
      (let [o (rock-obstacle rock)]
        (set! (.. rock -userData -obstacle) o)
        (.push obstacles o)))))

;; ---------------------------------------------------------------------------
;; Robot

(defn- make-robot []
  (let [g (THREE/Group.)
        metal (lambert 0xb8c0c8)
        dark (lambert 0x4a5560)
        body (shadowed (THREE/Mesh. (THREE/BoxGeometry. 0.8 0.8 0.55) metal))
        head (shadowed (THREE/Mesh. (THREE/BoxGeometry. 0.6 0.45 0.5) metal))
        eye-mat (THREE/MeshBasicMaterial. #js {:color 0x40e0ff})
        eye-l (THREE/Mesh. (THREE/BoxGeometry. 0.12 0.1 0.02) eye-mat)
        eye-r (THREE/Mesh. (THREE/BoxGeometry. 0.12 0.1 0.02) eye-mat)
        stalk (THREE/Mesh. (THREE/CylinderGeometry. 0.02 0.02 0.3 5) dark)
        bulb (THREE/Mesh. (THREE/SphereGeometry. 0.07 8 6) (THREE/MeshBasicMaterial. #js {:color 0xff4040}))
        leg (fn [x]
              (let [pivot (THREE/Group.)
                    m (shadowed (THREE/Mesh. (THREE/BoxGeometry. 0.22 0.45 0.25) dark))]
                (.set (.-position m) 0 -0.22 0)
                (.add pivot m)
                (.set (.-position pivot) x 0.45 0)
                pivot))
        arm (fn [x]
              (let [pivot (THREE/Group.)
                    m (shadowed (THREE/Mesh. (THREE/BoxGeometry. 0.15 0.5 0.15) dark))]
                (.set (.-position m) 0 -0.22 0)
                (.add pivot m)
                (.set (.-position pivot) x 1.1 0)
                pivot))
        leg-l (leg -0.2) leg-r (leg 0.2)
        arm-l (arm -0.5) arm-r (arm 0.5)]
    (.set (.-position body) 0 0.85 0)
    (.set (.-position head) 0 1.5 0)
    (.set (.-position eye-l) -0.13 1.53 0.26)
    (.set (.-position eye-r) 0.13 1.53 0.26)
    (.set (.-position stalk) 0 1.87 0)
    (.set (.-position bulb) 0 2.05 0)
    (.add g body head eye-l eye-r stalk bulb leg-l leg-r arm-l arm-r)
    {:group g :head head :bulb bulb :metal metal :legs [leg-l leg-r] :arms [arm-l arm-r]}))

(defn- make-marker []
  (let [m (THREE/Mesh. (doto (THREE/RingGeometry. 0.35 0.5 24) (.rotateX (- (/ js/Math.PI 2))))
                       (THREE/MeshBasicMaterial. #js {:color 0xffe066 :transparent true :opacity 0.9
                                                      :depthTest false}))]
    (set! (.-visible m) false)
    (set! (.-renderOrder m) 10)
    m))

;; ---------------------------------------------------------------------------
;; Game loop

;; The camera looks at the robot from `camera-distance` away, from the direction `yaw`
;; (around the vertical axis) and `pitch` (above the horizon). The start matches the
;; original diagonal view.
(def ^:private camera-distance (js/Math.hypot 18 20 18))
(def ^:private start-yaw (/ js/Math.PI 4))
(def ^:private start-pitch (js/Math.atan2 20 (js/Math.hypot 18 18)))

(defn- camera-offset [yaw pitch]
  (let [h (* camera-distance (js/Math.cos pitch))]
    (THREE/Vector3. (* h (js/Math.sin yaw)) (* camera-distance (js/Math.sin pitch)) (* h (js/Math.cos yaw)))))
(def walk-speed 5.0)
(def max-health 100)
(def ^:private metal-color (THREE/Color. 0xb8c0c8))
(def ^:private rust-color (THREE/Color. 0x8b4513))

(defn- water-depth [x z]
  (max 0 (- water-level (height-at x z))))

(defn- out-of-bounds? [x z]
  (or (> (js/Math.abs x) (- (.-half extent) 1))
      (> (js/Math.abs z) (- (.-half extent) 1))))

(defn- blocked?
  "True when something of `radius` (default the player robot's) at x, z would hit an
  obstacle other than `self`."
  ([obstacles x z] (blocked? obstacles x z nil 0.35))
  ([obstacles x z self radius]
   (or (out-of-bounds? x z)
       (some (fn [o]
               (and (not (identical? o self))
                    (let [dx (- x (aget o 0)) dz (- z (aget o 1)) r (+ radius (aget o 2))]
                      (< (+ (* dx dx) (* dz dz)) (* r r)))))
             obstacles))))

(defn- spawn-bots
  "Places three robots of each kind on free ground away from the start."
  [scene obstacles free? [sx sz]]
  (let [result (array)]
    (doseq [[k kind] (map-indexed vector bots/kinds)
            n (range 3)]
      (let [seed (+ (* 10 k) n)
            [x z] (or (first (for [i (range 200)
                                   :let [x (* world-size 0.8 (- (hash2 seed (+ i 0.37)) 0.5))
                                         z (* world-size 0.8 (- (hash2 (+ i 0.71) seed) 0.5))]
                                   :when (and (> (js/Math.hypot (- x sx) (- z sz)) 6)
                                              (free? #js {:radius 1} x z))]
                               [x z]))
                      [sx sz])
            ^js bot (bots/make-bot kind x z seed)]
        (.add scene (.-group bot))
        (when-not (.-flying bot) (.push obstacles (.-obstacle bot)))
        (.push result bot)))
    result))

(defn- make-hud
  "Health bar and speech bubble that float above the robot."
  []
  (let [root (js/document.createElement "div")
        bubble (js/document.createElement "div")
        bar (js/document.createElement "div")
        fill (js/document.createElement "div")]
    (set! (.-className root) "pointer-events-none absolute left-0 top-0 flex flex-col items-center gap-1")
    (set! (.-className bubble) "relative whitespace-nowrap rounded-xl border-2 border-slate-800 bg-white px-3 py-1 text-sm font-bold text-slate-900 shadow-lg")
    (set! (.-className bar) "h-2.5 w-20 overflow-hidden rounded-full border border-slate-900/70 bg-slate-900/60")
    (set! (.-className fill) "h-full rounded-full")
    (.append bar fill)
    (.append root bubble bar)
    {:root root :bubble bubble :bar bar :fill fill}))

(defn- start-position [obstacles]
  (or (first (for [r (range 0 30 0.5) a (range 0 6.3 0.4)
                   :let [x (* r (js/Math.cos a)) z (* r (js/Math.sin a))]
                   :when (and (> (height-at x z) 0.5) (not (blocked? obstacles x z)))]
               [x z]))
      [0 0]))

(defn start!
  "Starts the game in the container element. Returns a function that stops it."
  [^js container]
  (set! (.-length lands) 0)
  (set! (.-half extent) start-half)
  (let [renderer (THREE/WebGLRenderer. #js {:antialias true})
        scene (THREE/Scene.)
        camera (THREE/OrthographicCamera. -1 1 1 -1 0.1 500)
        sun (THREE/DirectionalLight. 0xffffff 2.2)
        terrain (make-terrain)
        [obstacles rocks trees] (scatter scene)
        houses (array)
        start (start-position obstacles)
        ;; the player robot is an obstacle for the roaming robots too
        player-obstacle (let [o #js [(first start) (second start) 0.35]] (.push obstacles o) o)
        bot-free? (fn [^js bot x z]
                    (if (.-flying bot)
                      (not (out-of-bounds? x z))
                      (and (> (height-at x z) 0.15)
                           (not (blocked? obstacles x z (.-obstacle bot) (* 0.6 (.-radius bot)))))))
        roamers (spawn-bots scene obstacles bot-free? start)
        rovers (.filter roamers #(= "rover" (.-kind ^js %)))
        rover-groups (.map rovers #(.-group ^js %))
        planner (volatile! (path/make-planner height-at (* 2 (.-half extent))))
        ;; routes keep a margin to obstacles that covers the grid's coarseness
        bot-plan (fn [^js bot]
                   (let [p (.. bot -group -position)]
                     (path/wander-route @planner obstacles (.-obstacle bot)
                                        (+ 0.5 (* 0.6 (.-radius bot)))
                                        (.-x p) (.-z p))))
        {:keys [group head bulb legs arms ^js metal]} (make-robot)
        {:keys [^js root ^js bubble ^js bar ^js fill]} (make-hud)
        head-pos (THREE/Vector3.)
        marker (make-marker)
        raycaster (THREE/Raycaster.)
        pointer (THREE/Vector2.)
        ^js state #js {:holding false :zoom 1.0 :t 0 :walk 0 :raf nil :last nil
                   :health max-health :respawned -10
                   :goal nil :carrying nil :down-at 0 :down-x 0 :down-y 0 :side 1
                   ;; camera direction around the robot, turned with the right mouse button
                   :yaw start-yaw :pitch start-pitch :rotating false :rot-button 2 :rot-x 0 :rot-y 0
                   :focus (THREE/Vector3.)
                   ;; houses built, expansions waiting for the current one to finish rising
                   :houses 0 :pending 0 :rising nil
                   ;; 0..1, how steeply the robot is walking uphill
                   :climb 0}
        counter (let [el (js/document.createElement "div")]
                  (set! (.-className el) "pointer-events-none absolute right-4 top-16 rounded-lg bg-slate-900/60 px-3 py-1.5 text-sm font-bold text-slate-100")
                  el)
        biome-name (fn [b] (if (= b "mountains") "vuoristo" "viidakko"))
        update-counter! (fn []
                          (set! (.-textContent counter)
                                (if-let [^js l (.-rising state)]
                                  (str "Uusi " (biome-name (.-biome l)) " nousee merestä!")
                                  (str "Talot " (mod (.-houses state) 3) "/3 – sitten saari laajenee"))))
        effects (array)
        ;; raises the next land from the sea over a few seconds
        expand!
        (fn expand! []
          (let [k (.-length lands)
                a (+ (- (/ js/Math.PI 4)) (* k 2.4))
                dist (+ 40 (* 14 (js/Math.floor (/ k 5))))
                ^js l #js {:cx (* dist (js/Math.cos a)) :cz (* dist (js/Math.sin a)) :r land-radius
                           :biome (if (even? k) "jungle" "mountains") :rise 0}
                reach (+ land-radius 1)
                old-geom (.-geometry terrain)]
            (.push lands l)
            (set! (.-half extent)
                  (max (.-half extent)
                       (* cell-step (js/Math.ceil (/ (+ 2 reach (max (js/Math.abs (.-cx l)) (js/Math.abs (.-cz l))))
                                                     cell-step)))))
            (set! (.-geometry terrain) (make-terrain-geometry k))
            (.dispose old-geom)
            (decorate-land! scene l k obstacles rocks trees)
            (set! (.-rising state) l)
            (update-counter!)
            (let [^js geom (.-geometry terrain)
                  rise (prepare-rise geom l k)
                  dur 5
                  age (atom 0)
                  spot (fn [^js o]
                         (if-let [h (.. o -userData -house)]
                           [(aget h 0) (aget h 1)]
                           [(.. o -position -x) (.. o -position -z)]))
                  ;; trees, rocks and houses on the changing ground move with it
                  movers (into-array
                          (for [^js o (concat trees rocks houses)
                                :when (identical? (.-parent o) scene)
                                :let [[x z] (spot o)]
                                :when (and (< (js/Math.abs (- x (.-cx l))) reach)
                                           (< (js/Math.abs (- z (.-cz l))) reach))]
                            (do (set! (.. o -userData -ground) (height-at x z)) o)))]
              (.push effects
                     (fn [dt]
                       (let [f (clamp01 (/ (swap! age + dt) dur))
                             e (smooth f)]
                         (set! (.-rise l) e)
                         (apply-rise! geom rise e)
                         (doseq [^js o movers :when (identical? (.-parent o) scene)]
                           (let [[x z] (spot o)
                                 g (height-at x z)]
                             (set! (.. o -position -y) (+ (.. o -position -y) (- g (.. o -userData -ground))))
                             (set! (.. o -userData -ground) g)))
                         (if (< f 1)
                           true
                           (do (set! (.-rise l) 1)
                               (.computeBoundingSphere geom)
                               (vreset! planner (path/make-planner height-at (* 2 (.-half extent))))
                               (set! (.-rising state) nil)
                               (if (pos? (.-pending state))
                                 (do (set! (.-pending state) (dec (.-pending state)))
                                     (expand!))
                                 (update-counter!))
                               false))))))))
        house-built! (fn []
                       (set! (.-houses state) (inc (.-houses state)))
                       (when (zero? (mod (.-houses state) 3))
                         (if (.-rising state)
                           (set! (.-pending state) (inc (.-pending state)))
                           (expand!)))
                       (update-counter!))
        ;; Rocks can be piled up: each rock knows the rock under it (`below`) and on top of
        ;; it (`above`). Only the bottom rock of a pile is an obstacle, as wide as the pile's
        ;; widest rock.
        top-of (fn [^js rock] (if-let [a (.. rock -userData -above)] (recur a) rock))
        base-of (fn [^js rock] (if-let [b (.. rock -userData -below)] (recur b) rock))
        refresh-pile! (fn [^js base]
                        (loop [^js r base w 0]
                          (if r
                            (recur (.. r -userData -above) (max w (rock-radius r)))
                            (aset (.. base -userData -obstacle) 2 w))))
        box (THREE/Box3.)
        ;; moves a spot out of the rocks and houses on the ground so that something of
        ;; radius r placed there just touches them. A rock placed with `nest` sits a little
        ;; into the rocks next to it, so that no gap shows between them.
        nest-factor 0.8
        rock-entry? (fn [^js o] (some? (.. ^js (aget o 3) -userData -size)))
        free-spot (fn [x z r & [nest]]
                    (loop [n 0 x x z z]
                      (let [[x z moved]
                            (reduce (fn [[x z moved] ^js o]
                                      (if-not (aget o 3)
                                        [x z moved]
                                        (let [dx (- x (aget o 0)) dz (- z (aget o 1))
                                              d (js/Math.hypot dx dz)
                                              need (* (+ r (aget o 2))
                                                      (if (and nest (rock-entry? o)) nest-factor 1))]
                                          (if (< d need)
                                            (let [a (if (< d 0.001) (* 6.283 (js/Math.random)) (js/Math.atan2 dx dz))]
                                              [(+ (aget o 0) (* need (js/Math.sin a)))
                                               (+ (aget o 1) (* need (js/Math.cos a)))
                                               true])
                                            [x z moved]))))
                                    [x z false] obstacles)]
                        (if (and moved (< n 12)) (recur (inc n) x z) #js [x z]))))
        ;; where a carried rock of radius r lands when put down at x, z: a rock dropped
        ;; less than its own width from another rock slides against it
        drop-spot (fn [x z r]
                    (let [^js o (reduce (fn [^js best ^js o]
                                          (if (and (aget o 3) (rock-entry? o)
                                                   (or (nil? best)
                                                       (< (js/Math.hypot (- x (aget o 0)) (- z (aget o 1)))
                                                          (js/Math.hypot (- x (aget best 0)) (- z (aget best 1))))))
                                            o best))
                                        nil obstacles)
                          [x z] (if-not o
                                  [x z]
                                  (let [dx (- x (aget o 0)) dz (- z (aget o 1))
                                        d (max 0.001 (js/Math.hypot dx dz))
                                        touch (* nest-factor (+ r (aget o 2)))]
                                    (if (< touch d (+ touch (max 1 (* 2 r))))
                                      [(+ (aget o 0) (* touch (/ dx d))) (+ (aget o 1) (* touch (/ dz d)))]
                                      [x z])))]
                      (free-spot x z r true)))
        pile-of (fn [^js base]
                  (loop [^js r base acc (array)]
                    (if r (recur (.. r -userData -above) (doto acc (.push r))) acc)))
        ;; turns a group of 10 or more touching rocks into a house. It runs only when the
        ;; robot puts a rock down, so the island's own rocks never become houses by themselves.
        check-house!
        (fn [^js rock]
          (let [bases (.filter rocks (fn [^js r]
                                       (and (identical? (.-parent r) scene)
                                            (not (.. r -userData -below))
                                            (.. r -userData -obstacle))))
                start (base-of rock)
                touching? (fn [^js a ^js b]
                            (let [oa (.. a -userData -obstacle) ob (.. b -userData -obstacle)]
                              (<= (js/Math.hypot (- (aget oa 0) (aget ob 0)) (- (aget oa 1) (aget ob 1)))
                                  (+ (aget oa 2) (aget ob 2) 0.5))))
                [members links]
                (loop [queue [start] seen #{start} links []]
                  (if-let [a (first queue)]
                    (let [near (filter #(and (not (identical? % a)) (touching? a %)) bases)
                          new (remove seen near)]
                      (recur (into (vec (rest queue)) new) (into seen new)
                             (into links (for [b new] [a b]))))
                    [seen links]))]
            (when (and (some #(identical? % start) bases)
                       (>= (reduce + (map #(.-length (pile-of %)) members)) 10))
              (let [info (fn [^js b]
                           (let [o (.. b -userData -obstacle)]
                             #js {:x (aget o 0) :z (aget o 1) :r (aget o 2) :count (.-length (pile-of b))}))
                    infos (into {} (map (fn [b] [b (info b)]) members))
                    pos (.-position group)
                    ^js built (house/build height-at (into-array (vals infos))
                                           (map (fn [[a b]] [(infos a) (infos b)]) links)
                                           [(.-x pos) (.-z pos)])
                    ^js hg (.-group built)
                    cells (.-cells built)]
                ;; the rocks go away and the house takes their place as an obstacle
                (doseq [b members ^js r (pile-of b)]
                  (.removeFromParent r)
                  (let [i (.indexOf rocks r)] (when (>= i 0) (.splice rocks i 1))))
                (doseq [b members]
                  (let [i (.indexOf obstacles (.. ^js b -userData -obstacle))]
                    (when (>= i 0) (.splice obstacles i 1))))
                (doseq [c cells] (.push obstacles #js [(aget c 0) (aget c 1) 0.72 hg]))
                (.add scene hg)
                ;; anyone standing where the house now is steps outside it
                (let [out! (fn [^js p r]
                             (let [spot (free-spot (.-x p) (.-z p) r)]
                               (set! (.-x p) (aget spot 0))
                               (set! (.-z p) (aget spot 1))))]
                  (out! pos 0.4)
                  (set! (.-y pos) (height-at (.-x pos) (.-z pos)))
                  (doseq [^js bot roamers :when (not (.-flying bot))]
                    (let [p (.. bot -group -position)]
                      (out! p (* 0.6 (.-radius bot)))
                      (aset (.-obstacle bot) 0 (.-x p))
                      (aset (.-obstacle bot) 1 (.-z p))
                      (set! (.-route bot) nil))))
                ;; the house rises out of a puff of dust
                (let [n (.-length cells)
                      cx (/ (reduce + (map #(aget % 0) cells)) n)
                      cz (/ (reduce + (map #(aget % 1) cells)) n)
                      age (atom 0)]
                  (set! (.. hg -userData -house) #js [cx cz])
                  (.push houses hg)
                  (.push effects (house/make-dust scene cx (height-at cx cz) cz))
                  (set! (.. hg -scale -y) 0.01)
                  (.push effects (fn [dt]
                                   (let [t (swap! age + dt)
                                         f (min 1 (/ t 0.9))]
                                     (set! (.. hg -scale -y) (max 0.01 (- 1 (js/Math.pow (- 1 f) 3))))
                                     ;; once the house stands, it counts towards new land
                                     (or (< t 0.9) (do (house-built!) false))))))))))
        pick-up! (fn [^js rock]
                   (let [s (.. rock -userData -size)]
                     (if-let [^js below (.. rock -userData -below)]
                       (do (set! (.. below -userData -above) nil)
                           (set! (.. rock -userData -below) nil)
                           (refresh-pile! (base-of below)))
                       (let [i (.indexOf obstacles (.. rock -userData -obstacle))]
                         (when (>= i 0) (.splice obstacles i 1))
                         (set! (.. rock -userData -obstacle) nil)))
                     (.add group rock)
                     (.set (.-position rock) 0 (+ 2.2 (* 0.35 s)) 0)
                     (set! (.-carrying state) rock)))
        put-down! (fn [x z]
                    (let [^js rock (.-carrying state)
                          s (.. rock -userData -size)
                          spot (drop-spot x z (rock-radius rock))
                          x (aget spot 0) z (aget spot 1)]
                      (.add scene rock)
                      (.set (.-position rock) x (ground-rock-y x z s) z)
                      (let [o (rock-obstacle rock)]
                        (set! (.. rock -userData -obstacle) o)
                        (.push obstacles o))
                      (set! (.-carrying state) nil)
                      (check-house! rock)))
        ;; puts the carried rock on top of a pile, resting on the top rock
        put-on! (fn [^js pile]
                  (let [^js rock (.-carrying state)
                        ^js top (top-of pile)
                        p (.-position rock)
                        tp (.-position top)]
                    (.add scene rock)
                    (.set p (.-x tp) 0 (.-z tp))
                    (.setFromObject box rock true)
                    (let [lift (- (.. box -min -y))]
                      (.setFromObject box top true)
                      (set! (.-y p) (+ (.. box -max -y) lift (* -0.06 (.. rock -userData -size)))))
                    (set! (.. top -userData -above) rock)
                    (set! (.. rock -userData -below) top)
                    (refresh-pile! (base-of top))
                    (set! (.-carrying state) nil)
                    (check-house! rock)))
        rock-under-pointer (fn []
                             (.setFromCamera raycaster pointer camera)
                             (let [^js hit (some (fn [^js h] (when (not= (.-object h) (.-carrying state)) h))
                                                 (.intersectObjects raycaster rocks false))]
                               (when hit (top-of (.-object hit)))))
        rover-under-pointer (fn []
                              (.setFromCamera raycaster pointer camera)
                              (when-let [^js hit (aget (.intersectObjects raycaster rover-groups true) 0)]
                                (loop [^js o (.-object hit)]
                                  (when o
                                    (or (some #(when (identical? (.-group ^js %) o) %) rovers)
                                        (recur (.-parent o)))))))
        ;; Riding a rover: state.ride is #js {:bot :phase :t :from}, where the phase is
        ;; "climb" (getting onto the roof), "ride" or "jump" (jumping back down).
        roof-point (fn [^js bot]
                     (.updateMatrixWorld (.-group bot) true)
                     (.localToWorld (.-tilt bot) (THREE/Vector3. 0 0.73 0.2)))
        start-climb! (fn [^js bot]
                       ;; the rover waits while the robot climbs up
                       (set! (.-wait bot) 1.6)
                       (set! (.-route bot) nil)
                       (set! (.-ride state) #js {:bot bot :phase "climb" :t 0
                                                 :from (.clone (.-position group))}))
        dismount! (fn []
                    (let [^js ride (.-ride state)
                          ^js bot (.-bot ride)
                          p (.. bot -group -position)
                          ry (.. bot -group -rotation -y)
                          fx (js/Math.sin ry) fz (js/Math.cos ry)
                          ;; beside the rover, or behind or in front of it if that is blocked
                          spots [[(* 1.3 fz) (* -1.3 fx)] [(* -1.3 fz) (* 1.3 fx)]
                                 [(* -1.7 fx) (* -1.7 fz)] [(* 1.7 fx) (* 1.7 fz)]]
                          [ox oz] (or (some (fn [[ox oz]]
                                              (let [x (+ (.-x p) ox) z (+ (.-z p) oz)]
                                                (when (and (> (height-at x z) 0.15)
                                                           (not (blocked? obstacles x z player-obstacle 0.35)))
                                                  [ox oz])))
                                            spots)
                                      (first spots))
                          x (+ (.-x p) ox) z (+ (.-z p) oz)]
                      (set! (.-ride state) #js {:bot bot :phase "jump" :t 0
                                                :from (.clone (.-position group))
                                                :to (THREE/Vector3. x (height-at x z) z)})))
        on-click (fn []
                   (let [rover (rover-under-pointer)
                         rock (when-not rover (rock-under-pointer))
                         ^js carried (.-carrying state)]
                     (cond
                       rover (set! (.-goal state) #js {:kind "ride" :bot rover})
                       (and rock (not carried)) (set! (.-goal state) #js {:kind "pickup" :rock rock})
                       (and rock carried) (set! (.-goal state) #js {:kind "stack" :rock rock})
                       carried
                       (do (.setFromCamera raycaster pointer camera)
                           (when-let [^js hit (aget (.intersectObject raycaster terrain) 0)]
                             (let [spot (drop-spot (.. hit -point -x) (.. hit -point -z) (rock-radius carried))]
                               (set! (.-goal state) #js {:kind "drop" :x (aget spot 0) :z (aget spot 1)})))))))
        respawn! (fn []
                   (set! (.-goal state) nil)
                   (set! (.-ride state) nil)
                   (.set (.-position group) (first start) (height-at (first start) (second start)) (second start))
                   (set! (.-health state) max-health)
                   (set! (.-respawned state) (.-t state))
                   (set! (.-holding state) false)
                   (set! (.-visible marker) false))
        view-size 14
        resize (fn []
                 (let [w (.-clientWidth container) h (.-clientHeight container)
                       aspect (/ w (max h 1))]
                   (.setSize renderer w h)
                   (set! (.-left camera) (* (- view-size) aspect 0.5))
                   (set! (.-right camera) (* view-size aspect 0.5))
                   (set! (.-top camera) (* view-size 0.5))
                   (set! (.-bottom camera) (* (- view-size) 0.5))
                   (.updateProjectionMatrix camera)))
        set-pointer (fn [^js e]
                      (let [r (.getBoundingClientRect (.-domElement renderer))]
                        (.set pointer
                              (- (* 2 (/ (- (.-clientX e) (.-left r)) (.-width r))) 1)
                              (+ (* -2 (/ (- (.-clientY e) (.-top r)) (.-height r))) 1))))
        on-down (fn [^js e]
                  (cond
                    ;; the right button turns the camera. Macs often have no right button
                    ;; (a trackpad, or Ctrl-click, which arrives as the main button), so a
                    ;; drag with Option or Ctrl held turns it too
                    (or (= 2 (.-button e))
                        (and (= 0 (.-button e)) (or (.-altKey e) (.-ctrlKey e))))
                    (do (set! (.-rotating state) true)
                        (set! (.-rot-button state) (.-button e))
                        (set! (.-rot-x state) (.-clientX e))
                        (set! (.-rot-y state) (.-clientY e))
                        (set! (.. renderer -domElement -style -cursor) "grabbing")
                        (.setPointerCapture (.-domElement renderer) (.-pointerId e)))
                    (not= 0 (.-button e)) nil
                    ;; any press while riding jumps off
                    (.-ride state)
                    (when (= "ride" (.-phase ^js (.-ride state))) (dismount!))
                    :else
                    (do
                    (set-pointer e)
                    (set! (.-holding state) true)
                    (set! (.-goal state) nil)
                    (set! (.-down-at state) (.-t state))
                    (set! (.-down-x state) (.-clientX e))
                    (set! (.-down-y state) (.-clientY e))
                    (.setPointerCapture (.-domElement renderer) (.-pointerId e)))))
        on-move (fn [^js e]
                  (set-pointer e)
                  (when (.-rotating state)
                    (let [dx (- (.-clientX e) (.-rot-x state))
                          dy (- (.-clientY e) (.-rot-y state))]
                      (set! (.-rot-x state) (.-clientX e))
                      (set! (.-rot-y state) (.-clientY e))
                      (set! (.-yaw state) (- (.-yaw state) (* 0.008 dx)))
                      (set! (.-pitch state) (-> (+ (.-pitch state) (* 0.005 dy)) (max 0.25) (min 1.35)))))
                  (when-not (or (.-holding state) (.-rotating state))
                    (set! (.. renderer -domElement -style -cursor)
                          (if (and (not (.-ride state)) (or (rover-under-pointer) (rock-under-pointer)))
                            "pointer" ""))))
        on-up (fn [^js e]
                (when (and (.-rotating state)
                           (or (= (.-rot-button state) (.-button e)) (= "pointercancel" (.-type e))))
                  (set! (.-rotating state) false)
                  (set! (.. renderer -domElement -style -cursor) ""))
                (when (and (.-holding state) (zero? (.-button e)))
                  (set! (.-holding state) false)
                  (set! (.-visible marker) false)
                  ;; a short press without dragging is a click: pick up a rock or put one down
                  (when (and (< (- (.-t state) (.-down-at state)) 0.3)
                             (< (js/Math.hypot (- (.-clientX e) (.-down-x state))
                                               (- (.-clientY e) (.-down-y state)))
                                8))
                    (set-pointer e)
                    (on-click))))
        on-wheel (fn [^js e]
                   (.preventDefault e)
                   ;; a sideways two-finger swipe on a trackpad turns the camera; a pinch
                   ;; arrives as a wheel event with Ctrl held and zooms like the wheel
                   (if (and (not (.-ctrlKey e))
                            (> (js/Math.abs (.-deltaX e)) (js/Math.abs (.-deltaY e))))
                     (set! (.-yaw state) (- (.-yaw state) (* 0.005 (.-deltaX e))))
                     (do (set! (.-zoom camera)
                               (-> (* (.-zoom camera) (js/Math.exp (* -0.001 (.-deltaY e))))
                                   (max 0.4) (min 3.5)))
                         (.updateProjectionMatrix camera))))
        frame (fn frame [now]
                (let [dt (if (.-last state) (min 0.05 (/ (- now (.-last state)) 1000)) 0)
                      _ (set! (.-last state) now)
                      t (+ (.-t state) dt)
                      ^js pos (.-position group)
                      ;; where to walk: the pointer while the button is held, otherwise a
                      ;; clicked rock to pick up or a clicked spot to put the carried rock down
                      ^js goal (.-goal state)
                      target
                      (cond
                        (.-holding state)
                        (do (.setFromCamera raycaster pointer camera)
                            (when-let [hit (aget (.intersectObject raycaster terrain) 0)]
                              (let [p (.-point hit)] #js [(.-x p) (.-z p) 0.15])))

                        (and goal (= "ride" (.-kind goal)))
                        (let [rp (.. goal -bot -group -position)]
                          #js [(.-x rp) (.-z rp) 1.3])

                        (and goal (.-rock goal))
                        (let [^js base (base-of (.-rock goal))
                              rp (.-position base)]
                          #js [(.-x rp) (.-z rp)
                               (+ (if (= "stack" (.-kind goal)) 0.95 0.85)
                                  (aget (.. base -userData -obstacle) 2))])

                        goal
                        #js [(.-x goal) (.-z goal)
                             (+ 0.95 (* 0.45 (.. ^js (.-carrying state) -userData -size)))])
                      moving
                      (when target
                        (let [tx (aget target 0) tz (aget target 1)
                              dx (- tx (.-x pos)) dz (- tz (.-z pos))
                              dist (js/Math.sqrt (+ (* dx dx) (* dz dz)))]
                            (.set (.-position marker) tx (+ (max water-level (height-at tx tz)) 0.05) tz)
                            (set! (.-visible marker) true)
                            (if (<= dist (aget target 2))
                              (when goal
                                (case (.-kind goal)
                                  "ride" (start-climb! (.-bot goal))
                                  "pickup" (pick-up! (top-of (.-rock goal)))
                                  "stack" (put-on! (.-rock goal))
                                  (put-down! (.-x goal) (.-z goal)))
                                (set! (.-goal state) nil)
                                (set! (.-visible marker) false)
                                false)
                              (let [depth (water-depth (.-x pos) (.-z pos))
                                    ;; uphill the robot slows down with the steepness, to a
                                    ;; third of its speed on the steepest slopes
                                    here (height-at (.-x pos) (.-z pos))
                                    grade (/ (- (height-at (+ (.-x pos) (* 0.4 (/ dx dist)))
                                                           (+ (.-z pos) (* 0.4 (/ dz dist))))
                                                here)
                                             0.4)
                                    climb (clamp01 (/ grade 1.8))
                                    _ (set! (.-climb state) (+ (.-climb state) (* (- climb (.-climb state)) (min 1 (* 6 dt)))))
                                    speed (* walk-speed
                                             (if (.-carrying state) 0.8 1)
                                             (if (> depth 0.1) (max 0.4 (- 0.75 (* 0.1 depth))) 1)
                                             (- 1 (* 0.67 (.-climb state))))
                                    step (min dist (* speed dt))
                                    heading (js/Math.atan2 dx dz)
                                    side (.-side state)
                                    ;; walk straight if possible, otherwise veer around the
                                    ;; obstacle, keeping to the same side as last time
                                    free (some (fn [turn]
                                                 (let [a (+ heading (* side turn))
                                                       sx (js/Math.sin a) sz (js/Math.cos a)
                                                       look (max step 0.3)]
                                                   (when-not (blocked? obstacles
                                                                       (+ (.-x pos) (* look sx))
                                                                       (+ (.-z pos) (* look sz))
                                                                       player-obstacle 0.35)
                                                     a)))
                                               [0 0.5 -0.5 1.0 -1.0 1.5 -1.5 2.0 -2.0])]
                                (if free
                                  (let [diff (-> (- free (.. group -rotation -y))
                                                 (+ js/Math.PI) (mod (* 2 js/Math.PI)) (- js/Math.PI))]
                                    (set! (.. group -rotation -y)
                                          (+ (.. group -rotation -y) (* diff (min 1 (* 12 dt)))))
                                    (set! (.-x pos) (+ (.-x pos) (* step (js/Math.sin free))))
                                    (set! (.-z pos) (+ (.-z pos) (* step (js/Math.cos free))))
                                    true)
                                  (do (set! (.-side state) (- side)) false))))))
                      _ (when-not moving (set! (.-climb state) (* (.-climb state) (- 1 (min 1 (* 6 dt))))))
                      climb (.-climb state)
                      ;; climbing: slower, shorter steps
                      walk (if moving (+ (.-walk state) (* dt 11 (- 1 (* 0.4 climb)))) (* (.-walk state) 0.85))
                      swing (if moving (* 0.7 (- 1 (* 0.4 climb)) (js/Math.sin walk)) (* (.. (first legs) -rotation -x) 0.8))]
                  ;; and a lean into the slope
                  (set! (.. group -rotation -x) (if (.-ride state) 0 (* 0.3 climb)))
                  (set! (.-t state) t)
                  ;; a riding robot is out of everyone's way; the rover is the obstacle
                  (aset player-obstacle 0 (if (.-ride state) 1e5 (.-x pos)))
                  (aset player-obstacle 1 (if (.-ride state) 1e5 (.-z pos)))
                  (doseq [bot roamers] (bots/update-bot! bot dt t bot-free? bot-plan height-at))
                  ;; an effect may start new ones while it runs
                  (doseq [f (.splice effects 0)]
                    (when (f dt) (.push effects f)))
                  (set! (.-walk state) walk)
                  (if-let [^js ride (.-ride state)]
                    (let [^js bot (.-bot ride)
                          rt (+ (.-t ride) dt)
                          ^js roof (roof-point bot)
                          ry (.. bot -group -rotation -y)
                          arms-up (fn [a]
                                    (set! (.. (first arms) -rotation -x) a)
                                    (set! (.. (second arms) -rotation -x) a))
                          legs-at (fn [a]
                                    (set! (.. (first legs) -rotation -x) a)
                                    (set! (.. (second legs) -rotation -x) a))]
                      (set! (.-t ride) rt)
                      (case (.-phase ride)
                        "climb"
                        ;; hands up onto the roof's edge, then a pull up and over
                        (let [^js from (.-from ride)
                              to-bot (js/Math.atan2 (- (.-x roof) (.-x from)) (- (.-z roof) (.-z from)))
                              f (max 0 (min 1 (/ (- rt 0.45) 0.75)))
                              e (* f f (- 3 (* 2 f)))]
                          (set! (.. group -rotation -y)
                                (+ to-bot (* e (-> (- ry to-bot) (+ js/Math.PI) (mod (* 2 js/Math.PI)) (- js/Math.PI)))))
                          (arms-up (if (.-carrying state) js/Math.PI (* -2.6 (min 1 (/ rt 0.35)) (- 1 (* 0.8 e)))))
                          (legs-at (* -1.1 (js/Math.sin (* js/Math.PI f))))
                          (.lerpVectors pos from roof e)
                          (set! (.-y pos) (+ (.-y pos) (* 0.5 (js/Math.sin (* js/Math.PI f)))))
                          (when (>= f 1) (set! (.-phase ride) "ride")))

                        "ride"
                        (do (.copy pos roof)
                            (set! (.. group -rotation -y) ry)
                            (arms-up (if (.-carrying state) js/Math.PI (* -0.25 (js/Math.sin (* t 3)))))
                            (legs-at 0))

                        "jump"
                        (let [^js to (.-to ride)
                              f (min 1 (/ rt 0.5))]
                          (.lerpVectors pos roof to f)
                          (set! (.-y pos) (+ (.-y pos) (* 1.0 (js/Math.sin (* js/Math.PI f)))))
                          (set! (.. group -rotation -y)
                                (js/Math.atan2 (- (.-x to) (.-x roof)) (- (.-z to) (.-z roof))))
                          (arms-up (if (.-carrying state) js/Math.PI -1.4))
                          (legs-at (* 0.5 (js/Math.sin (* js/Math.PI f))))
                          (when (>= f 1)
                            (.copy pos to)
                            (set! (.-ride state) nil)))))
                    (do
                      (set! (.-y pos) (+ (height-at (.-x pos) (.-z pos))
                                         (if moving (* 0.06 (js/Math.abs (js/Math.sin walk))) 0)))
                      (set! (.. (first legs) -rotation -x) swing)
                      (set! (.. (second legs) -rotation -x) (- swing))
                      (if (.-carrying state)
                        ;; arms raised to hold the rock above the head
                        (do (set! (.. (first arms) -rotation -x) (+ js/Math.PI (* 0.1 swing)))
                            (set! (.. (second arms) -rotation -x) (- js/Math.PI (* 0.1 swing))))
                        (do (set! (.. (first arms) -rotation -x) (- swing))
                            (set! (.. (second arms) -rotation -x) swing)))))
                  (set! (.. head -rotation -z) (* 0.05 (js/Math.sin (* t 1.7))))
                  ;; water rusts the robot; dry land slowly repairs it
                  (let [depth (water-depth (.-x pos) (.-z pos))
                        wet (> depth 0.1)
                        health (-> (.-health state)
                                   (+ (* dt (if wet (- (+ 6 (* 10 (min depth 2.5)))) 4)))
                                   (min max-health))
                        frac (/ (max health 0) max-health)]
                    (set! (.-health state) health)
                    (.lerpColors (.-color metal) metal-color rust-color (- 1 frac))
                    ;; health bar and speech bubble follow the robot's head on screen
                    (.project (.set head-pos (.-x pos) (+ (.-y pos) 2.3) (.-z pos)) camera)
                    (let [w (.-clientWidth container) h (.-clientHeight container)
                          sx (* (+ 1 (.-x head-pos)) 0.5 w)
                          sy (* (- 1 (.-y head-pos)) 0.5 h)
                          just-respawned (< (- t (.-respawned state)) 2.5)]
                      (set! (.. root -style -transform)
                            (str "translate(" sx "px," sy "px) translate(-50%,-100%)"))
                      (set! (.. bar -style -visibility) (if (or wet (< frac 1)) "visible" "hidden"))
                      (set! (.. fill -style -width) (str (* 100 frac) "%"))
                      (set! (.. fill -style -background)
                            (str "hsl(" (js/Math.round (* 120 frac)) ",80%,45%)"))
                      (set! (.-textContent bubble)
                            (cond just-respawned "Käynnistyn uudelleen…"
                                  wet "Apua, virtapiirini ruostuvat!"
                                  :else ""))
                      (set! (.. bubble -style -display) (if (or wet just-respawned) "block" "none")))
                    (when (<= health 0)
                      ;; a rusted-through robot drops what it carries where it stands
                      (when (.-carrying state) (put-down! (.-x pos) (.-z pos)))
                      (respawn!)))
                  (.setHex ^js (.-color (.-material ^js bulb)) (if (< (mod t 1.2) 0.6) 0xff4040 0x661818))
                  (.set (.. marker -scale) 1 1 1)
                  (.multiplyScalar (.. marker -scale) (+ 1 (* 0.15 (js/Math.sin (* t 8)))))
                  ;; camera follows the robot smoothly
                  (let [^js focus (.-focus state)]
                    (.lerp focus pos (min 1 (* 5 dt)))
                    (.copy (.-position camera) (.add (camera-offset (.-yaw state) (.-pitch state)) focus))
                    (.lookAt camera focus)
                    (.set (.-position sun) (+ (.-x pos) 15) 30 (+ (.-z pos) 8))
                    (.set (.. sun -target -position) (.-x pos) (.-y pos) (.-z pos)))
                  (.render renderer scene camera)
                  (set! (.-raf state) (js/requestAnimationFrame frame))))]
    (.setPixelRatio renderer (min 2 js/devicePixelRatio))
    (set! (.. renderer -shadowMap -enabled) true)
    (set! (.. renderer -shadowMap -type) THREE/PCFSoftShadowMap)
    (set! (.-background scene) (THREE/Color. 0x9fd4ef))
    (.add scene (THREE/HemisphereLight. 0xdff3ff 0x4a6a3a 1.1))
    (set! (.-castShadow sun) true)
    (.set (.. sun -shadow -mapSize) 2048 2048)
    (let [sc (.. sun -shadow -camera)]
      (set! (.-left sc) -25) (set! (.-right sc) 25)
      (set! (.-top sc) 25) (set! (.-bottom sc) -25)
      (set! (.-far sc) 100))
    (.add scene sun (.-target sun) terrain (make-water) (make-sea-floor) group marker)
    ;; turn first, then lean forward along the robot's own heading
    (set! (.. group -rotation -order) "YXZ")
    (.set (.-position group) (first start) (height-at (first start) (second start)) (second start))
    (.copy ^js (.-focus state) (.-position group))
    (let [el (.-domElement renderer)]
      (set! (.. el -style -display) "block")
      (set! (.. el -style -touchAction) "none")
      (.appendChild container el)
      (.appendChild container root)
      (.appendChild container counter)      (update-counter!)
      (.addEventListener el "pointerdown" on-down)
      (.addEventListener el "pointermove" on-move)
      (.addEventListener el "pointerup" on-up)
      (.addEventListener el "pointercancel" on-up)
      (.addEventListener el "wheel" on-wheel #js {:passive false})
      (.addEventListener el "contextmenu" (fn [e] (.preventDefault e))))
    (.addEventListener js/window "resize" resize)
    (resize)
    (set! (.-raf state) (js/requestAnimationFrame frame))
    (fn stop! []
      (js/cancelAnimationFrame (.-raf state))
      (.removeEventListener js/window "resize" resize)
      (.dispose renderer)
      (.remove root)
      (.remove counter)
      (.remove (.-domElement renderer)))))
