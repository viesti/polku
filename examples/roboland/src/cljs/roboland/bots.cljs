(ns roboland.bots
  "Robots that roam the island on their own: a four-wheeled rover, a ball robot balancing on
  one wheel and a hovering drone. Each one picks a destination, travels there, looks around
  for a while and picks a new one. The ground robots follow routes from `roboland.path`."
  (:require ["three" :as THREE]))

(defn- lambert [color] (THREE/MeshLambertMaterial. #js {:color color :flatShading true}))

(defn- mesh [geom mat & {:keys [pos rot]}]
  (let [m (THREE/Mesh. geom mat)]
    (set! (.-castShadow m) true)
    (when pos (.set (.-position m) (nth pos 0) (nth pos 1) (nth pos 2)))
    (when rot (.set (.-rotation m) (nth rot 0) (nth rot 1) (nth rot 2)))
    m))

(def ^:private half-pi (/ js/Math.PI 2))

;; ---------------------------------------------------------------------------
;; Looks

(defn- make-rover []
  (let [g (THREE/Group.)
        tilt (THREE/Group.)
        yellow (lambert 0xf2c230)
        dark (lambert 0x333a40)
        lens-mat (THREE/MeshBasicMaterial. #js {:color 0x66ccff})
        wheels (vec (for [x [-0.55 0.55] z [-0.45 0.45]]
                      (mesh (THREE/CylinderGeometry. 0.27 0.27 0.2 10) dark
                            :pos [x 0.27 z] :rot [0 0 half-pi])))
        body (mesh (THREE/BoxGeometry. 0.9 0.35 1.4) yellow :pos [0 0.55 0])
        stripe (mesh (THREE/BoxGeometry. 0.92 0.08 1.42) dark :pos [0 0.48 0])
        mast (mesh (THREE/CylinderGeometry. 0.05 0.05 0.6 6) dark :pos [0 1.0 -0.4])
        head (THREE/Group.)
        cam (mesh (THREE/BoxGeometry. 0.4 0.25 0.3) yellow)
        lens (THREE/Mesh. (THREE/CylinderGeometry. 0.08 0.08 0.06 10) lens-mat)]
    (.set (.-rotation lens) half-pi 0 0)
    (.set (.-position lens) 0 0 0.17)
    (.add head cam lens)
    (.set (.-position head) 0 1.35 -0.4)
    (doseq [w wheels] (.add tilt w))
    (.add tilt body stripe mast head)
    (.add g tilt)
    #js {:group g :tilt tilt :wheels (into-array wheels) :head head :speed 2.6 :radius 0.8}))

(defn- make-unicycle []
  (let [g (THREE/Group.)
        lean (THREE/Group.)
        red (lambert 0xd8433a)
        dark (lambert 0x2c2f33)
        wheel (mesh (THREE/TorusGeometry. 0.24 0.09 6 12) dark :pos [0 0.33 0] :rot [0 half-pi 0])
        fork (mesh (THREE/BoxGeometry. 0.08 0.4 0.08) dark :pos [0 0.55 0])
        body (mesh (THREE/SphereGeometry. 0.42 12 9) red :pos [0 1.05 0])
        visor (THREE/Mesh. (THREE/BoxGeometry. 0.5 0.12 0.1)
                           (THREE/MeshBasicMaterial. #js {:color 0xffee66}))
        antenna (mesh (THREE/CylinderGeometry. 0.02 0.02 0.3 5) dark :pos [0 1.55 0])
        tip (THREE/Mesh. (THREE/SphereGeometry. 0.06 8 6)
                         (THREE/MeshBasicMaterial. #js {:color 0xffee66}))]
    (.set (.-position visor) 0 1.12 0.37)
    (.set (.-position tip) 0 1.72 0)
    (.add lean wheel fork body visor antenna tip)
    (.add g lean)
    #js {:group g :lean lean :wheel wheel :head body :speed 3.2 :radius 0.55}))

(defn- make-drone []
  (let [g (THREE/Group.)
        body-g (THREE/Group.)
        green (lambert 0x4caf50)
        dark (lambert 0x2c2f33)
        rotor-mat (THREE/MeshLambertMaterial. #js {:color 0xdddddd :transparent true :opacity 0.6})
        body (mesh (THREE/SphereGeometry. 0.35 12 8) green :pos [0 0 0])
        eye (THREE/Mesh. (THREE/SphereGeometry. 0.1 8 6) (THREE/MeshBasicMaterial. #js {:color 0xff3355}))
        rotors (array)]
    (.set (.-scale body) 1 0.6 1)
    (.set (.-position eye) 0 -0.05 0.3)
    (.add body-g body eye)
    (doseq [a [0.785 2.356 3.927 5.498]]
      (let [x (* 0.6 (js/Math.cos a)) z (* 0.6 (js/Math.sin a))
            arm (mesh (THREE/BoxGeometry. 0.6 0.05 0.07) dark
                      :pos [(/ x 2) 0 (/ z 2)] :rot [0 (- a) 0])
            rotor (mesh (THREE/BoxGeometry. 0.55 0.02 0.08) rotor-mat :pos [x 0.1 z])]
        (.push rotors rotor)
        (.add body-g arm rotor)))
    (.add g body-g)
    (.set (.-scale g) 1.5 1.5 1.5)
    #js {:group g :body body-g :rotors rotors :head body-g :speed 3.8 :radius 0.6 :flying true}))

(def kinds [:rover :unicycle :drone])

(defn make-bot
  "Creates a robot of the given kind at x, z. Returns its state object."
  [kind x z seed]
  (let [^js bot (case kind
                  :rover (make-rover)
                  :unicycle (make-unicycle)
                  :drone (make-drone))]
    (set! (.-kind bot) (name kind))
    (set! (.-seed bot) seed)
    (set! (.-tx bot) x)
    (set! (.-tz bot) z)
    (set! (.-wait bot) (* 3 (js/Math.random)))
    (set! (.-stuck bot) 0)
    (set! (.-roll bot) 0)
    (set! (.-moving bot) 0)
    (set! (.-route bot) nil)
    (set! (.-ri bot) 0)
    (.set (.. bot -group -position) x 0 z)
    (set! (.. bot -group -rotation -y) (* 6.28 (js/Math.random)))
    ;; obstacle entry other robots and the player steer around: #js [x z radius]
    (set! (.-obstacle bot) #js [x z (* 0.6 (.-radius bot))])
    bot))

;; ---------------------------------------------------------------------------
;; Behaviour

(defn- pick-target!
  "Chooses a new destination near the robot where `free?` allows it to be."
  [^js bot free?]
  (let [p (.. bot -group -position)]
    (loop [i 0]
      (let [a (* 6.283 (js/Math.random))
            r (+ 4 (* 10 (js/Math.random)))
            x (+ (.-x p) (* r (js/Math.cos a)))
            z (+ (.-z p) (* r (js/Math.sin a)))]
        (if (or (free? bot x z) (> i 30))
          (do (set! (.-tx bot) x) (set! (.-tz bot) z))
          (recur (inc i)))))))

(defn- turn-towards [current target amount]
  (let [diff (-> (- target current) (+ js/Math.PI) (mod (* 2 js/Math.PI)) (- js/Math.PI))]
    (+ current (* diff (min 1 amount)))))

(defn- step-towards!
  "Takes one step towards x, z, veering a little around robots in the way.
  Returns true if the robot moved."
  [^js bot dt free? x z]
  (let [g (.-group bot)
        p (.-position g)
        heading (js/Math.atan2 (- x (.-x p)) (- z (.-z p)))
        step (min (* (.-speed bot) dt) (js/Math.hypot (- x (.-x p)) (- z (.-z p))))
        look (max step 0.3)
        free (some (fn [turn]
                     (let [a (+ heading turn)]
                       (when (free? bot
                                    (+ (.-x p) (* look (js/Math.sin a)))
                                    (+ (.-z p) (* look (js/Math.cos a))))
                         a)))
                   [0 0.4 -0.4 0.8 -0.8])]
    (when free
      (set! (.. g -rotation -y) (turn-towards (.. g -rotation -y) free (* 8 dt)))
      (set! (.-x p) (+ (.-x p) (* step (js/Math.sin free))))
      (set! (.-z p) (+ (.-z p) (* step (js/Math.cos free))))
      true)))

(defn- follow-route!
  "Moves a ground robot along its planned route. When the route is done it looks around for
  a while and then asks `plan` for a new one. If something stays in the way, it gives up
  the route after a moment and plans another. Returns true if the robot moved."
  [^js bot dt free? plan]
  (let [p (.. bot -group -position)
        ^js route (.-route bot)]
    (cond
      (> (.-wait bot) 0)
      (do (set! (.-wait bot) (- (.-wait bot) dt))
          (when (<= (.-wait bot) 0)
            (set! (.-route bot) (plan bot))
            (set! (.-ri bot) 0)
            (set! (.-stuck bot) 0)
            ;; boxed in completely: try again a little later
            (when-not (.-route bot) (set! (.-wait bot) (+ 1 (js/Math.random)))))
          false)

      (nil? route)
      (do (set! (.-wait bot) (+ 1 (* 4 (js/Math.random)))) false)

      :else
      (let [^js wp (aget route (.-ri bot))
            d (js/Math.hypot (- (aget wp 0) (.-x p)) (- (aget wp 1) (.-z p)))]
        (if (< d 0.25)
          (do (set! (.-ri bot) (inc (.-ri bot)))
              (when (>= (.-ri bot) (.-length route)) (set! (.-route bot) nil))
              true)
          (if (step-towards! bot dt free? (aget wp 0) (aget wp 1))
            (do (set! (.-stuck bot) 0) true)
            (do (set! (.-stuck bot) (+ (.-stuck bot) dt))
                ;; someone is in the way: wait a moment, then plan a new route
                (when (> (.-stuck bot) 0.8)
                  (set! (.-route bot) nil)
                  (set! (.-wait bot) (+ 0.3 (* 0.5 (js/Math.random)))))
                false)))))))

(defn update-bot!
  "Moves and animates one robot. `free?` says whether the robot may stand at x, z;
  `plan` returns a new route for a ground robot; `height-at` gives the ground height."
  [^js bot dt t free? plan height-at]
  (let [g (.-group bot)
        p (.-position g)
        dx (- (.-tx bot) (.-x p))
        dz (- (.-tz bot) (.-z p))
        dist (js/Math.hypot dx dz)
        flying (.-flying bot)
        moving
        (cond
          (not flying)
          (follow-route! bot dt free? plan)

          (> (.-wait bot) 0)
          (do (set! (.-wait bot) (- (.-wait bot) dt))
              (when (<= (.-wait bot) 0) (pick-target! bot free?))
              false)

          (< dist 0.4)
          (do (set! (.-wait bot) (+ 1 (* 4 (js/Math.random)))) false)

          :else
          (let [heading (js/Math.atan2 dx dz)
                step (* (.-speed bot) dt)
                look (max step (.-radius bot))
                ;; head straight for the target, otherwise veer around what is in the way
                free (some (fn [turn]
                             (let [a (+ heading turn)]
                               (when (free? bot
                                            (+ (.-x p) (* look (js/Math.sin a)))
                                            (+ (.-z p) (* look (js/Math.cos a))))
                                 a)))
                           [0 0.5 -0.5 1.0 -1.0 1.6 -1.6 2.2 -2.2])]
            (if free
              (do (set! (.. g -rotation -y) (turn-towards (.. g -rotation -y) free (* 6 dt)))
                  (set! (.-x p) (+ (.-x p) (* step (js/Math.sin free))))
                  (set! (.-z p) (+ (.-z p) (* step (js/Math.cos free))))
                  (set! (.-stuck bot) 0)
                  true)
              (do (set! (.-stuck bot) (+ (.-stuck bot) dt))
                  (when (> (.-stuck bot) 1.5)
                    (set! (.-stuck bot) 0)
                    (pick-target! bot free?))
                  false))))
        ;; 0..1, eases in and out so robots start and stop smoothly
        m (+ (.-moving bot) (* (- (if moving 1 0) (.-moving bot)) (min 1 (* 5 dt))))
        ground (height-at (.-x p) (.-z p))
        roll (+ (.-roll bot) (* m (.-speed bot) dt))]
    (set! (.-moving bot) m)
    (set! (.-roll bot) roll)
    (aset (.-obstacle bot) 0 (.-x p))
    (aset (.-obstacle bot) 1 (.-z p))
    ;; while waiting, the robot looks around
    (when-not moving
      (set! (.. bot -head -rotation -y) (* 0.9 (js/Math.sin (+ (* t 0.8) (.-seed bot))))))
    (when moving
      (set! (.. bot -head -rotation -y) (* (.. bot -head -rotation -y) (- 1 (min 1 (* 4 dt))))))
    (case (.-kind bot)
      "rover"
      (let [fx (js/Math.sin (.. g -rotation -y)) fz (js/Math.cos (.. g -rotation -y))
            front (height-at (+ (.-x p) (* 0.6 fx)) (+ (.-z p) (* 0.6 fz)))
            back (height-at (- (.-x p) (* 0.6 fx)) (- (.-z p) (* 0.6 fz)))]
        (set! (.-y p) ground)
        ;; nose follows the slope of the ground
        (set! (.. bot -tilt -rotation -x) (js/Math.atan2 (- back front) 1.2))
        (doseq [w (.-wheels bot)] (set! (.. w -rotation -x) (/ roll 0.27))))

      "unicycle"
      (do (set! (.-y p) ground)
          (set! (.. bot -lean -rotation -x) (+ (* 0.25 m) (* 0.04 (js/Math.sin (* t 3.1)))))
          (set! (.. bot -lean -rotation -z) (* 0.05 (js/Math.sin (+ (* t 2.3) (.-seed bot)))))
          (set! (.. bot -wheel -rotation -x) (/ roll 0.3)))

      "drone"
      (do (set! (.-y p) (+ (max ground 0) 4.2 (* 0.2 (js/Math.sin (+ (* t 1.7) (.-seed bot))))))
          (set! (.. bot -body -rotation -x) (* 0.25 m))
          (doseq [r (.-rotors bot)] (set! (.. r -rotation -y) (* t 40)))))))
