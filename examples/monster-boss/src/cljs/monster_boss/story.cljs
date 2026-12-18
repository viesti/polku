(ns monster-boss.story
  "Story Mode: Chapter 1 (Ghost escaping the creepy capsule factory), Chapter 2 (Dark nighttime forest returning to the factory), and Chapter 3 (Infiltrating the factory to free all imprisoned ghosts)."
  (:require [monster-boss.sound :as sfx]))

;; ---------------------------------------------------------------------------
;; Story factory constants (same 240px virtual height as main game)

(def ^:private virtual-height 240)
(def ^:private ground-y 204)
(def story-width 1920)
(def ^:private min-x 42)
(def ^:private exit-x 1810)

(def ^:private ghost-speed 102.0)
(def ^:private ghost-phase-speed 68.0)
(def ^:private ghost-jump-vy -192.0)
(def ^:private ghost-gravity 385.0)

(defn- rect! [^js ctx x y w h color]
  (set! (.-fillStyle ctx) color)
  (.fillRect ctx (js/Math.floor x) (js/Math.floor y) (js/Math.floor w) (js/Math.floor h)))

;; ---------------------------------------------------------------------------
;; Level layout: prison capsules, security lasers, patrol drones & floor shockers

(defn- generate-capsules
  ([] (generate-capsules false))
  ([all-broken?]
   ;; Capsule 0 at x=120 is always shattered; in Chapter 6 (internal ch 9, after Chapter 3 rescue!) ALL capsules are already broken & empty!
   (to-array
    (mapv (fn [c] (if all-broken? (assoc c :broken? true) c))
          [{:id 0 :x 118  :broken? true  :tint "#52f0ff" :eye "#16202e"}
           {:id 1 :x 275  :broken? false :tint "#7bf7ff" :eye "#142230"}
           {:id 2 :x 455  :broken? false :tint "#9effc6" :eye "#14261f"}
           {:id 3 :x 655  :broken? false :tint "#b8d4ff" :eye "#171f33"}
           {:id 4 :x 845  :broken? false :tint "#7bf7ff" :eye "#142230"}
           {:id 5 :x 1030 :broken? false :tint "#d0b3ff" :eye "#211630"}
           {:id 6 :x 1215 :broken? false :tint "#9effc6" :eye "#14261f"}
           {:id 7 :x 1395 :broken? false :tint "#7bf7ff" :eye "#142230"}
           {:id 8 :x 1570 :broken? false :tint "#b8d4ff" :eye "#171f33"}
           {:id 9 :x 1695 :broken? false :tint "#9effc6" :eye "#14261f"}]))))

(defn- generate-lasers []
  ;; :vertical cycles ON/OFF (walk through when OFF), :high is always ON at head height (hold ↓ to crouch-phase under!)
  (to-array
   [{:id 0 :kind :vertical :x 360  :period 3.4 :on-len 1.7 :phase 0.2}
    {:id 1 :kind :high     :x 545  :w 58 :y (- ground-y 22)}
    {:id 2 :kind :vertical :x 755  :period 3.2 :on-len 1.6 :phase 1.4}
    {:id 3 :kind :high     :x 935  :w 66 :y (- ground-y 22)}
    {:id 4 :kind :vertical :x 1135 :period 3.0 :on-len 1.55 :phase 0.7}
    {:id 5 :kind :vertical :x 1175 :period 3.0 :on-len 1.55 :phase 2.1}
    {:id 6 :kind :high     :x 1310 :w 62 :y (- ground-y 22)}
    {:id 7 :kind :vertical :x 1495 :period 2.9 :on-len 1.5 :phase 0.4}
    {:id 8 :kind :high     :x 1630 :w 54 :y (- ground-y 22)}]))

(defn- generate-drones []
  ;; High-flying industrial security eye-drones sweeping red searchlight cones across the factory floor
  (to-array
   [#js {:id 0 :x 640  :y (- ground-y 82) :lo 585  :hi 720  :speed 44 :dir 1  :aim_dir 1  :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}
    #js {:id 1 :x 1025 :y (- ground-y 88) :lo 975  :hi 1110 :speed 50 :dir -1 :aim_dir -1 :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}
    #js {:id 2 :x 1405 :y (- ground-y 80) :lo 1355 :hi 1470 :speed 52 :dir 1  :aim_dir 1  :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}
    #js {:id 3 :x 1715 :y (- ground-y 86) :lo 1665 :hi 1770 :speed 54 :dir -1 :aim_dir -1 :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}]))

(defn- generate-forest-obstacles []
  ;; Chapter 2 dark nighttime forest hazards:
  ;; :branch = low overhanging thorny pine branch (crouch-phase under with ↓!)
  ;; :trap   = factory perimeter electric shock fence on the forest floor (floaty jump over with ↑!)
  (to-array
   [{:id 0 :kind :trap   :x 335  :w 22 :h 16}
    {:id 1 :kind :branch :x 495  :w 60 :y (- ground-y 22)}
    {:id 2 :kind :trap   :x 725  :w 24 :h 16}
    {:id 3 :kind :branch :x 895  :w 62 :y (- ground-y 22)}
    {:id 4 :kind :trap   :x 1115 :w 22 :h 16}
    {:id 5 :kind :branch :x 1255 :w 58 :y (- ground-y 22)}
    {:id 6 :kind :trap   :x 1445 :w 24 :h 16}
    {:id 7 :kind :branch :x 1575 :w 56 :y (- ground-y 22)}]))

(defn- generate-forest-drones []
  ;; Factory hunter-drones searching the dark nighttime pine forest with sweeping red spotlights
  (to-array
   [#js {:id 0 :x 615  :y (- ground-y 84) :lo 570  :hi 690  :speed 46 :dir 1  :aim_dir 1  :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}
    #js {:id 1 :x 1015 :y (- ground-y 88) :lo 965  :hi 1085 :speed 50 :dir -1 :aim_dir -1 :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}
    #js {:id 2 :x 1365 :y (- ground-y 82) :lo 1320 :hi 1425 :speed 52 :dir 1  :aim_dir 1  :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}
    #js {:id 3 :x 1695 :y (- ground-y 86) :lo 1645 :hi 1750 :speed 54 :dir -1 :aim_dir -1 :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}]))

(defn- generate-rescue-lasers []
  ;; Chapter 3 factory rescue mission lasers guarding the Master Release Console
  (to-array
   [{:id 0 :kind :high     :x 330  :w 60 :y (- ground-y 22)}
    {:id 1 :kind :vertical :x 485  :period 3.1 :on-len 1.55 :phase 0.5}
    {:id 2 :kind :vertical :x 535  :period 3.1 :on-len 1.55 :phase 1.9}
    {:id 3 :kind :high     :x 720  :w 64 :y (- ground-y 22)}
    {:id 4 :kind :vertical :x 915  :period 2.9 :on-len 1.50 :phase 0.1}
    {:id 5 :kind :high     :x 1095 :w 62 :y (- ground-y 22)}
    {:id 6 :kind :vertical :x 1280 :period 2.8 :on-len 1.45 :phase 1.1}
    {:id 7 :kind :vertical :x 1330 :period 2.8 :on-len 1.45 :phase 2.4}
    {:id 8 :kind :high     :x 1510 :w 58 :y (- ground-y 22)}
    {:id 9 :kind :vertical :x 1665 :period 2.7 :on-len 1.40 :phase 0.6}]))

(defn- generate-rescue-drones []
  (to-array
   [#js {:id 0 :x 630  :y (- ground-y 82) :lo 575  :hi 695  :speed 48 :dir 1  :aim_dir 1  :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}
    #js {:id 1 :x 1005 :y (- ground-y 88) :lo 950  :hi 1075 :speed 52 :dir -1 :aim_dir -1 :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}
    #js {:id 2 :x 1420 :y (- ground-y 80) :lo 1365 :hi 1485 :speed 54 :dir 1  :aim_dir 1  :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}
    #js {:id 3 :x 1735 :y (- ground-y 86) :lo 1690 :hi 1775 :speed 50 :dir -1 :aim_dir -1 :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}]))

(defn- generate-return-lasers []
  ;; Chapter 6 (internal ch 9): High-security upgraded factory return laser gauntlet!
  (to-array
   [{:id 0  :kind :vertical :x 325  :period 2.7 :on-len 1.35 :phase 0.2}
    {:id 1  :kind :high     :x 455  :w 62 :y (- ground-y 22)}
    {:id 2  :kind :vertical :x 615  :period 2.6 :on-len 1.30 :phase 0.9}
    {:id 3  :kind :vertical :x 665  :period 2.6 :on-len 1.30 :phase 2.1}
    {:id 4  :kind :high     :x 865  :w 64 :y (- ground-y 22)}
    {:id 5  :kind :vertical :x 1035 :period 2.5 :on-len 1.25 :phase 0.4}
    {:id 6  :kind :high     :x 1190 :w 62 :y (- ground-y 22)}
    {:id 7  :kind :vertical :x 1355 :period 2.5 :on-len 1.25 :phase 1.2}
    {:id 8  :kind :vertical :x 1405 :period 2.5 :on-len 1.25 :phase 2.3}
    {:id 9  :kind :high     :x 1565 :w 58 :y (- ground-y 22)}
    {:id 10 :kind :vertical :x 1695 :period 2.4 :on-len 1.20 :phase 0.7}]))

(defn- generate-return-drones []
  ;; Upgraded fast-patrolling high-security drones in Chapter 6 (internal ch 9)
  (to-array
   [#js {:id 0 :x 535  :y (- ground-y 84) :lo 495  :hi 590  :speed 52 :dir 1  :aim_dir 1  :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}
    #js {:id 1 :x 770  :y (- ground-y 88) :lo 715  :hi 840  :speed 54 :dir -1 :aim_dir -1 :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}
    #js {:id 2 :x 1110 :y (- ground-y 82) :lo 1065 :hi 1170 :speed 56 :dir 1  :aim_dir 1  :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}
    #js {:id 3 :x 1485 :y (- ground-y 86) :lo 1435 :hi 1545 :speed 56 :dir -1 :aim_dir -1 :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}
    #js {:id 4 :x 1745 :y (- ground-y 84) :lo 1710 :hi 1780 :speed 52 :dir -1 :aim_dir -1 :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}]))

(defn- generate-owl-forest-obstacles []
  ;; Chapter 7 (internal ch 10 / Part 2 Night Forest): thorny pine branches & glowing VIOLET electric traps!
  (to-array
   [{:id 0 :kind :trap   :x 305  :w 24 :h 16}
    {:id 1 :kind :branch :x 515  :w 60 :y (- ground-y 22)}
    {:id 2 :kind :trap   :x 725  :w 24 :h 16}
    {:id 3 :kind :branch :x 950  :w 62 :y (- ground-y 22)}
    {:id 4 :kind :trap   :x 1185 :w 24 :h 16}
    {:id 5 :kind :branch :x 1390 :w 58 :y (- ground-y 22)}
    {:id 6 :kind :trap   :x 1590 :w 24 :h 16}]))

(defn- generate-owl-forest-drones []
  ;; Violet-powered forest hunter-drones patrolling Chapter 7 (internal ch 10)
  (to-array
   [#js {:id 0 :x 635  :y (- ground-y 86) :lo 585  :hi 700  :speed 48 :dir 1  :aim_dir 1  :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}
    #js {:id 1 :x 1095 :y (- ground-y 88) :lo 1035 :hi 1155 :speed 52 :dir -1 :aim_dir -1 :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}
    #js {:id 2 :x 1510 :y (- ground-y 84) :lo 1465 :hi 1565 :speed 52 :dir 1  :aim_dir 1  :alert_timer 0.0 :fire_cd 0.0 :flash 0.0}]))

(defn- generate-owls []
  ;; Fierce nocturnal Eagle Owls (Huuhkajat) perched on high pine branches in Chapter 7 (internal ch 10)!
  ;; When the Ghost approaches, an owl hoots, takes flight flapping its wings, and periodically swoops at the Ghost
  ;; until the Ghost escapes far enough away!
  (to-array
   [#js {:id 0 :home_x 425  :home_y (- ground-y 84) :x 425  :y (- ground-y 84) :vx 0.0 :vy 0.0 :facing -1 :state "perched" :timer 0.0 :tx 0.0 :ty 0.0 :wing 0.0}
    #js {:id 1 :home_x 835  :home_y (- ground-y 88) :x 835  :y (- ground-y 88) :vx 0.0 :vy 0.0 :facing -1 :state "perched" :timer 0.0 :tx 0.0 :ty 0.0 :wing 1.2}
    #js {:id 2 :home_x 1285 :home_y (- ground-y 84) :x 1285 :y (- ground-y 84) :vx 0.0 :vy 0.0 :facing -1 :state "perched" :timer 0.0 :tx 0.0 :ty 0.0 :wing 2.4}
    #js {:id 3 :home_x 1675 :home_y (- ground-y 88) :x 1675 :y (- ground-y 88) :vx 0.0 :vy 0.0 :facing -1 :state "perched" :timer 0.0 :tx 0.0 :ty 0.0 :wing 3.6}]))

(defn- generate-tuhodroids []
  ;; Ground-rolling wheeled Destroyer Droids with giant telescopic launching claw-hands (Chapter 4 / internal ch 5)
  (to-array
   [#js {:id 0 :x 420  :lo 310  :hi 535  :speed 52 :dir 1  :wheel 0.0 :reach 0.0 :stun 0.0 :grabbed nil :arm_state "idle" :arm_timer 0.0 :arm_cd 0.45 :arm_tx 0.0 :arm_ty 0.0 :arm_prog 0.0}
    #js {:id 1 :x 695  :lo 585  :hi 805  :speed 58 :dir -1 :wheel 0.0 :reach 0.0 :stun 0.0 :grabbed nil :arm_state "idle" :arm_timer 0.0 :arm_cd 0.55 :arm_tx 0.0 :arm_ty 0.0 :arm_prog 0.0}
    #js {:id 2 :x 965  :lo 855  :hi 1085 :speed 62 :dir 1  :wheel 0.0 :reach 0.0 :stun 0.0 :grabbed nil :arm_state "idle" :arm_timer 0.0 :arm_cd 0.50 :arm_tx 0.0 :arm_ty 0.0 :arm_prog 0.0}
    #js {:id 3 :x 1235 :lo 1125 :hi 1345 :speed 64 :dir -1 :wheel 0.0 :reach 0.0 :stun 0.0 :grabbed nil :arm_state "idle" :arm_timer 0.0 :arm_cd 0.55 :arm_tx 0.0 :arm_ty 0.0 :arm_prog 0.0}
    #js {:id 4 :x 1490 :lo 1390 :hi 1595 :speed 66 :dir 1  :wheel 0.0 :reach 0.0 :stun 0.0 :grabbed nil :arm_state "idle" :arm_timer 0.0 :arm_cd 0.50 :arm_tx 0.0 :arm_ty 0.0 :arm_prog 0.0}
    #js {:id 5 :x 1685 :lo 1610 :hi 1755 :speed 62 :dir -1 :wheel 0.0 :reach 0.0 :stun 0.0 :grabbed nil :arm_state "idle" :arm_timer 0.0 :arm_cd 0.55 :arm_tx 0.0 :arm_ty 0.0 :arm_prog 0.0}]))

(defn- generate-wander-ghosts []
  ;; Freed companion ghosts floating around outdoors while Destroyer Droids try to catch them!
  (to-array
   [#js {:id 0 :x 240  :y (- ground-y 44) :base_y (- ground-y 44) :vx 22  :lo 140  :hi 460  :tint "#7bf7ff" :phase 0.2 :grabbed_by nil}
    #js {:id 1 :x 385  :y (- ground-y 28) :base_y (- ground-y 28) :vx -26 :lo 270  :hi 560  :tint "#9effc6" :phase 1.1 :grabbed_by nil}
    #js {:id 2 :x 560  :y (- ground-y 52) :base_y (- ground-y 52) :vx 24  :lo 430  :hi 760  :tint "#b8d4ff" :phase 2.0 :grabbed_by nil}
    #js {:id 3 :x 745  :y (- ground-y 26) :base_y (- ground-y 26) :vx -28 :lo 590  :hi 890  :tint "#d0b3ff" :phase 2.9 :grabbed_by nil}
    #js {:id 4 :x 920  :y (- ground-y 48) :base_y (- ground-y 48) :vx 26  :lo 780  :hi 1120 :tint "#7bf7ff" :phase 3.7 :grabbed_by nil}
    #js {:id 5 :x 1075 :y (- ground-y 26) :base_y (- ground-y 26) :vx -25 :lo 890  :hi 1240 :tint "#9effc6" :phase 4.5 :grabbed_by nil}
    #js {:id 6 :x 1260 :y (- ground-y 50) :base_y (- ground-y 50) :vx 28  :lo 1100 :hi 1430 :tint "#fde68a" :phase 5.2 :grabbed_by nil}
    #js {:id 7 :x 1410 :y (- ground-y 27) :base_y (- ground-y 27) :vx -26 :lo 1260 :hi 1580 :tint "#b8d4ff" :phase 0.8 :grabbed_by nil}
    #js {:id 8 :x 1575 :y (- ground-y 46) :base_y (- ground-y 46) :vx 24  :lo 1420 :hi 1740 :tint "#d0b3ff" :phase 1.9 :grabbed_by nil}
    #js {:id 9 :x 1720 :y (- ground-y 32) :base_y (- ground-y 32) :vx -22 :lo 1560 :hi 1790 :tint "#7bf7ff" :phase 3.1 :grabbed_by nil}]))

(defn story-progress
  "Returns progress through the current chapter as an integer percentage 0..100."
  [^js s]
  (let [ch (or (.-chapter s) 1)]
    (if (or (= ch 4) (= ch 12) (= ch 7) (= ch 8) (= ch 11))
      (-> (js/Math.round (* 100.0 (/ (or (.-t s) 0) 7.4))) (max 0) (min 100))
      (let [span (max 1 (- (- exit-x 18) 120.0))
            pct  (js/Math.round (* 100.0 (/ (- (.-x s) 120.0) span)))]
        (-> pct (max 0) (min 100))))))

(defn story-cutscene-phase
  "Returns cutscene dialogue phase (0/1 for ch 4 villain hall & ch 8 teleporter warp; 0/1/2 for ch 12 forest rest, ch 7 finale & ch 11 squad search), else nil."
  [^js s]
  (let [ch (or (.-chapter s) 1)
        t  (or (.-t s) 0)]
    (case ch
      4  (if (< t 3.4) 0 1)
      12 (cond (< t 3.4) 0 (< t 5.4) 1 :else 2)
      7  (cond (< t 3.0) 0 (< t 6.0) 1 :else 2)
      8  (if (< t 3.3) 0 1)
      11 (cond (< t 3.2) 0 (< t 5.5) 1 :else 2)
      nil)))

(def ^:private haunted-tables
  ;; Solid monster tables/chests in Chapter 5 (internal ch 6): block walking through on the floor,
  ;; and allow jumping over or landing & standing right on top!
  [{:x 215  :w 32 :h 20 :kind :zombie}
   {:x 460  :w 32 :h 20 :kind :slime}
   {:x 630  :w 32 :h 20 :kind :vampire}
   {:x 880  :w 32 :h 20 :kind :ghost}
   {:x 1120 :w 32 :h 20 :kind :zombie}
   {:x 1350 :w 32 :h 20 :kind :vampire}
   {:x 1555 :w 32 :h 20 :kind :slime}
   {:x 1710 :w 32 :h 20 :kind :ghost}])

(defn- resolve-table-x [ch ox nx y]
  (if (not= ch 6)
    nx
    (reduce
     (fn [cx tb]
       (let [top   (- ground-y (:h tb))
             hw    (* (:w tb) 0.5)
             left  (- (:x tb) hw)
             right (+ (:x tb) hw)
             gr    7]
         (if (and (> y (+ top 2))
                  (> (+ cx gr) left)
                  (< (- cx gr) right))
           (if (>= cx ox)
             (- left gr)
             (+ right gr))
           cx)))
     nx
     haunted-tables)))

(defn- table-support-y [ch x old-y]
  (if (not= ch 6)
    ground-y
    (reduce
     (fn [sy tb]
       (let [top   (- ground-y (:h tb))
             hw    (* (:w tb) 0.5)
             left  (- (:x tb) hw)
             right (+ (:x tb) hw)]
         (if (and (> (+ x 6) left)
                  (< (- x 6) right)
                  (<= old-y (+ top 4)))
           (min sy top)
           sy)))
     ground-y
     haunted-tables)))

(defn- generate-cobwebs []
  ;; Chapter 5 (internal ch 6) sticky cobweb curtains hanging in the haunted house corridor — touching slows you down!
  (to-array
   [{:id 0 :x 280  :w 32 :h 32}
    {:id 1 :x 515  :w 34 :h 34}
    {:id 2 :x 775  :w 32 :h 32}
    {:id 3 :x 1020 :w 34 :h 34}
    {:id 4 :x 1255 :w 32 :h 32}
    {:id 5 :x 1485 :w 34 :h 34}
    {:id 6 :x 1645 :w 30 :h 32}]))

(defn- generate-hunters []
  ;; Wicked human intruders patrolling the haunted house with bright flashlights & tranquilizer rifles!
  (to-array
   [#js {:id 0 :x 435  :lo 345  :hi 495  :speed 34 :dir -1 :alert_timer 0.0 :fire_cd 0.0 :walk_phase 0.0}
    #js {:id 1 :x 680  :lo 580  :hi 755  :speed 38 :dir -1 :alert_timer 0.0 :fire_cd 0.0 :walk_phase 1.2}
    #js {:id 2 :x 935  :lo 835  :hi 1000 :speed 40 :dir -1 :alert_timer 0.0 :fire_cd 0.0 :walk_phase 2.4}
    #js {:id 3 :x 1185 :lo 1085 :hi 1240 :speed 42 :dir -1 :alert_timer 0.0 :fire_cd 0.0 :walk_phase 3.6}
    #js {:id 4 :x 1415 :lo 1315 :hi 1465 :speed 44 :dir -1 :alert_timer 0.0 :fire_cd 0.0 :walk_phase 4.8}
    #js {:id 5 :x 1600 :lo 1535 :hi 1630 :speed 40 :dir -1 :alert_timer 0.0 :fire_cd 0.0 :walk_phase 5.5}]))

(defn create-story-state
  "Creates a fresh state object for Story Mode:
  1 = Factory Escape, 12 = Forest Rest Cutscene (1->2), 2 = Dark Night Forest,
  3 = Factory Rescue, 4 = Grand Hall Villain Cutscene (3->4), 5 = Outdoor Destroyer Droids (Luku 4),
  6 = Haunted House Interior (Luku 5), 7 = Finale Cutscene (Ghost meets Zombie, Vampire & Slime!),
  8 = Teleporter Cutscene (Ghost warped back to factory!), 9 = High-Security Factory Return (Luku 6),
  10 = Owl Night Forest Return (Luku 7), 11 = Squad Search Cutscene (Zombie, Vampire & Slime look for Ghost!)."
  ([] (create-story-state 1))
  ([chapter]
   (let [ch (case chapter 12 12 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 1)]
     #js {:chapter       ch
          :x             120.0
          :y             ground-y
          :vx            0.0
          :vy            0.0
          :facing        1
          :on_ground     true
          :crouch        false
          :web_slow      0.0
          :caught        false
          :won           false
          :freed         false
          :cutscene_sfx1 false
          :cutscene_sfx2 false
          :retry_grace   0.0
          :t             0.0
          :cam_x         0.0
          :capsules      (case ch
                           1 (generate-capsules false)
                           3 (generate-capsules false)
                           9 (generate-capsules true)
                           #js [])
          :lasers        (case ch 1 (generate-lasers) 3 (generate-rescue-lasers) 9 (generate-return-lasers) #js [])
          :obstacles     (case ch 2 (generate-forest-obstacles) 10 (generate-owl-forest-obstacles) #js [])
          :drones        (case ch 1 (generate-drones) 2 (generate-forest-drones) 3 (generate-rescue-drones) 9 (generate-return-drones) 10 (generate-owl-forest-drones) #js [])
          :owls          (if (= ch 10) (generate-owls) #js [])
          :tuhodroids    (if (= ch 5) (generate-tuhodroids) #js [])
          :wander_ghosts (if (= ch 5) (generate-wander-ghosts) #js [])
          :cobwebs       (if (= ch 6) (generate-cobwebs) #js [])
          :hunters       (if (= ch 6) (generate-hunters) #js [])
          :story_darts   #js []
          :bolts         #js []
          :freed_ghosts  #js []
          :particles     #js []})))

(defn- reset-story-in-place! [^js s chapter]
  (let [^js fresh (create-story-state chapter)]
    (set! (.-chapter s) (.-chapter fresh))
    (set! (.-x s) (.-x fresh))
    (set! (.-y s) (.-y fresh))
    (set! (.-vx s) 0)
    (set! (.-vy s) 0)
    (set! (.-facing s) 1)
    (set! (.-on-ground s) true)
    (set! (.-crouch s) false)
    (set! (.-web-slow s) 0.0)
    (set! (.-caught s) false)
    (set! (.-won s) false)
    (set! (.-freed s) false)
    (set! (.-cutscene-sfx1 s) false)
    (set! (.-cutscene-sfx2 s) false)
    (set! (.-retry-grace s) 0)
    (set! (.-t s) 0)
    (set! (.-cam-x s) 0)
    (set! (.-capsules s) (.-capsules fresh))
    (set! (.-lasers s) (.-lasers fresh))
    (set! (.-obstacles s) (.-obstacles fresh))
    (set! (.-drones s) (.-drones fresh))
    (set! (.-owls s) (.-owls fresh))
    (set! (.-tuhodroids s) (.-tuhodroids fresh))
    (set! (.-wander-ghosts s) (.-wander-ghosts fresh))
    (set! (.-cobwebs s) (.-cobwebs fresh))
    (set! (.-hunters s) (.-hunters fresh))
    (set! (.-story-darts s) #js [])
    (set! (.-bolts s) #js [])
    (set! (.-freed-ghosts s) #js [])
    (set! (.-particles s) #js [])))

(defn advance-chapter!
  "Advances Story Mode to the next stage (1 -> 12 -> 2 -> 3 -> 4 -> 5 -> 6 -> 7; and 8 -> 9 -> 10 -> 11)."
  [^js s]
  (let [ch  (or (.-chapter s) 1)
        nxt (case ch
              1  12
              12 2
              2  3
              3  4
              4  5
              5  6
              6  7
              8  9
              9  10
              10 11
              nil)]
    (when nxt
      (reset-story-in-place! s nxt)
      (sfx/play-switch!)
      true)))

(defn restart-chapter!
  "Restarts the specified chapter (or the current chapter when nil)."
  ([^js s] (restart-chapter! s (or (.-chapter s) 1)))
  ([^js s chapter]
   (reset-story-in-place! s (or chapter (.-chapter s) 1))))

(defn- spawn-ghost-burst! [^js s x y rgb count]
  (dotimes [i count]
    (let [a   (* i (/ (* 2 js/Math.PI) (max 1 count)))
          spd (+ 24 (* (js/Math.random) 58))]
      (.push (.-particles s)
             #js {:x     x
                  :y     y
                  :vx    (* (js/Math.cos a) spd)
                  :vy    (- (* (js/Math.sin a) spd) 14)
                  :life  (+ 0.35 (* (js/Math.random) 0.3))
                  :age   0
                  :rgb   rgb
                  :alpha 0.9
                  :size  (if (even? i) 3 2)}))))

(defn- laser-phase-state
  "Returns :on, :warn, or :off for a vertical cycling laser at time `t`."
  [laser t]
  (let [p   (:period laser)
        on  (:on-len laser)
        u   (mod (+ t (:phase laser)) p)]
    (cond
      (< u on)              :on
      (>= u (- p 0.48))     :warn
      :else                 :off)))

(defn- release-all-ghosts!
  "Shatters all remaining glass capsules in Chapter 3 and spawns joyful freed ghosts celebrating!"
  [^js s]
  (set! (.-freed s) true)
  (let [^js caps (.-capsules s)
        ^js fg   (.-freed-ghosts s)
        tints    ["#7bf7ff" "#9effc6" "#b8d4ff" "#d0b3ff" "#7bf7ff" "#9effc6"]]
    (dotimes [i (.-length caps)]
      (let [c (aget caps i)]
        (when-not (:broken? c)
          (aset caps i (assoc c :broken? true))
          (.push fg #js {:x     (:x c)
                         :y     (- ground-y 32)
                         :vx    (+ 38 (* (mod i 3) 14))
                         :vy    (- -26 (* (mod i 4) 7))
                         :tint  (:tint c)
                         :phase (* i 0.9)}))))
    ;; Also burst 6 happy celebrating ghosts right around the rescue console area so the finale pops!
    (dotimes [j 6]
      (let [gx (+ (- exit-x 115) (* j 26))]
        (.push fg #js {:x     gx
                       :y     (- ground-y 26 (* (mod j 2) 14))
                       :vx    (+ -18 (* (mod j 3) 18))
                       :vy    (- -22 (* (mod j 3) 8))
                       :tint  (nth tints (mod j (count tints)))
                       :phase (* j 1.15)})
        (spawn-ghost-burst! s gx (- ground-y 32) "130, 255, 215" 6)))))

;; ---------------------------------------------------------------------------
;; Story update loop

(defn update-story!
  "Advances Story Mode physics across Chapters 1–3, patrolling security, forest hazards, and chapter transitions."
  [^js s ^js keys-held vw dt up-pressed down-pressed]
  (let [t (+ (.-t s) dt)]
    (set! (.-t s) t)
    ;; Update particles
    (let [^js arr (.-particles s)]
      (loop [i (dec (.-length arr))]
        (when (>= i 0)
          (let [^js p (aget arr i)]
            (set! (.-age p) (+ (.-age p) dt))
            (if (>= (.-age p) (.-life p))
              (.splice arr i 1)
              (do
                (set! (.-x p) (+ (.-x p) (* (.-vx p) dt)))
                (set! (.-y p) (+ (.-y p) (* (.-vy p) dt))))))
          (recur (dec i)))))

    ;; Animate joyfully celebrating freed ghosts in Chapter 3 finale!
    (let [^js fg (.-freed-ghosts s)]
      (dotimes [i (.-length fg)]
        (let [^js g (aget fg i)]
          (set! (.-x g) (+ (.-x g) (* (.-vx g) dt)))
          (set! (.-y g) (max 42 (+ (.-y g) (* (.-vy g) dt))))
          (when (<= (.-y g) 68)
            (set! (.-vy g) (* (.-vy g) 0.92)))
          (when (< (js/Math.random) (* dt 4.0))
            (.push (.-particles s)
                   #js {:x     (.-x g)
                        :y     (+ (.-y g) 4)
                        :vx    (* (- (js/Math.random) 0.5) 18)
                        :vy    (+ 6 (* (js/Math.random) 12))
                        :life  0.55
                        :age   0
                        :rgb   "150, 255, 225"
                        :alpha 0.65
                        :size  2})))))

    ;; Patrol security drones (slow down slightly while locked onto the ghost)
    (let [^js drones (.-drones s)]
      (dotimes [i (.-length drones)]
        (let [^js d   (aget drones i)
              alert?  (> (or (.-alert-timer d) 0) 0)
              spd-mul (if alert? 0.45 1.0)
              nx      (+ (.-x d) (* (.-dir d) (.-speed d) spd-mul dt))]
          (when (> (or (.-flash d) 0) 0)
            (set! (.-flash d) (max 0 (- (.-flash d) dt))))
          (when (or (.-caught s) (.-won s))
            (set! (.-alert-timer d) 0))
          (cond
            (<= nx (.-lo d)) (do (set! (.-x d) (.-lo d)) (set! (.-dir d) 1))
            (>= nx (.-hi d)) (do (set! (.-x d) (.-hi d)) (set! (.-dir d) -1))
            :else            (set! (.-x d) nx))
          (when-not alert?
            (set! (.-aim-dir d) (.-dir d))))))

    ;; Advance fired drone laser bolts
    (let [^js bolts (.-bolts s)]
      (loop [i (dec (.-length bolts))]
        (when (>= i 0)
          (let [^js b (aget bolts i)
                age   (+ (.-age b) dt)
                nx    (+ (.-x b) (* (.-vx b) dt))
                ny    (+ (.-y b) (* (.-vy b) dt))]
            (set! (.-age b) age)
            (set! (.-x b) nx)
            (set! (.-y b) ny)
            (cond
              (>= ny (- ground-y 1))
              (do
                (spawn-ghost-burst! s nx (- ground-y 2) "255, 77, 109" 4)
                (.splice bolts i 1))

              (or (>= age (.-life b)) (< ny 16) (< nx 0) (> nx story-width))
              (.splice bolts i 1)

              :else nil))
          (recur (dec i)))))

    ;; Cutscenes (ch 12 = Forest rest & sudden realization; ch 4 = Angry fancy villain in grand ornate hall)
    (cond
      (= (or (.-chapter s) 1) 12)
      (do
        (when (and (not (.-cutscene-sfx1 s)) (>= t 3.4))
          (set! (.-cutscene-sfx1 s) true)
          (spawn-ghost-burst! s (* vw 0.42) (- ground-y 32) "165, 243, 252" 16)
          (sfx/play-ghost-gasp!))
        (when (and (not (.-cutscene-sfx2 s)) (>= t 5.4))
          (set! (.-cutscene-sfx2 s) true)
          (sfx/play-jump! 0.9 true))
        ;; Sparkling cyan wisp trail as the ghost zooms off toward the dark forest!
        (when (and (>= t 5.4) (< (js/Math.random) (* dt 16.0)))
          (let [gx (+ (* vw 0.42) (* (- t 5.4) 175))]
            (.push (.-particles s)
                   #js {:x     (- gx 10)
                        :y     (- ground-y 26 (* (js/Math.sin (* t 8.0)) 3))
                        :vx    (- -26 (* (js/Math.random) 18))
                        :vy    (* (- (js/Math.random) 0.5) 16)
                        :life  0.48
                        :age   0
                        :rgb   "140, 248, 255"
                        :alpha 0.80
                        :size  3})))
        ;; Automatically enter Chapter 2: Pimeä yömetsä when finished, or early on ↓ press
        (when (or (>= t 7.5) (and down-pressed (>= t 0.7)))
          (reset-story-in-place! s 2)
          (sfx/play-switch!)))

      (= (or (.-chapter s) 1) 4)
      (do
        (when (and (not (.-cutscene-sfx1 s)) (>= t 0.22))
          (set! (.-cutscene-sfx1 s) true)
          (sfx/play-villain-rant!))
        (when (and (not (.-cutscene-sfx2 s)) (>= t 4.1))
          (set! (.-cutscene-sfx2 s) true)
          (sfx/play-droid-roll-out!))
        ;; Angry foot-stomp dust puffs while the villain paces & spins furiously
        (when (< (js/Math.random) (* dt 5.5))
          (let [vx (+ (* vw 0.5) (* (js/Math.sin (* t 3.3)) 74))]
            (.push (.-particles s)
                   #js {:x     vx
                        :y     (- ground-y 3)
                        :vx    (* (- (js/Math.random) 0.5) 28)
                        :vy    (- -12 (* (js/Math.random) 16))
                        :life  0.35
                        :age   0
                        :rgb   "253, 224, 71"
                        :alpha 0.55
                        :size  2})))
        ;; Advance into Chapter 4 outdoor level automatically after cutscene, or early on ↓ press
        (when (or (>= t 7.4) (and down-pressed (>= t 0.7)))
          (reset-story-in-place! s 5)
          (sfx/play-switch!)))

      (= (or (.-chapter s) 1) 7)
      ;; Chapter 5 Finale Cutscene: Ghost meets Zombie, Vampire & Slime (identical to main game!) and joins the squad!
      (do
        (when (and (not (.-cutscene-sfx1 s)) (>= t 2.95))
          (set! (.-cutscene-sfx1 s) true)
          (spawn-ghost-burst! s (* vw 0.48) (- ground-y 32) "130, 255, 210" 20)
          (sfx/play-map-piece!))
        (when (and (not (.-cutscene-sfx2 s)) (>= t 5.95))
          (set! (.-cutscene-sfx2 s) true)
          (set! (.-won s) true)
          (spawn-ghost-burst! s (* vw 0.50) (- ground-y 38) "253, 224, 71" 26)
          (sfx/play-map-complete!))
        (when (and (>= t 3.0) (< (js/Math.random) (* dt 5.0)))
          (.push (.-particles s)
                 #js {:x     (+ (* vw 0.34) (* (js/Math.random) (* vw 0.32)))
                      :y     (- ground-y 24 (* (js/Math.random) 26))
                      :vx    (* (- (js/Math.random) 0.5) 22)
                      :vy    (- -14 (* (js/Math.random) 18))
                      :life  0.65
                      :age   0
                      :rgb   (if (< (js/Math.random) 0.5) "125, 245, 255" "163, 255, 138")
                      :alpha 0.85
                      :size  2}))
        (when (and (.-won s) up-pressed)
          (reset-story-in-place! s 7)))

      (= (or (.-chapter s) 1) 8)
      ;; Teleporter Cutscene: Swirling portal pulls the Ghost straight back into the high-security factory!
      (do
        (when (and (not (.-cutscene-sfx1 s)) (>= t 0.2))
          (set! (.-cutscene-sfx1 s) true)
          (spawn-ghost-burst! s (* vw 0.56) (- ground-y 32) "192, 132, 252" 22)
          (sfx/play-teleporter-warp!))
        (when (and (not (.-cutscene-sfx2 s)) (>= t 3.35))
          (set! (.-cutscene-sfx2 s) true)
          (spawn-ghost-burst! s (* vw 0.44) (- ground-y 26) "125, 245, 255" 26)
          (sfx/play-ghost-gasp!))
        ;; Crackling violet-cyan teleporter vortex sparks!
        (when (< (js/Math.random) (* dt 16.0))
          (let [cx (if (< t 3.3) (* vw 0.56) (* vw 0.44))
                a  (* (js/Math.random) (* 2 js/Math.PI))
                r  (+ 12 (* (js/Math.random) 26))]
            (.push (.-particles s)
                   #js {:x     (+ cx (* (js/Math.cos a) r))
                        :y     (+ (- ground-y 34) (* (js/Math.sin a) r))
                        :vx    (* (- (js/Math.cos a)) 28)
                        :vy    (* (- (js/Math.sin a)) 28)
                        :life  0.52
                        :age   0
                        :rgb   (if (< (js/Math.random) 0.5) "192, 132, 252" "103, 232, 249")
                        :alpha 0.88
                        :size  2})))
        ;; Advance into Chapter 6 (internal ch 9: Takaisin kammottavalla tehtaalla) automatically, or early on ↓
        (when (or (>= t 7.2) (and down-pressed (>= t 0.7)))
          (reset-story-in-place! s 9)
          (sfx/play-switch!)))

      (= (or (.-chapter s) 1) 11)
      ;; Squad Search Cutscene (after Chapter 7): Zombie, Vampire & Slime worry about where Ghost vanished and set off together!
      (do
        (when (and (not (.-cutscene-sfx1 s)) (>= t 3.2))
          (set! (.-cutscene-sfx1 s) true)
          (spawn-ghost-burst! s (* vw 0.36) (- ground-y 16) "192, 132, 252" 16)
          (sfx/play-ghost-gasp!))
        (when (and (not (.-cutscene-sfx2 s)) (>= t 7.1))
          (set! (.-cutscene-sfx2 s) true)
          (set! (.-won s) true)
          (sfx/play-map-piece!))
        ;; Residual faint violet sparks crackling off the empty Teleporter pad on the city street!
        (when (< (js/Math.random) (* dt 5.5))
          (.push (.-particles s)
                 #js {:x     (+ (* vw 0.36) (* (- (js/Math.random) 0.5) 26))
                      :y     (- ground-y 6 (* (js/Math.random) 16))
                      :vx    (* (- (js/Math.random) 0.5) 14)
                      :vy    (- -10 (* (js/Math.random) 14))
                      :life  0.55
                      :age   0
                      :rgb   "192, 132, 252"
                      :alpha 0.75
                      :size  2}))
        (when (and (.-won s) up-pressed)
          (reset-story-in-place! s 11)))

      :else
      (do
    ;; Animate floating outdoor companion ghosts (Chapter 5 / Luku 4)
    (when-let [^js wgs (.-wander-ghosts s)]
      (dotimes [i (.-length wgs)]
        (let [^js g (aget wgs i)]
          (if-let [^js dr (.-grabbed-by g)]
            ;; Held inside a Destroyer Droid's big grabbing claw-hands!
            (do
              (set! (.-x g) (+ (.-x dr) (* (.-dir dr) 16)))
              (set! (.-y g) (- ground-y 16 (* (js/Math.sin (* t 18.0)) 2))))
            ;; Freely bobbing & drifting outdoors (flocking toward Sanctuary on win!)
            (let [vx (if (.-won s) 56 (.-vx g))
                  nx (+ (.-x g) (* vx dt))]
              (set! (.-y g) (+ (.-base-y g) (* (js/Math.sin (+ (* t 3.2) (.-phase g))) 8)))
              (cond
                (.-won s)        (set! (.-x g) (min (+ exit-x 18) nx))
                (<= nx (.-lo g)) (do (set! (.-x g) (.-lo g)) (set! (.-vx g) (js/Math.abs (.-vx g))))
                (>= nx (.-hi g)) (do (set! (.-x g) (.-hi g)) (set! (.-vx g) (- (js/Math.abs (.-vx g)))))
                :else            (set! (.-x g) nx)))))))

    ;; Patrol ground-rolling wheeled Destroyer Droids + telescopic launching claw-hand attacks (Chapter 5 / Luku 4)
    (when-let [^js tds (.-tuhodroids s)]
      (let [^js wgs (.-wander-ghosts s)
            px      (.-x s)
            py-mid  (- (.-y s) (if (.-crouch s) 8 15))
            active? (and (not (.-caught s)) (not (.-won s)))]
        (dotimes [i (.-length tds)]
          (let [^js d     (aget tds i)
                arm-state (or (.-arm-state d) "idle")]
            (cond
              (> (or (.-stun d) 0) 0)
              (do
                (set! (.-stun d) (max 0 (- (.-stun d) dt)))
                (set! (.-reach d) (max 0 (- (.-reach d) (* dt 3.0))))
                (set! (.-arm-state d) "idle")
                (set! (.-arm-prog d) 0.0))

              (and (not active?) (= arm-state "aim"))
              (do
                (set! (.-arm-state d) "idle")
                (set! (.-arm-prog d) 0.0))

              (= arm-state "aim")
              ;; Paused while telegraphing flashing red trajectory line toward the locked ghost position!
              (let [rem (- (or (.-arm-timer d) 0) dt)]
                (set! (.-arm-timer d) rem)
                (set! (.-reach d) (min 1.0 (+ (.-reach d) (* dt 3.0))))
                (when (<= rem 0)
                  (set! (.-arm-state d) "extend")
                  (set! (.-arm-prog d) 0.0)
                  (spawn-ghost-burst! s (+ (.-x d) (* (.-dir d) 8)) (- ground-y 18) "255, 100, 125" 5)
                  (sfx/play-arm-launch!)))

              (= arm-state "extend")
              ;; Claw-hand shooting straight out along the locked trajectory on a stretched metallic arm!
              (let [np (+ (or (.-arm-prog d) 0) (* dt 3.4))]
                (if (>= np 1.0)
                  (do
                    (set! (.-arm-prog d) 1.0)
                    (set! (.-arm-state d) "retract")
                    (spawn-ghost-burst! s (.-arm-tx d) (.-arm-ty d) "255, 90, 120" 6)
                    (sfx/play-droid-grab!))
                  (set! (.-arm-prog d) np)))

              (= arm-state "retract")
              ;; Smoothly reeling the stretched claw-hand back into the Destroyer Droid
              (let [np (- (or (.-arm-prog d) 0) (* dt 2.4))]
                (if (<= np 0.0)
                  (do
                    (set! (.-arm-prog d) 0.0)
                    (set! (.-arm-state d) "idle")
                    (set! (.-arm-cd d) 2.4))
                  (set! (.-arm-prog d) np)))

              :else
              (let [dx           (.-x d)
                    _            (when (> (or (.-arm-cd d) 0) 0)
                                   (set! (.-arm-cd d) (max 0 (- (.-arm-cd d) dt))))
                    dist-p       (js/Math.abs (- px dx))
                    can-launch?  (and active?
                                      (<= (or (.-arm-cd d) 0) 0)
                                      (>= dist-p 42)
                                      (<= dist-p 180))]
                (if can-launch?
                  ;; Lock trajectory straight toward the ghost's current spot and start aiming!
                  (do
                    (set! (.-dir d) (if (>= px dx) 1 -1))
                    (set! (.-arm-state d) "aim")
                    (set! (.-arm-timer d) 0.90)
                    (set! (.-arm-tx d) px)
                    (set! (.-arm-ty d) (max 90 (min (- ground-y 8) py-mid)))
                    (set! (.-arm-prog d) 0.0)
                    (sfx/play-drone-alert!))
                  ;; Regular wheeled patrol & close-range grabbing
                  (let [near-player? (and active?
                                          (<= dist-p 130)
                                          (>= px (- (.-lo d) 24))
                                          (<= px (+ (.-hi d) 24)))
                        ^js target-g (when (and (nil? (.-grabbed d)) wgs)
                                       (loop [j 0 best nil best-d 115]
                                         (if (= j (.-length wgs))
                                           best
                                           (let [^js g (aget wgs j)
                                                 gd    (js/Math.abs (- (.-x g) dx))]
                                             (if (and (nil? (.-grabbed-by g)) (< gd best-d))
                                               (recur (inc j) g gd)
                                               (recur (inc j) best best-d))))))
                        chase-x      (cond
                                       near-player? px
                                       target-g     (.-x target-g)
                                       :else        nil)
                        chasing?     (some? chase-x)
                        dir          (if chasing?
                                       (if (>= chase-x dx) 1 -1)
                                       (.-dir d))
                        spd          (* (.-speed d) (if chasing? 1.18 0.85))
                        nx           (+ dx (* dir spd dt))]
                    (set! (.-dir d) dir)
                    (set! (.-wheel d) (+ (.-wheel d) (* dir spd dt 0.22)))
                    (cond
                      (<= nx (.-lo d)) (do (set! (.-x d) (.-lo d)) (when-not chasing? (set! (.-dir d) 1)))
                      (>= nx (.-hi d)) (do (set! (.-x d) (.-hi d)) (when-not chasing? (set! (.-dir d) -1)))
                      :else            (set! (.-x d) nx))
                    ;; Extend giant mechanical grabbing arms when closing in on a ghost or the player!
                    (let [grabbing? (or (some? (.-grabbed d))
                                        (and chasing? (<= (js/Math.abs (- chase-x (.-x d))) 54)))]
                      (set! (.-reach d)
                            (if grabbing?
                              (min 1.0 (+ (.-reach d) (* dt 4.5)))
                              (max 0.0 (- (.-reach d) (* dt 3.0))))))
                    ;; Try to grab an ungrabbed low-floating companion ghost!
                    (when (and target-g (nil? (.-grabbed d)) (nil? (.-grabbed-by target-g)))
                      (let [hand-x (+ (.-x d) (* (.-dir d) 16))
                            gdx    (js/Math.abs (- (.-x target-g) hand-x))
                            gdy    (js/Math.abs (- (.-y target-g) (- ground-y 20)))]
                        (when (and (<= gdx 13) (<= gdy 18))
                          (set! (.-grabbed d) target-g)
                          (set! (.-grabbed-by target-g) d)
                          (spawn-ghost-burst! s hand-x (- ground-y 18) "255, 90, 120" 7)
                          (sfx/play-droid-grab!))))))))))))

    ;; Patrol wicked humans with flashlights & tranquilizer rifles (Chapter 6 / Luku 5)
    (when-let [^js hunters (.-hunters s)]
      (let [active? (and (not (.-caught s)) (not (.-won s)))]
        (dotimes [i (.-length hunters)]
          (let [^js h  (aget hunters i)
                alert? (and active? (> (or (.-alert-timer h) 0) 0))]
            (when (not active?)
              (set! (.-alert-timer h) 0))
            (when-not alert?
              (let [nx (+ (.-x h) (* (.-dir h) (.-speed h) dt))]
                (set! (.-walk-phase h) (+ (.-walk-phase h) (* dt 7.0)))
                (cond
                  (<= nx (.-lo h)) (do (set! (.-x h) (.-lo h)) (set! (.-dir h) 1))
                  (>= nx (.-hi h)) (do (set! (.-x h) (.-hi h)) (set! (.-dir h) -1))
                  :else            (set! (.-x h) nx))))))))

    ;; Advance fired haunted-house tranquilizer darts (Chapter 6 / Luku 5)
    (when-let [^js darts (.-story-darts s)]
      (loop [i (dec (.-length darts))]
        (when (>= i 0)
          (let [^js dr (aget darts i)
                age    (+ (.-age dr) dt)
                nx     (+ (.-x dr) (* (.-vx dr) dt))]
            (set! (.-age dr) age)
            (set! (.-x dr) nx)
            (when (or (>= age (.-life dr)) (< nx 0) (> nx story-width))
              (.splice darts i 1)))
          (recur (dec i)))))

    (if (or (.-caught s) (.-won s))
      (do
        (when (> (.-retry-grace s) 0)
          (set! (.-retry-grace s) (max 0 (- (.-retry-grace s) dt))))
        (when (<= (.-retry-grace s) 0)
          (cond
            (and (.-won s) down-pressed (let [c (or (.-chapter s) 1)] (or (< c 7) (= c 9) (= c 10))))
            (advance-chapter! s)

            up-pressed
            (reset-story-in-place! s (or (.-chapter s) 1)))))

      ;; Active ghostly escape gameplay
      (let [ch      (or (.-chapter s) 1)
            ox      (.-x s)
            oy      (.-y s)
            dir     (+ (if (.-right keys-held) 1 0)
                       (if (.-left keys-held) -1 0))
            crouch? (and (.-down keys-held) (.-on-ground s))
            _       (when (> (or (.-web-slow s) 0) 0)
                      (set! (.-web-slow s) (max 0 (- (.-web-slow s) dt))))
            slowed? (> (or (.-web-slow s) 0) 0)
            base-sp (if crouch? ghost-phase-speed ghost-speed)
            spd     (if slowed? (* base-sp 0.40) base-sp)
            raw-nx  (-> (+ ox (* dir spd dt))
                        (max min-x)
                        (min (+ exit-x 16)))
            nx      (resolve-table-x ch ox raw-nx oy)
            supp-y  (table-support-y ch nx oy)]
        (set! (.-crouch s) crouch?)
        (when-not (zero? dir)
          (set! (.-facing s) dir))
        (set! (.-x s) nx)
        (set! (.-vx s) (* dir spd))
        ;; Walked off the edge of a raised table platform -> gently fall to the floor!
        (when (and (.-on-ground s) (< oy supp-y))
          (set! (.-on-ground s) false))
        ;; Subtle sticky cobweb silk puffs when pushing through cobwebs
        (when (and slowed? (not (zero? dir)) (< (js/Math.random) (* dt 8.0)))
          (.push (.-particles s)
                 #js {:x     nx
                      :y     (- oy 12)
                      :vx    (* (- (.-facing s)) 8)
                      :vy    (- -6 (* (js/Math.random) 8))
                      :life  0.35
                      :age   0
                      :rgb   "226, 232, 240"
                      :alpha 0.70
                      :size  2}))

        ;; Floaty ghost jump on ↑
        (when (and up-pressed (.-on-ground s))
          (set! (.-vy s) ghost-jump-vy)
          (set! (.-on-ground s) false)
          (set! (.-crouch s) false)
          (spawn-ghost-burst! s nx (- oy 6) "165, 243, 252" 5)
          (sfx/play-jump! 0.8 true))

        ;; Gentle floaty ghost gravity + solid landing on tables or floor
        (when-not (.-on-ground s)
          (let [vy (+ (.-vy s) (* ghost-gravity dt))
                ny (+ oy (* vy dt))]
            (set! (.-vy s) vy)
            (cond
              (and (>= vy 0) (<= oy (+ supp-y 4)) (>= ny supp-y))
              (do
                (set! (.-y s) supp-y)
                (set! (.-vy s) 0)
                (set! (.-on-ground s) true))

              (>= ny ground-y)
              (do
                (set! (.-y s) ground-y)
                (set! (.-vy s) 0)
                (set! (.-on-ground s) true))

              :else
              (set! (.-y s) ny))))

        ;; Ambient ethereal ghost wisp particles while moving
        (when (and (not (zero? dir)) (< (js/Math.random) (* dt 7.0)))
          (.push (.-particles s)
                 #js {:x     (- nx (* (.-facing s) 6))
                      :y     (- (.-y s) (if crouch? 8 15))
                      :vx    (* (- (.-facing s)) 12)
                      :vy    (- -4 (* (js/Math.random) 10))
                      :life  0.38
                      :age   0
                      :rgb   "165, 243, 252"
                      :alpha 0.55
                      :size  2}))

        ;; Camera smoothly tracks ghost with generous forward look-ahead
        (let [desired (-> (- (+ nx (* (.-facing s) 42)) (* vw 0.42))
                          (max 0)
                          (min (max 0 (- story-width vw))))]
          (set! (.-cam-x s) (+ (.-cam-x s) (* (- desired (.-cam-x s)) (min 1 (* 6.5 dt))))))

        ;; Check factory security collisions (lasers & patrolling drones)
        (let [gx   (.-x s)
              gy   (.-y s)
              gtop (- gy (if (.-crouch s) 14 27))
              gbot (- gy 2)
              zap! (fn []
                     (set! (.-caught s) true)
                     (set! (.-retry-grace s) 0.45)
                     (spawn-ghost-burst! s gx (- gy 14) (if (or (= ch 9) (= ch 10)) "192, 132, 252" "255, 77, 109") 18)
                     (sfx/play-ghost-zap!))]
          ;; 1. Lasers — only lethal when the ghost visibly touches an active RED laser beam!
          (let [^js lasers (.-lasers s)]
            (dotimes [i (.-length lasers)]
              (when-not (.-caught s)
                (let [l (aget lasers i)]
                  (if (= (:kind l) :vertical)
                    ;; Strictly lethal ONLY when the red beam is :on (never during :off or yellow :warn)
                    (when (and (= (laser-phase-state l t) :on)
                               (<= (js/Math.abs (- gx (:x l))) 5))
                      (zap!))
                    ;; :high horizontal red laser — strictly between the two steel pylons, safe to crouch under!
                    (let [lx (:x l)
                          lw (:w l)
                          ly (:y l)]
                      (when (and (>= gx (+ lx 1))
                                 (<= gx (+ lx lw -1))
                                 (<= gtop (+ ly 1))
                                 (>= gbot (- ly 1)))
                        (zap!))))))))
          ;; 1b. Forest obstacles (Chapter 2: low thorny branches to crouch under, electric traps to jump over)
          (when-let [^js obs (.-obstacles s)]
            (dotimes [i (.-length obs)]
              (when-not (.-caught s)
                (let [o (aget obs i)]
                  (if (= (:kind o) :branch)
                    (let [bx (:x o)
                          bw (:w o)
                          by (:y o)]
                      (when (and (>= gx (+ bx 2))
                                 (<= gx (+ bx bw -2))
                                 (<= gtop (+ by 1))
                                 (>= gbot (- by 6)))
                        (zap!)))
                    ;; :trap floor shock barrier — jump cleanly over with ↑!
                    (let [tx (:x o)
                          tw (:w o)
                          th (:h o)]
                      (when (and (>= gx (+ tx 2))
                                 (<= gx (+ tx tw -2))
                                 (>= gbot (- ground-y th -2)))
                        (zap!))))))))
          ;; 2. High-flying patrol drones: stepping into red spotlight alerts drone & makes it fire laser bolts!
          (let [^js drones (.-drones s)
                gmid       (* 0.5 (+ gtop gbot))]
            (dotimes [i (.-length drones)]
              (let [^js d    (aget drones i)
                    dx       (.-x d)
                    dy       (.-y d)
                    cone-top (+ dy 6)
                    cone-h   (max 1 (- ground-y cone-top))
                    frac     (-> (/ (- gmid cone-top) cone-h) (max 0) (min 1))
                    half-w   (+ 7 (* 18 frac))
                    in-light? (and (>= gbot cone-top)
                                   (<= (js/Math.abs (- gx dx)) half-w))]
                (when in-light?
                  (when (<= (or (.-alert-timer d) 0) 0)
                    (set! (.-fire-cd d) 0.50)
                    (sfx/play-drone-alert!))
                  (set! (.-alert-timer d) 2.6))
                (when (> (or (.-alert-timer d) 0) 0)
                  (if (> (js/Math.abs (- gx dx)) 210)
                    (set! (.-alert-timer d) 0)
                    (do
                      (set! (.-alert-timer d) (max 0 (- (.-alert-timer d) dt)))
                      (set! (.-aim-dir d) (if (>= gx dx) 1 -1))
                      (let [cd (- (or (.-fire-cd d) 0) dt)]
                        (if (<= cd 0)
                          (let [ox   dx
                                oy   (+ dy 6)
                                tx   gx
                                ty   gmid
                                vx0  (- tx ox)
                                vy0  (- ty oy)
                                dist (max 1 (js/Math.hypot vx0 vy0))
                                spd  125.0]
                            (.push (.-bolts s)
                                   #js {:x    ox
                                        :y    oy
                                        :vx   (* (/ vx0 dist) spd)
                                        :vy   (* (/ vy0 dist) spd)
                                        :age  0.0
                                        :life 2.4})
                            (set! (.-fire-cd d) 0.95)
                            (set! (.-flash d) 0.14)
                            (spawn-ghost-burst! s ox oy (if (or (= ch 9) (= ch 10)) "192, 132, 252" "255, 110, 130") 4)
                            (sfx/play-drone-laser!))
                          (set! (.-fire-cd d) cd)))))))))
          ;; 3. Fired drone laser bolts — dodgeable! Only zaps if a bolt actually hits the ghost
          (let [^js bolts (.-bolts s)]
            (loop [i (dec (.-length bolts))]
              (when (and (>= i 0) (not (.-caught s)))
                (let [^js b (aget bolts i)
                      bx    (.-x b)
                      by    (.-y b)]
                  (when (and (<= (js/Math.abs (- bx gx)) 6)
                             (>= by gtop)
                             (<= by gbot))
                    (.splice bolts i 1)
                    (zap!)))
                (recur (dec i)))))

          ;; 4. Ground-rolling wheeled Tuhodroidit (Chapter 5 / Luku 4):
          ;; Jump on top of a droid to bounce & stun it (freeing any grabbed ghost!), or dodge its body & launched claw-hand!
          (when-let [^js tds (.-tuhodroids s)]
            (dotimes [i (.-length tds)]
              (when-not (.-caught s)
                (let [^js d (aget tds i)]
                  (when (<= (or (.-stun d) 0) 0)
                    (let [dx          (.-x d)
                          arm-st      (or (.-arm-state d) "idle")
                          launched?   (or (= arm-st "extend") (= arm-st "retract"))
                          hand-x      (+ dx (* (.-dir d) (+ 10 (* (.-reach d) 9))))
                          near-x?     (or (<= (js/Math.abs (- gx dx)) 12)
                                          (and (not launched?) (<= (js/Math.abs (- gx hand-x)) 9)))
                          stomp?      (and (> (.-vy s) 0)
                                           (<= (js/Math.abs (- gx dx)) 16)
                                           (>= gbot (- ground-y 32))
                                           (<= gbot (- ground-y 15)))
                          ;; Launched stretching claw-hand collision check!
                          claw-hit?   (when (and launched? (> (or (.-arm-prog d) 0) 0.08))
                                        (let [ox (+ dx (* (.-dir d) 6))
                                              oy (- ground-y 18)
                                              p  (.-arm-prog d)
                                              cx (+ ox (* (- (.-arm-tx d) ox) p))
                                              cy (+ oy (* (- (.-arm-ty d) oy) p))]
                                          (and (<= (js/Math.abs (- cx gx)) 9)
                                               (>= cy (- gtop 4))
                                               (<= cy (+ gbot 4)))))]
                      (cond
                        stomp?
                        (do
                          (set! (.-vy s) -178.0)
                          (set! (.-on-ground s) false)
                          (set! (.-stun d) 3.2)
                          (set! (.-arm-state d) "idle")
                          (set! (.-arm-prog d) 0.0)
                          (set! (.-arm-cd d) 2.2)
                          (when-let [^js cg (.-grabbed d)]
                            (set! (.-grabbed-by cg) nil)
                            (set! (.-grabbed d) nil)
                            (spawn-ghost-burst! s (.-x cg) (.-y cg) "125, 255, 220" 12))
                          (spawn-ghost-burst! s dx (- ground-y 26) "253, 224, 71" 10)
                          (sfx/play-minion-pop! 0.9))

                        (or claw-hit? (and near-x? (>= gbot (- ground-y 22))))
                        (do
                          (sfx/play-droid-grab!)
                          (zap!)))))))))

          ;; 5. Sticky cobwebs (Chapter 6 / Luku 5): slow the ghost's movement when gliding through them!
          (when-let [^js webs (.-cobwebs s)]
            (dotimes [i (.-length webs)]
              (let [w  (aget webs i)
                    wx (:x w)
                    ww (:w w)
                    wh (:h w)]
                (when (and (>= gx (- wx 3))
                           (<= gx (+ wx ww 3))
                           (>= gbot (- ground-y wh)))
                  (set! (.-web-slow s) 0.28)))))

          ;; 6. Wicked humans with flashlights & tranquilizer rifles (Chapter 6 / Luku 5)!
          (when-let [^js hunters (.-hunters s)]
            (dotimes [i (.-length hunters)]
              (when-not (.-caught s)
                (let [^js h   (aget hunters i)
                      hx      (.-x h)
                      hdir    (.-dir h)
                      rel-x   (* (- gx hx) hdir)
                      ;; Bright yellow flashlight cone reaches 84px forward; crouching low sneaks beneath it!
                      in-beam? (and (>= rel-x 4)
                                    (<= rel-x 84)
                                    (not (.-crouch s))
                                    (>= gbot (- ground-y 32)))]
                  (when in-beam?
                    (when (<= (or (.-alert-timer h) 0) 0)
                      (set! (.-fire-cd h) 0.72)
                      (sfx/play-drone-alert!))
                    (set! (.-alert-timer h) 1.55))
                  (when (> (or (.-alert-timer h) 0) 0)
                    (if (> (js/Math.abs (- gx hx)) 130)
                      (set! (.-alert-timer h) 0)
                      (do
                        (set! (.-alert-timer h) (max 0 (- (.-alert-timer h) dt)))
                        (set! (.-dir h) (if (>= gx hx) 1 -1))
                        (let [cd (- (or (.-fire-cd h) 0) dt)]
                          (if (<= cd 0)
                            (let [fdir (.-dir h)]
                              (.push (.-story-darts s)
                                     #js {:x    (+ hx (* fdir 12))
                                          :y    (- ground-y 19)
                                          :vx   (* fdir 154.0)
                                          :dir  fdir
                                          :age  0.0
                                          :life 1.5})
                              (set! (.-fire-cd h) 1.85)
                              (sfx/play-dart-shot! 0.9))
                            (set! (.-fire-cd h) cd))))))))))

          ;; 7. Fired tranquilizer darts — crouch (↓) to glide underneath or jump (↑) over!
          (when-let [^js darts (.-story-darts s)]
            (loop [i (dec (.-length darts))]
              (when (and (>= i 0) (not (.-caught s)))
                (let [^js dr (aget darts i)
                      dx     (.-x dr)
                      dy     (.-y dr)]
                  (when (and (<= (js/Math.abs (- dx gx)) 7)
                             (>= dy gtop)
                             (<= dy gbot))
                    (.splice darts i 1)
                    (set! (.-caught s) true)
                    (set! (.-retry-grace s) 0.45)
                    (spawn-ghost-burst! s gx (- gy 14) "103, 232, 249" 18)
                    (sfx/play-player-sleep!)))
                (recur (dec i)))))

          ;; 8. Nocturnal Eagle Owls (Huuhkajat — Chapter 7 / internal ch 10)!
          ;; Sit perched on pine branches; when Ghost approaches, take off flapping and periodically swoop
          ;; until Ghost escapes far enough away!
          (when-let [^js owls (.-owls s)]
            (dotimes [i (.-length owls)]
              (let [^js o   (aget owls i)
                    st      (.-state o)
                    ox      (.-x o)
                    oy      (.-y o)
                    hx      (.-home-x o)
                    hy      (.-home-y o)
                    dist-g  (js/Math.abs (- gx ox))
                    dist-hm (js/Math.abs (- gx hx))
                    hover-y (- ground-y 76)]
                (when (not= st "perched")
                  (set! (.-wing o) (+ (.-wing o) (* dt (if (= st "swoop") 19.0 13.5)))))
                (case st
                  "perched"
                  (do
                    (set! (.-facing o) (if (>= gx ox) 1 -1))
                    (when (and (not (.-caught s)) (<= dist-g 145))
                      (set! (.-state o) "hover")
                      (set! (.-timer o) 0.95)
                      (sfx/play-owl-hoot!)))

                  "hover"
                  (let [dx   (- gx ox)
                        step (* (if (>= dx 0) 1 -1) (min (js/Math.abs dx) (* 76.0 dt)))
                        nx   (+ ox step)
                        ny   (+ oy (* (- hover-y oy) (min 1.0 (* 4.2 dt))) (* (js/Math.sin (* t 6.0)) 0.35))
                        rem  (- (.-timer o) dt)]
                    (set! (.-x o) nx)
                    (set! (.-y o) ny)
                    (set! (.-facing o) (if (>= dx 0) 1 -1))
                    (set! (.-timer o) rem)
                    (cond
                      (or (> dist-hm 235) (> dist-g 205))
                      (set! (.-state o) "return")

                      (and (<= rem 0) (<= (js/Math.abs (- gx nx)) 128) (not (.-caught s)))
                      (do
                        (set! (.-state o) "windup")
                        (set! (.-timer o) 0.56)
                        (set! (.-tx o) gx)
                        (set! (.-ty o) (- gy 15)))))

                  "windup"
                  (let [rem (- (.-timer o) dt)]
                    (set! (.-facing o) (if (>= (.-tx o) ox) 1 -1))
                    (set! (.-y o) (+ oy (* (- (- hover-y 8) oy) (min 1.0 (* 6.0 dt)))))
                    (set! (.-timer o) rem)
                    (when (<= rem 0)
                      (let [ddx (- (.-tx o) ox)
                            ddy (- (.-ty o) oy)
                            len (max 1.0 (js/Math.hypot ddx ddy))
                            spd 182.0]
                        (set! (.-vx o) (* (/ ddx len) spd))
                        (set! (.-vy o) (* (/ ddy len) spd))
                        (set! (.-state o) "swoop")
                        (set! (.-timer o) 0.68)
                        (sfx/play-owl-swoop!))))

                  "swoop"
                  (let [nx  (+ ox (* (.-vx o) dt))
                        ny  (min (- ground-y 10) (+ oy (* (.-vy o) dt)))
                        rem (- (.-timer o) dt)]
                    (set! (.-x o) nx)
                    (set! (.-y o) ny)
                    (set! (.-timer o) rem)
                    ;; Swoop collision check against Ghost!
                    (when (and (not (.-caught s))
                               (<= (js/Math.abs (- nx gx)) 11)
                               (>= (+ ny 6) gtop)
                               (<= (- ny 6) gbot))
                      (set! (.-caught s) true)
                      (set! (.-retry-grace s) 0.45)
                      (spawn-ghost-burst! s gx (- gy 14) "251, 191, 36" 18)
                      (sfx/play-ghost-zap!))
                    (when (or (<= rem 0)
                              (and (<= (js/Math.abs (- nx (.-tx o))) 8)
                                   (<= (js/Math.abs (- ny (.-ty o))) 8))
                              (>= ny (- ground-y 11)))
                      (set! (.-state o) "recover")
                      (set! (.-timer o) 0.65)))

                  "recover"
                  (let [nx  (+ ox (* (.-facing o) 42.0 dt))
                        ny  (+ oy (* (- hover-y oy) (min 1.0 (* 4.8 dt))))
                        rem (- (.-timer o) dt)]
                    (set! (.-x o) nx)
                    (set! (.-y o) ny)
                    (set! (.-timer o) rem)
                    (when (<= rem 0)
                      (if (or (> (js/Math.abs (- gx hx)) 235) (> (js/Math.abs (- gx nx)) 205))
                        (set! (.-state o) "return")
                        (do
                          (set! (.-state o) "hover")
                          (set! (.-timer o) 1.55)))))

                  "return"
                  (let [ddx (- hx ox)
                        ddy (- hy oy)
                        d   (js/Math.hypot ddx ddy)]
                    (set! (.-facing o) (if (>= ddx 0) 1 -1))
                    (if (<= d 6.0)
                      (do
                        (set! (.-x o) hx)
                        (set! (.-y o) hy)
                        (set! (.-state o) "perched"))
                      (let [spd 84.0]
                        (set! (.-x o) (+ ox (* (/ ddx d) spd dt)))
                        (set! (.-y o) (+ oy (* (/ ddy d) spd dt))))))

                  nil)))))

        ;; Check chapter victory at exit-x!
        (when (and (not (.-caught s)) (>= (.-x s) (- exit-x 18)))
          (set! (.-won s) true)
          (set! (.-retry-grace s) 0.45)
          (cond
            (= (or (.-chapter s) 1) 3)
            (do
              (release-all-ghosts! s)
              (spawn-ghost-burst! s exit-x (- ground-y 32) "110, 255, 195" 32)
              (sfx/play-ghosts-freed!))

            (= (or (.-chapter s) 1) 5)
            (do
              ;; Free any remaining held companion ghosts as everyone celebrates at the Sanctuary!
              (when-let [^js tds (.-tuhodroids s)]
                (dotimes [i (.-length tds)]
                  (let [^js d (aget tds i)]
                    (set! (.-stun d) 9.9)
                    (when-let [^js cg (.-grabbed d)]
                      (set! (.-grabbed-by cg) nil)
                      (set! (.-grabbed d) nil)))))
              (spawn-ghost-burst! s exit-x (- ground-y 30) "130, 255, 220" 30)
              (sfx/play-ghosts-freed!))

            :else
            (do
              (spawn-ghost-burst! s exit-x (- ground-y 28) "110, 255, 195" 26)
              (sfx/play-story-win!))))))))))

;; ---------------------------------------------------------------------------
;; Story rendering: creepy haunted factory, ghost capsules, lasers, drones, exit & ghost hero

(defn- draw-factory-bg! [^js ctx vw cam-x t]
  ;; Dark industrial steel wall background
  (rect! ctx 0 0 vw virtual-height "#0d111a")
  (rect! ctx 0 18 vw (- ground-y 18) "#131926")
  ;; Subtle horizontal steel wall plating seams (parallax 0.55)
  (let [ox (js/Math.floor (mod (* cam-x 0.55) 48))]
    (doseq [py [42 86 130 172]]
      (rect! ctx 0 py vw 1 "#1c2436"))
    (loop [x (- ox)]
      (when (< x (+ vw 48))
        (rect! ctx x 18 1 (- ground-y 18) "#192133")
        ;; Vertical heavy steel support I-beams every 96px
        (when (zero? (mod (+ x ox) 96))
          (rect! ctx (- x 4) 18 10 (- ground-y 18) "#1c2333")
          (rect! ctx (- x 2) 18 6  (- ground-y 18) "#252e42")
          (rect! ctx (- x 4) 18 2  (- ground-y 18) "#111622"))
        (recur (+ x 48)))))
  ;; Overhead humming industrial pipes & cables near ceiling
  (rect! ctx 0 0 vw 18 "#181e2c")
  (rect! ctx 0 16 vw 2 "#2a354d")
  (rect! ctx 0 24 vw 5 "#1f2b3d")
  (rect! ctx 0 25 vw 1 "#364a66")
  (rect! ctx 0 33 vw 3 "#1a2333")
  ;; Flickering creepy green/amber overhead factory cage lamps
  (let [off (js/Math.floor (mod cam-x 160))]
    (loop [x (- 60 off) idx 0]
      (when (< x (+ vw 160))
        (let [flicker (> (js/Math.sin (+ (* t 9.0) (* idx 2.3))) -0.78)
              col     (if (even? idx) "rgba(72, 235, 195, 0.08)" "rgba(255, 186, 66, 0.07)")
              bulb    (if (even? idx) "#63f5d4" "#ffca58")]
          (rect! ctx (- x 6) 18 12 4 "#283247")
          (when flicker
            (rect! ctx (- x 3) 22 6 3 bulb)
            (rect! ctx (- x 18) 25 36 45 col)
            (rect! ctx (- x 30) 70 60 134 col)))
        (recur (+ x 160) (inc idx)))))
  ;; Heavy iron-grate factory catwalk floor + yellow/black hazard trim!
  (rect! ctx 0 ground-y vw 6 "#2b3344")
  (rect! ctx 0 ground-y vw 2 "#4a5873")
  (rect! ctx 0 (+ ground-y 6) vw (- virtual-height ground-y 6) "#111621")
  (let [hoff (js/Math.floor (mod cam-x 24))]
    (loop [x (- hoff)]
      (when (< x (+ vw 24))
        (rect! ctx x (+ ground-y 6) 12 4 "#eab824")
        (rect! ctx (+ x 12) (+ ground-y 6) 12 4 "#181c24")
        ;; Grate vertical floor ribs below catwalk
        (rect! ctx (+ x 4) (+ ground-y 10) 2 26 "#1b2233")
        (rect! ctx (+ x 16) (+ ground-y 10) 2 26 "#1b2233")
        (recur (+ x 24))))))

(defn- draw-capsule!
  "Draws a spooky glass containment capsule holding an imprisoned ghost (or broken/shattered for capsule 0)."
  [^js ctx {:keys [id x broken? tint eye]} cam-x vw t]
  (let [sx (js/Math.floor (- x cam-x))]
    (when (and (> sx -40) (< sx (+ vw 40)))
      (let [top (- ground-y 66)]
        ;; Heavy bottom pedestal & top steel clamp connected to ceiling pipes
        (rect! ctx (- sx 16) (- ground-y 12) 32 12 "#263042")
        (rect! ctx (- sx 14) (- ground-y 10) 28 3  "#3c4c66")
        (rect! ctx (- sx 16) top             32 9  "#263042")
        (rect! ctx (- sx 14) (+ top 6)       28 2  "#3c4c66")
        ;; Ceiling power cable feeding top of capsule
        (rect! ctx (- sx 2) 18 4 (- top 18) "#1f293b")
        (rect! ctx (- sx 1) 18 1 (- top 18) "#384b6b")

        (if broken?
          ;; Shattered starting prison capsule with sparking cable & glass shards on the floor!
          (do
            (rect! ctx (- sx 13) (+ top 9) 26 45 "rgba(18, 30, 44, 0.55)")
            ;; Jagged remaining glass edges at top and bottom
            (rect! ctx (- sx 13) (+ top 9) 5 10 "rgba(130, 230, 255, 0.35)")
            (rect! ctx (+ sx 8)  (+ top 9) 5 14 "rgba(130, 230, 255, 0.35)")
            (rect! ctx (- sx 13) (- ground-y 22) 6 10 "rgba(130, 230, 255, 0.35)")
            (rect! ctx (+ sx 7)  (- ground-y 20) 6 8  "rgba(130, 230, 255, 0.35)")
            ;; Flashing red "BREACH!" warning LED on pedestal
            (rect! ctx (- sx 3) (- ground-y 7) 6 3 (if (< (mod t 0.45) 0.22) "#ff3b5c" "#5e1523"))
            ;; Glass shards on floor beside broken capsule
            (rect! ctx (- sx 22) (- ground-y 2) 4 2 "#8be9fd")
            (rect! ctx (+ sx 18) (- ground-y 2) 5 2 "#8be9fd")
            (rect! ctx (+ sx 25) (- ground-y 1) 3 1 "#c9f7ff"))

          ;; Intact eerie glowing green/cyan glass capsule holding an imprisoned ghost!
          (let [bob   (js/Math.round (* (js/Math.sin (+ (* t 2.6) (* id 1.3))) 3))
                gy    (+ (- ground-y 38) bob)
                tap?  (< (mod (+ t (* id 0.9)) 3.2) 0.55)
                pulse (+ 0.14 (* 0.06 (js/Math.sin (+ (* t 3.0) id))))]
            ;; Glowing containment energy fluid inside cylinder
            (rect! ctx (- sx 13) (+ top 9) 26 45 (str "rgba(56, 224, 198, " (.toFixed pulse 2) ")"))
            ;; Rising tiny containment bubbles
            (let [b1 (mod (+ (* t 14) (* id 11)) 38)
                  b2 (mod (+ (* t 11) (* id 23)) 38)]
              (rect! ctx (- sx 8) (- (- ground-y 15) b1) 2 2 "rgba(210, 255, 248, 0.5)")
              (rect! ctx (+ sx 6) (- (- ground-y 15) b2) 1 1 "rgba(210, 255, 248, 0.6)"))
            ;; Imprisoned ghost floating sadly inside the glass capsule!
            (rect! ctx (- sx 6) (- gy 10) 12 16 tint)
            (rect! ctx (- sx 8) (- gy 7)  16 11 tint)
            (rect! ctx (- sx 4) (- gy 12) 8  3  "#eaffff")
            ;; Wispy little ghost bottom scallops
            (rect! ctx (- sx 7) (+ gy 5) 3 3 tint)
            (rect! ctx (- sx 2) (+ gy 6) 4 3 tint)
            (rect! ctx (+ sx 4) (+ gy 5) 3 3 tint)
            ;; Sad expressive eyes + tiny hand tapping on glass!
            (rect! ctx (- sx 4) (- gy 6) 2 3 eye)
            (rect! ctx (+ sx 2) (- gy 6) 2 3 eye)
            (rect! ctx (- sx 1) (- gy 1) 3 2 eye)
            (when tap?
              (rect! ctx (+ sx 6) (- gy 2) 4 3 "#ffffff"))
            ;; Thick glass tube vertical walls & glossy reflection highlight
            (rect! ctx (- sx 14) (+ top 9) 2 45 "rgba(175, 245, 255, 0.55)")
            (rect! ctx (+ sx 12) (+ top 9) 2 45 "rgba(175, 245, 255, 0.45)")
            (rect! ctx (- sx 10) (+ top 12) 2 38 "rgba(235, 252, 255, 0.25)")
            ;; Status emerald/cyan power LED on pedestal
            (rect! ctx (- sx 4) (- ground-y 7) 8 2 "#38f2c8")))))))

(defn- draw-lasers!
  ([^js ctx ^js lasers cam-x vw t] (draw-lasers! ctx lasers cam-x vw t false))
  ([^js ctx ^js lasers cam-x vw t violet?]
   (let [c-on   (if violet? "#a855f7" "#ff3b5c")
         c-off  (if violet? "#4c1d95" "#6e2536")
         c-glow (if violet? "rgba(168, 85, 247, 0.30)" "rgba(255, 59, 92, 0.26)")
         c-core (if violet? "#f3e8ff" "#ffd6de")
         c-warn (if violet? "rgba(216, 180, 254, 0.72)" "rgba(255, 196, 77, 0.65)")]
     (dotimes [i (.-length lasers)]
       (let [l (aget lasers i)]
         (if (= (:kind l) :vertical)
           (let [sx (js/Math.floor (- (:x l) cam-x))]
             (when (and (> sx -20) (< sx (+ vw 20)))
               (let [st (laser-phase-state l t)]
                 ;; Ceiling & floor laser emitters
                 (rect! ctx (- sx 5) 18 10 6 "#323d54")
                 (rect! ctx (- sx 3) 24 6  3 (if (= st :on) c-on c-off))
                 (rect! ctx (- sx 5) (- ground-y 4) 10 4 "#323d54")
                 (case st
                   :on
                   (do
                     (rect! ctx (- sx 4) 27 8 (- ground-y 31) c-glow)
                     (rect! ctx (- sx 2) 27 4 (- ground-y 31) c-on)
                     (rect! ctx (- sx 1) 27 2 (- ground-y 31) c-core))

                   :warn
                   (when (< (mod t 0.16) 0.08)
                     (rect! ctx (- sx 1) 27 2 (- ground-y 31) c-warn))

                   :off nil))))
           ;; :high horizontal head-height laser beam (crouch-phase underneath with ↓!)
           (let [sx (js/Math.floor (- (:x l) cam-x))
                 lw (:w l)
                 ly (:y l)]
             (when (and (> (+ sx lw) -20) (< sx (+ vw 20)))
               ;; Left & right steel laser emitter pylons
               (rect! ctx (- sx 4) (- ly 4) 5 (+ (- ground-y ly) 4) "#2b354a")
               (rect! ctx (+ sx lw -1) (- ly 4) 5 (+ (- ground-y ly) 4) "#2b354a")
               (rect! ctx (- sx 3) (- ly 2) 3 5 c-on)
               (rect! ctx (+ sx lw) (- ly 2) 3 5 c-on)
               ;; Glowing horizontal beam + subtle safe-crawl glow underneath
               (rect! ctx sx (- ly 2) lw 6 c-glow)
               (rect! ctx sx (- ly 1) lw 3 c-on)
               (rect! ctx sx ly       lw 1 c-core)))))))))

(defn- draw-drones!
  ([^js ctx ^js drones cam-x vw t] (draw-drones! ctx drones cam-x vw t false))
  ([^js ctx ^js drones cam-x vw t violet?]
   (let [cone-ap (if violet? "rgba(192, 132, 252, 0.38)" "rgba(255, 45, 85, 0.36)")
         cone-a  (if violet? "rgba(168, 85, 247, 0.26)"  "rgba(255, 59, 92, 0.24)")
         cone-n  (if violet? "rgba(168, 85, 247, 0.16)"  "rgba(255, 59, 92, 0.14)")
         pool-a  (if violet? "rgba(192, 132, 252, 0.74)" "rgba(255, 70, 102, 0.72)")
         pool-n  (if violet? "rgba(168, 85, 247, 0.38)"  "rgba(255, 59, 92, 0.34)")
         lens-a  (if violet? "#c084fc" "#ff3b5c")
         lens-n  (if violet? "#581c87" "#991b33")
         eye-ap  (if violet? "#e879f9" "#ff8599")
         eye-n   (if violet? "#a855f7" "#ff3b5c")
         eye-hi  (if violet? "#f5f3ff" "#fff0f3")
         bdg-p   (if violet? "#a855f7" "#e11d48")
         bdg-n   (if violet? "#6b21a8" "#9f1239")
         bdg-s   (if violet? "#c084fc" "#ff4d6d")
         bdg-d   (if violet? "#f3e8ff" "#ffd6de")]
     (dotimes [i (.-length drones)]
       (let [^js d   (aget drones i)
             dx      (js/Math.floor (- (.-x d) cam-x))
             dy      (js/Math.floor (+ (.-y d) (* (js/Math.sin (+ (* t 6.0) (.-id d))) 2)))
             alert?  (> (or (.-alert-timer d) 0) 0)
             flash?  (> (or (.-flash d) 0) 0)
             pulse?  (< (mod t 0.22) 0.11)]
         (when (and (> dx -36) (< dx (+ vw 36)))
           ;; Sweeping widening security searchlight cone down to the factory floor
           (.save ctx)
           (.beginPath ctx)
           (.moveTo ctx (- dx 7) (+ dy 6))
           (.lineTo ctx (+ dx 7) (+ dy 6))
           (.lineTo ctx (+ dx 25) ground-y)
           (.lineTo ctx (- dx 25) ground-y)
           (.closePath ctx)
           (set! (.-fillStyle ctx)
                 (cond
                   (and alert? pulse?) cone-ap
                   alert?              cone-a
                   :else               cone-n))
           (.fill ctx)
           (.restore ctx)
           ;; Bright scanner pool on the metal floor
           (rect! ctx (- dx 25) (- ground-y 2) 50 2
                  (if alert? pool-a pool-n))
           ;; Hovering metallic security drone body + propellers + underbelly laser turret
           (rect! ctx (- dx 11) (- dy 9) 22 2 (if (< (mod t 0.1) 0.05) "#cbd5e1" "#475569"))
           (rect! ctx (- dx 8)  (- dy 6) 16 11 "#283247")
           (rect! ctx (- dx 6)  (- dy 7) 12 2  "#475569")
           (rect! ctx (- dx 6)  (+ dy 4) 12 3  "#181e2c")
           ;; Underbelly laser lens (glows white during muzzle flash!)
           (rect! ctx (- dx 3) (+ dy 5) 6 2 (cond flash? "#ffffff" alert? lens-a :else lens-n))
           ;; Glowing scanner eye tracking patrol or ghost direction
           (let [ex (+ dx (* (or (.-aim-dir d) (.-dir d)) 3))]
             (rect! ctx (- ex 3) (- dy 3) 6 5 "#141824")
             (rect! ctx (- ex 2) (- dy 2) 4 3 (if (and alert? pulse?) eye-ap eye-n))
             (rect! ctx (- ex 1) (- dy 2) 2 1 eye-hi))
           ;; Pulsing '!' alert badge above the drone when locked onto the ghost!
           (when alert?
             (let [ay (- dy 22)]
               (rect! ctx (- dx 5) ay 10 11 (if pulse? bdg-p bdg-n))
               (rect! ctx (- dx 4) (+ ay 1) 8 9 "#141824")
               (rect! ctx (- dx 1) (+ ay 2) 2 4 bdg-s)
               (rect! ctx (- dx 1) (+ ay 7) 2 2 bdg-d)))))))))

(defn- draw-bolts!
  ([^js ctx ^js bolts cam-x vw] (draw-bolts! ctx bolts cam-x vw false))
  ([^js ctx ^js bolts cam-x vw violet?]
   (let [c-aura (if violet? "rgba(168, 85, 247, 0.44)" "rgba(255, 59, 92, 0.38)")
         c-bolt (if violet? "#c084fc" "#ff3b5c")
         c-core (if violet? "#f5f3ff" "#ffe4e9")]
     (dotimes [i (.-length bolts)]
       (let [^js b (aget bolts i)
             bx    (- (.-x b) cam-x)
             by    (.-y b)]
         (when (and (> bx -24) (< bx (+ vw 24)))
           (let [vx   (.-vx b)
                 vy   (.-vy b)
                 len  (max 1 (js/Math.hypot vx vy))
                 tx   (- bx (* (/ vx len) 12))
                 ty   (- by (* (/ vy len) 12))]
             (.save ctx)
             (set! (.-lineCap ctx) "round")
             ;; Soft outer energy aura
             (set! (.-strokeStyle ctx) c-aura)
             (set! (.-lineWidth ctx) 6)
             (.beginPath ctx)
             (.moveTo ctx tx ty)
             (.lineTo ctx bx by)
             (.stroke ctx)
             ;; Crisp bright laser bolt
             (set! (.-strokeStyle ctx) c-bolt)
             (set! (.-lineWidth ctx) 3)
             (.beginPath ctx)
             (.moveTo ctx tx ty)
             (.lineTo ctx bx by)
             (.stroke ctx)
             ;; Hot bright core
             (set! (.-strokeStyle ctx) c-core)
             (set! (.-lineWidth ctx) 1.2)
             (.beginPath ctx)
             (.moveTo ctx tx ty)
             (.lineTo ctx bx by)
             (.stroke ctx)
             (.restore ctx))))))))

(defn- draw-exit-door! [^js ctx cam-x vw t]
  (let [ex (js/Math.floor (- exit-x cam-x))]
    (when (and (> ex -60) (< ex (+ vw 60)))
      (let [top   (- ground-y 62)
            pulse (< (mod t 0.7) 0.35)]
        ;; Heavy armored factory exit frame
        (rect! ctx (- ex 22) top 44 62 "#283247")
        (rect! ctx (- ex 19) (+ top 3) 38 59 "#182133")
        ;; Bright moonlit night sky shining through the open escape doorway!
        (rect! ctx (- ex 14) (+ top 8) 28 54 "#18334f")
        (rect! ctx (- ex 12) (+ top 10) 24 52 "#255078")
        (rect! ctx (- ex 10) (+ top 14) 20 48 "rgba(110, 255, 205, 0.25)")
        ;; Glowing green EXIT sign above blast door!
        (rect! ctx (- ex 18) (- top 14) 36 11 "#142622")
        (rect! ctx (- ex 17) (- top 13) 34 9  (if pulse "#22c55e" "#16a34a"))
        ;; Crisp pixel "EXIT" letters
        ;; E
        (rect! ctx (- ex 13) (- top 11) 1 5 "#062112")
        (rect! ctx (- ex 12) (- top 11) 3 1 "#062112")
        (rect! ctx (- ex 12) (- top 9)  2 1 "#062112")
        (rect! ctx (- ex 12) (- top 7)  3 1 "#062112")
        ;; X
        (rect! ctx (- ex 7)  (- top 11) 1 1 "#062112")
        (rect! ctx (- ex 4)  (- top 11) 1 1 "#062112")
        (rect! ctx (- ex 6)  (- top 10) 2 1 "#062112")
        (rect! ctx (- ex 6)  (- top 9)  2 1 "#062112")
        (rect! ctx (- ex 6)  (- top 8)  2 1 "#062112")
        (rect! ctx (- ex 7)  (- top 7)  1 1 "#062112")
        (rect! ctx (- ex 4)  (- top 7)  1 1 "#062112")
        ;; I
        (rect! ctx (- ex 1)  (- top 11) 2 5 "#062112")
        ;; T
        (rect! ctx (+ ex 3)  (- top 11) 6 1 "#062112")
        (rect! ctx (+ ex 5)  (- top 10) 2 4 "#062112")
        ;; Inviting arrow chevron pointing into freedom
        (let [bob (if pulse 0 -2)]
          (rect! ctx (+ ex -1) (+ top 26 bob) 3 12 "#86efac")
          (rect! ctx (+ ex -4) (+ top 30 bob) 9 2  "#86efac")
          (rect! ctx (+ ex -2) (+ top 28 bob) 5 2  "#86efac"))))))

(defn- draw-ghost-hero! [^js ctx ^js s cam-x t]
  (let [gx      (js/Math.floor (- (.-x s) cam-x))
        crouch? (.-crouch s)
        hover   (if (.-on-ground s) (js/Math.round (* (js/Math.sin (* t 5.5)) 2)) 0)
        gy      (js/Math.floor (+ (.-y s) hover))
        facing  (.-facing s)
        caught? (.-caught s)
        wisp    (if (< (mod t 0.28) 0.14) 0 1)]
    ;; Soft glowing cyan floor/table reflection underneath floating ghost
    (rect! ctx (- gx 9) (+ (if (.-on-ground s) (.-y s) ground-y) 1) 18 2 "rgba(120, 245, 255, 0.35)")
    (.save ctx)
    (.translate ctx gx gy)
    (when (neg? facing) (.scale ctx -1 1))
    (set! (.-globalAlpha ctx) (cond caught? 0.45 crouch? 0.62 :else 0.94))
    (if crouch?
      ;; Low sleek translucent crouch-phase form (glides cleanly under high lasers!)
      (do
        (rect! ctx -10 -12 20 9  "#a8f6ff")
        (rect! ctx -8  -14 16 10 "#e6feff")
        (rect! ctx -12 -6  5  3  "#7be8f7")
        (rect! ctx -4  -5  6  3  "#a8f6ff")
        (rect! ctx 4   -6  5  3  "#7be8f7")
        ;; Determined glowing eyes peering forward
        (rect! ctx 2 -11 2 3 "#132236")
        (rect! ctx 6 -11 2 3 "#132236")
        (rect! ctx 3 -11 1 1 "#ffffff")
        (rect! ctx 7 -11 1 1 "#ffffff"))
      ;; Tall adorable glowing floating Ghost hero!
      (do
        ;; Ethereal outer aura glow
        (rect! ctx -10 -26 20 22 "rgba(125, 245, 255, 0.22)")
        ;; Main rounded ghost body
        (rect! ctx -7 -27 14 21 "#d8fcff")
        (rect! ctx -9 -24 18 17 "#c2f7ff")
        (rect! ctx -5 -29 10 3  "#f5ffff")
        (rect! ctx -6 -25 4  12 "#ffffff")
        ;; Animated wispy floating ghost tail scallops
        (rect! ctx (- -9 wisp) -7 4 4 "#9aeef9")
        (rect! ctx -3          (+ -7 wisp) 6 5 "#b8f6ff")
        (rect! ctx (+ 4 wisp)  -7 4 4 "#9aeef9")
        ;; Cute little floating ghost hands reaching forward
        (rect! ctx 8 -18 4 3 "#e8feff")
        (rect! ctx -11 -17 3 3 "#b8f6ff")
        ;; Big expressive dark eyes + white sparkle + tiny worried/determined mouth
        (rect! ctx 1 -22 3 4 "#132236")
        (rect! ctx 5 -22 3 4 "#132236")
        (rect! ctx 2 -22 1 1 "#ffffff")
        (rect! ctx 6 -22 1 1 "#ffffff")
        (rect! ctx 3 -16 3 2 "#2b425c")))
    ;; Silvery cobweb strands visibly clinging across the ghost while slowed by a cobweb!
    (when (> (or (.-web-slow s) 0) 0)
      (set! (.-globalAlpha ctx) 0.85)
      (rect! ctx -9 -16 18 1 "#e2e8f0")
      (rect! ctx -7 -10 14 1 "#cbd5e1")
      (rect! ctx -4 -20 1 12 "#e2e8f0")
      (rect! ctx 4  -19 1 11 "#cbd5e1"))
    (.restore ctx)))

;; ---------------------------------------------------------------------------
;; Chapter 2 Dark Nighttime Forest & Chapter 3 Rescue Finale rendering

(defn- draw-forest-bg! [^js ctx vw cam-x t]
  ;; Deep dark midnight forest sky gradient bands
  (rect! ctx 0 0 vw 56 "#050912")
  (rect! ctx 0 56 vw 56 "#091120")
  (rect! ctx 0 112 vw 54 "#0e1a2b")
  (rect! ctx 0 166 vw (- ground-y 166) "#132334")
  ;; Twinkling stars high in the night sky
  (let [ox (js/Math.floor (* cam-x 0.08))]
    (dotimes [i 34]
      (let [sx (mod (- (* i 67) ox) (+ vw 40))
            sy (+ 8 (mod (* i 29) 76))
            tw (+ 0.35 (* 0.55 (js/Math.abs (js/Math.sin (+ (* t 1.9) i)))))]
        (rect! ctx sx sy (if (zero? (mod i 5)) 2 1) 1 (str "rgba(215, 235, 255, " (.toFixed tw 2) ")")))))
  ;; Pale eerie full moon with soft glowing mist halo
  (let [mx (- (js/Math.floor (* vw 0.78)) (js/Math.floor (* cam-x 0.04)))]
    (rect! ctx (- mx 22) 14 44 44 "rgba(180, 225, 255, 0.07)")
    (rect! ctx (- mx 15) 21 30 30 "rgba(205, 240, 255, 0.14)")
    (rect! ctx (- mx 10) 26 20 20 "#d8eeff")
    (rect! ctx (- mx 8)  28 16 16 "#eef8ff")
    (rect! ctx (- mx 4)  32 4  3  "#bfd8ec")
    (rect! ctx (+ mx 2)  38 3  3  "#bfd8ec"))
  ;; Far dark spruce treeline silhouettes (parallax 0.22)
  (let [ox (js/Math.floor (mod (* cam-x 0.22) 44))]
    (loop [x (- (- ox) 44) idx 0]
      (when (< x (+ vw 44))
        (let [h (+ 78 (mod (* idx 23) 34))
              top (- ground-y h)]
          (rect! ctx (+ x 14) top 6 h "#08101c")
          (rect! ctx (+ x 10) (+ top 10) 14 (- h 10) "#08101c")
          (rect! ctx (+ x 5)  (+ top 24) 24 (- h 24) "#08101c")
          (rect! ctx x        (+ top 42) 34 (- h 42) "#08101c"))
        (recur (+ x 44) (inc idx)))))
  ;; Mid-layer towering dark pine trees & occasional blinking yellow owl eyes (parallax 0.48)
  (let [ox (js/Math.floor (mod (* cam-x 0.48) 76))]
    (loop [x (- (- ox) 76) idx 0]
      (when (< x (+ vw 76))
        (let [h (+ 105 (mod (* idx 31) 42))
              top (- ground-y h)]
          ;; Dark gnarled trunk
          (rect! ctx (+ x 26) (+ top 22) 10 (- h 22) "#0d1421")
          (rect! ctx (+ x 28) (+ top 24) 3  (- h 24) "#141f31")
          ;; Layered spruce boughs
          (rect! ctx (+ x 24) top 14 14 "#0b1a24")
          (rect! ctx (+ x 16) (+ top 14) 30 18 "#0d1f2b")
          (rect! ctx (+ x 10) (+ top 32) 42 22 "#0b1b26")
          (rect! ctx (+ x 6)  (+ top 54) 50 24 "#091721")
          ;; Occasional glowing eerie owl eyes peeking from tree shadow
          (when (and (zero? (mod idx 3)) (> (js/Math.sin (+ (* t 1.2) idx)) -0.4))
            (rect! ctx (+ x 27) (+ top 38) 2 2 "#fde047")
            (rect! ctx (+ x 32) (+ top 38) 2 2 "#fde047")))
        (recur (+ x 76) (inc idx)))))
  ;; Drifting pale silvery-cyan ground mist bands
  (let [m1 (js/Math.floor (mod (+ (* cam-x 0.65) (* t 12)) 160))
        m2 (js/Math.floor (mod (+ (* cam-x 0.85) (* t 19)) 200))]
    (loop [x (- (- m1) 160)]
      (when (< x (+ vw 160))
        (rect! ctx x (- ground-y 26) 96 10 "rgba(130, 195, 220, 0.08)")
        (rect! ctx (+ x 24) (- ground-y 16) 110 14 "rgba(110, 185, 210, 0.09)")
        (recur (+ x 160))))
    (loop [x (- (- m2) 200)]
      (when (< x (+ vw 200))
        (rect! ctx x (- ground-y 10) 124 8 "rgba(150, 225, 235, 0.08)")
        (recur (+ x 200)))))
  ;; Floating warm golden-mint fireflies drifting lazily in the dark woods
  (dotimes [i 18]
    (let [fx (- (+ 80 (* i 104) (* (js/Math.sin (+ (* t 1.4) i)) 14)) cam-x)
          fy (+ 128 (mod (* i 19) 62) (* (js/Math.cos (+ (* t 2.1) i)) 7))]
      (when (and (> fx -8) (< fx (+ vw 8)))
        (let [glow (+ 0.35 (* 0.65 (js/Math.abs (js/Math.sin (+ (* t 3.2) (* i 1.7))))))]
          (rect! ctx (- fx 1) (- fy 1) 4 4 (str "rgba(163, 255, 180, " (.toFixed (* glow 0.3) 2) ")"))
          (rect! ctx fx fy 2 2 (str "rgba(235, 255, 165, " (.toFixed glow 2) ")"))))))
  ;; Dark mossy forest floor & roots
  (rect! ctx 0 ground-y vw (- virtual-height ground-y) "#0b141a")
  (rect! ctx 0 ground-y vw 4 "#17302c")
  (rect! ctx 0 (+ ground-y 4) vw 3 "#10211f")
  ;; Grass tufts, ferns & mossy stones along the forest path
  (let [ox (js/Math.floor (mod cam-x 32))]
    (loop [x (- ox) idx 0]
      (when (< x (+ vw 32))
        (rect! ctx (+ x 4)  (- ground-y 3) 2 3 "#1e4238")
        (rect! ctx (+ x 8)  (- ground-y 4) 2 4 "#255244")
        (rect! ctx (+ x 18) (+ ground-y 8) 10 3 "#132329")
        (when (even? idx)
          (rect! ctx (+ x 22) (- ground-y 2) 6 2 "#21363d"))
        (recur (+ x 32) (inc idx))))))

(defn- draw-forest-obstacles!
  ([^js ctx ^js obstacles cam-x vw t] (draw-forest-obstacles! ctx obstacles cam-x vw t false))
  ([^js ctx ^js obstacles cam-x vw t violet?]
   (let [t-tip  (if violet? "#c084fc" "#ff3b5c")
         t-glow (if violet? "rgba(168, 85, 247, 0.30)" "rgba(255, 59, 92, 0.26)")
         t-arc1 (if violet? "#a855f7" "#ff3b5c")
         t-arc2 (if violet? "#e879f9" "#fde047")
         t-arc3 (if violet? "#f5f3ff" "#ffd6de")]
     (dotimes [i (.-length obstacles)]
       (let [o (aget obstacles i)]
         (if (= (:kind o) :branch)
           ;; Low overhanging gnarled thorny tree branch (crouch-phase under with ↓!)
           (let [sx (js/Math.floor (- (:x o) cam-x))
                 bw (:w o)
                 by (:y o)]
             (when (and (> (+ sx bw) -24) (< sx (+ vw 24)))
               ;; Dark gnarled foreground tree trunk anchoring the right side of the branch
               (rect! ctx (+ sx bw -4) 16 14 (- ground-y 16) "#111a26")
               (rect! ctx (+ sx bw -2) 18 4  (- ground-y 18) "#1b2838")
               ;; Overhanging twisted dark wooden limb at head height
               (rect! ctx sx (- by 6) bw 7 "#1c2633")
               (rect! ctx (+ sx 4) (- by 8) (- bw 8) 3 "#131c28")
               (rect! ctx (+ sx 2) (- by 4) (- bw 4) 2 "#2b394a")
               ;; Glowing warning thorns underneath the branch so crouch clearance is crystal clear!
               (loop [tx (+ sx 4)]
                 (when (< tx (+ sx bw -4))
                   (rect! ctx tx (+ by 1) 2 3 "#c026d3")
                   (rect! ctx tx (+ by 2) 1 2 (if violet? "#f3e8ff" "#fda4af"))
                   (recur (+ tx 9))))))
           ;; :trap — Factory perimeter electric shock barrier on the forest floor (jump over with ↑!)
           (let [sx  (js/Math.floor (- (:x o) cam-x))
                 tw  (:w o)
                 th  (:h o)
                 top (- ground-y th)
                 zap (< (mod (+ t (* (:id o) 0.3)) 0.24) 0.12)]
             (when (and (> (+ sx tw) -20) (< sx (+ vw 20)))
               ;; Steel shock trap base & twin Tesla emitter posts
               (rect! ctx sx (- ground-y 4) tw 4 "#2b354a")
               (rect! ctx sx top 4 th "#3b4761")
               (rect! ctx (+ sx tw -4) top 4 th "#3b4761")
               (rect! ctx (+ sx 1) (- top 2) 2 3 t-tip)
               (rect! ctx (+ sx tw -3) (- top 2) 2 3 t-tip)
               ;; Crackling electric barrier arcs!
               (rect! ctx (+ sx 4) (+ top 1) (- tw 8) (- th 5) t-glow)
               (rect! ctx (+ sx 4) (+ top (if zap 2 5)) (- tw 8) 2 t-arc1)
               (rect! ctx (+ sx 4) (+ top (if zap 7 3)) (- tw 8) 2 t-arc2)
               (rect! ctx (+ sx 4) (+ top (if zap 10 8)) (- tw 8) 1 t-arc3)))))))))

(defn- draw-owls!
  "Draws nocturnal Eagle Owls (Huuhkajat) perched on high pine branches, flapping through the air,
  and telegraphing/diving in swoops at the Ghost in Chapter 7 (internal ch 10)!"
  [^js ctx ^js owls cam-x vw t]
  (when owls
    (dotimes [i (.-length owls)]
      (let [^js o (aget owls i)
            hx    (js/Math.floor (- (.-home-x o) cam-x))
            hy    (js/Math.floor (.-home-y o))
            ox    (js/Math.floor (- (.-x o) cam-x))
            oy    (js/Math.floor (.-y o))
            st    (.-state o)
            dir   (or (.-facing o) -1)]
        ;; Draw the dark pine tree trunk & perch branch that the owl rests on!
        (when (and (> hx -48) (< hx (+ vw 48)))
          (rect! ctx (+ hx 10) 14 11 (- ground-y 14) "#0e1722")
          (rect! ctx (+ hx 12) 16 3  (- ground-y 16) "#182636")
          (rect! ctx (- hx 14) (+ hy 6) 28 4 "#1c2a3a")
          (rect! ctx (- hx 10) (+ hy 9) 18 2 "#111b26"))
        ;; Draw the Eagle Owl itself!
        (when (and (> ox -40) (< ox (+ vw 40)))
          ;; Subtle amber dashed swoop trajectory telegraph during windup!
          (when (= st "windup")
            (let [tx (js/Math.floor (- (.-tx o) cam-x))
                  ty (js/Math.floor (.-ty o))
                  pulse? (< (mod t 0.18) 0.09)]
              (.save ctx)
              (set! (.-strokeStyle ctx) (if pulse? "rgba(251, 191, 36, 0.85)" "rgba(245, 158, 11, 0.45)"))
              (set! (.-lineWidth ctx) 1.5)
              (.setLineDash ctx #js [4 4])
              (.beginPath ctx)
              (.moveTo ctx ox (+ oy 2))
              (.lineTo ctx tx ty)
              (.stroke ctx)
              (.restore ctx)
              ;; Pulsing amber '!' swoop warning badge above the owl!
              (let [ay (- oy 22)]
                (rect! ctx (- ox 4) ay 9 10 (if pulse? "#f59e0b" "#b45309"))
                (rect! ctx (- ox 3) (+ ay 1) 7 8 "#141824")
                (rect! ctx (- ox 1) (+ ay 2) 2 4 "#fde047")
                (rect! ctx (- ox 1) (+ ay 7) 2 1 "#fef9c3"))))
          (let [perched? (= st "perched")
                swoop?   (= st "swoop")
                flap     (if perched? 0 (js/Math.round (* (js/Math.sin (.-wing o)) 6)))]
            (.save ctx)
            (.translate ctx ox oy)
            (when (neg? dir) (.scale ctx -1 1))
            ;; Broad flapping feathered wings when airborne (tucked when perched!)
            (if perched?
              (do
                (rect! ctx -7 -4 3 10 "#4a2e16")
                (rect! ctx 4  -4 3 10 "#4a2e16"))
              (let [wy (if swoop? -6 (- flap))]
                ;; Left & right outspread wings with layered tan feather tips!
                (rect! ctx -16 (+ -4 wy) 11 5 "#5c3a1d")
                (rect! ctx -18 (+ -2 wy) 7  3 "#8a5a30")
                (rect! ctx -19 (+ -1 wy) 3  2 "#d6b286")
                (rect! ctx 5   (+ -4 wy) 11 5 "#6b4423")
                (rect! ctx 11  (+ -2 wy) 7  3 "#8a5a30")
                (rect! ctx 16  (+ -1 wy) 3  2 "#d6b286")))
            ;; Rounded woodland-brown Eagle Owl body & speckled tan chest
            (rect! ctx -6 -6 12 13 "#6b4423")
            (rect! ctx -4 -2 8  8  "#c9a273")
            (rect! ctx -3 0  2  2  "#5c3a1d")
            (rect! ctx 1  2  2  2  "#5c3a1d")
            ;; Signature Eagle Owl feathery ear tufts (korvatupsut)!
            (rect! ctx -6 -11 3 4 "#4a2e16")
            (rect! ctx 3  -11 3 4 "#4a2e16")
            (rect! ctx -7 -12 2 2 "#8a5a30")
            (rect! ctx 5  -12 2 2 "#8a5a30")
            ;; Owl head + fierce glowing golden-orange nocturnal eyes & hooked yellow beak!
            (rect! ctx -5 -9 10 7 "#7c502b")
            (rect! ctx -4 -8 3 3 (if (or swoop? (= st "windup")) "#fef08a" "#f59e0b"))
            (rect! ctx 1  -8 3 3 (if (or swoop? (= st "windup")) "#fef08a" "#f59e0b"))
            (rect! ctx -3 -7 1 2 "#14141c")
            (rect! ctx 2  -7 1 2 "#14141c")
            (rect! ctx -1 -5 3 3 "#fbbf24")
            ;; Sharp golden talons (extended downward during swoop!)
            (rect! ctx -4 6 2 (if swoop? 4 2) "#f59e0b")
            (rect! ctx 2  6 2 (if swoop? 4 2) "#f59e0b")
            (.restore ctx)))))))

(defn- draw-forest-clearing-exit!
  "Draws a warm moonlit Forest Clearing Trail Archway & glowing lantern at the end of Chapter 7 (internal ch 10)!"
  [^js ctx cam-x vw t]
  (let [ex (js/Math.floor (- exit-x cam-x))]
    (when (and (> ex -70) (< ex (+ vw 70)))
      (let [top   (- ground-y 62)
            pulse (< (mod t 0.65) 0.32)]
        ;; Warm moonlit golden-emerald glow welcoming Kummitus out of the dark owl forest
        (rect! ctx (- ex 26) (- top 6) 52 68 "rgba(52, 211, 153, 0.16)")
        ;; Rustic wooden forest trail archway posts & crossbar
        (rect! ctx (- ex 22) top 6 62 "#4a3222")
        (rect! ctx (+ ex 16) top 6 62 "#4a3222")
        (rect! ctx (- ex 26) (- top 4) 52 7 "#5c3d28")
        (rect! ctx (- ex 24) (- top 2) 48 2 "#7c5439")
        ;; Hanging glowing trail lantern + guiding arrow sign!
        (rect! ctx (- ex 1) (+ top 3) 2 6 "#94a3b8")
        (rect! ctx (- ex 4) (+ top 9) 8 9 (if pulse "#fde047" "#34d399"))
        (rect! ctx (- ex 2) (+ top 11) 4 5 "#fffbeb")
        ;; Glowing safe-clearing sign above arch
        (rect! ctx (- ex 18) (- top 14) 36 8 "#0f2922")
        (rect! ctx (- ex 16) (- top 12) 32 4 (if pulse "#34d399" "#67e8f9"))))))

(defn- draw-factory-gate! [^js ctx cam-x vw t]
  ;; Looming dark Kammottava tehdas entrance rising at the right edge of the forest in Chapter 2
  (let [ex (js/Math.floor (- exit-x cam-x))]
    (when (and (> ex -90) (< ex (+ vw 90)))
      (let [pulse (< (mod t 0.7) 0.35)]
        ;; Giant dark industrial factory facade & smokestacks
        (rect! ctx (- ex 36) 24 140 (- ground-y 24) "#141a26")
        (rect! ctx (- ex 32) 28 132 (- ground-y 28) "#1a2233")
        (rect! ctx (- ex 16) 4  14  22 "#1e2738")
        (rect! ctx (+ ex 18) 8  12  18 "#1e2738")
        ;; Blinking red aviation warning beacons atop smokestacks
        (rect! ctx (- ex 11) 2 4 3 (if pulse "#ff3b5c" "#6e1d2d"))
        (rect! ctx (+ ex 22) 6 4 3 (if pulse "#6e1d2d" "#ff3b5c"))
        ;; Eerie glowing cyan factory windows high up
        (rect! ctx (- ex 24) 48 16 14 "#123440")
        (rect! ctx (- ex 22) 50 12 10 "#38f2c8")
        (rect! ctx (+ ex 10) 48 16 14 "#123440")
        (rect! ctx (+ ex 12) 50 12 10 "#38f2c8")
        ;; Glowing TEHDAS side entrance doorway
        (let [top (- ground-y 62)]
          (rect! ctx (- ex 22) top 44 62 "#283247")
          (rect! ctx (- ex 18) (+ top 4) 36 58 "#0f172a")
          (rect! ctx (- ex 14) (+ top 8) 28 54 "rgba(56, 242, 200, 0.25)")
          ;; Glowing cyan beacon bar above entrance
          (rect! ctx (- ex 18) (- top 12) 36 9 "#0f292e")
          (rect! ctx (- ex 16) (- top 10) 32 5 (if pulse "#38f2c8" "#0ea5e9"))
          ;; Downward/right beckoning chevron
          (let [bob (if pulse 0 -2)]
            (rect! ctx (- ex 1) (+ top 24 bob) 3 12 "#7bf7ff")
            (rect! ctx (- ex 4) (+ top 28 bob) 9 2  "#7bf7ff")
            (rect! ctx (- ex 2) (+ top 26 bob) 5 2  "#7bf7ff")))))))

(defn- draw-release-console! [^js ctx cam-x vw t freed?]
  ;; Dramatic Master Capsule Release Console at the end of Chapter 3!
  (let [ex (js/Math.floor (- exit-x cam-x))]
    (when (and (> ex -70) (< ex (+ vw 70)))
      (let [top   (- ground-y 58)
            pulse (< (mod t 0.5) 0.25)]
        ;; Heavy armored steel master power pillar & conduit cables up to the ceiling
        (rect! ctx (- ex 10) 18 20 (- top 18) "#1e2738")
        (rect! ctx (- ex 4)  18 8  (- top 18) (if freed? "#22c55e" (if pulse "#38f2c8" "#0e7490")))
        ;; Main control console desk & glowing screen
        (rect! ctx (- ex 24) top 48 58 "#283247")
        (rect! ctx (- ex 20) (+ top 4) 40 54 "#182133")
        ;; Monitor screen showing capsule status (locked red -> unlocked bright emerald!)
        (rect! ctx (- ex 16) (+ top 8) 32 18 "#0b1320")
        (rect! ctx (- ex 14) (+ top 10) 28 14 (if freed? "#14532d" "#0e2b36"))
        (rect! ctx (- ex 11) (+ top 13) 6 8 (if freed? "#4ade80" "#7bf7ff"))
        (rect! ctx (- ex 3)  (+ top 13) 6 8 (if freed? "#4ade80" "#9effc6"))
        (rect! ctx (+ ex 5)  (+ top 13) 6 8 (if freed? "#4ade80" "#b8d4ff"))
        ;; Giant glowing master release lever/button!
        (rect! ctx (- ex 12) (+ top 32) 24 10 "#0f172a")
        (rect! ctx (- ex 10) (+ top 34) 20 6
               (cond
                 freed? "#22c55e"
                 pulse  "#38f2c8"
                 :else  "#10b981"))
        ;; Overhead glowing sign bar
        (rect! ctx (- ex 20) (- top 12) 40 9 "#112422")
        (rect! ctx (- ex 18) (- top 10) 36 5 (if freed? "#4ade80" (if pulse "#38f2c8" "#06b6d4")))))))

(defn- draw-freed-ghosts! [^js ctx ^js freed-ghosts cam-x vw t]
  (dotimes [i (.-length freed-ghosts)]
    (let [^js g (aget freed-ghosts i)
          gx    (js/Math.floor (- (.-x g) cam-x))
          gy    (js/Math.floor (+ (.-y g) (* (js/Math.sin (+ (* t 5.5) (.-phase g))) 3)))]
      (when (and (> gx -20) (< gx (+ vw 20)))
        (.save ctx)
        (set! (.-globalAlpha ctx) 0.92)
        ;; Ethereal glow aura
        (rect! ctx (- gx 9) (- gy 16) 18 18 "rgba(140, 255, 225, 0.25)")
        ;; Joyful little freed ghost body
        (rect! ctx (- gx 6) (- gy 14) 12 12 (.-tint g))
        (rect! ctx (- gx 4) (- gy 16) 8  3  "#ffffff")
        (rect! ctx (- gx 7) (- gy 3)  3  3  (.-tint g))
        (rect! ctx (- gx 1) (- gy 2)  3  3  (.-tint g))
        (rect! ctx (+ gx 4) (- gy 3)  3  3  (.-tint g))
        ;; Happy cheering eyes & smile!
        (rect! ctx (- gx 3) (- gy 11) 2 2 "#142230")
        (rect! ctx (+ gx 2) (- gy 11) 2 2 "#142230")
        (rect! ctx (- gx 2) (- gy 7)  5 2 "#142230")
        (.restore ctx)))))

;; ---------------------------------------------------------------------------
;; Chapter 4 Cutscene (Ornate Grand Hall + Angry Fancy Villain) & Chapter 5 Outdoor Tuhodroidit rendering

(defn- draw-tuhodroid-sprite!
  "Draws a single ground-rolling wheeled Destroyer Droid with giant mechanical grabbing arms."
  ([^js ctx dx dy dir wheel reach stun? grabbed? t]
   (draw-tuhodroid-sprite! ctx dx dy dir wheel reach stun? grabbed? t false))
  ([^js ctx dx dy dir wheel reach stun? grabbed? t arm-launched?]
   (let [pulse? (< (mod t 0.24) 0.12)
         bob    (if stun? 0 (js/Math.round (* (js/Math.sin (* t 10.0)) 1)))]
     (.save ctx)
     (.translate ctx (js/Math.floor dx) (js/Math.floor dy))
     ;; Ground shadow
     (rect! ctx -14 -1 28 2 "rgba(0,0,0,0.45)")
     ;; Twin big studded wheels rolling on the ground!
     (doseq [wx [-9 7]]
       (rect! ctx (- wx 4) -9 9 9 "#111827")
       (rect! ctx (- wx 3) -8 7 7 "#334155")
       (rect! ctx (- wx 2) -7 5 5 "#1e293b")
       ;; Rotating metallic wheel spoke pixel
       (let [sp (js/Math.round (* (js/Math.cos wheel) 2))
             sy (js/Math.round (* (js/Math.sin wheel) 2))]
         (rect! ctx (+ wx sp) (+ -5 sy) 2 2 "#cbd5e1")
         (rect! ctx (- wx sp) (- -5 sy) 2 2 "#94a3b8")))
     ;; Heavy armored robotic chassis
     (.save ctx)
     (when (neg? dir) (.scale ctx -1 1))
     (rect! ctx -10 (+ -24 bob) 20 16 "#1e293b")
     (rect! ctx -9  (+ -23 bob) 18 14 "#334155")
     (rect! ctx -8  (+ -22 bob) 16 4  "#475569")
     ;; Crimson destroyer armor stripe
     (rect! ctx -9 (+ -14 bob) 18 3 "#be123c")
     ;; Head dome + spinning amber/red alert beacon
     (rect! ctx -6 (+ -29 bob) 12 6 "#283247")
     (rect! ctx -2 (+ -33 bob) 4  4 (if stun? "#64748b" (if pulse? "#ff3b5c" "#f59e0b")))
     ;; Glowing red scanner visor slit
     (rect! ctx -2 (+ -26 bob) 8 3 "#0f172a")
     (rect! ctx -1 (+ -25 bob) 6 2 (if stun? "#94a3b8" "#ff3b5c"))
     (when-not stun?
       (rect! ctx 2 (+ -25 bob) 2 1 "#ffe4e9"))
     ;; BIG ARTICULATED MECHANICAL GRABBING ARMS & CLAWS reaching forward!
     (let [ext   (if stun? 0 (js/Math.round (* reach 8)))
           arm-y (if stun? (+ -13 bob) (+ -19 bob))
           jaw   (if (or grabbed? (< (mod t 0.36) 0.18)) 2 5)]
       ;; Back arm (slightly darker)
       (rect! ctx 4 (+ arm-y 4) (+ 9 ext) 4 "#475569")
       ;; Shoulder socket
       (rect! ctx 1 (+ arm-y -1) 5 6 "#64748b")
       ;; Front giant mechanical arm & claw (hidden here while launched mid-flight along trajectory!)
       (when-not arm-launched?
         (rect! ctx 5  arm-y (+ 10 ext) 5 "#94a3b8")
         (rect! ctx 6  (+ arm-y 1) (+ 8 ext) 2 "#cbd5e1")
         ;; Huge twin claw pincers opening & snapping shut!
         (let [cx (+ 14 ext)]
           (rect! ctx cx (- arm-y jaw)       6 3 "#e11d48")
           (rect! ctx (+ cx 4) (- arm-y (- jaw 2)) 3 3 "#fda4af")
           (rect! ctx cx (+ arm-y 2 jaw)     6 3 "#e11d48")
           (rect! ctx (+ cx 4) (+ arm-y jaw) 3 3 "#fda4af"))))
     (.restore ctx)
     ;; Dizzy yellow stars orbiting overhead when stunned by a bounce!
     (when stun?
       (dotimes [k 3]
         (let [a  (+ (* t 6.5) (* k 2.09))
               sx (js/Math.round (* (js/Math.cos a) 10))
               sy (+ -35 (js/Math.round (* (js/Math.sin a) 3)))]
           (rect! ctx (- sx 1) sy 3 3 "#fde047"))))
     (.restore ctx))))

(defn- draw-grand-hall! [^js ctx vw t]
  ;; Luxurious ornate gilded palace hall ("todella hieno / korea sali")!
  ;; Warm cream-burgundy paneled grand walls
  (rect! ctx 0 0 vw ground-y "#26121b")
  (rect! ctx 0 14 vw (- ground-y 14) "#381826")
  ;; Ornate gilded wainscoting & golden ceiling molding
  (rect! ctx 0 12 vw 6 "#d97706")
  (rect! ctx 0 13 vw 3 "#fde68a")
  (rect! ctx 0 (- ground-y 38) vw 38 "#2b121d")
  (rect! ctx 0 (- ground-y 40) vw 3 "#fbbf24")
  ;; Tall fluted cream marble columns + gilded capitals spaced across the grand hall
  (let [step 84]
    (loop [x 18]
      (when (< x vw)
        ;; Column shaft + highlights
        (rect! ctx x 18 18 (- ground-y 18) "#d6c8b4")
        (rect! ctx (+ x 3) 18 4 (- ground-y 18) "#f5efe6")
        (rect! ctx (+ x 13) 18 3 (- ground-y 18) "#b5a38b")
        ;; Gilded capital & base plinth
        (rect! ctx (- x 3) 18 24 7 "#f59e0b")
        (rect! ctx (- x 1) 19 20 3 "#fef08a")
        (rect! ctx (- x 3) (- ground-y 10) 24 10 "#f59e0b")
        (rect! ctx (- x 1) (- ground-y 8) 20 4 "#fef08a")
        (recur (+ x step)))))
  ;; Tall royal crimson velvet drapes with gold tie-backs framing the hall
  (doseq [cx [54 (- vw 82)]]
    (rect! ctx cx 18 28 (- ground-y 26) "#7f1d1d")
    (rect! ctx (+ cx 4) 18 7 (- ground-y 26) "#991b1b")
    (rect! ctx (+ cx 16) 18 6 (- ground-y 26) "#b91c1c")
    (rect! ctx (- cx 1) (- ground-y 76) 30 4 "#fbbf24"))
  ;; Sparkling golden crystal chandeliers hanging from the ceiling!
  (doseq [lx [(js/Math.floor (* vw 0.28)) (js/Math.floor (* vw 0.72))]]
    (rect! ctx (- lx 1) 16 2 18 "#fbbf24")
    (rect! ctx (- lx 18) 34 36 3 "#f59e0b")
    (rect! ctx (- lx 12) 37 24 3 "#fef08a")
    ;; Warm flickering candlelight glow halos
    (let [gl (if (< (mod t 0.3) 0.15) "rgba(254, 240, 138, 0.20)" "rgba(254, 240, 138, 0.14)")]
      (rect! ctx (- lx 26) 24 52 24 gl))
    (doseq [cx [(- lx 16) (- lx 6) (+ lx 4) (+ lx 14)]]
      (rect! ctx cx 29 2 5 "#fffbeb")
      (rect! ctx cx 27 2 2 "#fde047")))
  ;; Center grand gilded security wall screen showing EMPTY shattered ghost capsules (0/10!)
  (let [mx (js/Math.floor (* vw 0.5))
        alarm? (< (mod t 0.45) 0.22)]
    (rect! ctx (- mx 54) 56 108 58 "#f59e0b")
    (rect! ctx (- mx 51) 59 102 52 "#0c1220")
    ;; Red flashing alarm header inside screen
    (rect! ctx (- mx 48) 62 96 9 (if alarm? "#dc2626" "#7f1d1d"))
    (rect! ctx (- mx 20) 65 40 3 "#ffe4e9")
    ;; 4 tiny empty shattered capsules displayed on the monitor
    (doseq [ox [-34 -12 10 32]]
      (rect! ctx (+ mx ox -6) 76 12 28 "#1e293b")
      (rect! ctx (+ mx ox -4) 78 8  22 "#0f172a")
      (rect! ctx (+ mx ox -3) 96 2  3  "#67e8f9")
      (rect! ctx (+ mx ox 2)  95 2  3  "#67e8f9")
      (rect! ctx (+ mx ox -2) 101 4 2  "#ef4444")))
  ;; Polished checkered marble floor + plush royal crimson & gold red carpet!
  (rect! ctx 0 ground-y vw (- virtual-height ground-y) "#2e1a24")
  (loop [x 0 idx 0]
    (when (< x vw)
      (rect! ctx x ground-y 18 36 (if (even? idx) "#e7dccb" "#b8a792"))
      (recur (+ x 18) (inc idx))))
  ;; Plush royal red carpet with gold border trim running down the grand hall
  (rect! ctx 0 (+ ground-y 4) vw 24 "#991b1b")
  (rect! ctx 0 (+ ground-y 6) vw 20 "#b91c1c")
  (rect! ctx 0 (+ ground-y 4) vw 2  "#fbbf24")
  (rect! ctx 0 (+ ground-y 26) vw 2 "#fbbf24"))

(defn- draw-fancy-villain! [^js ctx vw t]
  ;; Extravagantly dressed aristocratic villain furiously pacing & spinning around the grand hall!
  (let [cx     (* vw 0.5)
        vx     (js/Math.floor (+ cx (* (js/Math.sin (* t 3.3)) 74)))
        ;; Rapidly spins direction as he paces and fumes!
        facing (if (>= (js/Math.cos (* t 3.3)) 0) 1 -1)
        spin?  (< (js/Math.abs (js/Math.cos (* t 3.3))) 0.22)
        stomp  (js/Math.abs (js/Math.round (* (js/Math.sin (* t 14.0)) 3)))
        vy     (- ground-y stomp)
        arm-up (js/Math.round (* (js/Math.sin (* t 18.0)) 3))]
    ;; Floor shadow
    (rect! ctx (- vx 11) (+ ground-y 1) 22 3 "rgba(0,0,0,0.4)")
    (.save ctx)
    (.translate ctx vx vy)
    (when (neg? facing) (.scale ctx -1 1))
    ;; Billowing royal crimson velvet cape trailing behind his spin!
    (rect! ctx (if spin? -14 -16) -34 (if spin? 28 14) 26 "#991b1b")
    (rect! ctx (if spin? -12 -14) -32 (if spin? 24 10) 22 "#dc2626")
    (rect! ctx -15 -10 10 2 "#fbbf24")
    ;; Polished boots stomping
    (rect! ctx -6 -8 5 8 "#111827")
    (rect! ctx 2  (- -8 (if (pos? stomp) 2 0)) 5 8 "#111827")
    (rect! ctx 2  -2 6 2 "#f59e0b")
    ;; Extravagant royal indigo-purple tailcoat with gold trim, buttons & crisp white cravat!
    (rect! ctx -8 -30 16 22 "#312e81")
    (rect! ctx -7 -29 14 20 "#4338ca")
    ;; Gleaming gold epaulets on both shoulders!
    (rect! ctx -11 -31 5 4 "#f59e0b")
    (rect! ctx -10 -31 3 2 "#fef08a")
    (rect! ctx 6   -31 5 4 "#f59e0b")
    (rect! ctx 7   -31 3 2 "#fef08a")
    ;; Crisp white ruffled cravat & gold buttons down the vest
    (rect! ctx -2 -29 5 9 "#ffffff")
    (rect! ctx -1 -28 3 2 "#e2e8f0")
    (rect! ctx 0  -19 2 2 "#fde047")
    (rect! ctx 0  -15 2 2 "#fde047")
    ;; Angry fists shaking wildly in the air!
    (rect! ctx 7   (- -36 arm-up) 4 10 "#4338ca")
    (rect! ctx 7   (- -39 arm-up) 5 4  "#f5c29b")
    (rect! ctx -11 (- -34 (- arm-up)) 4 10 "#312e81")
    (rect! ctx -12 (- -37 (- arm-up)) 5 4  "#f5c29b")
    ;; Furious red-flushed face with monocle, fancy curled mustache & open shouting mouth!
    (rect! ctx -6 -42 12 12 "#f7b59a")
    (rect! ctx -5 -41 10 4  "#f89b87")
    ;; Angled furious eyebrows + glaring eyes + gleaming gold monocle!
    (rect! ctx -4 -39 4 2 "#1c1917")
    (rect! ctx 2  -39 4 2 "#1c1917")
    (rect! ctx -3 -37 2 2 "#111827")
    (rect! ctx 3  -37 2 2 "#111827")
    (rect! ctx 2  -38 4 4 "rgba(186, 230, 253, 0.45)")
    (rect! ctx 2  -38 4 1 "#fbbf24")
    (rect! ctx 2  -35 4 1 "#fbbf24")
    ;; Fancy aristocratic mustache & shouting open mouth!
    (rect! ctx -4 -34 9 2 "#292524")
    (rect! ctx -1 -32 4 (if (< (mod t 0.22) 0.11) 3 2) "#7f1d1d")
    ;; Tall gleaming black silk top hat with gold band & crimson feather plume!
    (rect! ctx -10 -44 20 3 "#111827")
    (rect! ctx -7  -57 14 13 "#18181b")
    (rect! ctx -5  -55 3  10 "#3f3f46")
    (rect! ctx -7  -47 14 3 "#f59e0b")
    (rect! ctx -6  -46 12 1 "#fef08a")
    ;; Fancy crimson plume feather atop the top hat!
    (rect! ctx 4 -62 4 7 "#e11d48")
    (rect! ctx 6 -64 3 4 "#fb7185")
    ;; Flashing red anger vein pop above his hat!
    (when (< (mod t 0.34) 0.22)
      (rect! ctx -14 -54 5 2 "#ff3b5c")
      (rect! ctx -12 -56 2 6 "#ff3b5c"))
    (.restore ctx)
    ;; At t >= 4.1s, twin wheeled Tuhodroidit roll dramatically into the grand hall from both sides!
    (when (>= t 4.1)
      (let [p (min 1.0 (/ (- t 4.1) 1.5))]
        (draw-tuhodroid-sprite! ctx (+ -20 (* p 82)) ground-y 1 (* t 8.0) 0.9 false false t)
        (draw-tuhodroid-sprite! ctx (- (+ vw 20) (* p 82)) ground-y -1 (* (- t) 8.0) 0.9 false false t)))))

(defn- draw-outdoor-bg! [^js ctx vw cam-x t]
  ;; Dramatic moonlit twilight countryside meadow outside the factory (Luku 4: Tuhodroidit)
  (rect! ctx 0 0 vw 58 "#0a1026")
  (rect! ctx 0 58 vw 58 "#141f40")
  (rect! ctx 0 116 vw 48 "#212e54")
  (rect! ctx 0 164 vw (- ground-y 164) "#2e3559")
  ;; Warm violet-rose dusk glow right above the distant hills
  (rect! ctx 0 (- ground-y 26) vw 26 "rgba(192, 132, 252, 0.11)")
  ;; Twinkling stars & crescent-full moon
  (let [ox (js/Math.floor (* cam-x 0.08))]
    (dotimes [i 32]
      (let [sx (mod (- (* i 71) ox) (+ vw 40))
            sy (+ 8 (mod (* i 31) 82))
            tw (+ 0.4 (* 0.55 (js/Math.abs (js/Math.sin (+ (* t 2.1) i)))))]
        (rect! ctx sx sy (if (zero? (mod i 4)) 2 1) 1 (str "rgba(230, 242, 255, " (.toFixed tw 2) ")")))))
  (let [mx (- (js/Math.floor (* vw 0.75)) (js/Math.floor (* cam-x 0.03)))]
    (rect! ctx (- mx 16) 18 32 32 "rgba(253, 230, 138, 0.14)")
    (rect! ctx (- mx 10) 24 20 20 "#fef3c7")
    (rect! ctx (- mx 8)  26 16 16 "#fffbeb"))
  ;; Rolling twilight hills (parallax 0.22)
  (let [ox (js/Math.floor (mod (* cam-x 0.22) 120))]
    (loop [x (- (- ox) 120) idx 0]
      (when (< x (+ vw 120))
        (let [h (+ 38 (mod (* idx 19) 24))]
          (rect! ctx (+ x 14) (- ground-y h) 92 h "#162238")
          (rect! ctx (+ x 28) (- ground-y (+ h 8)) 64 10 "#162238"))
        (recur (+ x 120) (inc idx)))))
  ;; Distant silhouette of the creepy factory far behind on the left!
  (let [fx (- 48 (js/Math.floor (* cam-x 0.28)))]
    (when (> (+ fx 110) 0)
      (rect! ctx fx (- ground-y 88) 76 88 "#111827")
      (rect! ctx (+ fx 12) (- ground-y 112) 10 24 "#111827")
      (rect! ctx (+ fx 48) (- ground-y 106) 10 18 "#111827")
      (rect! ctx (+ fx 15) (- ground-y 114) 4 3 (if (< (mod t 0.6) 0.3) "#ef4444" "#7f1d1d"))))
  ;; Countryside wooden fence posts & bushes along the meadow (parallax 0.65)
  (let [ox (js/Math.floor (mod (* cam-x 0.65) 56))]
    (loop [x (- (- ox) 56) idx 0]
      (when (< x (+ vw 56))
        (rect! ctx (+ x 8) (- ground-y 18) 4 18 "#3b2c26")
        (rect! ctx x (- ground-y 13) 56 2 "#4a372f")
        (rect! ctx x (- ground-y 7)  56 2 "#4a372f")
        (when (even? idx)
          (rect! ctx (+ x 24) (- ground-y 12) 18 12 "#163832")
          (rect! ctx (+ x 28) (- ground-y 15) 10 5  "#1f4d44"))
        (recur (+ x 56) (inc idx)))))
  ;; Lush night meadow & dirt path floor
  (rect! ctx 0 ground-y vw (- virtual-height ground-y) "#1c2420")
  (rect! ctx 0 ground-y vw 5 "#1e4d3d")
  (rect! ctx 0 (+ ground-y 5) vw 4 "#2b3a30")
  (let [ox (js/Math.floor (mod cam-x 28))]
    (loop [x (- ox) idx 0]
      (when (< x (+ vw 28))
        (rect! ctx (+ x 4) (- ground-y 3) 2 3 "#2a6b54")
        (rect! ctx (+ x 14) (+ ground-y 10) 8 2 "#334238")
        (when (zero? (mod idx 3))
          (rect! ctx (+ x 10) (- ground-y 4) 2 2 "#a5f3fc"))
        (recur (+ x 28) (inc idx))))))

(defn- draw-haunted-house-exterior! [^js ctx cam-x vw t]
  ;; Creaky Victorian Gothic Haunted House ("Kummitustalo") at the right end of Chapter 4 (internal ch 5)!
  (let [ex (js/Math.floor (- exit-x cam-x))]
    (when (and (> ex -110) (< ex (+ vw 110)))
      (let [pulse (< (mod t 0.7) 0.35)]
        ;; Crooked chimney + gentle drifting smoke wisps
        (rect! ctx (+ ex 20) 24 12 36 "#1e1b2e")
        (rect! ctx (+ ex 18) 22 16 4  "#2e2942")
        (let [sw (js/Math.round (* (js/Math.sin (* t 2.2)) 4))]
          (rect! ctx (+ ex 24 sw) 12 7 6 "rgba(180, 195, 220, 0.20)")
          (rect! ctx (+ ex 28 (- sw)) 4 9 6 "rgba(180, 195, 220, 0.14)"))
        ;; Main Haunted Mansion dark slate-violet walls
        (rect! ctx (- ex 42) 64 112 (- ground-y 64) "#1c172b")
        (rect! ctx (- ex 38) 68 104 (- ground-y 68) "#251f38")
        ;; Wooden horizontal clapboard siding seams
        (doseq [sy [84 102 120 138 156 174]]
          (rect! ctx (- ex 38) sy 104 1 "#181326"))
        ;; Stepped Gothic pointed roof & spooky iron spire!
        (rect! ctx (- ex 48) 58 124 8  "#131020")
        (rect! ctx (- ex 40) 50 108 8  "#19152b")
        (rect! ctx (- ex 30) 42 88  8  "#1f1a36")
        (rect! ctx (- ex 18) 34 64  8  "#262040")
        (rect! ctx (- ex 6)  26 40  8  "#2e274d")
        (rect! ctx (+ ex 12) 12 4   16 "#64748b")
        (rect! ctx (+ ex 10) 16 8   2  "#94a3b8")
        ;; Glowing eerie haunted upper windows with wooden panes
        (doseq [wx [(- ex 28) (+ ex 24)]]
          (rect! ctx wx 78 18 24 "#110d1c")
          (rect! ctx (+ wx 2) 80 14 20 (if pulse "#fde047" "#f59e0b"))
          (rect! ctx (+ wx 8) 80 2  20 "#110d1c")
          (rect! ctx (+ wx 2) 89 14 2  "#110d1c"))
        ;; Creaky wooden porch canopy & welcoming open arched double doorway!
        (rect! ctx (- ex 26) (- ground-y 66) 52 6 "#131020")
        (rect! ctx (- ex 24) (- ground-y 60) 4  60 "#3b2f4d")
        (rect! ctx (+ ex 20) (- ground-y 60) 4  60 "#3b2f4d")
        ;; Warm glowing open Haunted House entrance!
        (rect! ctx (- ex 16) (- ground-y 56) 32 56 "#0e0a17")
        (rect! ctx (- ex 13) (- ground-y 53) 26 53 "rgba(253, 224, 71, 0.24)")
        (rect! ctx (- ex 10) (- ground-y 48) 20 48 "rgba(120, 255, 225, 0.26)")
        ;; Swaying wrought-iron porch lantern glowing above doorway
        (let [sw (if pulse 1 -1)]
          (rect! ctx (+ ex -1 sw) (- ground-y 60) 2 5 "#64748b")
          (rect! ctx (+ ex -3 sw) (- ground-y 55) 6 7 (if pulse "#fef08a" "#fbbf24")))))))

;; ---------------------------------------------------------------------------
;; Chapter 5 (internal ch 6): Haunted House Interior — Sticky Cobwebs & Wicked Humans!

(defn- draw-haunted-interior-bg! [^js ctx vw cam-x t]
  ;; Dusty plum-violet Victorian haunted house striped wallpaper
  (rect! ctx 0 0 vw virtual-height "#160f20")
  (let [ox (js/Math.floor (mod (* cam-x 0.65) 24))]
    (loop [x (- ox)]
      (when (< x (+ vw 24))
        (rect! ctx x 18 10 (- ground-y 18) "#1e152b")
        (recur (+ x 24)))))
  ;; Ornate dusty ceiling trim & tall dark mahogany wainscoting
  (rect! ctx 0 14 vw 5 "#2d1f3d")
  (rect! ctx 0 (- ground-y 38) vw 38 "#21161c")
  (rect! ctx 0 (- ground-y 40) vw 3 "#3d2830")
  ;; Moonlit tall Gothic windows, crooked monster portraits & dusty chandeliers (parallax 0.65)
  (let [ox (js/Math.floor (mod (* cam-x 0.65) 160))]
    (loop [x (- (- ox) 160) idx 0]
      (when (< x (+ vw 160))
        ;; Tall Gothic moonlit window with blue-silver moonbeam slanting onto floor!
        (rect! ctx (+ x 22) 38 30 62 "#100c18")
        (rect! ctx (+ x 25) 41 24 56 "#1e3a5f")
        (rect! ctx (+ x 27) 43 20 52 "#2a5282")
        (rect! ctx (+ x 36) 41 2  56 "#100c18")
        (rect! ctx (+ x 25) 64 24 2  "#100c18")
        (rect! ctx (+ x 18) 100 44 (- ground-y 100) "rgba(147, 197, 253, 0.06)")
        ;; Spooky gilded monster portrait hanging beside the window!
        (rect! ctx (+ x 92) 52 26 32 "#92400e")
        (rect! ctx (+ x 94) 54 22 28 "#1b1429")
        (case (mod idx 3)
          0 (do (rect! ctx (+ x 100) 60 10 12 "#65a30d") (rect! ctx (+ x 102) 63 2 2 "#111827") (rect! ctx (+ x 106) 63 2 2 "#111827"))
          1 (do (rect! ctx (+ x 100) 60 10 12 "#e2e8f0") (rect! ctx (+ x 100) 58 10 3 "#111827") (rect! ctx (+ x 102) 64 2 2 "#e11d48") (rect! ctx (+ x 106) 64 2 2 "#e11d48"))
          (do (rect! ctx (+ x 100) 61 10 11 "#7bf7ff") (rect! ctx (+ x 102) 64 2 2 "#0f172a") (rect! ctx (+ x 106) 64 2 2 "#0f172a")))
        ;; Dusty flickering wrought-iron chandelier hanging from ceiling
        (rect! ctx (+ x 140) 18 2 14 "#475569")
        (rect! ctx (+ x 128) 32 26 2 "#475569")
        (let [fl (< (mod (+ t idx) 0.36) 0.18)]
          (rect! ctx (+ x 128) 27 2 5 "#f8fafc")
          (rect! ctx (+ x 128) 25 2 2 (if fl "#fde047" "#f59e0b"))
          (rect! ctx (+ x 152) 27 2 5 "#f8fafc")
          (rect! ctx (+ x 152) 25 2 2 (if fl "#f59e0b" "#fde047")))
        ;; Decorative upper-corner cobwebs in the eaves
        (rect! ctx (+ x 2) 19 14 2 "rgba(226, 232, 240, 0.25)")
        (rect! ctx (+ x 2) 21 9  2 "rgba(226, 232, 240, 0.20)")
        (rect! ctx (+ x 2) 23 5  2 "rgba(226, 232, 240, 0.16)")
        (recur (+ x 160) (inc idx)))))
  ;; Creaky aged dark wooden floorboards!
  (rect! ctx 0 ground-y vw (- virtual-height ground-y) "#241614")
  (rect! ctx 0 ground-y vw 4 "#3d251e")
  (let [ox (js/Math.floor (mod cam-x 38))]
    (loop [x (- ox)]
      (when (< x (+ vw 38))
        (rect! ctx x (+ ground-y 4) 1 (- virtual-height ground-y 4) "#170d0b")
        (rect! ctx (+ x 10) (+ ground-y 14) 16 1 "#331e19")
        (recur (+ x 38))))))

(defn- draw-hiding-monsters! [^js ctx cam-x vw t]
  ;; Friendly haunted-house monsters peeking nervously from behind solid antique tables/chests!
  (let [trem (js/Math.round (* (js/Math.sin (* t 14.0)) 1))]
    (doseq [{wx :x kind :kind} haunted-tables]
      (let [sx (js/Math.floor (- wx cam-x))]
        (when (and (> sx -36) (< sx (+ vw 36)))
          ;; Dusty antique wooden chest / velvet armchair that the little monster hides behind!
          (rect! ctx (- sx 14) (- ground-y 18) 28 18 "#3b231c")
          (rect! ctx (- sx 16) (- ground-y 20) 32 4  "#523228")
          (rect! ctx (- sx 3)  (- ground-y 15) 6  4  "#d97706")
          ;; Cute worried haunted-house monster peeking over the top!
          (let [mx (+ sx trem)
                my (- ground-y 20)]
            (case kind
              :zombie
              (do
                (rect! ctx (- mx 6) (- my 11) 12 11 "#65a30d")
                (rect! ctx (- mx 4) (- my 8)  2  3  "#fef08a")
                (rect! ctx (+ mx 2) (- my 8)  2  3  "#fef08a")
                (rect! ctx (- mx 3) (- my 7)  1  2  "#111827")
                (rect! ctx (+ mx 3) (- my 7)  1  2  "#111827"))
              :vampire
              (do
                (rect! ctx (- mx 7) (- my 11) 14 11 "#991b1b")
                (rect! ctx (- mx 5) (- my 11) 10 10 "#e2e8f0")
                (rect! ctx (- mx 6) (- my 13) 12 3  "#111827")
                (rect! ctx (- mx 3) (- my 8)  2  2  "#e11d48")
                (rect! ctx (+ mx 2) (- my 8)  2  2  "#e11d48"))
              :slime
              (do
                (rect! ctx (- mx 7) (- my 9)  14 9  "#22c55e")
                (rect! ctx (- mx 5) (- my 11) 10 3  "#4ade80")
                (rect! ctx (- mx 3) (- my 7)  2  3  "#052e16")
                (rect! ctx (+ mx 2) (- my 7)  2  3  "#052e16"))
              ;; :ghost
              (do
                (rect! ctx (- mx 6) (- my 11) 12 11 "#b8d4ff")
                (rect! ctx (- mx 4) (- my 13) 8  3  "#ffffff")
                (rect! ctx (- mx 3) (- my 8)  2  3  "#132236")
                (rect! ctx (+ mx 2) (- my 8)  2  3  "#132236")))))))))

(defn- draw-cobwebs! [^js ctx ^js cobwebs cam-x vw t]
  ;; Sticky silvery-white spiderweb curtains hanging in the haunted house corridor!
  (dotimes [i (.-length cobwebs)]
    (let [w  (aget cobwebs i)
          sx (js/Math.floor (- (:x w) cam-x))
          ww (:w w)
          wh (:h w)
          top (- ground-y wh)
          cx (+ sx (* ww 0.5))
          cy (+ top (* wh 0.45))]
      (when (and (> (+ sx ww) -20) (< sx (+ vw 20)))
        (.save ctx)
        ;; Silk anchor thread running up to the dark ceiling
        (rect! ctx cx 18 1 (- top 18) "rgba(226, 232, 240, 0.30)")
        ;; Translucent sticky web backdrop glow
        (rect! ctx sx top ww wh "rgba(226, 232, 240, 0.10)")
        ;; Crisp radial spiderweb spokes & concentric sticky rings!
        (set! (.-strokeStyle ctx) "rgba(226, 232, 240, 0.72)")
        (set! (.-lineWidth ctx) 1.2)
        (.beginPath ctx)
        ;; Radial spokes from center to edges
        (doseq [[ex ey] [[sx top] [(+ sx ww) top] [sx ground-y] [(+ sx ww) ground-y]
                         [cx top] [cx ground-y] [sx cy] [(+ sx ww) cy]]]
          (.moveTo ctx cx cy)
          (.lineTo ctx ex ey))
        (.stroke ctx)
        ;; Concentric sticky rings
        (set! (.-strokeStyle ctx) "rgba(241, 245, 249, 0.62)")
        (doseq [r [5 10 15]]
          (.beginPath ctx)
          (.arc ctx cx cy r 0 (* 2 js/Math.PI))
          (.stroke ctx))
        ;; Cute tiny dangling pixel spider bobbing on a silk thread above the web!
        (let [sy (+ (- top 12) (js/Math.round (* (js/Math.sin (+ (* t 3.0) (:id w))) 4)))]
          (rect! ctx (- cx 2) sy 5 4 "#0f172a")
          (rect! ctx (- cx 4) (+ sy 1) 2 1 "#1e293b")
          (rect! ctx (+ cx 3) (+ sy 1) 2 1 "#1e293b")
          (rect! ctx (- cx 1) (+ sy 1) 1 1 "#ef4444")
          (rect! ctx (+ cx 1) (+ sy 1) 1 1 "#ef4444"))
        (.restore ctx)))))

(defn- draw-hunters! [^js ctx ^js hunters cam-x vw t]
  ;; Wicked human intruders with sweeping bright yellow flashlights & cyan tranquilizer rifles!
  (dotimes [i (.-length hunters)]
    (let [^js h   (aget hunters i)
          hx      (js/Math.floor (- (.-x h) cam-x))
          dir     (.-dir h)
          alert?  (> (or (.-alert-timer h) 0) 0)
          pulse?  (< (mod t 0.22) 0.11)
          step    (js/Math.round (* (js/Math.sin (.-walk-phase h)) 2))]
      (when (and (> hx -96) (< hx (+ vw 96)))
        ;; Sweeping bright yellow horizontal flashlight beam cone ahead of the hunter!
        (let [lx (+ hx (* dir 10))
              ly (- ground-y 18)
              bx (+ lx (* dir 82))]
          (.save ctx)
          (.beginPath ctx)
          (.moveTo ctx lx (- ly 2))
          (.lineTo ctx bx (- ly 13))
          (.lineTo ctx bx (+ ly 11))
          (.lineTo ctx lx (+ ly 3))
          (.closePath ctx)
          (set! (.-fillStyle ctx)
                (if alert?
                  (if pulse? "rgba(255, 110, 90, 0.34)" "rgba(253, 224, 71, 0.32)")
                  "rgba(253, 224, 71, 0.20)"))
          (.fill ctx)
          (.restore ctx))
        ;; Wicked human intruder sprite
        (.save ctx)
        (.translate ctx hx ground-y)
        (when (neg? dir) (.scale ctx -1 1))
        ;; Shadow
        (rect! ctx -7 -1 14 2 "rgba(0,0,0,0.4)")
        ;; Boots & dark trousers
        (rect! ctx (- -4 step) -9 4 9 "#1e293b")
        (rect! ctx (+ 1 step)  -9 4 9 "#0f172a")
        ;; Sinister dark trench coat / intruder jacket
        (rect! ctx -6 -22 12 14 "#27272a")
        (rect! ctx -5 -21 10 12 "#3f3f46")
        (rect! ctx -2 -21 4  8  "#7f1d1d")
        ;; Angry human head + dark cap/beanie
        (rect! ctx -4 -31 9 9 "#f2c29b")
        (rect! ctx -5 -34 11 4 "#18181b")
        (rect! ctx -2 -31 8  2 "#18181b")
        ;; Angry squinting eyes & scowl
        (rect! ctx 1 -28 3 2 "#111827")
        (rect! ctx 1 -25 3 1 "#7c2d12")
        ;; Yellow flashlight in lower hand + cyan-tipped tranquilizer rifle aimed forward!
        (rect! ctx 4 -17 7 3 "#f59e0b")
        (rect! ctx 10 -17 2 3 "#fef08a")
        (rect! ctx 3 -21 12 3 "#334155")
        (rect! ctx 12 -21 4 2 "#22d3ee")
        (rect! ctx 15 -21 2 2 "#a5f3fc")
        (.restore ctx)
        ;; Flashing crimson '!' alert badge above head when spotting the ghost!
        (when alert?
          (let [ay (- ground-y 47)]
            (rect! ctx (- hx 5) ay 10 11 (if pulse? "#e11d48" "#9f1239"))
            (rect! ctx (- hx 4) (+ ay 1) 8 9 "#141824")
            (rect! ctx (- hx 1) (+ ay 2) 2 4 "#ff4d6d")
            (rect! ctx (- hx 1) (+ ay 7) 2 2 "#ffd6de")))))))

(defn- draw-story-darts! [^js ctx ^js darts cam-x vw]
  ;; Glowing cyan tranquilizer darts fired by the wicked humans!
  (dotimes [i (.-length darts)]
    (let [^js dr (aget darts i)
          dx     (js/Math.floor (- (.-x dr) cam-x))
          dy     (js/Math.floor (.-y dr))
          dir    (.-dir dr)]
      (when (and (> dx -16) (< dx (+ vw 16)))
        (rect! ctx (- dx 6) (- dy 2) 12 5 "rgba(34, 211, 238, 0.30)")
        (rect! ctx (- dx 4) (- dy 1) 8  3 "#22d3ee")
        (rect! ctx (if (pos? dir) (+ dx 3) (- dx 5)) (- dy 1) 3 3 "#ecfeff")
        (rect! ctx (if (pos? dir) (- dx 6) (+ dx 3)) (- dy 2) 3 5 "#f43f5e")))))

(defn- draw-haunted-exit-door! [^js ctx cam-x vw t]
  ;; Glowing safe back doorway leading out of the Haunted House past all the wicked humans!
  (let [ex (js/Math.floor (- exit-x cam-x))]
    (when (and (> ex -60) (< ex (+ vw 60)))
      (let [top   (- ground-y 64)
            pulse (< (mod t 0.65) 0.32)]
        (rect! ctx (- ex 24) top 48 64 "#3b231c")
        (rect! ctx (- ex 20) (+ top 4) 40 60 "#1a1026")
        (rect! ctx (- ex 15) (+ top 8) 30 56 "rgba(110, 255, 205, 0.28)")
        (rect! ctx (- ex 11) (+ top 12) 22 52 "rgba(165, 243, 252, 0.34)")
        ;; Glowing spectral safe lantern sign above exit
        (rect! ctx (- ex 18) (- top 12) 36 9 "#0f292e")
        (rect! ctx (- ex 16) (- top 10) 32 5 (if pulse "#34d399" "#22d3ee"))
        (let [bob (if pulse 0 -2)]
          (rect! ctx (- ex 1) (+ top 24 bob) 3 12 "#86efac")
          (rect! ctx (- ex 4) (+ top 28 bob) 9 2  "#86efac")
          (rect! ctx (- ex 2) (+ top 26 bob) 5 2  "#86efac"))))))

(defn- draw-wander-ghosts! [^js ctx ^js wgs cam-x vw t]
  (dotimes [i (.-length wgs)]
    (let [^js g    (aget wgs i)
          gx       (js/Math.floor (- (.-x g) cam-x))
          gy       (js/Math.floor (.-y g))
          grabbed? (some? (.-grabbed-by g))]
      (when (and (> gx -20) (< gx (+ vw 20)))
        (.save ctx)
        (set! (.-globalAlpha ctx) 0.92)
        (rect! ctx (- gx 8) (- gy 14) 16 16 (if grabbed? "rgba(255, 90, 120, 0.30)" "rgba(140, 255, 235, 0.22)"))
        (rect! ctx (- gx 6) (- gy 13) 12 11 (.-tint g))
        (rect! ctx (- gx 4) (- gy 15) 8  3  "#ffffff")
        (rect! ctx (- gx 7) (- gy 3)  3  3  (.-tint g))
        (rect! ctx (- gx 1) (- gy 2)  3  3  (.-tint g))
        (rect! ctx (+ gx 4) (- gy 3)  3  3  (.-tint g))
        ;; Expressive face (worried 'o' if grabbed by a Tuhodroid, cheerful when free!)
        (rect! ctx (- gx 3) (- gy 10) 2 2 "#142230")
        (rect! ctx (+ gx 2) (- gy 10) 2 2 "#142230")
        (if grabbed?
          (do
            (rect! ctx (- gx 1) (- gy 6) 3 3 "#142230")
            (when (< (mod t 0.3) 0.15)
              (rect! ctx (- gx 1) (- gy 23) 2 4 "#fde047")
              (rect! ctx (- gx 1) (- gy 18) 2 2 "#fde047")))
          (rect! ctx (- gx 2) (- gy 6) 4 1 "#142230"))
        (.restore ctx)))))

(defn- draw-tuhodroids! [^js ctx ^js tds cam-x vw t]
  (dotimes [i (.-length tds)]
    (let [^js d     (aget tds i)
          dx        (- (.-x d) cam-x)
          arm-st    (or (.-arm-state d) "idle")
          launched? (or (= arm-st "extend") (= arm-st "retract"))]
      (when (and (> dx -38) (< dx (+ vw 38)))
        (draw-tuhodroid-sprite! ctx dx ground-y (.-dir d) (.-wheel d) (.-reach d)
                                (> (or (.-stun d) 0) 0) (some? (.-grabbed d)) t launched?)))))

(defn- draw-tuhodroid-arms!
  "Draws the flashing flight trajectory telegraph ('lentorata') while aiming, and the stretched
  telescopic metallic arm + flying giant claw-hand during launch/retract!"
  [^js ctx ^js tds cam-x vw t]
  (dotimes [i (.-length tds)]
    (let [^js d  (aget tds i)
          arm-st (or (.-arm-state d) "idle")]
      (when (and (not= arm-st "idle") (<= (or (.-stun d) 0) 0))
        (let [ox (- (+ (.-x d) (* (.-dir d) 6)) cam-x)
              oy (- ground-y 18)
              tx (- (.-arm-tx d) cam-x)
              ty (.-arm-ty d)]
          (when (or (and (> ox -180) (< ox (+ vw 180)))
                    (and (> tx -40)  (< tx (+ vw 40))))
            (if (= arm-st "aim")
              ;; Flashing crimson/amber dashed trajectory line ('lentorata') + target reticle!
              (let [pulse? (< (mod t 0.20) 0.10)]
                (.save ctx)
                ;; Soft outer warning glow along flight trajectory
                (set! (.-strokeStyle ctx) (if pulse? "rgba(255, 59, 92, 0.38)" "rgba(251, 191, 36, 0.24)"))
                (set! (.-lineWidth ctx) 5)
                (.beginPath ctx)
                (.moveTo ctx ox oy)
                (.lineTo ctx tx ty)
                (.stroke ctx)
                ;; Animated moving dashed laser-sight line straight from droid shoulder to locked target!
                (.setLineDash ctx #js [6 5])
                (set! (.-lineDashOffset ctx) (* -36 t))
                (set! (.-strokeStyle ctx) (if pulse? "#ff3b5c" "#fde047"))
                (set! (.-lineWidth ctx) 2)
                (.beginPath ctx)
                (.moveTo ctx ox oy)
                (.lineTo ctx tx ty)
                (.stroke ctx)
                (.setLineDash ctx #js [])
                ;; Pulsing target crosshair reticle right at (tx, ty)!
                (let [r (if pulse? 9 7)]
                  (set! (.-strokeStyle ctx) (if pulse? "#ff3b5c" "#fde047"))
                  (set! (.-lineWidth ctx) 2)
                  (.beginPath ctx)
                  (.arc ctx tx ty r 0 (* 2 js/Math.PI))
                  (.stroke ctx)
                  (rect! ctx (- tx (+ r 3)) (- ty 1) 4 2 "#ffe4e9")
                  (rect! ctx (+ tx (- r 1)) (- ty 1) 4 2 "#ffe4e9")
                  (rect! ctx (- tx 1) (- ty (+ r 3)) 2 4 "#ffe4e9")
                  (rect! ctx (- tx 1) (+ ty (- r 1)) 2 4 "#ffe4e9")
                  (rect! ctx (- tx 1) (- ty 1) 2 2 "#ff3b5c"))
                (.restore ctx))

              ;; Launched ("extend" / "retract"): Stretched telescoping metallic arm + giant flying claw-hand!
              (let [p   (or (.-arm-prog d) 0)
                    cx  (+ ox (* (- tx ox) p))
                    cy  (+ oy (* (- ty oy) p))
                    ang (js/Math.atan2 (- ty oy) (- tx ox))
                    jaw (if (= arm-st "extend") 5 2)]
                (.save ctx)
                ;; Faint remaining trajectory guide while extending
                (when (= arm-st "extend")
                  (.setLineDash ctx #js [4 4])
                  (set! (.-strokeStyle ctx) "rgba(255, 59, 92, 0.30)")
                  (set! (.-lineWidth ctx) 1.5)
                  (.beginPath ctx)
                  (.moveTo ctx cx cy)
                  (.lineTo ctx tx ty)
                  (.stroke ctx)
                  (.setLineDash ctx #js []))
                ;; Stretched segmented metallic telescopic arm from droid shoulder to flying claw!
                (set! (.-strokeStyle ctx) "#1e293b")
                (set! (.-lineWidth ctx) 6)
                (.beginPath ctx)
                (.moveTo ctx ox oy)
                (.lineTo ctx cx cy)
                (.stroke ctx)
                (set! (.-strokeStyle ctx) "#94a3b8")
                (set! (.-lineWidth ctx) 3.5)
                (.beginPath ctx)
                (.moveTo ctx ox oy)
                (.lineTo ctx cx cy)
                (.stroke ctx)
                ;; Segmented crimson-steel telescoping rings along the stretched arm!
                (let [dist  (js/Math.hypot (- cx ox) (- cy oy))
                      steps (max 1 (js/Math.floor (/ dist 14)))]
                  (dotimes [k steps]
                    (let [f  (/ (+ k 0.5) steps)
                          rx (+ ox (* (- cx ox) f))
                          ry (+ oy (* (- cy oy) f))]
                      (rect! ctx (- rx 2) (- ry 2) 4 4 (if (even? k) "#e11d48" "#e2e8f0")))))
                ;; Giant articulated crimson-and-steel claw-hand angled straight along the flight path!
                (.translate ctx cx cy)
                (.rotate ctx ang)
                ;; Heavy wrist cuff
                (rect! ctx -5 -4 7 8 "#475569")
                (rect! ctx -4 -3 5 6 "#cbd5e1")
                ;; Giant crimson twin claw pincers!
                (rect! ctx 1 (- -3 jaw) 8 3 "#e11d48")
                (rect! ctx 6 (- -2 jaw) 4 3 "#fda4af")
                (rect! ctx 1 (+ 0 jaw)  8 3 "#e11d48")
                (rect! ctx 6 (- (+ 0 jaw) 1) 4 3 "#fda4af")
                ;; Glowing energy core inside claw palm
                (rect! ctx 1 -1 3 2 "#fef08a")
                (.restore ctx)))))))))

(defn- draw-forest-cutscene!
  "Chapter 1->2 cutscene: the ghost lounges in the dark moonlit forest, ponders its imprisoned friends
  in a dreamy thought cloud, bolts upright shouting to rescue them, and zooms off!"
  [^js ctx vw t]
  (draw-forest-bg! ctx vw 140 t)
  (let [cx (js/Math.floor (* vw 0.42))]
    ;; Soft silvery shaft of moonlight illuminating the forest clearing
    (rect! ctx (- cx 38) 18 76 (- ground-y 18) "rgba(180, 230, 255, 0.06)")
    ;; Cozy mossy fallen log & forest ferns where the ghost has been resting!
    (rect! ctx (- cx 30) (- ground-y 11) 60 11 "#241914")
    (rect! ctx (- cx 28) (- ground-y 12) 56 4  "#36251d")
    (rect! ctx (- cx 24) (- ground-y 13) 18 3  "#1f5c47")
    (rect! ctx (+ cx 4)  (- ground-y 13) 16 3  "#277358")
    (rect! ctx (- cx 34) (- ground-y 7)  7  7  "#1b4739")
    (rect! ctx (+ cx 28) (- ground-y 8)  8  8  "#1b4739")
    (cond
      ;; Phase 0 (0..3.4s): Lounging horizontally on the mossy log, staring up & thinking of its friends!
      (< t 3.4)
      (let [bob (js/Math.round (* (js/Math.sin (* t 2.6)) 1.5))]
        ;; Ethereal glow under lounging ghost
        (rect! ctx (- cx 22) (- ground-y 26) 44 14 "rgba(125, 245, 255, 0.16)")
        ;; Relaxed horizontal lounging ghost body (head on left resting on hands, floating wispy tail on right!)
        (rect! ctx (- cx 18) (+ (- ground-y 23) bob) 26 11 "#c2f7ff")
        (rect! ctx (- cx 15) (+ (- ground-y 25) bob) 22 10 "#e6feff")
        (rect! ctx (- cx 12) (+ (- ground-y 24) bob) 14 4  "#ffffff")
        ;; Little hands tucked behind head
        (rect! ctx (- cx 20) (+ (- ground-y 20) bob) 5 4 "#9aeef9")
        ;; Gentle swaying tail wisps on the right
        (rect! ctx (+ cx 7)  (+ (- ground-y 23) bob) 6 4 "#9aeef9")
        (rect! ctx (+ cx 9)  (+ (- ground-y 18) bob) 5 4 "#b8f6ff")
        ;; Thoughtful eyes gazing up at the night sky
        (rect! ctx (- cx 12) (+ (- ground-y 22) bob) 3 3 "#132236")
        (rect! ctx (- cx 6)  (+ (- ground-y 22) bob) 3 3 "#132236")
        (rect! ctx (- cx 12) (+ (- ground-y 22) bob) 1 1 "#ffffff")
        (rect! ctx (- cx 6)  (+ (- ground-y 22) bob) 1 1 "#ffffff")
        ;; Dreamy pixel-art thought cloud showing two sad trapped ghosts in glass capsules!
        (when (>= t 0.45)
          (let [tx (+ cx 44)
                ty (- ground-y 76)
                tb (js/Math.round (* (js/Math.sin (* t 3.0)) 2))]
            ;; Little ascending thought bubbles
            (rect! ctx (+ cx 8)  (+ (- ground-y 35) tb) 4 4 "rgba(224, 242, 254, 0.72)")
            (rect! ctx (+ cx 16) (+ (- ground-y 44) tb) 6 6 "rgba(224, 242, 254, 0.82)")
            ;; Cloud body
            (rect! ctx (- tx 28) (+ ty tb)      56 30 "rgba(224, 242, 254, 0.90)")
            (rect! ctx (- tx 32) (+ ty 4 tb)    64 22 "rgba(224, 242, 254, 0.90)")
            (rect! ctx (- tx 22) (+ ty -4 tb)   44 38 "rgba(224, 242, 254, 0.90)")
            (rect! ctx (- tx 26) (+ ty 2 tb)    52 26 "#0f1c2e")
            ;; Two miniature glass capsules inside the thought cloud holding imprisoned friends!
            (doseq [[ox tint] [[-12 "#7bf7ff"] [12 "#9effc6"]]]
              (rect! ctx (+ tx ox -8) (+ ty 5 tb)  16 20 "#1d3b47")
              (rect! ctx (+ tx ox -6) (+ ty 7 tb)  12 16 "rgba(56, 242, 200, 0.25)")
              (rect! ctx (+ tx ox -4) (+ ty 10 tb) 8  9  tint)
              (rect! ctx (+ tx ox -2) (+ ty 12 tb) 1  2  "#142230")
              (rect! ctx (+ tx ox 1)  (+ ty 12 tb) 1  2  "#142230")
              (rect! ctx (+ tx ox -1) (+ ty 16 tb) 3  1  "#142230")))))

      ;; Phase 1 (3.4..5.4s): Suddenly bolts upright startled with a glowing golden '!' & determined eyes!
      (< t 5.4)
      (let [leap (js/Math.round (* (js/Math.abs (js/Math.sin (* (- t 3.4) 6.0))) 6))
            gy   (- ground-y 16 leap)
            wisp (if (< (mod t 0.22) 0.11) 0 1)]
        ;; Ethereal aura
        (rect! ctx (- cx 12) (- gy 28) 24 24 "rgba(125, 245, 255, 0.28)")
        ;; Upright startled ghost hero!
        (rect! ctx (- cx 7) (- gy 27) 14 21 "#d8fcff")
        (rect! ctx (- cx 9) (- gy 24) 18 17 "#c2f7ff")
        (rect! ctx (- cx 5) (- gy 29) 10 3  "#f5ffff")
        (rect! ctx (- cx 6) (- gy 25) 4  12 "#ffffff")
        (rect! ctx (- cx (+ 9 wisp)) (- gy 7) 4 4 "#9aeef9")
        (rect! ctx (- cx 3) (+ (- gy 7) wisp) 6 5 "#b8f6ff")
        (rect! ctx (+ cx 4 wisp) (- gy 7) 4 4 "#9aeef9")
        ;; Both little arms raised in sudden determination!
        (rect! ctx (- cx 13) (- gy 24) 4 5 "#e8feff")
        (rect! ctx (+ cx 9)  (- gy 24) 4 5 "#e8feff")
        ;; Wide determined eyes & shouting mouth!
        (rect! ctx (+ cx 1) (- gy 23) 3 4 "#132236")
        (rect! ctx (+ cx 5) (- gy 23) 3 4 "#132236")
        (rect! ctx (+ cx 2) (- gy 23) 1 1 "#ffffff")
        (rect! ctx (+ cx 6) (- gy 23) 1 1 "#ffffff")
        (rect! ctx (+ cx 2) (- gy 16) 4 3 "#132236")
        ;; Flashing golden-amber '!' realization badge above head!
        (let [ay (- gy 46)]
          (rect! ctx (- cx 5) ay 10 12 (if (< (mod t 0.24) 0.12) "#f59e0b" "#06b6d4"))
          (rect! ctx (- cx 4) (+ ay 1) 8 10 "#0f172a")
          (rect! ctx (- cx 1) (+ ay 2) 2 5 "#fde047")
          (rect! ctx (- cx 1) (+ ay 8) 2 2 "#fef9c3")))

      ;; Phase 2 (>= 5.4s): Zooming heroically off to the right into the dark night forest!
      :else
      (let [gx   (js/Math.floor (+ cx (* (- t 5.4) 175)))
            gy   (js/Math.floor (- ground-y 18 (* (js/Math.sin (* t 8.0)) 3)))
            wisp (if (< (mod t 0.18) 0.09) 0 1)]
        (when (< gx (+ vw 24))
          ;; Speed streak lines behind zooming ghost
          (rect! ctx (- gx 26) (- gy 20) 14 2 "rgba(165, 243, 252, 0.55)")
          (rect! ctx (- gx 22) (- gy 12) 10 2 "rgba(165, 243, 252, 0.40)")
          ;; Forward-leaning determined ghost hero zooming right!
          (rect! ctx (- gx 9) (- gy 26) 18 20 "rgba(125, 245, 255, 0.26)")
          (rect! ctx (- gx 7) (- gy 26) 14 19 "#d8fcff")
          (rect! ctx (- gx 9) (- gy 23) 18 15 "#c2f7ff")
          (rect! ctx (- gx 4) (- gy 28) 10 3  "#f5ffff")
          (rect! ctx (- gx (+ 11 wisp)) (- gy 9) 5 4 "#9aeef9")
          (rect! ctx (- gx 4) (+ (- gy 8) wisp) 6 4 "#b8f6ff")
          (rect! ctx (+ gx 3 wisp) (- gy 9) 4 4 "#9aeef9")
          (rect! ctx (+ gx 8) (- gy 19) 5 3 "#e8feff")
          (rect! ctx (+ gx 2) (- gy 22) 3 4 "#132236")
          (rect! ctx (+ gx 6) (- gy 22) 3 4 "#132236")
          (rect! ctx (+ gx 3) (- gy 22) 1 1 "#ffffff")
          (rect! ctx (+ gx 7) (- gy 22) 1 1 "#ffffff"))))))

(defn- draw-finale-cutscene!
  "Grand Finale Cutscene after Chapter 5: the Ghost emerges from the Haunted House into the moonlit
  city outskirts and meets the EXACT main-game trio (Zombie, Vampire & Slime) who welcome it to the squad!"
  [^js ctx vw t draw-monster-fn]
  ;; Starry moonlit night street sky bridging Story Mode directly into the Main Game!
  (rect! ctx 0 0 vw 58 "#080d1e")
  (rect! ctx 0 58 vw 60 "#101a34")
  (rect! ctx 0 118 vw (- ground-y 118) "#182544")
  ;; Twinkling night stars & luminous full moon
  (dotimes [i 34]
    (let [sx (mod (* i 67) (+ vw 20))
          sy (+ 8 (mod (* i 29) 86))
          tw (+ 0.4 (* 0.55 (js/Math.abs (js/Math.sin (+ (* t 2.2) i)))))]
      (rect! ctx sx sy (if (zero? (mod i 4)) 2 1) 1 (str "rgba(235, 244, 255, " (.toFixed tw 2) ")"))))
  (let [mx (js/Math.floor (* vw 0.76))]
    (rect! ctx (- mx 18) 18 36 36 "rgba(253, 230, 138, 0.14)")
    (rect! ctx (- mx 11) 25 22 22 "#fef3c7")
    (rect! ctx (- mx 9)  27 18 18 "#fffbeb"))
  ;; Distant Haunted House silhouette on the far left & warm city skyline silhouette on the right!
  (rect! ctx 8 (- ground-y 92) 58 92 "#171226")
  (rect! ctx 2 (- ground-y 98) 70 8  "#100c1c")
  (rect! ctx 14 (- ground-y 108) 46 10 "#171226")
  (rect! ctx 20 (- ground-y 74) 10 14 "#fde047")
  (rect! ctx 42 (- ground-y 74) 10 14 "#fde047")
  (let [rx (- vw 96)]
    (rect! ctx rx (- ground-y 84) 36 84 "#131c31")
    (rect! ctx (+ rx 40) (- ground-y 102) 48 102 "#162038")
    (doseq [[wx wy] [[(+ rx 8) (- ground-y 72)] [(+ rx 20) (- ground-y 54)]
                     [(+ rx 50) (- ground-y 88)] [(+ rx 68) (- ground-y 66)]]]
      (rect! ctx wx wy 6 8 "#fde68a")))
  ;; Warm glowing night-street lamppost right between them!
  (let [cx (js/Math.floor (* vw 0.5))]
    (rect! ctx (- cx 2) (- ground-y 74) 4 74 "#334155")
    (rect! ctx (- cx 6) (- ground-y 78) 12 6 "#475569")
    (rect! ctx (- cx 4) (- ground-y 75) 8  5 "#fef08a")
    (rect! ctx (- cx 38) (- ground-y 72) 76 72 "rgba(254, 240, 138, 0.08)"))
  ;; City sidewalk & asphalt street floor matching the main game!
  (rect! ctx 0 ground-y vw 8 "#394254")
  (rect! ctx 0 (+ ground-y 8) vw (- virtual-height ground-y 8) "#1e2430")
  (loop [x 12]
    (when (< x vw)
      (rect! ctx x (+ ground-y 20) 16 2 "#94a3b8")
      (recur (+ x 36))))
  ;; Characters meeting under the streetlamp!
  (let [cx     (js/Math.floor (* vw 0.5))
        arrive (min 1.0 (/ t 2.2))
        gx     (js/Math.floor (+ 56 (* arrive (- (- cx 48) 56))))
        cheer? (>= t 3.0)
        hop1   (if cheer? (js/Math.round (* (js/Math.abs (js/Math.sin (* (- t 3.0) 6.0))) 10)) 0)
        hop2   (if cheer? (js/Math.round (* (js/Math.abs (js/Math.sin (+ (* (- t 3.0) 6.0) 0.9))) 10)) 0)
        hop3   (if cheer? (js/Math.round (* (js/Math.abs (js/Math.sin (+ (* (- t 3.0) 6.0) 1.8))) 12)) 0)
        ghop   (if cheer? (js/Math.round (* (js/Math.abs (js/Math.sin (+ (* (- t 3.0) 6.0) 0.4))) 9)) 0)
        squad-facing (if (>= t 6.0) 1 -1)]
    ;; Draw our Ghost hero gliding in to meet them (using exact main-game draw-monster-fn when available!)
    (if draw-monster-fn
      (do
        (draw-monster-fn ctx "ghost"   gx          (- ground-y ghop) {:facing 1 :crouch false :on-ground (zero? ghop) :vy 0 :walk-phase (* t 7) :t t :squash 0})
        (draw-monster-fn ctx "zombie"  (+ cx 14)   (- ground-y hop1) {:facing squad-facing :crouch false :on-ground (zero? hop1) :vy (if (pos? hop1) -60 0) :walk-phase (if cheer? (* t 8) 0) :t t :squash 0})
        (draw-monster-fn ctx "vampire" (+ cx 46)   (- ground-y hop2) {:facing squad-facing :crouch false :on-ground (zero? hop2) :vy (if (pos? hop2) -60 0) :walk-phase (if cheer? (* t 8) 0) :t t :squash 0})
        (draw-monster-fn ctx "slime"   (+ cx 78)   (- ground-y hop3) {:facing squad-facing :crouch false :on-ground (zero? hop3) :vy (if (pos? hop3) -80 0) :walk-phase (if cheer? (* t 8) 0) :t t :squash 0}))
      nil)
    ;; Little celebratory pixel heart/star floating between the Ghost and the Trio once they greet!
    (when cheer?
      (let [hx (- cx 16)
            hy (- ground-y 48 (js/Math.round (* (js/Math.sin (* t 5.0)) 3)))]
        (rect! ctx (- hx 4) hy       3 3 "#f43f5e")
        (rect! ctx (+ hx 1) hy       3 3 "#f43f5e")
        (rect! ctx (- hx 4) (+ hy 2) 8 3 "#f43f5e")
        (rect! ctx (- hx 3) (+ hy 5) 6 2 "#fb7185")
        (rect! ctx (- hx 1) (+ hy 7) 2 2 "#fda4af")))))

(defn- draw-teleporter-pad!
  "Draws a glowing sci-fi violet-cyan teleporter pad (used at the start & escape exit of Chapter 6 / ch 9)."
  [^js ctx px cam-x vw t exit?]
  (let [sx (js/Math.floor (- px cam-x))]
    (when (and (> sx -50) (< sx (+ vw 50)))
      (let [pulse (< (mod t 0.36) 0.18)
            glow  (if exit? "rgba(52, 211, 153, 0.28)" "rgba(192, 132, 252, 0.28)")
            beam  (if exit? (if pulse "#34d399" "#67e8f9") (if pulse "#c084fc" "#67e8f9"))]
        ;; Shimmering vertical portal beam column
        (rect! ctx (- sx 18) (- ground-y 62) 36 60 glow)
        (rect! ctx (- sx 11) (- ground-y 56) 22 54 (if exit? "rgba(103, 232, 249, 0.22)" "rgba(216, 180, 254, 0.22)"))
        ;; Rising energy rings inside portal column
        (dotimes [k 3]
          (let [ry (- ground-y 8 (mod (js/Math.floor (+ (* t 36) (* k 18))) 50))]
            (rect! ctx (- sx 14) ry 28 2 beam)))
        ;; Metallic sci-fi emitter base
        (rect! ctx (- sx 22) (- ground-y 5) 44 5 "#334155")
        (rect! ctx (- sx 18) (- ground-y 7) 36 3 "#475569")
        (rect! ctx (- sx 14) (- ground-y 6) 28 2 beam)
        ;; Glowing sign above pad
        (rect! ctx (- sx 18) (- ground-y 74) 36 10 "#0f172a")
        (rect! ctx (- sx 16) (- ground-y 72) 32 6 (if exit? "#065f46" "#4c1d95"))
        (rect! ctx (- sx 10) (- ground-y 70) 20 2 beam)))))

(defn- draw-teleporter-cutscene!
  "Dramatic Teleporter Cutscene (internal ch 8): first a swirling violet-cyan teleporter vortex
  opens on the night street and pulls Kummitus in; then a bright flash drops Kummitus straight
  back onto a crackling Teleporter Pad inside the high-security creepy factory!"
  [^js ctx vw t draw-monster-fn]
  (let [in-factory? (>= t 3.3)
        flash-a     (let [d (js/Math.abs (- t 3.3))]
                      (if (< d 0.35) (- 1.0 (/ d 0.35)) 0.0))]
    (if-not in-factory?
      ;; PHASE 0: Moonlit street with swirling teleporter vortex sucking Kummitus in!
      (let [px   (js/Math.floor (* vw 0.56))
            py   (- ground-y 32)
            pull (min 1.0 (/ t 2.9))
            gx   (js/Math.floor (+ (* vw 0.26) (* pull (- px (* vw 0.26)))))
            gy   (js/Math.floor (- ground-y (* pull 18) (* (js/Math.sin (* t 9)) 3)))]
        (rect! ctx 0 0 vw 58 "#0a0c1f")
        (rect! ctx 0 58 vw (- ground-y 58) "#151935")
        (dotimes [i 26]
          (rect! ctx (mod (* i 73) (+ vw 16)) (+ 8 (mod (* i 31) 80)) 2 1 "rgba(226, 232, 240, 0.75)"))
        ;; City buildings silhouette + sidewalk
        (rect! ctx 18 (- ground-y 88) 48 88 "#141c30")
        (rect! ctx (- vw 76) (- ground-y 96) 54 96 "#141c30")
        (rect! ctx 0 ground-y vw 8 "#394254")
        (rect! ctx 0 (+ ground-y 8) vw (- virtual-height ground-y 8) "#1e2430")
        ;; Swirling purple-cyan Teleporter Vortex!
        (let [pulse (js/Math.round (* (js/Math.sin (* t 14.0)) 3))]
          (rect! ctx (- px (+ 24 pulse)) (- py (+ 28 pulse)) (* 2 (+ 24 pulse)) (* 2 (+ 28 pulse)) "rgba(168, 85, 247, 0.24)")
          (rect! ctx (- px 18) (- py 22) 36 44 "rgba(192, 132, 252, 0.45)")
          (rect! ctx (- px 12) (- py 16) 24 32 "rgba(103, 232, 249, 0.72)")
          (rect! ctx (- px 6)  (- py 10) 12 20 "#f5f3ff")
          ;; Orbiting electric energy pixels
          (dotimes [k 6]
            (let [a (+ (* t 6.5) (* k (/ (* 2 js/Math.PI) 6)))
                  ox (+ px (js/Math.round (* 22 (js/Math.cos a))))
                  oy (+ py (js/Math.round (* 26 (js/Math.sin a))))]
              (rect! ctx ox oy 3 3 (if (even? k) "#e879f9" "#67e8f9")))))
        ;; Teleporter metal ring base on the ground
        (rect! ctx (- px 22) (- ground-y 4) 44 4 "#334155")
        (rect! ctx (- px 16) (- ground-y 6) 32 2 "#c084fc")
        ;; Ghost getting pulled helplessly toward the vortex!
        (when (< t 3.15)
          (if draw-monster-fn
            (draw-monster-fn ctx "ghost" gx gy {:facing 1 :crouch false :on-ground false :vy -40 :walk-phase (* t 10) :t t :squash 0})
            (rect! ctx (- gx 8) (- gy 24) 16 20 "#c2f7ff"))))

      ;; PHASE 1: Inside the High-Security Upgraded Creepy Factory!
      (let [px (js/Math.floor (* vw 0.44))
            dt2 (- t 3.3)
            hop (js/Math.round (* (js/Math.abs (js/Math.sin (* dt2 7.0))) (max 0 (- 10 (* dt2 3)))))]
        (draw-factory-bg! ctx vw 0 t)
        ;; High-security violet alarm glow across ceiling
        (rect! ctx 0 0 vw 44 (if (< (mod t 0.45) 0.22) "rgba(168, 85, 247, 0.22)" "rgba(192, 38, 211, 0.14)"))
        ;; Glowing arrival Teleporter Pad inside the factory!
        (draw-teleporter-pad! ctx px 0 vw t false)
        ;; Empty reinforced capsules & patrolling security drones looming ominously!
        (rect! ctx (- vw 84) (- ground-y 64) 28 64 "rgba(192, 132, 252, 0.16)")
        (rect! ctx (- vw 86) (- ground-y 68) 32 5  "#475569")
        (rect! ctx (- vw 86) (- ground-y 4)  32 4  "#475569")
        ;; Ominous violet-powered security eye drone hovering right
        (let [dx (+ (js/Math.floor (* vw 0.72)) (js/Math.round (* (js/Math.sin (* t 2.4)) 22)))
              dy (- ground-y 82)]
          (rect! ctx (- dx 16) (+ dy 8) 32 (- ground-y dy 8) "rgba(168, 85, 247, 0.18)")
          (rect! ctx (- dx 10) (- dy 5) 20 10 "#1e293b")
          (rect! ctx (- dx 4)  (- dy 2) 8  5  "#a855f7")
          (rect! ctx (- dx 2)  (- dy 1) 4  2  "#f5f3ff"))
        ;; Startled Ghost standing on the factory Teleporter Pad!
        (if draw-monster-fn
          (draw-monster-fn ctx "ghost" px (- ground-y hop) {:facing 1 :crouch false :on-ground (zero? hop) :vy 0 :walk-phase (* t 5) :t t :squash 0})
          (rect! ctx (- px 8) (- ground-y 24) 16 20 "#c2f7ff"))
        ;; Exclamation shock mark over Ghost's head!
        (when (< dt2 2.2)
          (rect! ctx (- px 1) (- ground-y 44) 3 7 "#fde047")
          (rect! ctx (- px 1) (- ground-y 35) 3 3 "#fde047"))))
    ;; Bright violet-white teleport flash transition!
    (when (> flash-a 0.02)
      (rect! ctx 0 0 vw virtual-height (str "rgba(233, 213, 255, " (.toFixed flash-a 2) ")")))))

(defn render-story!
  "Renders the active Story Mode stage:
  1 = Factory Escape, 12 = Forest Rest Cutscene, 2 = Dark Night Forest,
  3 = Factory Rescue, 4 = Ornate Grand Hall Villain Cutscene, 5 = Outdoor Destroyer Droids (Luku 4),
  6 = Haunted House Interior (Luku 5), 7 = Finale Cutscene (Ghost meets Zombie, Vampire & Slime!),
  8 = Teleporter Cutscene (Ghost warped back to factory!), 9 = High-Security Factory Return (Luku 6)."
  ([^js ctx ^js s vw t] (render-story! ctx s vw t nil))
  ([^js ctx ^js s vw _t draw-monster-fn]
   (let [st    (.-t s)
         cam-x (.-cam-x s)
         ch    (or (.-chapter s) 1)]
     (set! (.-imageSmoothingEnabled ctx) false)
     (case ch
       12
       (draw-forest-cutscene! ctx vw st)

       2
       (do
         (draw-forest-bg! ctx vw cam-x st)
         (draw-factory-gate! ctx cam-x vw st)
         (draw-forest-obstacles! ctx (.-obstacles s) cam-x vw st)
         (draw-drones! ctx (.-drones s) cam-x vw st)
         (draw-ghost-hero! ctx s cam-x st)
         (draw-bolts! ctx (.-bolts s) cam-x vw))

       4
       (do
         (draw-grand-hall! ctx vw st)
         (draw-fancy-villain! ctx vw st))

       5
       (do
         (draw-outdoor-bg! ctx vw cam-x st)
         (draw-haunted-house-exterior! ctx cam-x vw st)
         (draw-wander-ghosts! ctx (.-wander-ghosts s) cam-x vw st)
         (draw-tuhodroids! ctx (.-tuhodroids s) cam-x vw st)
         (draw-ghost-hero! ctx s cam-x st)
         (draw-tuhodroid-arms! ctx (.-tuhodroids s) cam-x vw st))

       6
       (do
         (draw-haunted-interior-bg! ctx vw cam-x st)
         (draw-haunted-exit-door! ctx cam-x vw st)
         (draw-hiding-monsters! ctx cam-x vw st)
         (draw-cobwebs! ctx (.-cobwebs s) cam-x vw st)
         (draw-hunters! ctx (.-hunters s) cam-x vw st)
         (draw-ghost-hero! ctx s cam-x st)
         (draw-story-darts! ctx (.-story-darts s) cam-x vw))

       7
       (draw-finale-cutscene! ctx vw st draw-monster-fn)

       8
       (draw-teleporter-cutscene! ctx vw st draw-monster-fn)

       10
       ;; Chapter 7 (Part 2): Dark Night Forest with VIOLET traps, VIOLET drones & swooping Eagle Owls!
       (do
         (draw-forest-bg! ctx vw cam-x st)
         (draw-forest-clearing-exit! ctx cam-x vw st)
         (draw-forest-obstacles! ctx (.-obstacles s) cam-x vw st true)
         (draw-drones! ctx (.-drones s) cam-x vw st true)
         (draw-owls! ctx (.-owls s) cam-x vw st)
         (draw-ghost-hero! ctx s cam-x st)
         (draw-bolts! ctx (.-bolts s) cam-x vw true))

       11
       ;; Squad Search Cutscene: Zombie, Vampire & Slime worry about Ghost and march off into the night!
       (do
         ;; Moonlit city street backdrop matching the main game!
         (rect! ctx 0 0 vw 58 "#080d1e")
         (rect! ctx 0 58 vw 60 "#101a34")
         (rect! ctx 0 118 vw (- ground-y 118) "#182544")
         (dotimes [i 32]
           (let [sx (mod (* i 67) (+ vw 20))
                 sy (+ 8 (mod (* i 29) 84))
                 tw (+ 0.4 (* 0.55 (js/Math.abs (js/Math.sin (+ (* st 2.2) i)))))]
             (rect! ctx sx sy (if (zero? (mod i 4)) 2 1) 1 (str "rgba(235, 244, 255, " (.toFixed tw 2) ")"))))
         (let [mx (js/Math.floor (* vw 0.78))]
           (rect! ctx (- mx 18) 18 36 36 "rgba(253, 230, 138, 0.14)")
           (rect! ctx (- mx 11) 25 22 22 "#fef3c7")
           (rect! ctx (- mx 9)  27 18 18 "#fffbeb"))
         ;; City buildings left & dark pine treeline silhouette right (where they head out searching!)
         (rect! ctx 10 (- ground-y 94) 46 94 "#131c31")
         (rect! ctx 60 (- ground-y 76) 38 76 "#162038")
         (doseq [[wx wy] [[20 (- ground-y 80)] [38 (- ground-y 62)] [70 (- ground-y 62)] [82 (- ground-y 44)]]]
           (rect! ctx wx wy 6 8 "#fde68a"))
         (let [fx (- vw 92)]
           (rect! ctx (+ fx 16) (- ground-y 64) 24 64 "#0e1d26")
           (rect! ctx (+ fx 48) (- ground-y 78) 32 78 "#0b1720")
           (rect! ctx (+ fx 22) (- ground-y 76) 12 14 "#0e1d26")
           (rect! ctx (+ fx 56) (- ground-y 92) 16 16 "#0b1720"))
         ;; Streetlamp + silent dimmed Teleporter ring where Ghost vanished!
         (let [tx (js/Math.floor (* vw 0.36))]
           (rect! ctx (- tx 36) (- ground-y 74) 4 74 "#334155")
           (rect! ctx (- tx 40) (- ground-y 78) 12 6 "#475569")
           (rect! ctx (- tx 38) (- ground-y 75) 8  5 "#fef08a")
           ;; Dimmed Teleporter pad on the sidewalk
           (rect! ctx (- tx 20) (- ground-y 4) 40 4 "#334155")
           (rect! ctx (- tx 15) (- ground-y 6) 30 2 (if (< (mod st 0.48) 0.24) "#c084fc" "#581c87")))
         ;; Sidewalk & road
         (rect! ctx 0 ground-y vw 8 "#394254")
         (rect! ctx 0 (+ ground-y 8) vw (- virtual-height ground-y 8) "#1e2430")
         (loop [x 12]
           (when (< x vw)
             (rect! ctx x (+ ground-y 20) 16 2 "#94a3b8")
             (recur (+ x 36))))
         ;; Exact main-game Zombie, Vampire & Slime worrying, rallying, and marching off right to find Ghost!
         (let [cx       (js/Math.floor (* vw 0.54))
               march-t  (max 0.0 (- st 5.5))
               march-x  (js/Math.floor (* march-t 64.0))
               march?   (> march-t 0)
               rally?   (and (>= st 3.2) (< st 5.5))
               look-dir (cond
                          march? 1
                          rally? -1
                          :else  (if (< (mod st 1.6) 0.8) -1 1))
               zx       (+ (- cx 18) march-x)
               vx       (+ (+ cx 16) march-x)
               sx       (+ (+ cx 50) march-x)
               hop1     (if (or march? rally?) (js/Math.round (* (js/Math.abs (js/Math.sin (* st 7.5))) (if march? 4 7))) 0)
               hop2     (if (or march? rally?) (js/Math.round (* (js/Math.abs (js/Math.sin (+ (* st 7.5) 1.0))) (if march? 4 7))) 0)
               hop3     (if (or march? rally?) (js/Math.round (* (js/Math.abs (js/Math.sin (+ (* st 7.5) 2.0))) (if march? 8 10))) 0)]
           (when draw-monster-fn
             (draw-monster-fn ctx "zombie"  zx (- ground-y hop1) {:facing look-dir :crouch false :on-ground (zero? hop1) :vy (if (pos? hop1) -50 0) :walk-phase (if march? (* st 9) 0) :t st :squash 0})
             (draw-monster-fn ctx "vampire" vx (- ground-y hop2) {:facing look-dir :crouch false :on-ground (zero? hop2) :vy (if (pos? hop2) -50 0) :walk-phase (if march? (* st 9) 0) :t st :squash 0})
             (draw-monster-fn ctx "slime"   sx (- ground-y hop3) {:facing look-dir :crouch false :on-ground (zero? hop3) :vy (if (pos? hop3) -75 0) :walk-phase (if march? (* st 9) 0) :t st :squash 0}))
           ;; Floating worried '?' marks in Phase 0, turning to determined '!' marks in Phase 1!
           (cond
             (< st 3.2)
             (let [bob (js/Math.round (* (js/Math.sin (* st 5.0)) 2))]
               (doseq [qx [zx vx sx]]
                 (let [qy (+ (- ground-y 42) bob)]
                   (rect! ctx (- qx 3) qy       6 2 "#fde047")
                   (rect! ctx (+ qx 1) (+ qy 2) 2 3 "#fde047")
                   (rect! ctx (- qx 1) (+ qy 4) 3 2 "#fde047")
                   (rect! ctx (- qx 1) (+ qy 7) 2 2 "#fef9c3"))))

             rally?
             (doseq [qx [zx vx sx]]
               (let [qy (- ground-y 44)]
                 (rect! ctx (- qx 1) qy       3 6 "#38f6ff")
                 (rect! ctx (- qx 1) (+ qy 8) 3 2 "#e0f2fe"))))))

       ;; Chapters 1, 3 & 9 (Luku 6: High-Security Factory Return!): Creepy Ghost-Capsule Factory interior!
       (let [violet? (= ch 9)]
         (draw-factory-bg! ctx vw cam-x st)
         ;; High-security violet alarm ambience in Chapter 6 (internal ch 9)!
         (when violet?
           (rect! ctx 0 0 vw 38 (if (< (mod st 0.5) 0.25) "rgba(168, 85, 247, 0.20)" "rgba(126, 34, 206, 0.13)"))
           (draw-teleporter-pad! ctx 95 cam-x vw st false))
         (let [^js caps (.-capsules s)]
           (dotimes [i (.-length caps)]
             (draw-capsule! ctx (aget caps i) cam-x vw st)))
         (if (= ch 3)
           (draw-release-console! ctx cam-x vw st (boolean (.-freed s)))
           (draw-exit-door! ctx cam-x vw st))
         (draw-lasers! ctx (.-lasers s) cam-x vw st violet?)
         (draw-drones! ctx (.-drones s) cam-x vw st violet?)
         (draw-freed-ghosts! ctx (.-freed-ghosts s) cam-x vw st)
         (draw-ghost-hero! ctx s cam-x st)
         (draw-bolts! ctx (.-bolts s) cam-x vw violet?)))
     ;; Ethereal wisps & electric sparks
     (let [^js arr (.-particles s)]
       (dotimes [i (.-length arr)]
         (let [^js p (aget arr i)
               fade  (- 1 (/ (.-age p) (.-life p)))
               sz    (or (.-size p) 2)]
           (set! (.-fillStyle ctx) (str "rgba(" (.-rgb p) ", " (.toFixed (* fade (.-alpha p)) 2) ")"))
           (.fillRect ctx (js/Math.floor (- (.-x p) (if (or (= ch 4) (= ch 12) (= ch 7) (= ch 8) (= ch 11)) 0 cam-x))) (js/Math.floor (.-y p)) sz sz)))))))
