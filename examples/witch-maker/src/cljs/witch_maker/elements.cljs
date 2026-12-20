(ns witch-maker.elements
  "The elements a wizard can choose and the powers each element gives."
  (:require [witch-maker.difficulty :as difficulty]))

;; :glow overrides :color for the staff and the name.
(def elements
  [{:id "ice"   :name "Jää"  :icon "❄️" :color "#7dd3fc" :dark "#0284c7"}
   {:id "fire"  :name "Tuli" :icon "🔥" :color "#f97316" :dark "#b91c1c"}
   {:id "water" :name "Vesi" :icon "💧" :color "#3b82f6" :dark "#1e3a8a"}
   {:id "light" :name "Valo" :icon "☀️" :color "#fde047" :dark "#ca8a04"}
   {:id "earth" :name "Maa"  :icon "🪨" :color "#a16207" :dark "#57534e"}
   {:id "air"   :name "Ilma" :icon "💨" :color "#e2e8f0" :dark "#94a3b8"}
   {:id "darkness" :name "Pimeys" :icon "🌑" :color "#374151" :dark "#030712" :glow "#c084fc"}
   {:id "lightning" :name "Salama" :icon "⚡" :color "#818cf8" :dark "#3730a3"}
   {:id "nature" :name "Luonto" :icon "🌿" :color "#4ade80" :dark "#15803d"}])

(def no-element {:color "#c4b5fd" :robe "#7c3aed" :dark "#4c1d95"})

(def gold "rgba(217, 169, 56, 0.75)")

(defn accent
  "The colour that shines: the staff's glow and the element's name."
  [element]
  (or (:glow element) (:color element)))

(defn element-by-id [id]
  (some #(when (= id (:id %)) %) elements))

(defn wizard-colors
  "Robe, trim and staff glow colours for a wizard of `element` (nil before choosing)."
  [element]
  {:robe      (if element (:color element) (:robe no-element))
   :robe-dark (or (:dark element) (:dark no-element))
   :glow      (or (accent element) (:color no-element))})

;; Each element has six powers, from weakest to strongest. The first three are there
;; from the start, the last three open with experience points. A :shield power also
;; blocks the next enemy attack; a :heal power gives the wizard that much energy back
;; instead of hurting the enemy.
(def powers
  {"ice"       [{:icon "🧊" :name "Jääpiikki"}
                {:icon "🛡️" :name "Huurrekilpi" :shield true}
                {:icon "🌨️" :name "Lumimyrsky"}
                {:icon "🥶" :name "Jäätävä tuuli"}
                {:icon "🏰" :name "Jääpalatsi" :shield true}
                {:icon "❄️" :name "Ikuinen talvi"}]
   "fire"      [{:icon "☄️" :name "Tulipallo"}
                {:icon "🧱" :name "Liekkimuuri"}
                {:icon "♨️" :name "Hehkuva hiillos"}
                {:icon "🌋" :name "Laavavirta"}
                {:icon "🦅" :name "Feeniksin siivet" :shield true}
                {:icon "🔥" :name "Tulimyrsky"}]
   "water"     [{:icon "🌊" :name "Hyökyaalto"}
                {:icon "🪢" :name "Vesipiiska"}
                {:icon "⛲" :name "Parantava lähde" :shield true}
                {:icon "🫧" :name "Kuplasuoja" :shield true}
                {:icon "🌀" :name "Vesipyörre"}
                {:icon "🐍" :name "Merikäärme"}]
   "light"     [{:icon "✨" :name "Valokipinä"}
                {:icon "💥" :name "Häikäisevä välähdys"}
                {:icon "😇" :name "Pyhä kehä" :shield true}
                {:icon "🌞" :name "Auringonsäde"}
                {:icon "🗡️" :name "Valon miekka"}
                {:icon "🌠" :name "Tähtisade"}]
   "earth"     [{:icon "🪨" :name "Kivivyöry"}
                {:icon "🫨" :name "Maanjäristys"}
                {:icon "🛡️" :name "Kivihaarniska" :shield true}
                {:icon "🧱" :name "Kalliomuuri" :shield true}
                {:icon "💎" :name "Kristallikeihäs"}
                {:icon "⛰️" :name "Vuoren voima"}]
   "air"       [{:icon "🍃" :name "Tuulenpuuska"}
                {:icon "🌪️" :name "Pyörremyrsky"}
                {:icon "🪶" :name "Leijuminen" :shield true}
                {:icon "☁️" :name "Ukkospilvi"}
                {:icon "🌬️" :name "Tuulimuuri" :shield true}
                {:icon "🌀" :name "Hurrikaani"}]
   "darkness"  [{:icon "🦇" :name "Varjoviitta" :shield true}
                {:icon "💀" :name "Yön kirous"}
                {:icon "🌀" :name "Pimeyden portti"}
                {:icon "🖐️" :name "Varjokäsi"}
                {:icon "🌫️" :name "Yön sumu" :shield true}
                {:icon "🌌" :name "Tähtien sammutus"}]
   "lightning" [{:icon "⚡" :name "Salamanisku"}
                {:icon "⛈️" :name "Ukkosmyrsky"}
                {:icon "🔗" :name "Kipinäketju"}
                {:icon "🔮" :name "Pallosalama"}
                {:icon "🛡️" :name "Sähkökilpi" :shield true}
                {:icon "🔨" :name "Taivaan vasara"}]
   "nature"    [{:icon "🌱" :name "Köynnösansa"}
                {:icon "🌼" :name "Parantava yrtti" :heal 35}
                {:icon "🦊" :name "Eläinystävä"}
                {:icon "🌵" :name "Piikkipensas"}
                {:icon "🌳" :name "Puuhaarniska" :shield true}
                {:icon "🦌" :name "Metsän henki"}]})

;; Energy cost, damage and the experience points needed, by the power's place in the list.
(def power-strength
  [{:cost 6  :damage 15 :xp 0}
   {:cost 12 :damage 30 :xp 0}
   {:cost 22 :damage 55 :xp 0}
   {:cost 16 :damage 40 :xp 30}
   {:cost 26 :damage 65 :xp 80}
   {:cost 34 :damage 90 :xp 150}])

(defn element-powers
  "The powers of `element` with their :cost, :damage and :xp."
  [element]
  (mapv merge (get powers (:id element)) power-strength))

(defn unlocked?
  "True when `xp` experience points have opened `power`."
  [power xp]
  (<= (:xp power) (or xp 0)))

(defn next-unlock
  "The experience points needed for the next locked power of `element`, or nil."
  [element xp]
  (some #(when-not (unlocked? % xp) (:xp %)) (element-powers element)))

;; --- Energy grown from experience ------------------------------------------------

(def base-energy (if difficulty/hard? 80 100))
(def energy-per-level (if difficulty/hard? 1 5))

(defn- energy-step
  "Experience the `i`th energy level needs on top of the one before: 25–50,
  varying from level to level."
  [i]
  (+ 25 (mod (* 17 (+ i 3)) 26)))

(def ^:private energy-thresholds
  ;; total experience at which each energy level is reached
  (vec (take 200 (reductions + (map energy-step (range))))))

(defn energy-level
  "How many energy levels `xp` experience points have reached."
  [xp]
  (count (take-while #(<= % (or xp 0)) energy-thresholds)))

(defn max-energy-for
  "The wizard's maximum energy with `xp` experience points."
  [xp]
  (+ base-energy (* energy-per-level (energy-level xp))))

(defn next-energy-at
  "Total experience needed for the next energy level."
  [xp]
  (energy-thresholds (energy-level xp)))
