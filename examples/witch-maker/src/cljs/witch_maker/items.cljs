(ns witch-maker.items
  "Things the wizard can buy in the village, and the inventory they go into.
  The inventory is {:coins n :items {item-id count}} and lives in localStorage."
  (:require [witch-maker.difficulty :as difficulty]))

(def coins-per-win 10)

;; :energy items are eaten in the forest for energy. :armor takes that much off
;; every enemy hit (the best armour owned counts); :power adds that much to the
;; damage of every attacking power (weapons add up). Gear is bought only once.
(def ^:private base-items
  [{:id "mushroom" :shop :shop   :icon "🍄" :name "Energiasieni"   :price 20  :energy 25
    :about "Syö taistelussa: +25 energiaa"}
   {:id "herb"     :shop :shop   :icon "🌿" :name "Taikayrtti"     :price 35  :energy 50
    :about "Syö taistelussa: +50 energiaa"}
   {:id "potion"   :shop :shop   :icon "🧪" :name "Kuujuoma"       :price 80 :energy 100
    :about "Juo taistelussa: täysi energia"}
   {:id "leather"  :shop :smithy :icon "🦺" :name "Nahkapanssari"  :price 50  :armor 3
    :about "Vihollisten iskut −3"}
   {:id "chain"    :shop :smithy :icon "🛡️" :name "Rautapanssari"  :price 120 :armor 6
    :about "Vihollisten iskut −6"}
   {:id "sword"    :shop :smithy :icon "🗡️" :name "Velhon miekka"  :price 80  :power 5
    :about "Hyökkäävät voimat +5"}
   {:id "staff"    :shop :smithy :icon "🪄" :name "Kristallisauva" :price 150 :power 10
    :about "Hyökkäävät voimat +10"}])

;; hard mode makes everything dearer
(def items
  (mapv #(update % :price (fn [p] (js/Math.ceil (* p difficulty/price-factor)))) base-items))

(def item-by-id (into {} (map (juxt :id identity)) items))

(defn consumable? [item] (some? (:energy item)))

;; :worn is the set of gear ids the wizard has on; only worn gear counts.
;; :condition is each piece of gear's condition, from 100 (new) down to 0 (broken).
(def empty-inventory {:coins 0 :items {} :worn #{} :condition {}})

(def inventory-key (difficulty/save-key "inventory"))

;; Two-player rewards were once paid over and over. This sets every wizard's
;; coins, in both modes, to 50 once, keeping the items, and reloads the page so
;; nothing still open saves the old amount back.
(def ^:private coin-reset-key "witch-maker/coin-reset-1")

(defonce ^:private coin-reset
  (when-not (js/localStorage.getItem coin-reset-key)
    (doseq [i (range (.-length js/localStorage))
            :let [k (.key js/localStorage i)]
            :when (and (.startsWith k "witch-maker/") (.endsWith k "inventory"))]
      (try
        (let [inv (js/JSON.parse (js/localStorage.getItem k))]
          (set! (.-coins inv) 50)
          (js/localStorage.setItem k (js/JSON.stringify inv)))
        (catch :default _ nil)))
    (js/localStorage.setItem coin-reset-key "1")
    (js/setTimeout #(.reload js/location) 0)
    true))

(declare put-on)

(defn load-inventory
  "The inventory saved under `k`: the wizard being played's by default."
  ([] (load-inventory inventory-key))
  ([k]
  (try
    (let [{:strs [coins items worn condition]} (js->clj (js/JSON.parse (or (js/localStorage.getItem k) "{}")))]
      (let [inventory {:coins (or coins 0) :items (or items {}) :worn (set worn) :condition (or condition {})}]
        (if (some? worn)
          inventory
          ;; saved before gear could be taken off: everything bought is on
          (reduce (fn [inv {:keys [id] :as item}]
                    (if (and (not (consumable? item)) (pos? (get (:items inv) id 0))) (put-on inv id) inv))
                  inventory
                  (sort-by #(:armor % 0) items)))))
    (catch :default _ empty-inventory))))

(defn save-inventory!
  "Saves `inventory` under `k`: the wizard being played's by default."
  ([inventory] (save-inventory! inventory-key inventory))
  ([k inventory]
   (js/localStorage.setItem k (js/JSON.stringify (clj->js inventory)))))

(defn owned [inventory id] (get-in inventory [:items id] 0))

(defn can-buy? [inventory {:keys [id price] :as item}]
  (and (>= (:coins inventory) price)
       (or (consumable? item) (zero? (owned inventory id)))))

(defn worn? [inventory id] (contains? (:worn inventory) id))

(defn put-on
  "Puts on a piece of gear; only one armour fits at a time, so another comes off."
  [inventory id]
  (let [armor? (some? (:armor (item-by-id id)))
        others (if armor? (set (keep #(when (:armor %) (:id %)) items)) #{})]
    (update inventory :worn #(conj (apply disj (set %) others) id))))

(defn take-off [inventory id]
  (update inventory :worn #(disj (set %) id)))

(defn buy
  "Pays for an item; new gear is put on straight away."
  [inventory {:keys [id price] :as item}]
  (if (can-buy? inventory item)
    (cond-> (-> inventory
                (update :coins - price)
                (update-in [:items id] (fnil inc 0)))
      (not (consumable? item)) (-> (put-on id) (assoc-in [:condition id] 100)))
    inventory))

;; --- Wear and repair -------------------------------------------------------------
;; Armour wears with every enemy hit, weapons with every attacking power used.

(def armor-wear 1)     ; condition lost per enemy hit
(def weapon-wear 0.5)  ; condition lost per attacking power

(defn condition [inventory id] (get-in inventory [:condition id] 100))

(defn broken? [inventory id] (<= (condition inventory id) 0))

(defn worn-out?
  "Below half condition gear works only half as well."
  [inventory id]
  (< (condition inventory id) 50))

(defn- strength [inventory id value]
  (cond
    (broken? inventory id)   0
    (worn-out? inventory id) (js/Math.round (/ value 2))
    :else                    value))

(defn wear
  "Wears the gear worn: `kind` is :armor or :weapon."
  [inventory kind]
  (reduce (fn [inv id]
            (let [item (item-by-id id)]
              (if (and (pos? (owned inv id))
                       (if (= kind :armor) (:armor item) (:power item)))
                (assoc-in inv [:condition id]
                          (max 0 (- (condition inv id) (if (= kind :armor) armor-wear weapon-wear))))
                inv)))
          inventory
          (:worn inventory)))

(defn repair-cost
  "What the smith asks for mending `item`: up to half its price when broken."
  [inventory {:keys [id price]}]
  (js/Math.ceil (* (/ price 2) (/ (- 100 (condition inventory id)) 100))))

(defn can-repair? [inventory item]
  (let [cost (repair-cost inventory item)]
    (and (pos? (owned inventory (:id item))) (pos? cost) (>= (:coins inventory) cost))))

(defn repair [inventory item]
  (if (can-repair? inventory item)
    (-> inventory
        (update :coins - (repair-cost inventory item))
        (assoc-in [:condition (:id item)] 100))
    inventory))

(defn take-one
  "One `id` fewer in the inventory."
  [inventory id]
  (let [n (dec (owned inventory id))]
    (if (pos? n)
      (assoc-in inventory [:items id] n)
      (update inventory :items dissoc id))))

(defn wearing
  "The ids of the gear the wizard owns, has on and that is not broken."
  [inventory]
  (set (filter #(and (pos? (owned inventory %)) (not (broken? inventory %))) (:worn inventory))))

(defn armor
  "How much the armour worn takes off each enemy hit."
  [inventory]
  (reduce max 0 (keep #(some->> (:armor (item-by-id %)) (strength inventory %)) (wearing inventory))))

(defn power-bonus
  "How much the weapons carried add to each attacking power."
  [inventory]
  (reduce + 0 (keep #(some->> (:power (item-by-id %)) (strength inventory %)) (wearing inventory))))
