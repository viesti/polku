(ns witch-maker.difficulty
  "Normal and hard mode. Hard mode is a game of its own: everything it saves
  goes under its own localStorage keys, and switching reloads the page.")

(def mode-key "witch-maker/mode")

(def hard?
  "True in hard mode. Read once when the page loads."
  (= "hard" (js/localStorage.getItem mode-key)))

(def price-factor  (if hard? 1.5 1))   ; shop and smithy prices
(def enemy-factor  (if hard? 1.5 1))   ; damage enemies do to the wizard
(def wizard-factor (if hard? 0.75 1))  ; damage the wizard's powers do

(defn switch!
  "Switches to hard (`true`) or normal mode and starts that game."
  [hard]
  (js/localStorage.setItem mode-key (if hard "hard" "normal"))
  (.reload js/location))

;; --- Several wizards ---------------------------------------------------------------
;; Each mode has up to three wizards. The first one (slot 0) keeps the keys saved
;; before there were several, so nothing made earlier is lost.

(def max-wizards 3)

(def ^:private mode-prefix (if hard? "witch-maker/hard/" "witch-maker/"))
(def ^:private slots-key (str mode-prefix "slots"))
(def ^:private slot-key (str mode-prefix "slot"))

(def slots
  "The slot numbers of this mode's wizards, in the order they were made."
  (let [v (try (js->clj (js/JSON.parse (or (js/localStorage.getItem slots-key) "[0]")))
               (catch :default _ [0]))]
    (if (and (vector? v) (seq v)) v [0])))

(def active-slot
  "The slot of the wizard being played. Read once when the page loads."
  (let [n (js/parseInt (or (js/localStorage.getItem slot-key) "0") 10)]
    (if (some #{n} slots) n (first slots))))

(defn key-for
  "The localStorage key for `k` of the wizard in `slot`."
  [slot k]
  (if (zero? slot) (str mode-prefix k) (str mode-prefix "w" slot "/" k)))

(defn save-key
  "The localStorage key for `k` of the wizard being played, in the current mode."
  [k]
  (key-for active-slot k))

(defn wizards
  "This mode's wizards as {:slot :name :element-id}, from localStorage."
  []
  (for [slot slots]
    {:slot       slot
     :name       (js/localStorage.getItem (key-for slot "name"))
     :element-id (js/localStorage.getItem (key-for slot "element"))}))

(defn switch-wizard!
  "Starts playing the wizard in `slot`."
  [slot]
  (js/localStorage.setItem slot-key (str slot))
  (.reload js/location))

(defn new-wizard!
  "Makes a new wizard that starts from scratch, and plays it."
  []
  (when (< (count slots) max-wizards)
    (let [slot (inc (apply max slots))]
      (js/localStorage.setItem slots-key (js/JSON.stringify (clj->js (conj slots slot))))
      (switch-wizard! slot))))
