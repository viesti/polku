(ns witch-maker.pets
  "Pets that keep the wizard company, and the power each one brings.")

;; :card-name has soft hyphens (\u00AD) so long names break inside the card.
;; :size is the pet's height as a share of the wizard's, :overlap how far it stands
;; behind the wizard (small pets default to 0.34 and none).
;; Each pet's :power costs 10 energy; a :shield power also blocks the next attack.
(def pets
  [{:id "dragon"  :name "Taskulohikäärme" :card-name "Tasku\u00ADlohi\u00ADkäärme" :icon "🐉" :color "#f87171"
    :power {:icon "🔥" :name "Tulenhenkäys"}}
   {:id "frog"    :name "Sammakko"        :icon "🐸" :color "#86efac"
    :power {:icon "👅" :name "Kielisieppaus"}}
   {:id "owl"     :name "Pöllö"           :icon "🦉" :color "#d6a76c"
    :power {:icon "🪶" :name "Hiljainen syöksy"}}
   {:id "spider"  :name "Hämähäkki"       :card-name "Hämä\u00ADhäkki" :icon "🕷️" :color "#c4b5fd"
    :power {:icon "🕸️" :name "Seittiansa"}}
   {:id "mouse"   :name "Hiiri"           :icon "🐭" :color "#e5e7eb"
    :power {:icon "🦷" :name "Näykkäisy"}}
   {:id "cat"     :name "Kissa"           :icon "🐈‍⬛" :color "#fcd34d"
    :power {:icon "🐾" :name "Kynsiraapaisu"}}
   {:id "bat"     :name "Lepakko"         :icon "🦇" :color "#a78bfa"
    :power {:icon "🔊" :name "Kaikuhuuto"}}
   {:id "snake"   :name "Käärme"          :icon "🐍" :color "#4ade80"
    :power {:icon "🧪" :name "Myrkkypurema"}}
   {:id "unicorn" :name "Yksisarvinen"    :card-name "Yksi\u00ADsarvinen" :icon "🦄" :color "#f9a8d4"
    ;; nearly the wizard's size: the head reaches about the wizard's shoulders
    :size 0.72 :overlap "2.5rem"
    :power {:icon "🌈" :name "Sarven valo" :shield true}}])

(def pet-power-strength {:cost 0 :damage 25 :xp 0}) ; pet powers are free

(defn pet-by-id [id]
  (some #(when (= id (:id %)) %) pets))

(defn pet-power
  "The power `pet` brings, ready for the powers list and the fight, or nil."
  [pet]
  (when pet
    (merge (:power pet) pet-power-strength {:pet pet})))
