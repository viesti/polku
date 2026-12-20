(ns witch-maker.adventure
  "Try your wizard: walk a forest path and fight the enemies met on it."
  (:require [witch-maker.difficulty :as difficulty]
            [uix.core :as uix :refer [$ defui use-state use-effect use-memo]]
            [witch-maker.elements :refer [accent wizard-colors element-powers unlocked? next-unlock max-energy-for]]
            [witch-maker.audio :as audio]
            [witch-maker.forest :refer [forest enemies]]
            [witch-maker.items :as items :refer [coins-per-win]]
            [witch-maker.pet-art :refer [pet-figure]]
            [witch-maker.pets :refer [pet-power]]
            [witch-maker.spells :refer [spell spell-kind]]
            [witch-maker.temple :refer [temple-hall opponent-for]]
            [witch-maker.villagers :as villagers]
            [witch-maker.ui :refer [gold-button pet-companion sound-toggle]]
            [witch-maker.wizard :refer [wizard]]))

;; The fight updates ten times a second. These drawings are redrawn only when
;; their own props change, so the forest and the figures do not slow it down.
(def ^:private forest*       (uix/memo forest))
(def ^:private temple-hall*  (uix/memo temple-hall))
(def ^:private wizard*       (uix/memo wizard))
(def ^:private pet-companion* (uix/memo pet-companion))
(def ^:private memo-view (memoize uix/memo))
(def ^:private villager* (uix/memo villagers/villager))

(defn max-energy
  "The wizard's maximum energy in this fight; it grows with experience."
  [state]
  (or (:max-energy state) 100))
(def tired-energy 50)   ; energy given back when the wizard wears out
(def tired-factor 2)    ; worn out, powers cost this many times more
(def reward 20)
(def reply-ms 800)      ; how long the enemy waits before striking back
(def tick-ms 100)
(def best-key (difficulty/save-key "best"))  ; most enemies beaten in one adventure

(defn- walk-time [] (+ 3000 (rand-int 2500)))

(defn- ally-state
  "The companion wizard's own energy, experience and gear."
  [{:keys [xp gear name powers]}]
  {:name       name
   :powers     powers
   :xp         (or xp 0)
   :energy     (max-energy-for xp)
   :max-energy (max-energy-for xp)
   :armor      (:armor gear 0)
   :bonus      (:bonus gear 0)
   :tired?     false})

(defn initial-state
  "`gear` is {:armor n :bonus n} from the items the wizard owns. `mode` is
  :forest for the adventure or :temple for training duels. `ally` is the invited
  companion as {:xp :gear :name}, or nil."
  [xp gear mode & [ally]]
  {:phase     :walking
   :ally      (when ally (ally-state ally))
   :mode      (or mode :forest)
   :armor     (:armor gear 0)  ; taken off every enemy hit
   :bonus     (:bonus gear 0)  ; added to every attacking power
   :xp        (or xp 0)  ; experience points of the wizard's element
   :energy     (max-energy-for xp)
   :max-energy (max-energy-for xp)
   :walk-left 2500
   :enemy     nil
   :shield    nil
   :tired?    false
   :defeated  0
   :n         0          ; counter that keys the animations
   :log       (if (= mode :temple)
                "Velho astuu temppelin harjoitusareenalle…"
                "Velho lähtee kulkemaan metsäpolkua…")})

(defn- next-n [state] (update state :n inc))

(defn- wizard-damage
  "What a power's `damage` does with the wizard's weapons; less in hard mode."
  [state damage]
  (js/Math.round (* difficulty/wizard-factor (+ (or damage 0) (:bonus state 0)))))

(defn- enemy-damage
  "What an enemy blow of `damage` does through the wizard's armour; more in hard mode."
  [state damage]
  (max 1 (- (js/Math.round (* difficulty/enemy-factor damage)) (:armor state 0))))

(defn eat
  "The wizard eats or drinks an item from the inventory for energy."
  [{:keys [energy tired?] :as state} {:keys [name] :as item}]
  (let [after   (min (max-energy state) (+ energy (:energy item)))
        rested? (and tired? (>= after (max-energy state)))]
    (assoc state
           :energy after
           :tired? (and tired? (not rested?))
           :log (str name ": +" (- after energy) " energiaa." (when rested? " Uupumus haihtui!")))))

(defn power-cost
  "What `power` costs now: more when the wizard is worn out."
  [{:keys [tired?]} power]
  (cond-> (:cost power) tired? (* tired-factor)))

(defn- check-energy
  "When the energy no longer pays for any of `powers`, the wizard wears out, or,
  already worn out, the adventure ends."
  [{:keys [energy tired? log xp] :as state} powers]
  (let [cheapest (->> powers
                      (filter #(unlocked? % xp))
                      (map #(power-cost state %))
                      ;; free pet powers do not keep the wizard going
                      (filter pos?)
                      (apply min ##Inf))]
    (cond
      (>= energy cheapest) state
      tired?               (assoc state :phase :over :log "Energia loppui – seikkailu päättyi.")
      :else                (assoc state
                                  :tired? true
                                  :energy tired-energy
                                  :log (str log " Velho uupui! Energiaa on taas "
                                            tired-energy ", mutta voimat maksavat kaksinkertaisesti.")))))

(def duo-factor 1.3) ; enemies' strength when a companion fights along

(def captive-chance 0.1) ; how often a caged villager waits on the forest path
(def captive-reward 30)  ; coins the freed villager gives each wizard

(defn- spawn [{:keys [mode defeated] :as state}]
  (if (and (not= mode :temple) (< (rand) captive-chance))
    ;; a villager caught in a cage, calling for help
    (let [s (next-n state)]
      (assoc s
             :freed nil
             :phase :rescue
             :captive {:id (:n s) :look (rand-nth (keys villagers/looks))}
             :log "Polun varrella on häkki, jossa on vangittu kyläläinen! Vapauta hänet."))
  (let [temple? (= mode :temple)
        e (if temple? (opponent-for defeated) (rand-nth enemies))
        ;; two wizards have twice the energy, so enemies grow stronger to match
        e (if (:ally state)
            (-> e
                (update :hp #(js/Math.round (* % duo-factor)))
                (update :damage #(js/Math.round (* % duo-factor)))
                (assoc :boost duo-factor))
            e)
        s (next-n state)]
    (assoc s
           :wizard-hit nil
           :blocked nil
           :freed nil
           :foe-blocked nil
           :enemy-hit nil
           :phase :fighting
           :enemy (assoc e :hp-left (:hp e) :spawn-id (:n s))
           :log (str (if temple? "Areenalle astuu " "Polulle hyppää ") (:name e) "! Valitse voima.")))))

(defn free-captive
  "The wizards open the cage; the villager thanks them with coins."
  [{:keys [captive ally] :as state}]
  (if (= :rescue (:phase state))
    (assoc state
           :phase :walking
           :captive nil
           :freed (assoc captive :id (:id captive))
           :walk-left (walk-time)
           :log (str "Kyläläinen pääsi vapaaksi ja kiittää: +" captive-reward " kolikkoa"
                     (when ally " kummallekin") "!"))
    state))

(def foe-rest 15) ; energy a training wizard gathers when it cannot afford any power

(defn- foe-cost [foe power] (cond-> (:cost power) (:tired? foe) (* tired-factor)))

(defn- foe-spend
  "A training wizard spends energy; running out the first time wears it out."
  [{:keys [hp-left tired?] :as foe} amount]
  (let [left (- hp-left amount)]
    (if (and (<= left 0) (not tired?))
      (assoc foe :hp-left tired-energy :tired? true :just-tired? true)
      (assoc foe :hp-left (max 0 left)))))

(defn- choose-power
  "The training wizard's pick: heal when low, otherwise one of its two
  strongest powers it can afford; nil when it can afford none."
  [{:keys [powers hp-left] :as foe}]
  (let [affordable (filter #(<= (foe-cost foe %) hp-left) powers)
        heal       (first (filter :heal affordable))]
    (cond
      (empty? affordable)            nil
      (and heal (< hp-left 60))      heal
      :else (let [strongest (take 2 (sort-by #(- (or (:damage %) 0)) (remove :heal affordable)))]
              (if (seq strongest) (rand-nth (vec strongest)) heal)))))

(defn- foe-turn
  "A training wizard's turn: it casts one of its powers at the wizard."
  [{:keys [enemy shield energy] :as state} powers]
  (let [s     (-> state next-n (update :enemy dissoc :attack-in :just-tired?))
        n     (:n s)
        foe   (assoc (:enemy s) :attack-id n)
        power (choose-power foe)]
    (cond
      (nil? power)
      (assoc s :enemy (-> foe (update :hp-left #(min (:hp foe) (+ % foe-rest))) (assoc :cast-kind :rest))
               :log (str (:name enemy) " kerää voimia. +" foe-rest " energiaa."))

      (:heal power)
      (let [foe (foe-spend foe (foe-cost foe power))
            foe (update foe :hp-left #(min (:hp foe) (+ % (:heal power))))]
        (assoc s :enemy (assoc foe :cast-kind :heal)
                 :log (str (:name enemy) " käyttää voiman " (:name power) " ja paranee.")))

      :else
      (let [foe (-> (foe-spend foe (foe-cost foe power))
                    (assoc :cast-kind :attack)
                    (cond-> (:shield power) (assoc :shield (:name power))))
            hit (enemy-damage state (* (:damage power) (:boost enemy 1)))
            tired-note (when (:just-tired? foe) (str " " (:name enemy) " uupui!"))]
        (if shield
          (assoc s :enemy foe :shield nil :blocked {:id n}
                   :log (str (:name enemy) " käyttää voiman " (:name power) ", mutta " shield " torjui sen!" tired-note))
          (-> s
              (assoc :enemy foe
                     :energy (max 0 (- energy hit))
                     :wizard-hit {:id n :amount hit}
                     :log (str (:name enemy) " käyttää voiman " (:name power) "! −" hit " energiaa." tired-note))
              (check-energy powers)))))))

(defn- enemy-attacks
  "The enemy strikes back after the wizard's turn."
  [{:keys [enemy shield energy] :as state} powers]
  (if (:wizard? enemy)
    (foe-turn state powers)
  (let [s (-> state next-n (update :enemy dissoc :attack-in))
        n (:n s)
        s (assoc-in s [:enemy :attack-id] n)
        hit (enemy-damage state (:damage enemy))]
    (if shield
      (assoc s :shield nil :blocked {:id n} :log (str shield " torjui " (:genitive enemy) " hyökkäyksen!"))
      (-> s
          (assoc :energy (max 0 (- energy hit))
                 :wizard-hit {:id n :amount hit}
                 :log (str (:name enemy) " hyökkää! −" hit " energiaa."
                           (when (pos? (:armor state 0)) " Panssari vaimensi iskua.")))
          (check-energy powers))))))

;; --- Two wizards -------------------------------------------------------------------
;; The companion's energy and gear live under :ally. To let it act, its keys are
;; swapped to the top of the state, the usual rules run, and they are swapped back.

;; :shield is each wizard's own: it blocks only blows aimed at that wizard
(def ^:private wizard-keys [:energy :max-energy :tired? :xp :armor :bonus :out? :name :powers :shield])

(defn- swap-ally [state]
  (let [me (select-keys state wizard-keys)]
    (-> (apply dissoc state wizard-keys)
        (merge (:ally state))
        (assoc :ally me))))

(defn- settle
  "After a wizard at the top of the state acted or was hit: when it ran out of
  energy but the other wizard can still go on, it rests and the fight goes on."
  [before after]
  (let [other (:ally after)]
    (if (and (= :over (:phase after)) other (not (:out? other)))
      (assoc after
             :phase (if (:enemy after) :fighting (:phase before))
             :out? true
             :energy 0
             :log (str (or (not-empty (:name after)) "Velho") " jää lepäämään – "
                       (or (not-empty (:name other)) "kaveri") " jatkaa!"))
      after)))

(defn- share-xp
  "When an enemy fell, the wizard who did not strike gets the experience too."
  [before after]
  (if (and (:ally after) (> (:defeated after) (:defeated before)))
    (let [gain (get-in after [:fallen :xp] 0)]
      (update after :ally (fn [a] (let [xp (+ (:xp a) gain)]
                                    (assoc a :xp xp :max-energy (max (:max-energy a) (max-energy-for xp)))))))
    after))

(defn- whose-turn
  "Whose turn it is, given who should go: a resting wizard is skipped."
  [s wanted]
  (cond (nil? (:ally s))   :main
        (= wanted :ally)   (if (:out? (:ally s)) :main :ally)
        :else              (if (:out? s) (if (:out? (:ally s)) :main :ally) :main)))

(defn as-ally
  "Runs `f` with the companion as the wizard who acts."
  [state f]
  (let [s (swap-ally state)]
    (swap-ally (settle s (f s)))))

(defn enemy-turn?
  "True while the enemy is about to strike back."
  [state]
  (some? (get-in state [:enemy :attack-in])))

(defn tick [{:keys [phase] :as state} dt powers]
  (case phase
    :walking  (let [left (- (:walk-left state) dt)]
                (if (pos? left) (assoc state :walk-left left) (spawn state)))
    :fighting (if (enemy-turn? state)
                (let [s (update-in state [:enemy :attack-in] - dt)]
                  (if (pos? (get-in s [:enemy :attack-in]))
                    s
                    (let [ally     (:ally s)
                          ;; every four blows give each wizard two, in a random order;
                          ;; a wizard who rests is skipped
                          bag      (or (seq (:target-bag s)) (shuffle [:main :main :ally :ally]))
                          s        (assoc s :target-bag (vec (rest bag)))
                          at-ally? (and ally (not (:out? ally))
                                        (or (:out? s) (= :ally (first bag))))]
                      (if at-ally?
                        (-> (as-ally s #(enemy-attacks % (:powers ally))) (assoc :hit-who :ally)
                            (as-> g (assoc g :turn (whose-turn g (:turn g)))))
                        (-> (settle s (enemy-attacks s powers)) (assoc :hit-who :main)
                            (as-> g (assoc g :turn (whose-turn g (:turn g)))))))))
                state)
    state))

(defn- cast-power* [{:keys [phase energy enemy tired?] :as state} {:keys [name icon damage shield] :as power} powers]
  (let [cost (power-cost state power)]
  (cond
    (or (not= phase :fighting) (enemy-turn? state)) state
    (< energy cost)        (assoc state :log (str "Energia ei riitä voimaan " name "."))

    ;; a healing power gives back more energy than it costs and leaves the enemy be
    (:heal power)
    (let [s      (next-n state)
          n      (:n s)
          after  (min (max-energy state) (+ (- energy cost) (:heal power)))]
      (assoc s
             :energy after
             :cast {:id n :icon icon :name name :pet? (some? (:pet power))}
             :enemy (assoc enemy :attack-in reply-ms)
             :log (str name " paransi velhoa: +" (- after energy) " energiaa.")))

    ;; a training wizard's shield turns the power aside
    (and (:wizard? enemy) (:shield enemy))
    (let [s (next-n state)
          n (:n s)]
      (-> (assoc s
                 :energy (- energy cost)
                 :cast {:id n :icon icon :name name :pet? (some? (:pet power))}
                 :foe-blocked {:id n}
                 :enemy (assoc enemy :shield nil :attack-in reply-ms)
                 :log (str (:name enemy) " torjui voiman " name " suojallaan " (:shield enemy) "!"))
          (cond-> shield (assoc :shield name))
          (check-energy powers)))

    ;; a training wizard running out of energy the first time wears out
    (and (:wizard? enemy) (not (:tired? enemy))
         (<= (- (:hp-left enemy) (wizard-damage state damage)) 0))
    (let [s (next-n state)
          n (:n s)
          damage (wizard-damage state damage)]
      (-> (assoc s
                 :energy (- energy cost)
                 :cast {:id n :icon icon :name name :pet? (some? (:pet power))}
                 :enemy-hit {:id n :amount damage}
                 :enemy (assoc enemy :hp-left tired-energy :tired? true :attack-in reply-ms)
                 :log (str name "! " (:name enemy) " uupui! Sen energia palasi " tired-energy
                           ":een, mutta sen voimat maksavat nyt kaksinkertaisesti."))
          (cond-> shield (assoc :shield name))
          (check-energy powers)))

    :else
    (let [s       (next-n state)
          n       (:n s)
          damage  (wizard-damage state damage)
          hp-left (- (:hp-left enemy) damage)
          s       (cond-> (assoc s
                                 :energy (- energy cost)
                                 :cast {:id n :icon icon :name name :pet? (some? (:pet power))}
                                 :enemy-hit {:id n :amount damage})
                    shield (assoc :shield name))]
      (if (<= hp-left 0)
        (let [xp       (+ (:xp s) (:xp enemy))
              grown    (- (max-energy-for xp) (max-energy s))
              top      (+ (max-energy s) grown)
              energy   (min top (+ (:energy s) reward grown))
              rested?  (and tired? (>= energy top))
              opened   (filter #(and (unlocked? % xp) (not (unlocked? % (:xp s)))) powers)]
          (-> (assoc s
                     :phase :walking
                     :enemy nil
                     :fallen (assoc enemy :fall-id n)
                     :energy energy
                     :max-energy top
                     :xp xp
                     :tired? (and tired? (not rested?))
                     :defeated (inc (:defeated s))
                     :walk-left (walk-time)
                     :log (str name " kaatoi " (:genitive enemy) "! +" reward " energiaa, +"
                               (:xp enemy) " kokemusta"
                               (cond (= :temple (:mode s)) "."
                                     (:ally s) (str ", +" (/ coins-per-win 2) " kolikkoa kummallekin.")
                                     :else     (str ", +" coins-per-win " kolikkoa."))
                               (when rested? " Uupumus haihtui!")))
              (cond-> (seq opened) (assoc :opened {:id n :powers opened})
                      (pos? grown) (assoc :energy-up {:id n :amount grown}))
              (check-energy powers)))
        (-> (assoc s
                   :enemy (assoc enemy :hp-left hp-left :attack-in reply-ms)
                   :log (str name "! " (:name enemy) " menetti " damage (if (:wizard? enemy) " energiaa." " voimaa.")
                             (when shield " Suoja on päällä.")))
            (check-energy powers)))))))

(defn cast-power
  "The wizard being played uses `power`."
  [state power powers]
  (if (:out? state)
    state
    (let [after (settle state (cast-power* state power powers))]
      (if (= (:n after) (:n state))
        after
        (-> (share-xp state (assoc-in after [:cast :who] :main))
            (as-> g (assoc g :turn (whose-turn g :ally))))))))

(defn cast-ally-power
  "The companion uses `power`."
  [state power]
  (let [ally (:ally state)]
    (if (or (nil? ally) (:out? ally))
      state
      (let [after (-> (as-ally state #(cast-power* % power (:powers ally)))
                      (assoc-in [:cast :who] :ally))
            ;; share-xp works on the top-level wizard as the one who did not strike
            gain  (when (> (:defeated after) (:defeated state)) (get-in after [:fallen :xp] 0))]
        (cond-> after
          gain (as-> g (let [xp (+ (:xp g) gain)]
                         (assoc g :xp xp :max-energy (max (:max-energy g) (max-energy-for xp)))))
          (not= (:n after) (:n state)) (as-> g (assoc g :turn (whose-turn g :main))))))))

;; --- View ----------------------------------------------------------------------

(defui energy-bar
  "`flash` is {:id :delay}: the bar flashes red once, after `delay`, for each new id."
  [{:keys [energy top color flash]}]
  ($ :div {:class "flex flex-col items-center gap-1"}
     ($ :div {:class "relative h-5 w-72 overflow-hidden rounded-full border-2 border-amber-500/70 bg-slate-950/80"}
        ($ :div {:class "h-full rounded-full transition-all duration-300"
                 :style {:width      (str (* 100 (/ energy top)) "%")
                         :background (str "linear-gradient(90deg, " color ", #fde68a)")
                         :boxShadow  (str "0 0 10px " color)}})
        (when flash
          ($ :div {:key   (str "flash" (:id flash))
                   :class "absolute inset-0 bg-red-500"
                   :style {:animation (str "bar-flash 0.6s ease-out " (:delay flash) " both")}})))
     ($ :span {:class "text-sm tracking-wide text-amber-100"} (str "Energia " energy " / " top))))

(defui float-number [{:keys [amount text class delay]}]
  ($ :span {:class (str "absolute -top-6 left-1/2 whitespace-nowrap font-display font-bold " (or class "text-2xl"))
            :style {:animation (str "float-up " (if text 1.3 0.9) "s ease-out " (or delay "0s") " both")}}
     (or text (str "−" amount))))

(defui enemy-view [{:keys [enemy enemy-hit foe-blocked at-ally?]}]
  (let [{:keys [view height hp hp-left name attack-id attack width wizard? tired? shield]} enemy
        {:keys [move dur color]} attack]
    ($ :div {:class "absolute bottom-[20%] right-[18%] flex flex-col items-center"
             :style {:animation "enemy-enter 0.8s ease-out"}}
       ($ :span {:class "font-display text-lg font-bold text-red-200"} name)
       (if wizard?
         ;; a training wizard has energy like the player's wizard
         ($ :div {:class "mb-2 flex flex-col items-center gap-0.5"}
            ($ :div {:class "h-3 w-36 overflow-hidden rounded-full border border-amber-500/70 bg-slate-950/80"}
               ($ :div {:class "h-full rounded-full transition-all duration-300"
                        :style {:width (str (max 0 (* 100 (/ hp-left hp))) "%")
                                :background (str "linear-gradient(90deg, " (if tired? "#94a3b8" color) ", #fde68a)")}}))
            ($ :span {:class "text-xs text-amber-100"} (str "Energia " hp-left " / " hp))
            (when tired?
              ($ :span {:class "rounded-full border border-red-300/60 bg-red-950/70 px-2 text-xs font-bold text-red-200"}
                 "😮‍💨 Uupunut")))
         ($ :div {:class "mb-2 h-2.5 w-28 overflow-hidden rounded-full border border-red-300/60 bg-slate-950/80"}
            ($ :div {:class "h-full bg-red-500 transition-all duration-300"
                     :style {:width (str (max 0 (* 100 (/ hp-left hp))) "%")}})))
       ;; melee enemies go over to the wizard, strike and come back; the wizard
       ;; stands at 12% from the left and is about 150px wide, the enemy at 18% from the right
       ($ :div {:key   (str "lunge" attack-id)
                :class "relative"
                :style (when attack-id
                         (clj->js
                          (if move
                            {"--reach"  (str "calc(" (if at-ally? "-51vw" "-70vw") " + " (+ 150 width) "px)")
                             :animation (str "attack-" move " " dur "s ease-in-out")}
                            {:animation "cast-back 0.6s ease-in-out"})))}
          ($ :div {:key (str "shake" (:id enemy-hit)) :class height
                   :style (when enemy-hit {:animation "shake 0.4s ease-in-out"})}
             ($ (memo-view view) (:view-props enemy)))
          ;; a training wizard's shield, and the power it turned aside
          (when shield
            ($ :div {:class "pointer-events-none absolute -inset-3 rounded-full border-4"
                     :title shield
                     :style {:borderColor color :boxShadow (str "0 0 24px " color ", inset 0 0 24px " color) :opacity 0.7}}))
          (when foe-blocked
            ($ float-number {:key (str "fblock" (:id foe-blocked)) :text "Torjuttu!"
                             :class "text-3xl text-sky-200 drop-shadow-[0_0_8px_#0ea5e9]"}))
          (when enemy-hit
            ($ float-number {:key (str "dmg" (:id enemy-hit)) :amount (:amount enemy-hit) :class "text-amber-200"}))))))

(defui dark-bolt
  "An enemy spell flying at the wizard: the shadow ghost's purple darkness, or
  a training wizard's spell in the `color` of its element."
  [{:keys [color to] :or {color "#a855f7" to "20%"}}]
  ($ :div {:class "pointer-events-none absolute z-20"
           :style #js {:bottom    "calc(20% + 90px)"
                       "--from"   "76%"
                       "--to"     to
                       :animation "bolt-fly 0.6s ease-in forwards"}}
     ($ :div {:class "absolute left-1/2 top-1/2 h-3 w-28 -translate-y-1/2 rounded-full"
              :style {:background (str "linear-gradient(90deg, " color ", transparent)") :filter "blur(3px)"}})
     ($ :div {:class "relative h-10 w-10 rounded-full"
              :style {:background (str "radial-gradient(circle at 40% 40%, #ffffff, " color " 45%, #0f0a1e)")
                      :boxShadow  (str "0 0 26px 10px " color)}})))

(defn- attack-delay
  "When the enemy's blow lands, as a CSS time, so the wizard flinches only then."
  [enemy]
  (str (get-in enemy [:attack :hit-at] 0) "s"))

(defui adventure
  "`xp` is the element's experience points at the start; `on-xp` is called with the new total.
  `inventory` holds the coins and items; `set-inventory!` takes an update function."
  [{:keys [element wizard-name pet xp on-xp on-back inventory set-inventory! mode ally on-ally-xp set-ally-inventory!]}]
  (let [armor (items/armor inventory)
        bonus (items/power-bonus inventory)
        gear  {:armor armor :bonus bonus}
        temple? (= mode :temple)
        ;; whether a companion fights along; effects that pay rewards depend on
        ;; this and not on the companion itself, whose coins change with them
        duo? (some? ally)
        ;; the invited companion: its powers, and its gear, which does not wear
        ally-powers (use-memo #(when ally
                                 (cond-> (element-powers (:element ally))
                                   (:pet ally) (conj (pet-power (:pet ally)))))
                              [ally])
        ally-input (fn [xp]
                     (when ally
                       {:xp     xp
                        :name   (or (not-empty (:name ally)) "Kaveri")
                        :powers ally-powers
                        :gear   {:armor (items/armor (:inventory ally)) :bonus (items/power-bonus (:inventory ally))}}))
        start  (fn [xp ally-xp]
                 (assoc (initial-state xp gear mode (ally-input ally-xp))
                        :name (or (not-empty wizard-name) "Velho")))
        [game set-game!] (use-state #(start xp (:xp ally)))
        [best set-best!] (use-state #(js/parseInt (or (js/localStorage.getItem best-key) "0") 10))
        [record set-record!] (use-state nil)  ; set when this adventure beats the record
        {:keys [phase energy enemy shield tired? defeated log cast enemy-hit wizard-hit blocked fallen opened energy-up turn]} game
        ally-turn? (= :ally turn)
        heavy-hit? (get-in enemy [:attack :quake])
        game-xp (:xp game)
        next-xp (next-unlock element game-xp)
        color   (accent element)
        powers  (use-memo #(cond-> (element-powers element) pet (conj (pet-power pet))) [element pet])
        ;; in the temple the wizard waits on the spot for the next opponent
        walking? (and (= phase :walking) (not temple?))]
    (use-effect
     (fn []
       (let [id (js/setInterval #(set-game! (fn [g] (tick g tick-ms powers))) tick-ms)]
         #(js/clearInterval id)))
     [powers])
    (use-effect
     (fn [] (when (not= game-xp xp) (on-xp game-xp)))
     [game-xp xp on-xp])
    (let [ally-xp (get-in game [:ally :xp])]
      (use-effect
       (fn [] (when (and ally-xp on-ally-xp) (on-ally-xp ally-xp)))
       [ally-xp on-ally-xp]))
    ;; the most enemies beaten in one adventure, kept in localStorage
    (use-effect
     (fn []
       (when (and (not temple?) (> defeated best))
         (js/localStorage.setItem best-key (str defeated))
         (set-best! defeated)
         (set-record! defeated)))
     [defeated best temple?])
    ;; every enemy beaten drops coins
    (use-effect
     (fn []
       (when (and (pos? defeated) (not temple?))
         ;; two wizards share the coins
         (if (and duo? set-ally-inventory!)
           (do (set-inventory! #(update % :coins + (/ coins-per-win 2)))
               (set-ally-inventory! #(update % :coins + (/ coins-per-win 2))))
           (set-inventory! #(update % :coins + coins-per-win)))))
     [defeated set-inventory! temple? duo? set-ally-inventory!])
    ;; a freed villager gives each wizard a reward
    (let [freed-id (:id (:freed game))]
      (use-effect
       (fn []
         (when freed-id
           (audio/play! :unlock)
           (set-inventory! #(update % :coins + captive-reward))
           (when (and duo? set-ally-inventory!)
             (set-ally-inventory! #(update % :coins + captive-reward)))))
       [freed-id set-inventory! duo? set-ally-inventory!]))
    ;; armour wears with each hit taken, weapons with each attacking power
    (let [hit-id  (:id wizard-hit)
          hit-id  (when (= :main (:hit-who game)) hit-id)
          cast-id (when (= :main (:who cast)) (:id cast))
          heal?   (= :heal (spell-kind (:name cast)))]
      (use-effect
       (fn [] (when (and hit-id (not temple?)) (set-inventory! #(items/wear % :armor))))
       [hit-id set-inventory! temple?])
      (use-effect
       (fn [] (when (and cast-id (not heal?) (not temple?)) (set-inventory! #(items/wear % :weapon))))
       [cast-id heal? set-inventory! temple?]))
    ;; gear that wears out or breaks counts for less straight away
    (use-effect
     (fn [] (set-game! #(assoc % :armor armor :bonus bonus)))
     [armor bonus])

    ;; music and sound effects follow what happens in the game
    (use-effect
     (fn []
       (audio/set-mode! :forest)
       #(audio/set-mode! :calm))
     [])
    (let [cast-id    (:id cast)
          pet-cast?  (:pet? cast)
          element-id (:id element)
          spawn-id   (:spawn-id enemy)
          attack-id  (:attack-id enemy)
          hit?       (and attack-id (= attack-id (:id wizard-hit)))
          hit-at     (get-in enemy [:attack :hit-at] 0)
          fall-id    (:fall-id fallen)
          opened-id  (:id opened)
          over?      (= phase :over)]
      (use-effect
       (fn [] (when cast-id (audio/play! (if pet-cast? :pet-power :power) element-id)))
       [cast-id pet-cast? element-id])
      (use-effect
       (fn [] (when spawn-id (audio/play! :enemy-appears)))
       [spawn-id])
      (use-effect
       (fn []
         (when attack-id
           (let [t (js/setTimeout #(audio/play! (if hit? :enemy-attack :blocked)) (* 1000 hit-at))]
             #(js/clearTimeout t))))
       [attack-id hit? hit-at])
      (use-effect
       (fn [] (when fall-id (audio/play! :enemy-falls)))
       [fall-id])
      (use-effect
       (fn []
         (when opened-id
           (let [t (js/setTimeout #(audio/play! :unlock) 500)]
             #(js/clearTimeout t))))
       [opened-id])
      (use-effect
       (fn [] (when tired? (audio/play! :tired)))
       [tired?])
      (use-effect
       (fn [] (when over? (audio/play! :over)))
       [over?]))
    ($ :main {:class "fixed inset-0 overflow-hidden font-fell text-white"}
       ;; an earthquake shakes the whole forest, and so does the golem's fist
       (let [quake? (= :quake (spell-kind (:name cast)))
             slam?  (and (:attack-id enemy) (get-in enemy [:attack :quake]))]
         ($ :div {:key   (str "ground" (when quake? (:id cast)) "-" (when slam? (:attack-id enemy)))
                  :class "absolute inset-0"
                  :style (cond
                           quake? {:animation "scene-shake 0.6s ease-in-out 2"}
                           slam?  {:animation (str "scene-shake 0.4s ease-in-out " (attack-delay enemy))})}
            (if temple?
              ($ temple-hall*)
              ($ forest* {:walking? walking?}))))

       ;; top bar
       ($ :header {:class "absolute inset-x-0 top-0 z-10 flex items-start justify-between p-3"}
          ($ :div {:class "flex items-start gap-2"}
             ($ sound-toggle)
             ($ gold-button {:on-click on-back :class "text-lg"} "← Palaa"))
          ($ :div {:class "flex items-start gap-2 rounded-xl bg-slate-950/60 px-3 py-2"}
           ($ :div {:class (str "flex flex-col items-center gap-1 rounded-lg px-2 py-1 transition "
                                (when (and (:ally game) (not ally-turn?)) "bg-amber-400/10 ring-2 ring-amber-300/80"))}
             ($ :span {:class "font-display text-xl font-bold tracking-wider" :style {:color color}}
                (or (not-empty wizard-name) "Nimetön velho") " " (:icon element))
             ($ energy-bar {:energy energy :top (max-energy game) :color (if (or tired? (:out? game)) "#94a3b8" color)
                            :flash  (when (and wizard-hit (= :main (:hit-who game))) {:id (:id wizard-hit) :delay (attack-delay enemy)})})
             (when (:out? game)
               ($ :span {:class "rounded-full border border-slate-300/60 bg-slate-800/80 px-3 text-sm font-bold text-slate-200"} "💤 Lepää"))
             (when tired?
               ($ :span {:class "rounded-full border border-red-300/60 bg-red-950/70 px-3 text-sm font-bold tracking-wide text-red-200"
                         :title "Uupumus haihtuu, kun energia nousee taas täyteen"}
                  "😮‍💨 Uupunut – voimat maksavat 2×")))
           ;; the companion's name and energy beside the wizard's
           (when-let [a (:ally game)]
             (let [acolor (accent (:element ally))]
               ($ :div {:class (str "flex flex-col items-center gap-1 rounded-lg px-2 py-1 transition "
                                    (when ally-turn? "bg-amber-400/10 ring-2 ring-amber-300/80"))}
                  ($ :span {:class "font-display text-xl font-bold tracking-wider" :style {:color acolor}}
                     (:name a) " " (:icon (:element ally)))
                  ($ energy-bar {:energy (:energy a) :top (:max-energy a)
                                 :color  (if (or (:tired? a) (:out? a)) "#94a3b8" acolor)
                                 :flash  (when (and wizard-hit (= :ally (:hit-who game))) {:id (:id wizard-hit) :delay (attack-delay enemy)})})
                  (cond
                    (:out? a)   ($ :span {:class "rounded-full border border-slate-300/60 bg-slate-800/80 px-3 text-sm font-bold text-slate-200"} "💤 Lepää")
                    (:tired? a) ($ :span {:class "rounded-full border border-red-300/60 bg-red-950/70 px-3 text-sm font-bold tracking-wide text-red-200"} "😮‍💨 Uupunut – voimat maksavat 2×"))))))
          ($ :div {:class "flex flex-col items-end gap-2"}
             ($ :div {:class "flex flex-col items-end rounded-xl bg-slate-950/60 px-4 py-2 font-display text-lg text-amber-200"}
                ($ :span (str "Voitettu: " defeated))
                ($ :span {:class (str "flex items-center gap-2 text-base " (when temple? "hidden"))}
                   (when record
                     ($ :span {:key   (str "new" record)
                               :class "font-fell text-sm italic text-yellow-300"
                               :style {:animation "unlock-pop 2.5s ease-out forwards"}}
                        "Uusi ennätys!"))
                   ($ :span {:key   (str "best" best)
                             :class "inline-block"
                             :style (when record {:animation "record-flash 1.2s ease-out"})}
                      (str "Paras: " best)))
                ($ :span {:class "text-base"} (str "Kokemus: " game-xp (when next-xp (str " / " next-xp))))
                ($ :span {:class "font-fell text-sm italic text-amber-100/70"}
                   (if next-xp "seuraavaan voimaan" "kaikki voimat avattu")))
             ;; food and drink bought in the village, eaten for energy
             ;; on the companion's turn, its own food from its own items
             (let [a        (when ally-turn? (:ally game))
                   inv      (if a (:inventory ally) inventory)
                   who      (when (:ally game) (if a (:name a) (or (not-empty wizard-name) "Velho")))
                   full?    (if a (>= (:energy a) (:max-energy a)) (>= energy (max-energy game)))
                   resting? (if a (:out? a) (:out? game))
                   food     (filter #(and (items/consumable? %) (pos? (items/owned inv (:id %)))) items/items)]
               (when (seq food)
                 ($ :div {:class "flex flex-col items-stretch gap-1.5"}
                    (when who
                      ($ :span {:class "self-end rounded-md bg-slate-950/60 px-2 font-display text-sm text-amber-200"}
                         (str "Eväät: " who)))
                    (for [{:keys [id icon name about] :as item} food]
                      ($ gold-button {:key       id
                                      :disabled? (or (= phase :over) full? resting?)
                                      :sound     :chime
                                      :title     about
                                      :on-click  (fn []
                                                   (if a
                                                     (do (set-ally-inventory! #(items/take-one % id))
                                                         (set-game! #(as-ally % (fn [s] (eat s item)))))
                                                     (do (set-inventory! #(items/take-one % id))
                                                         (set-game! #(eat % item)))))
                                      :class     "flex items-center gap-1.5 px-3 py-1 text-sm"}
                         ($ :span {:class "text-lg"} icon)
                         ($ :span {:class "text-emerald-200"} name)
                         ($ :span {:class "ml-auto font-fell text-amber-100/80"}
                            (str "×" (items/owned inv id) " 💚+" (:energy item))))))))))

       ;; experience grew the wizard's energy
       (when energy-up
         ($ :div {:key   (str "eup" (:id energy-up))
                  :class "pointer-events-none absolute left-1/2 top-[30%] z-30 -translate-x-1/2 rounded-2xl border-2 border-amber-400 bg-slate-950/85 px-6 py-3 font-display text-3xl font-bold text-amber-200"
                  :style {:animation "unlock-pop 2.5s ease-out forwards" :boxShadow "0 0 30px #f59e0b"}}
            (str "✦ Energia kasvoi! +" (:amount energy-up))))

       ;; a new power opened
       (when opened
         ($ :div {:key   (str "opened" (:id opened))
                  :class "pointer-events-none absolute inset-x-0 top-32 z-10 flex justify-center"
                  :style {:animation "unlock-pop 3.5s ease-out forwards"}}
            ($ :div {:class "rounded-xl border-4 border-double bg-slate-950/85 px-6 py-3 text-center"
                     :style {:borderColor color :boxShadow (str "0 0 30px " color)}}
               ($ :div {:class "font-display text-2xl font-bold tracking-wider text-amber-200"} "Uusi voima!")
               (for [{:keys [icon name]} (:powers opened)]
                 ($ :div {:key name :class "text-2xl" :style {:color color}} icon " " name)))))

       ;; the companion standing beside the wizard on the right, with its own pet
       (when-let [a (:ally game)]
         (let [ally-hit (when (= :ally (:hit-who game)) wizard-hit)]
           ($ :div {:class (str "absolute bottom-[18%] left-[31%] h-56 " (when (:out? a) "opacity-50 grayscale"))}
              (when (:pet ally)
                ($ pet-companion* {:pet (:pet ally) :moving? walking?}))
              ($ :div {:key   (str "ahurt" (:id ally-hit))
                       :class "relative z-10 h-full"
                       :style (when (and ally-hit (not walking?))
                                {:animation (str (if heavy-hit? "knockback 0.8s" "hurt 0.5s") " ease-in-out " (attack-delay enemy))})}
                 (when (:shield a)
                   (let [acolor (accent (:element ally))]
                     ($ :div {:class "absolute -inset-4 rounded-full border-4"
                              :style {:borderColor acolor :boxShadow (str "0 0 24px " acolor ", inset 0 0 24px " acolor)
                                      :opacity 0.7}})))
                 ($ :div {:class "h-full"
                          :style {:transformOrigin "bottom center"
                                  :animation (cond
                                               (:out? a) nil
                                               walking?  "wizard-walk 0.6s ease-in-out infinite"
                                               :else     "wizard-breathe 3.4s ease-in-out infinite")
                                  :transform (when (or (:tired? a) (:out? a)) "rotate(6deg)")}}
                    ($ wizard* (assoc (wizard-colors (:element ally))
                                     :gear   (items/wearing (:inventory ally))
                                     :motion (when (and walking? (not (:out? a))) :walk))))
                 (when ally-hit
                   ($ float-number {:key   (str "ahit" (:id ally-hit)) :amount (:amount ally-hit)
                                    :class "text-2xl text-red-400" :delay (attack-delay enemy)}))))))

       ;; the wizard, with the pet walking beside on the same ground
       ($ :div {:class (str "absolute bottom-[18%] left-[12%] h-56 " (when (:out? game) "opacity-50 grayscale"))}
          (when pet
            ($ pet-companion* {:pet pet :moving? walking?}))
          ($ :div {:key   (str "hurt" (:id wizard-hit))
                   :class "relative z-10 h-full"
                   :style (when (and wizard-hit (not walking?) (not= :ally (:hit-who game)))
                            {:animation (str (if heavy-hit? "knockback 0.8s" "hurt 0.5s")
                                             " ease-in-out " (attack-delay enemy))})}
             ;; worn out, the wizard puffs for breath
             (when tired?
               (for [i (range 3)]
                 ($ :span {:key   (str "puff" i)
                           :class "absolute right-[30%] top-[22%] h-4 w-4 rounded-full bg-slate-200/70 blur-[1px]"
                           :style {:animation (str "puff 1.8s ease-out " (* i 0.6) "s infinite")}})))
             (when shield
               ($ :div {:class "absolute -inset-4 rounded-full border-4"
                        :style {:borderColor color :boxShadow (str "0 0 24px " color ", inset 0 0 24px " color)
                                :opacity 0.7}}))
             ;; walking briskly, trudging when worn out, or breathing while standing
             ($ :div {:class "h-full"
                      :style {:transformOrigin "bottom center"
                              :animation (cond
                                           (and walking? tired?) "wizard-trudge 1.2s ease-in-out infinite"
                                           walking?              "wizard-walk 0.6s ease-in-out infinite"
                                           tired?                nil
                                           :else                 "wizard-breathe 3.2s ease-in-out infinite")
                              :transform (when (and tired? (not walking?)) "rotate(6deg)")}}
                ($ wizard* (assoc (wizard-colors element)
                                 :gear   (items/wearing inventory)
                                 :motion (when walking? (if tired? :tired :walk)))))
             (when (and wizard-hit (not= :ally (:hit-who game)))
               ($ float-number {:key   (str "hit" (:id wizard-hit)) :amount (:amount wizard-hit)
                                :class (if heavy-hit? "text-5xl text-red-500 drop-shadow-[0_0_8px_#000]" "text-2xl text-red-400")
                                :delay (attack-delay enemy)}))
             (when blocked
               ($ float-number {:key   (str "blocked" (:id blocked))
                                :text  "Torjuttu!"
                                :class "text-3xl text-sky-200 drop-shadow-[0_0_8px_#0ea5e9]"
                                :delay (attack-delay enemy)}))))

       ;; the shadow ghost's spell flying at the wizard
       (when (and (:attack-id enemy) (get-in enemy [:attack :spell]))
         (when (or (not (:wizard? enemy)) (= :attack (:cast-kind enemy)))
           ($ dark-bolt {:key (str "dark" (:attack-id enemy)) :color (get-in enemy [:attack :color] "#a855f7")
                         :to  (if (= :ally (:hit-who game)) "39%" "20%")})))

       ;; the spell of the power just used
       (when cast
         ($ spell {:key (str "cast" (:id cast)) :power-name (:name cast)
                   :pet (if (= :ally (:who cast)) (:pet ally) pet)}))

       ;; a beaten enemy fading away
       (when (and fallen (not enemy))
         (let [{:keys [view height fall-id]} fallen]
           ($ :div {:key   (str "fall" fall-id)
                    :class (str "pointer-events-none absolute bottom-[20%] right-[18%] " height)
                    :style {:animation "fade-out 0.8s ease-in forwards"}}
              ($ (memo-view view) (:view-props fallen)))))

       ;; a caged villager waiting on the path
       (when-let [{:keys [id look]} (:captive game)]
         ($ :div {:key   (str "cage" id)
                  :class "absolute bottom-[20%] right-[18%] z-10 flex flex-col items-center"
                  :style {:animation "enemy-enter 0.8s ease-out"}}
            ($ :div {:class "mb-1 animate-bounce rounded-xl bg-amber-50 px-3 py-1 font-display text-lg font-bold text-amber-900 shadow-lg"}
               "Apua!")
            ($ :div {:class "relative h-40 w-32"}
               ($ :div {:class "absolute inset-x-4 bottom-2 top-6"}
                  ($ villager* {:look look :walking? false}))
               ($ :svg {:viewBox "0 0 128 160" :class "absolute inset-0 h-full w-full"}
                  ($ :rect {:x 4 :y 8 :width 120 :height 10 :rx 3 :fill "#78350f" :stroke "#451a03" :strokeWidth 2})
                  ($ :rect {:x 4 :y 146 :width 120 :height 10 :rx 3 :fill "#78350f" :stroke "#451a03" :strokeWidth 2})
                  (for [x (range 10 124 16)]
                    ($ :rect {:key x :x x :y 14 :width 6 :height 136 :fill "#a16207" :stroke "#451a03" :strokeWidth 1.5}))
                  ($ :rect {:x 56 :y 70 :width 16 :height 14 :rx 2 :fill "#71717a" :stroke "#3f3f46" :strokeWidth 2})
                  ($ :path {:d "M59 70 V64 Q64 58 69 64 V70" :stroke "#3f3f46" :strokeWidth 3 :fill "none"})))))

       ;; the freed villager thanks the wizards and goes home
       (when-let [{:keys [id look]} (when (= phase :walking) (:freed game))]
         ($ :div {:key   (str "freed" id)
                  :class "pointer-events-none absolute bottom-[20%] right-[18%] z-10 flex flex-col items-center"
                  :style {:animation "fade-out 2.5s ease-in forwards"}}
            ($ :div {:class "mb-1 rounded-xl bg-amber-50 px-3 py-1 font-display text-lg font-bold text-amber-900 shadow-lg"}
               (str "Kiitos! 🪙 " captive-reward))
            ($ :div {:class "h-32 w-24"}
               ($ villager* {:look look :walking? true}))))

       (when enemy
         ($ enemy-view {:key (:spawn-id enemy) :enemy enemy :enemy-hit enemy-hit :foe-blocked (:foe-blocked game)
                        :at-ally? (= :ally (:hit-who game))}))

       ;; powers and the message line
       ($ :footer {:class "absolute inset-x-0 bottom-0 z-10 flex flex-col items-center gap-2 bg-gradient-to-t from-slate-950/90 to-transparent px-3 pb-3 pt-6"}
          ($ :p {:class "text-xl italic text-amber-100 drop-shadow"} log)
          (when-let [a (:ally game)]
            ($ :p {:class "font-display text-lg font-bold tracking-wider"
                   :style {:color (if ally-turn? (accent (:element ally)) color)}}
               (str "✦ Vuorossa: " (if ally-turn? (:name a) (or (not-empty wizard-name) "Velho")) " ✦")))
          ;; at a cage the powers make way for opening it
          (when (= phase :rescue)
            ($ gold-button {:on-click #(set-game! free-captive) :sound :chime :class "px-8 text-2xl"}
               "🔓 Vapauta kyläläinen"))
          ($ :div {:class (str "flex flex-wrap justify-center gap-2" (when (or ally-turn? (= phase :rescue)) " hidden"))}
             (for [{:keys [icon name shield] :as power} powers
                   :when (unlocked? power game-xp)
                   :let [cost      (power-cost game power)
                         power-pet (:pet power)]]
               ($ gold-button {:key       name
                               :disabled? (or (not= phase :fighting) (enemy-turn? game) (< energy cost) (:out? game))
                               :sound     nil
                               :on-click  #(set-game! (fn [g] (cast-power g power powers)))
                               :title     (cond-> ""
                                            power-pet (str "Lemmikin voima (" (:name power-pet) "). ")
                                            shield    (str "Suojaa myös seuraavalta hyökkäykseltä."))
                               :class     "flex items-center gap-1.5 text-sm"}
                  (when power-pet
                    ($ pet-figure {:pet power-pet :class "h-6 w-6"}))
                  ($ :span {:class "text-xl"} icon)
                  ($ :span {:style {:color (if power-pet (:color power-pet) color)}} name)
                  ($ :span {:class "font-fell text-sm text-amber-100/80"}
                     (str cost "✦" (when shield " 🛡") (when (:heal power) (str " 💚+" (:heal power))))))))
          ;; the companion's powers, on its turn
          (when-let [a (when (and ally-turn? (not= phase :rescue)) (:ally game))]
            (let [acolor (accent (:element ally))]
              ($ :div {:class "flex flex-wrap items-center justify-center gap-2"}
                 (for [{:keys [icon name shield] :as power} (:powers a)
                       :when (unlocked? power (:xp a))
                       :let [cost      (power-cost a power)
                             power-pet (:pet power)]]
                   ($ gold-button {:key       name
                                   :disabled? (or (not= phase :fighting) (enemy-turn? game) (< (:energy a) cost) (:out? a))
                                   :sound     nil
                                   :on-click  #(set-game! (fn [g] (cast-ally-power g power)))
                                   :class     "flex items-center gap-1.5 text-sm"}
                      (when power-pet
                        ($ pet-figure {:pet power-pet :class "h-6 w-6"}))
                      ($ :span {:class "text-xl"} icon)
                      ($ :span {:style {:color (if power-pet (:color power-pet) acolor)}} name)
                      ($ :span {:class "font-fell text-sm text-amber-100/80"}
                         (str cost "✦" (when shield " 🛡") (when (:heal power) (str " 💚+" (:heal power)))))))))))

       ;; out of energy while worn out
       (when (= phase :over)
         ($ :div {:class "absolute inset-0 z-20 flex flex-col items-center justify-center gap-4 bg-slate-950/75"}
            ($ :h2 {:class "font-display text-5xl font-bold tracking-widest text-amber-200"} (if temple? "Harjoitus päättyi" "Seikkailu päättyi"))
            ($ :p {:class "text-2xl italic text-amber-100"}
               (str "Voitit " defeated (if temple? " harjoitusottelua." " vihollista.")))
            ($ :div {:class "flex gap-4"}
               ($ gold-button {:on-click #(set-game! (start game-xp (get-in game [:ally :xp]))) :class "text-xl"} "Yritä uudelleen")
               ($ gold-button {:on-click on-back :class "text-xl"} "Palaa")))))))
