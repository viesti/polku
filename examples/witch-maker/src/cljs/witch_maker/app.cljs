(ns witch-maker.app
  (:require [witch-maker.difficulty :as difficulty]
            [polku.client.core :as polku]
            [uix.core :refer [$ defui use-state use-effect use-callback use-memo]]
            [uix.dom]
            [witch-maker.adventure :refer [adventure]]
            [witch-maker.items :as items]
            [witch-maker.village :refer [village]]
            [witch-maker.elements :refer [elements accent gold element-by-id wizard-colors element-powers unlocked? next-unlock max-energy-for next-energy-at energy-per-level]]
            [witch-maker.pet-art :refer [pet-figure]]
            [witch-maker.pets :refer [pets pet-by-id pet-power]]
            [witch-maker.thorns :refer [thorn-frame]]
            [witch-maker.audio :as audio]
            [witch-maker.ui :refer [gold-button heading-class pet-companion sound-toggle]]
            [witch-maker.wizard :refer [wizard]]))

(def storage-key (difficulty/save-key "element"))
(def name-key (difficulty/save-key "name"))

(def xp-key (difficulty/save-key "xp"))
(def pet-key (difficulty/save-key "pet"))

(def companion-key (difficulty/save-key "companion"))

(defn- load-xp
  "Experience points by element id, from localStorage under `k`."
  ([] (load-xp xp-key))
  ([k]
   (try
     (js->clj (js/JSON.parse (or (js/localStorage.getItem k) "{}")))
     (catch :default _ {}))))

(defn- load-companion
  "The invited wizard in `slot`, read from its own save, or nil when it has
  no element yet or is not one of this mode's other wizards."
  [slot]
  (let [slot (when (seq slot) (js/parseInt slot 10))]
    (when (and slot (not= slot difficulty/active-slot) (some #{slot} difficulty/slots))
      (let [k       #(difficulty/key-for slot %)
            element (element-by-id (js/localStorage.getItem (k "element")))]
        (when element
          {:slot      slot
           :name      (js/localStorage.getItem (k "name"))
           :element   element
           :pet       (pet-by-id (js/localStorage.getItem (k "pet")))
           :xp        (get (load-xp (k "xp")) (:id element) 0)
           :inventory (items/load-inventory (k "inventory"))})))))

(defn- save-companion-xp!
  "Keeps the experience the companion earned in its own save."
  [{:keys [slot element]} total]
  (let [k  (difficulty/key-for slot "xp")
        xp (assoc (load-xp k) (:id element) total)]
    (js/localStorage.setItem k (js/JSON.stringify (clj->js xp)))))

(defn- use-stored
  "Like use-state, but the value is kept in localStorage under `k`."
  [k]
  (let [[v set-v!] (use-state #(js/localStorage.getItem k))]
    (use-effect
     (fn []
       (if (seq v)
         (js/localStorage.setItem k v)
         (js/localStorage.removeItem k)))
     [k v])
    [v set-v!]))

(defui name-plate [{:keys [value on-change]}]
  ($ :label {:class "relative block rounded-xl border-4 border-double bg-slate-900/80 px-6 py-1"
             :style {:borderColor gold :boxShadow "inset 0 0 14px rgba(217, 169, 56, 0.2)"}}
     ($ :span {:class "pointer-events-none absolute inset-1 rounded-md border border-amber-500/30"})
     ($ :input {:class       "w-72 bg-transparent text-center font-display text-2xl font-bold tracking-wider text-amber-200 outline-none placeholder:text-amber-200/40"
                :placeholder "Velhon nimi"
                :maxLength   24
                :value       (or value "")
                :on-change   #(on-change (.. % -target -value))})))

(defui xp-bar [{:keys [element xp color]}]
  (let [goal (next-unlock element xp)]
    ($ :div {:class "flex w-full flex-col gap-0.5"}
       ($ :div {:class "flex justify-between text-sm text-amber-100/80"}
          ($ :span "Kokemus")
          ($ :span (if goal (str xp " / " goal) (str xp " – kaikki voimat avattu"))))
       ($ :div {:class "h-2 overflow-hidden rounded-full border border-amber-500/50 bg-slate-950/80"}
          ($ :div {:class "h-full rounded-full"
                   :style {:width      (str (if goal (min 100 (* 100 (/ xp goal))) 100) "%")
                           :background (str "linear-gradient(90deg, " color ", #fde68a)")}})))))

(defui pet-power-item
  "The pet's own power, marked with a small drawing of the pet."
  [{:keys [pet]}]
  (let [{:keys [icon name cost shield]} (pet-power pet)]
    ($ :li {:class "flex items-center gap-2 rounded-lg border border-amber-500/40 bg-slate-900/70 px-3 py-1"
            :title (str "Lemmikin voima (" (:name pet) ")" (when shield ". Suojaa myös seuraavalta hyökkäykseltä."))
            :style {:boxShadow (str "inset 0 0 10px " (:color pet) "33")}}
       ($ pet-figure {:pet pet :class "h-6 w-6"})
       ($ :span {:class "text-xl"} icon)
       ($ :span {:class "flex-1 text-lg leading-tight" :style {:color (:color pet)}} name)
       ($ :span {:class "text-sm text-amber-100/70" :title "Energiaa"} (str cost " ✦")))))

(defui power-list [{:keys [element xp pet]}]
  (let [color (accent element)]
    ($ :section {:class "relative flex w-64 shrink-0 flex-col items-center gap-2"}
       ($ :h2 {:class heading-class} "Voimat")
       (if element
         ($ :<>
            ($ xp-bar {:element element :xp xp :color color})
            ;; experience grows the wizard's energy too
            ($ :div {:class "flex w-full justify-between text-sm text-amber-100/80"
                     :title (str "Joka energiatasolla velhon enimmäisenergia kasvaa " energy-per-level)}
               ($ :span {:class "font-bold" :style {:color color}} (str "✦ Energia " (max-energy-for xp)))
               ($ :span (str "+" energy-per-level " kun " (next-energy-at xp) " KP")))
            ($ :ul {:class "flex w-full flex-col gap-1"}
               (for [{:keys [icon name cost] :as power} (element-powers element)
                     :let [open? (unlocked? power xp)]]
                 ($ :li {:key   name
                         :class (str "flex items-center gap-2 rounded-lg border border-amber-500/40 bg-slate-900/70 px-3 py-1"
                                     (when-not open? " opacity-50"))
                         :style {:boxShadow (when open? (str "inset 0 0 10px " color "33"))}}
                    ($ :span {:class (str "text-xl" (when-not open? " grayscale"))} icon)
                    ($ :span {:class "flex-1 text-lg leading-tight"
                              :style {:color (if open? color "#d6d3d1")}} name)
                    (if open?
                      ($ :span {:class "text-sm text-amber-100/70"
                                :title (if (:heal power) (str "Maksaa " cost ", parantaa " (:heal power)) "Energiaa")}
                         (str cost " ✦" (when (:heal power) " 💚")))
                      ($ :span {:class "text-sm text-amber-100/80" :title "Tarvittavat kokemuspisteet"}
                         (str "🔒 " (:xp power) " KP")))))
               (when pet
                 ($ pet-power-item {:pet pet}))))
         ($ :p {:class "text-center text-lg italic text-amber-100/60"}
            "Valitse elementti, niin näet velhon voimat")))))

;; One flame with several tongues, in a 100x160 box standing on y=160.
(def flame-path
  (str "M50 160 C12 160 2 124 12 98 C18 82 14 66 22 50 C25 68 32 74 35 66 "
       "C35 46 44 28 39 4 C56 24 61 44 58 62 C64 54 67 42 64 28 C79 48 85 70 81 92 "
       "C90 86 91 74 89 64 C100 92 96 128 81 148 C72 157 62 160 50 160 Z"))

(defn- flame-layer
  "The flame shape shrunk to `scale` towards its base, twitching on its own beat."
  [{:keys [fill scale beat opacity]}]
  ($ :g {:style {:transformOrigin "50px 160px"
                 :transformBox    "view-box"
                 :animation       (str "flame-flicker " beat "s linear infinite")}}
     ($ :path {:d         flame-path
               :fill      fill
               :opacity   opacity
               :transform (str "translate(50 160) scale(" scale ") translate(-50 -160)")})))

(defui swirl
  "A real-looking flame in the old and new colours: the old colour outside, the
  new one inside and a white-hot core, with wavering edges. It flares up over
  the wizard, then dies away upward into sparks."
  [{:keys [from to id]}]
  (let [warp (str "flame-warp-" id)
        grad (str "flame-core-" id)]
    ($ :div {:class "pointer-events-none absolute bottom-0 left-1/2 z-20 h-[130%] w-[110%]"
             :style {:transform       "translateX(-50%)"
                     :transformOrigin "bottom center"
                     :animation       "flame-column 1.1s ease-in-out forwards"}}
       ($ :svg {:viewBox "0 0 100 160" :preserveAspectRatio "none" :class "h-full w-full overflow-visible"
                :style   {:filter (str "drop-shadow(0 0 14px " from ") drop-shadow(0 0 10px " to ")")}}
          ($ :defs
             ;; rising noise bends the flame's edges so they waver like real fire
             ($ :filter {:id warp :x "-20%" :y "-20%" :width "140%" :height "140%"}
                ($ :feTurbulence {:type "fractalNoise" :baseFrequency "0.05 0.13" :numOctaves 2 :seed 4 :result "noise"}
                   ($ :animate {:attributeName "baseFrequency" :dur "0.7s" :repeatCount "indefinite"
                                :values "0.05 0.13;0.07 0.11;0.045 0.15;0.06 0.12;0.05 0.13"}))
                ($ :feOffset {:in "noise" :dx 0 :dy 0 :result "rising"}
                   ($ :animate {:attributeName "dy" :from 0 :to -160 :dur "0.4s" :repeatCount "indefinite"}))
                ($ :feDisplacementMap {:in "SourceGraphic" :in2 "rising" :scale 18
                                       :xChannelSelector "R" :yChannelSelector "G"}))
             ($ :linearGradient {:id grad :x1 0 :y1 1 :x2 0 :y2 0}
                ($ :stop {:offset "0%" :stopColor "#ffffff"})
                ($ :stop {:offset "60%" :stopColor "#fef9c3"})
                ($ :stop {:offset "100%" :stopColor to})))
          ($ :g {:filter (str "url(#" warp ")")}
             ;; loose tongues licking up from the flame's tips, each on its own beat
             (for [[i [x y w h beat color]] (map-indexed vector [[39 18 9 26 0.31 from] [64 38 8 22 0.37 from]
                                                                  [24 58 7 18 0.27 from] [86 74 6 16 0.41 from]
                                                                  [52 50 7 20 0.23 to]])]
               ($ :path {:key   i
                         :d     (str "M" (- x w) " " y " Q" x " " (- y (* 0.4 h)) " " x " " (- y h)
                                     " Q" x " " (- y (* 0.4 h)) " " (+ x w) " " y " Z")
                         :fill  color
                         :style {:transformOrigin (str x "px " y "px")
                                 :transformBox    "view-box"
                                 :animation       (str "flame-lick " beat "s " (* i -0.07) "s linear infinite")}}))
             (flame-layer {:fill from :scale 1 :beat 0.53 :opacity 0.95})
             (flame-layer {:fill to :scale 0.74 :beat 0.41 :opacity 0.95})
             (flame-layer {:fill (str "url(#" grad ")") :scale 0.45 :beat 0.33 :opacity 0.9})))
     ;; sparks flying off as the flame breaks up
     (for [i (range 14)]
       ($ :span {:key   (str "spark" i)
                 :class "absolute h-1.5 w-1.5 rounded-full"
                 :style {:left       (str (+ 15 (mod (* i 41) 70)) "%")
                         :bottom     (str (+ 40 (mod (* i 23) 55)) "%")
                         :background (if (even? i) from to)
                         :boxShadow  (str "0 0 8px 3px " (if (even? i) from to))
                         :opacity    0
                         :animation  (str "spark-up 0.6s " (+ 0.55 (* 0.02 i)) "s ease-out forwards")}})))))

(defui changing-wizard
  "The wizard; changing the element hides it in a swirl of the old and new
  colours, and it pops out wearing the new ones."
  [{:keys [element gear]}]
  (let [[shown set-shown!] (use-state element)
        [change set-change!] (use-state nil)
        id (:id element)]
    (use-effect
     (fn []
       (when (not= id (:id shown))
         (set-change! {:from (:glow (wizard-colors shown))
                       :to   (:glow (wizard-colors element))
                       :n    (js/Date.now)})
         (let [swap (js/setTimeout #(set-shown! element) 550)]
           #(js/clearTimeout swap))))
     [id element shown])
    (use-effect
     (fn []
       (when change
         (let [done (js/setTimeout #(set-change! nil) 1150)]
           #(js/clearTimeout done))))
     [change])
    (let [hidden? (and change (not= (:id shown) id))]
      ($ :div {:class "relative z-10 h-full"}
         ($ :div {:key   (str "wizard" (:id shown))
                  :class "h-full transition-all duration-300"
                  :style (cond
                           hidden? {:opacity 0 :transform "scale(0.6)"}
                           change  {:animation "pop-in 0.5s ease-out"})}
            ($ wizard (assoc (wizard-colors shown) :gear gear)))
         (when change
           ($ swirl {:key (:n change) :id (:n change) :from (:from change) :to (:to change)}))))))

(defui element-card [{:keys [element selected? on-select]}]
  (let [{:keys [name card-name icon]} element
        color (accent element)]
    ;; A fixed size keeps the grid the same whether it shows elements or pets.
    ($ :button {:class    "relative flex h-[6.25rem] w-28 flex-col items-center justify-center gap-1 overflow-hidden rounded-xl border-4 border-double bg-slate-900/80 px-2 py-2 transition hover:-translate-y-1 hover:bg-slate-800"
                :style    {:borderColor (if selected? color gold)
                           :boxShadow   (if selected?
                                          (str "0 0 24px " color ", inset 0 0 12px " color "55")
                                          "inset 0 0 14px rgba(217, 169, 56, 0.2)")}
                :on-click on-select}
       ($ :span {:class "pointer-events-none absolute inset-1 rounded-md border border-amber-500/30"})
       ($ :span {:class "text-4xl"} icon)
       ;; Long names get a smaller font and break at their soft hyphens.
       ($ :span {:class (str "w-full text-center font-display font-bold leading-tight hyphens-manual "
                             (if card-name "text-xs" "text-base tracking-wide"))
                 :style {:color color}}
          (or card-name name)))))

(defn- bush
  "A thorny bush seen from the front, in a 100x100 box."
  [i]
  ($ :g
     ($ :circle {:cx 50 :cy 55 :r 44 :fill "#052e16"})
     ($ :circle {:cx 30 :cy 45 :r 30 :fill "#14532d"})
     ($ :circle {:cx 68 :cy 40 :r 28 :fill "#166534"})
     ($ :circle {:cx 52 :cy 68 :r 30 :fill "#15532d"})
     ($ :path {:d "M12 70 Q40 50 88 62 M20 30 Q50 44 84 24" :stroke "#3f2a14" :strokeWidth 4 :fill "none"})
     ($ :path {:d "M30 56 l-4 -7 M52 54 l2 -8 M70 60 l5 -6 M36 33 l-3 -7 M62 31 l4 -6" :stroke "#a8a29e" :strokeWidth 2})
     ($ :circle {:cx (+ 25 (mod (* i 17) 50)) :cy 52 :r 4 :fill "#b91c1c"})
     ($ :circle {:cx (+ 35 (mod (* i 29) 40)) :cy 30 :r 3.5 :fill "#b91c1c"})))

(defui bush-cover
  "Thorny bushes grow over the whole screen and pull back again, in `ms`."
  [{:keys [ms]}]
  ($ :div {:class "pointer-events-auto fixed inset-0 z-50 overflow-hidden"}
     (for [row (range 5) col (range 7)
           :let [i     (+ (* row 7) col)
                 ;; bushes at the edges start first, the middle ones last
                 edge  (min row (- 4 row) col (- 6 col))
                 delay (* edge 40)]]
       ($ :svg {:key     i
                :viewBox "0 0 100 100"
                :class   "absolute h-[34vh] w-[24vw] min-w-[34vh] overflow-visible"
                :style   {:left      (str (- (* col 15.5) 6) "%")
                          :top       (str (- (* row 21) 6) "%")
                          :transform "scale(0)"
                          :animation (str "bush-cover " (- ms delay delay) "ms ease-in-out " delay "ms forwards")}}
          (bush i)))))

(defui wizard-picker
  "The Omat velhot button and the list of this mode's wizards."
  [{:keys [wizard-name element companion-slot set-companion-slot!]}]
  (let [[open? set-open!] (use-state false)
        several? (> (count difficulty/slots) 1)
        full? (>= (count difficulty/slots) difficulty/max-wizards)]
    ($ :div {:class "relative z-30"}
       ($ gold-button {:on-click #(set-open! not) :class "text-base"} "🧙 Omat velhot")
       (when open?
         ($ :div {:class "absolute left-1/2 top-full mt-2 w-72 -translate-x-1/2 rounded-xl border-2 border-amber-500/70 bg-slate-950/95 p-3 shadow-2xl"
                  :style {:boxShadow "0 0 24px rgba(217, 169, 56, 0.3)"}}
            ($ :ul {:class "flex flex-col gap-1.5"}
               (for [{:keys [slot name element-id]} (difficulty/wizards)
                     :let [current? (= slot difficulty/active-slot)
                           name     (if current? wizard-name name)
                           e        (if current? element (element-by-id element-id))]]
                 ($ :li {:key slot :class "flex items-center gap-1.5"}
                    ($ :button {:class    (str "flex min-w-0 flex-1 items-center gap-2 rounded-lg border px-3 py-1.5 text-left text-lg "
                                               (if current?
                                                 "border-amber-300 bg-amber-900/40 text-amber-100"
                                                 "border-amber-500/30 bg-slate-900/70 text-amber-100/80 hover:border-amber-300 hover:bg-slate-800"))
                                :disabled current?
                                :on-click #(do (audio/play! :click) (difficulty/switch-wizard! slot))}
                       ($ :span {:class "text-xl"} (if e (:icon e) "❔"))
                       ($ :span {:class "flex-1 truncate font-display font-bold"
                                 :style {:color (when e (accent e))}}
                          (if (seq name) name "Nimetön velho"))
                       (cond
                         current?
                         ($ :span {:class "text-xs italic text-amber-200/80"} "pelissä")
                         (= (str slot) companion-slot)
                         ($ :span {:class "text-xs italic text-emerald-300"} "Mukana")))
                    ;; inviting another wizard along as a companion
                    (when (and several? (not current?))
                      (let [along? (= (str slot) companion-slot)]
                        ($ :button {:class    (str "shrink-0 rounded-lg border px-2 py-1.5 text-sm font-bold "
                                                   (if along?
                                                     "border-red-300/60 bg-red-950/60 text-red-200 hover:bg-red-900/60"
                                                     "border-emerald-300/60 bg-emerald-950/60 text-emerald-200 hover:bg-emerald-900/60 disabled:opacity-40"))
                                    :disabled (and (not along?) (nil? e))
                                    :title    (cond along?  "Kaveri jää pois pelistäsi"
                                                    (nil? e) "Tällä velholla ei ole vielä elementtiä"
                                                    :else    "Kutsu velho kaveriksi peliisi")
                                    :on-click #(do (audio/play! :click)
                                                   (set-companion-slot! (when-not along? (str slot))))}
                           (if along? "Poista kutsu" "Kutsu")))))))
            ($ :div {:class "mt-3 flex justify-center"}
               ($ gold-button {:on-click  difficulty/new-wizard!
                               :disabled? full?
                               :title     (when full? "Velhoja voi olla enintään kolme")
                               :class     "text-base"}
                  (if full? "Velhoja on jo kolme" "✨ Uusi velho"))))))))

(defui maker [{:keys [companion-slot set-companion-slot! element xp selected set-selected! pet set-pet-id! wizard-name set-wizard-name! on-try on-village inventory]}]
  (let [[show-pets? set-show-pets!] (use-state false)]
  ($ :main {:class "relative flex min-h-screen flex-col items-center gap-3 overflow-hidden bg-gradient-to-b from-slate-950 to-indigo-950 p-4 font-fell text-white"}
     ($ thorn-frame)
     ;; gold-button sets its own position, so a wrapper places the toggle in the corner
     ($ :div {:class "absolute left-4 top-4 z-20"}
        ($ sound-toggle))
     ($ :div {:class "absolute bottom-4 left-4 z-20"}
        ($ gold-button {:on-click on-village :class "text-xl"} "🏘️ Kylä"))
     ;; hard mode is a game of its own; normal mode keeps everything saved
     ($ :div {:class "absolute right-4 top-4 z-20"}
        (if difficulty/hard?
          ($ gold-button {:on-click #(difficulty/switch! false) :class "text-lg"
                          :title "Palaa normaaliin peliin – sen tiedot ovat tallessa"}
             "🌿 Normaali")
          ($ gold-button {:on-click #(difficulty/switch! true) :class "text-lg"
                          :title "Vaikea tila on oma pelinsä, joka alkaa alusta"}
             "💀 Vaikea")))
     ($ :header {:class "relative"}
        ($ name-plate {:value wizard-name :on-change set-wizard-name!}))
     ;; Fixed column widths and top alignment keep the columns still when the element changes.
     ($ :div {:class "flex w-full flex-1 flex-col items-center gap-6 pt-2 md:flex-row md:items-start md:justify-around"}
        ($ :section {:class "relative flex w-[24rem] shrink-0 flex-col items-center gap-2"}
           ($ wizard-picker {:wizard-name wizard-name :element element
                             :companion-slot companion-slot :set-companion-slot! set-companion-slot!})
           ($ :div {:class "relative h-[38vh] max-h-[320px] min-h-[180px]"}
              (when pet
                ($ pet-companion {:pet pet}))
              ($ changing-wizard {:element element :gear (items/wearing inventory)}))
           ($ :p {:class "whitespace-nowrap text-2xl italic text-amber-100"}
              (if element
                ($ :<> "Velhon elementti: "
                   ($ :span {:class "font-display font-bold not-italic" :style {:color (accent element)}}
                      (:icon element) " " (:name element)))
                ($ :span {:class "text-amber-100/60"} "Valitse velholle elementti")))
           (when pet
             ($ :p {:class "whitespace-nowrap text-lg italic text-amber-100"}
                "Lemmikki: "
                ($ :span {:class "font-display font-bold not-italic" :style {:color (:color pet)}}
                   (:icon pet) " " (:name pet))))
           ($ gold-button {:on-click #(set-show-pets! not) :class "mt-1 text-lg"}
              (if show-pets? "✦ Elementit" "🐾 Lemmikit")))
        ($ power-list {:element element :xp xp :pet pet})
        ($ :section {:class "relative flex w-[23rem] shrink-0 flex-col items-center gap-3"}
           ($ :h1 {:class heading-class} (if show-pets? "Lemmikit" "Elementit"))
           ($ :div {:class "grid grid-cols-3 gap-3"}
              (if show-pets?
                (for [p pets]
                  ($ element-card {:key       (:id p)
                                   :element   p
                                   :selected? (= (:id p) (:id pet))
                                   :on-select #(let [chosen? (not= (:id p) (:id pet))]
                                                 (audio/play! (if chosen? :pet :click))
                                                 (set-pet-id! (when chosen? (:id p))))}))
                (for [e elements]
                  ($ element-card {:key       (:id e)
                                   :element   e
                                   :selected? (= (:id e) selected)
                                   :on-select #(do (audio/play! :chime)
                                                   (set-selected! (:id e)))}))))))
     ($ :footer {:class "relative pb-1"}
        ($ gold-button {:on-click  on-try
                        :disabled? (nil? element)
                        :title     (when-not element "Valitse ensin velholle elementti")
                        :class     "text-2xl"}
           "Kokeile velhoasi")))))

;; The wizard maker, or the adventure once "Kokeile velhoasi" is pressed.
(defui app []
  (let [[selected set-selected!] (use-stored storage-key)
        [wizard-name set-wizard-name!] (use-stored name-key)
        [screen set-screen!] (use-state :maker)
        [xp set-xp!] (use-state load-xp)
        [pet-id set-pet-id!] (use-stored pet-key)
        [inventory set-inventory!] (use-state items/load-inventory)
        [covering set-covering!] (use-state nil)
        [companion-slot set-companion-slot!] (use-stored companion-key)
        ;; the invited wizard, read again whenever a screen opens
        companion-base (use-memo #(load-companion companion-slot) [companion-slot screen])
        ;; the companion's own coins and items, which it can spend in the village
        [ally-inv set-ally-inv!] (use-state nil)  ; {:slot n :inv inventory}
        companion (when companion-base
                    (cond-> companion-base
                      (= (:slot ally-inv) (:slot companion-base)) (assoc :inventory (:inv ally-inv))))
        set-ally-inventory! (use-callback (fn [f] (set-ally-inv! #(update % :inv f))) [])
        on-ally-xp (use-callback (fn [total] (when companion (save-companion-xp! companion total))) [companion])
        pet (pet-by-id pet-id)
        element (element-by-id selected)
        element-xp (get xp selected 0)
        on-xp (use-callback (fn [total] (set-xp! #(assoc % selected total))) [selected])
        ;; the village comes and goes behind thorny bushes
        go-through-bushes (fn [to]
                            (set-covering! (js/Date.now))
                            (js/setTimeout #(set-screen! to) 500)
                            (js/setTimeout #(set-covering! nil) 1000))]
    (use-effect
     (fn [] (js/localStorage.setItem xp-key (js/JSON.stringify (clj->js xp))))
     [xp])
    (use-effect
     (fn [] (items/save-inventory! inventory))
     [inventory])
    (use-effect
     (fn [] (set-ally-inv! (when companion-base {:slot (:slot companion-base) :inv (:inventory companion-base)})))
     [companion-base])
    (use-effect
     (fn []
       (when (and ally-inv (= (:slot ally-inv) (:slot companion-base)))
         (items/save-inventory! (difficulty/key-for (:slot ally-inv) "inventory") (:inv ally-inv))))
     [ally-inv companion-base])
    ($ :<>
       (cond
         (and (= screen :temple) element)
         ($ adventure {:key            "temple"
                       :mode           :temple
                       :ally           companion
                       :on-ally-xp     on-ally-xp
                       :set-ally-inventory! set-ally-inventory!
                       :element        element
                       :wizard-name    wizard-name
                       :pet            pet
                       :xp             element-xp
                       :on-xp          on-xp
                       :inventory      inventory
                       :set-inventory! set-inventory!
                       :on-back        #(go-through-bushes :village)})

         (and (= screen :adventure) element)
         ($ adventure {:ally           companion
                       :on-ally-xp     on-ally-xp
                       :set-ally-inventory! set-ally-inventory!
                       :element        element
                       :wizard-name    wizard-name
                       :pet            pet
                       :xp             element-xp
                       :on-xp          on-xp
                       :inventory      inventory
                       :set-inventory! set-inventory!
                       :on-back        #(set-screen! :maker)})

         (= screen :village)
         ($ village {:ally           companion
                     :set-ally-inventory! set-ally-inventory!
                     :wizard-name    wizard-name
                     :element        element
                     :pet            pet
                     :inventory      inventory
                     :set-inventory! set-inventory!
                     :on-back        #(go-through-bushes :maker)
                     :on-forest      #(go-through-bushes :adventure)
                     :on-temple      #(go-through-bushes :temple)})

         :else
         ($ maker {:companion-slot   companion-slot
                   :set-companion-slot! set-companion-slot!
                   :element          element
                   :inventory        inventory
                   :xp               element-xp
                   :selected         selected
                   :set-selected!    set-selected!
                   :pet              pet
                   :set-pet-id!      set-pet-id!
                   :wizard-name      wizard-name
                   :set-wizard-name! set-wizard-name!
                   :on-try           #(set-screen! :adventure)
                   :on-village       #(go-through-bushes :village)}))
       (when covering
         ($ bush-cover {:key covering :ms 1000}))
       (when difficulty/hard?
         ($ :div {:class "pointer-events-none fixed left-1/2 top-0 z-50 -translate-x-1/2 rounded-b-lg border border-t-0 border-red-400/70 bg-red-950/85 px-3 py-0.5 font-display text-xs font-bold tracking-widest text-red-200"
                  :style {:boxShadow "0 0 12px #b91c1c"}}
            "💀 VAIKEA TILA")))))

;; Polku server URL, set from POLKU_ENDPOINT in shadow-cljs.edn
(goog-define polku-endpoint "")

(defn- polku-url
  "POLKU_ENDPOINT when set, otherwise port 5077 on the host that served the page. Polku's own
  default is port 4777, which the demo and the other examples use."
  []
  (if (seq polku-endpoint)
    polku-endpoint
    (str js/location.protocol "//" (or (not-empty js/location.hostname) "localhost") ":5077")))

(defonce root
  (uix.dom/create-root (js/document.getElementById "app")))

(defn ^:dev/after-load render []
  (uix.dom/render-root ($ app) root))

(defn init []
  (when ^boolean goog.DEBUG
    (polku/init {:lang      "en-US"
                 :languages ["en-US" "fi-FI"]
                 :endpoint  (polku-url)}))
  (render))
