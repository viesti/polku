(ns witch-maker.ui
  "Shared decorated building blocks."
  (:require [uix.core :refer [$ defui use-state]]
            [witch-maker.audio :as audio]
            [witch-maker.elements :refer [gold]]
            [witch-maker.pet-art :refer [pet-figure]]))

(def heading-class
  "font-display text-3xl font-bold tracking-widest text-amber-200 drop-shadow-[0_0_8px_rgba(251,191,36,0.5)]")

;; How each pet moves: [walking, standing still]
(def gaits
  {"dragon"  ["pet-soar 2.8s ease-in-out infinite"    "pet-soar 3.6s ease-in-out infinite"]
   "cat"     ["pet-trot 0.38s ease-in-out infinite"    "pet-breathe 2.6s ease-in-out infinite"]
   "mouse"   ["pet-trot 0.25s ease-in-out infinite"    "pet-breathe 1.6s ease-in-out infinite"]
   "unicorn" ["pet-trot 0.5s ease-in-out infinite"     "pet-breathe 3s ease-in-out infinite"]
   "frog"    ["pet-hop 0.7s ease-in-out infinite"      "pet-breathe 1.2s ease-in-out infinite"]
   "owl"     ["pet-soar 2.4s ease-in-out infinite"     "pet-soar 3.2s ease-in-out infinite"]
   "bat"     ["pet-soar 1.6s ease-in-out infinite"     "pet-soar 2.2s ease-in-out infinite"]
   "snake"   ["pet-slither 0.7s ease-in-out infinite"  "pet-breathe 2.4s ease-in-out infinite"]
   "spider"  ["pet-scuttle 0.16s linear infinite"      "pet-breathe 2s ease-in-out infinite"]})

;; Wingbeat length for the flyers: [flying along, hovering]
(def flaps
  {"dragon" ["0.7s" "0.95s"]
   "owl"    ["0.32s" "0.45s"]
   "bat"    ["0.16s" "0.24s"]})

(defn pet-motion
  "The CSS animation for `pet` walking or standing still."
  [pet moving?]
  (let [[walk still] (get gaits (:id pet))]
    (if moving? walk still)))

(defn flight
  "Class and style that make a flying pet's wings beat; nil for other pets."
  [pet moving?]
  (when-let [[along hover] (get flaps (:id pet))]
    {:class "flying" :style {"--flap" (if moving? along hover)}}))

(defui pet-companion
  "The wizard's pet on the ground to the wizard's left. Place it inside the
  wizard's box, before the wizard, which should sit above it (z-10). `moving?`
  makes it walk, fly, hop or slither its own way."
  [{:keys [pet moving?]}]
  ($ :div {:class "pointer-events-none absolute bottom-[2%] aspect-square"
           :title (:name pet)
           :style {:height (str (* 100 (or (:size pet) 0.34)) "%")
                   :right  (str "calc(100% - " (or (:overlap pet) "-0.5rem") ")")}}
     (let [{:keys [class style]} (flight pet moving?)]
       ($ :div {:class (str "h-full w-full " class)
                :style (merge {:transformOrigin "bottom center" :animation (pet-motion pet moving?)} style)}
          ($ pet-figure {:pet pet :class "h-full w-full drop-shadow-xl"})))))

(defui gold-button
  "A button with the same double gold border as the element cards. It clicks
  audibly unless `sound` is given; pass `:sound nil` for silence."
  [{:keys [on-click disabled? class children title sound] :as props}]
  ($ :button {:class    (str "relative rounded-xl border-4 border-double bg-slate-900/80 px-6 py-2 font-display font-bold tracking-wider text-amber-200 transition "
                             (if disabled? "cursor-not-allowed opacity-40 " "hover:-translate-y-0.5 hover:bg-slate-800 ")
                             class)
              :style    {:borderColor gold :boxShadow "inset 0 0 14px rgba(217, 169, 56, 0.2)"}
              :disabled disabled?
              :title    title
              :on-click (fn [e]
                          (when-let [s (if (contains? props :sound) sound :click)]
                            (audio/play! s))
                          (when on-click (on-click e)))}
     ($ :span {:class "pointer-events-none absolute inset-1 rounded-md border border-amber-500/30"})
     children))

(defui sound-toggle
  "Turns the music and sound effects on and off."
  [{:keys [class]}]
  (let [[muted? set-muted!] (use-state audio/muted?)]
    ($ gold-button {:class    (str "px-3 py-1 text-xl " class)
                    :title    (if muted? "Laita äänet päälle" "Laita äänet pois")
                    :sound    nil
                    :on-click (fn []
                                (let [m (not muted?)]
                                  (audio/set-muted! m)
                                  (set-muted! m)
                                  (when-not m (audio/play! :chime))))}
       (if muted? "🔇" "🎵"))))
