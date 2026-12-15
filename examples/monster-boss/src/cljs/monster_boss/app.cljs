(ns monster-boss.app
  (:require [monster-boss.game :as game]
            [polku.client.core :as polku]
            [uix.core :refer [$ defui use-effect use-ref use-state]]
            [uix.dom]))

(defui world [{:keys [on-hud!]}]
  (let [container (use-ref nil)]
    (use-effect
     (fn [] (game/start! @container on-hud!))
     [on-hud!])
    ($ :div {:ref container :class "absolute inset-0"})))

;; Bumped on every reload so the canvas loop restarts with the new code
(defonce reloads (atom 0))

(defn- monster-meta [monster]
  (case monster
    "vampire" {:label "Vampyyri"  :pill "border-rose-400/50 bg-rose-950/80 text-rose-300"}
    "slime"   {:label "Limapallo" :pill "border-emerald-400/50 bg-emerald-950/80 text-emerald-300"}
    {:label "Zombi" :pill "border-lime-400/50 bg-lime-950/80 text-lime-300"}))

(defui app [{:keys [reload]}]
  (let [[hud set-hud!] (use-state {:police-alert nil :police-count 0 :sleeping false :exploded false :driving false :car-hp nil :has-rifle false :monster "zombie"})
        {:keys [label pill]} (monster-meta (:monster hud))]
    ($ :main {:class "fixed inset-0 overflow-hidden bg-slate-950 select-none"}
       ($ world {:key reload :on-hud! set-hud!})
       ($ :div {:class "pointer-events-none absolute left-4 top-4 rounded-lg border border-slate-700/70 bg-slate-950/75 px-4 py-2.5 text-slate-100 shadow-lg backdrop-blur-xs"}
          ($ :div {:class "flex items-center gap-2"}
             ($ :h1 {:class "text-lg font-bold tracking-wide text-lime-300"} "Monster Boss")
             ($ :span {:class (str "rounded-full border px-2 py-0.5 text-[11px] font-semibold " pill)}
                label)
             (when (:has-rifle hud)
               ($ :span {:class "rounded-full border border-cyan-400/50 bg-cyan-950/80 px-2 py-0.5 text-[11px] font-semibold text-cyan-300"}
                  "Nukutuskivääri")))
          ($ :p {:class "mt-0.5 text-xs text-slate-300"}
             (cond
               (or (:sleeping hud) (:exploded hud))
               "← → Katsele katua  •  ↑ Aloita alusta"

               (:driving hud)
               "← → Aja poliisiautolla  •  ↓ Poistu autosta"

               :else
               "← → Kävele  •  ↓ Kyykisty / auto / kivääri  •  ↑ Hyppää / nappaa / vaihda")))
       (when-let [hp (:car-hp hud)]
         (let [bar-color (cond
                           (> hp 60) "bg-emerald-400"
                           (> hp 30) "bg-amber-400"
                           :else     "bg-rose-500 animate-pulse")]
           ($ :div {:class "pointer-events-none absolute left-1/2 top-4 -translate-x-1/2 rounded-lg border border-slate-700/80 bg-slate-950/80 px-4 py-2 shadow-lg backdrop-blur-xs"}
              ($ :div {:class "flex items-center justify-between gap-4 text-xs font-semibold text-slate-200"}
                 ($ :span "Poliisiauto")
                 ($ :span (str hp "%")))
              ($ :div {:class "mt-1.5 h-2.5 w-44 overflow-hidden rounded-full bg-slate-800"}
                 ($ :div {:class (str "h-full rounded-full transition-all duration-150 " bar-color)
                          :style {:width (str (max 0 (min 100 hp)) "%")}})))))
       (when-let [alert (:police-alert hud)]
         ($ :div {:class "pointer-events-none absolute right-4 top-4 flex items-center gap-2 rounded-lg border border-sky-400/50 bg-slate-950/80 px-3.5 py-2 text-sm font-semibold text-slate-100 shadow-lg backdrop-blur-xs"}
            ($ :span {:class "inline-block h-2.5 w-2.5 animate-pulse rounded-full bg-rose-500"})
            ($ :span {:class "inline-block h-2.5 w-2.5 animate-pulse rounded-full bg-sky-400"})
            ($ :span
               (cond
                 (and (= alert "arrived") (pos? (:police-count hud)))
                 (str "Poliiseja paikalla: " (:police-count hud))

                 (= alert "arrived")
                 "Poliisi paikalla!"

                 :else
                 "Poliisi hälytetty!"))))
       (when (:sleeping hud)
         ($ :div {:class "pointer-events-none absolute left-1/2 top-4 -translate-x-1/2"}
            ($ :div {:class "rounded-xl border border-cyan-400/60 bg-slate-950/85 px-5 py-2.5 text-center shadow-2xl backdrop-blur-xs"}
               ($ :p {:class "text-base font-bold text-cyan-300"} (str label " nukutettiin!"))
               ($ :p {:class "mt-0.5 text-xs text-slate-300"} "← → Katsele katua  •  ↑ Aloita alusta"))))
       (when (:exploded hud)
         ($ :div {:class "pointer-events-none absolute left-1/2 top-4 -translate-x-1/2"}
            ($ :div {:class "rounded-xl border border-orange-400/70 bg-slate-950/90 px-5 py-2.5 text-center shadow-2xl backdrop-blur-xs"}
               ($ :p {:class "text-base font-bold text-orange-400"} "Poliisiauto räjähti!")
               ($ :p {:class "mt-0.5 text-xs text-slate-300"} "← → Katsele katua  •  ↑ Aloita alusta")))))))

;; Polku server URL, set from POLKU_ENDPOINT in shadow-cljs.edn
(goog-define polku-endpoint "")

(defn- polku-url
  "POLKU_ENDPOINT when set, otherwise port 4977 on the host that served the page. Polku's own
  default is port 4777 (Mine Valley) and Roboland uses 4877."
  []
  (if (seq polku-endpoint)
    polku-endpoint
    (str js/location.protocol "//" (or (not-empty js/location.hostname) "localhost") ":4977")))

(defonce root
  (uix.dom/create-root (js/document.getElementById "app")))

(defn ^:dev/after-load render []
  (uix.dom/render-root ($ app {:reload (swap! reloads inc)}) root))

(defn init []
  (when ^boolean goog.DEBUG
    (polku/init {:lang      "en-US"
                 :languages ["en-US" "fi-FI"]
                 :endpoint  (polku-url)}))
  (render))
