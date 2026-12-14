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

(defui app [{:keys [reload]}]
  (let [[hud set-hud!] (use-state {:police-alert nil :sleeping false})]
    ($ :main {:class "fixed inset-0 overflow-hidden bg-slate-950 select-none"}
       ($ world {:key reload :on-hud! set-hud!})
       ($ :div {:class "pointer-events-none absolute left-4 top-4 rounded-lg border border-slate-700/70 bg-slate-950/75 px-4 py-2.5 text-slate-100 shadow-lg backdrop-blur-xs"}
          ($ :h1 {:class "text-lg font-bold tracking-wide text-lime-300"} "Monster Boss")
          ($ :p {:class "mt-0.5 text-xs text-slate-300"} "← → Kävele  •  ↓ Kyykisty / hiivi  •  ↑ Hyppää / nappaa & heitä"))
       (when-let [alert (:police-alert hud)]
         ($ :div {:class "pointer-events-none absolute right-4 top-4 flex items-center gap-2 rounded-lg border border-sky-400/50 bg-slate-950/80 px-3.5 py-2 text-sm font-semibold text-slate-100 shadow-lg backdrop-blur-xs"}
            ($ :span {:class "inline-block h-2.5 w-2.5 animate-pulse rounded-full bg-rose-500"})
            ($ :span {:class "inline-block h-2.5 w-2.5 animate-pulse rounded-full bg-sky-400"})
            ($ :span (if (= alert "arrived") "Poliisi paikalla!" "Poliisi hälytetty!"))))
       (when (:sleeping hud)
         ($ :div {:class "pointer-events-none absolute inset-x-0 top-1/4 flex justify-center"}
            ($ :div {:class "rounded-xl border border-cyan-400/60 bg-slate-950/85 px-6 py-3 text-center shadow-2xl backdrop-blur-xs"}
               ($ :p {:class "text-xl font-bold text-cyan-300"} "Zombi nukutettiin!")
               ($ :p {:class "mt-1 text-xs text-slate-300"} "Peli alkaa alusta...")))))))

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
