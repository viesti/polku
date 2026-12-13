(ns monster-boss.app
  (:require [monster-boss.game :as game]
            [polku.client.core :as polku]
            [uix.core :refer [$ defui use-effect use-ref]]
            [uix.dom]))

(defui world []
  (let [container (use-ref nil)]
    (use-effect
     (fn [] (game/start! @container))
     [])
    ($ :div {:ref container :class "absolute inset-0"})))

;; Bumped on every reload so the canvas loop restarts with the new code
(defonce reloads (atom 0))

(defui app [{:keys [reload]}]
  ($ :main {:class "fixed inset-0 overflow-hidden bg-slate-950 select-none"}
     ($ world {:key reload})
     ($ :div {:class "pointer-events-none absolute left-4 top-4 rounded-lg border border-slate-700/70 bg-slate-950/75 px-4 py-2.5 text-slate-100 shadow-lg backdrop-blur-xs"}
        ($ :h1 {:class "text-lg font-bold tracking-wide text-lime-300"} "Monster Boss")
        ($ :p {:class "mt-0.5 text-xs text-slate-300"} "← → Kävele  •  ↓ Kyykisty / hiivi  •  ↑ Hyppää / nappaa & heitä"))))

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
