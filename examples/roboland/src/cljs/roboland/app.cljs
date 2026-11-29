(ns roboland.app
  (:require [polku.client.core :as polku]
            [roboland.game :as game]
            [roboland.music :as music]
            [uix.core :refer [$ defui use-effect use-ref use-state]]
            [uix.dom]))

(defui world []
  (let [container (use-ref nil)]
    (use-effect
     (fn [] (game/start! @container))
     [])
    ($ :div {:ref container :class "absolute inset-0"})))

(defui music-button []
  (let [[muted? set-muted!] (use-state (music/muted?))]
    ($ :button {:class (str "absolute right-4 top-4 rounded-lg bg-slate-900/60 px-4 py-2 text-lg font-bold hover:bg-slate-900/80 "
                            (if muted? "text-slate-100/40 line-through" "text-slate-100"))
                :title (if muted? "Musiikki päälle" "Musiikki pois")
                :on-click #(do (.blur (.-currentTarget %)) (set-muted! (music/toggle-muted!)))}
       "♪ Musiikki")))

;; Bumped on every reload so the 3D world restarts with the new code
(defonce reloads (atom 0))

(defui app [{:keys [reload]}]
  ($ :main {:class "fixed inset-0 overflow-hidden bg-sky-200 select-none"}
     ($ world {:key reload})
     ($ music-button)
     ($ :div {:class "pointer-events-none absolute left-4 top-4 rounded-lg bg-slate-900/60 px-4 py-2 text-slate-100"}
        ($ :h1 {:class "text-2xl font-bold"} "Roboland")
        ($ :p {:class "text-sm opacity-80"} "Pidä hiiren nappia pohjassa ja osoita, minne robotti kävelee. Rullalla zoomaat, ja oikealla napilla (tai Option- tai Ctrl-näppäin pohjassa) vetämällä käännät kuvakulmaa."))))

;; Polku server URL, set from POLKU_ENDPOINT in shadow-cljs.edn
(goog-define polku-endpoint "")

(defn- polku-url
  "POLKU_ENDPOINT when set, otherwise port 4877 on the host that served the page. Polku's own
  default is port 4777, which Mine Valley uses."
  []
  (if (seq polku-endpoint)
    polku-endpoint
    (str js/location.protocol "//" (or (not-empty js/location.hostname) "localhost") ":4877")))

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
