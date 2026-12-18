(ns monster-boss.app
  (:require [monster-boss.game :as game]
            [monster-boss.sound :as sfx]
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
    "vampire" {:label "Vampyyri"  :gen "Vampyyrin"   :pill "border-rose-400/50 bg-rose-950/80 text-rose-300"}
    "slime"   {:label "Limapallo" :gen "Limapallon"  :pill "border-emerald-400/50 bg-emerald-950/80 text-emerald-300"}
    "ghost"   {:label "Kummitus"  :gen "Kummituksen" :pill "border-cyan-300/65 bg-cyan-950/85 text-cyan-200"}
    {:label "Zombi" :gen "Zombin" :pill "border-lime-400/50 bg-lime-950/80 text-lime-300"}))

(defn- boss-meta [kind]
  (case kind
    "snowman"   {:label "Iso lumiukko"     :icon "⛄"}
    "stickman"  {:label "Iso tikku-ukko"   :icon "✏️"}
    "mummy"     {:label "Suuri muumio"     :icon "🏺"}
    "apartment" {:label "Iso kerrostalo"   :icon "🏢"}
    "yeti"      {:label "Jeti"             :icon "🐾"}
    "blob"      {:label "Iso pallurahahmo" :icon "🎨"}
    "maharaja"  {:label "Mahtava maharadža" :icon "👑"}
    {:label "Iso kauhakaivuri" :icon "🚜"}))

(defn- detect-touch? []
  (or (> (or (.-maxTouchPoints js/navigator) 0) 0)
      (and (exists? js/window.matchMedia)
           (.-matches (.matchMedia js/window "(pointer: coarse)")))
      (js-in "ontouchstart" js/window)))

(defui arrow-svg [{:keys [dir]}]
  (let [path (case dir
               :left  "M15 6L9 12L15 18"
               :right "M9 6L15 12L9 18"
               :up    "M6 15L12 9L18 15"
               :down  "M6 9L12 15L18 9")]
    ($ :svg {:viewBox "0 0 24 24"
             :fill "none"
             :stroke "currentColor"
             :strokeWidth "2.75"
             :strokeLinecap "round"
             :strokeLinejoin "round"
             :class "h-8 w-8 pointer-events-none"}
       ($ :path {:d path}))))

(defui touch-controls []
  (let [[active-dir set-active-dir!] (use-state nil)
        [up-down? set-up-down!]      (use-state false)
        [down-down? set-down-down!]  (use-state false)
        dir-ptr                      (use-ref nil)
        up-ptr                       (use-ref nil)
        down-ptr                     (use-ref nil)
        apply-dir!                   (fn [d]
                                       (game/set-virtual-key! :left (= d :left))
                                       (game/set-virtual-key! :right (= d :right))
                                       (set-active-dir! d))
        dir-from-event               (fn [^js e]
                                       (let [rect (.getBoundingClientRect (.-currentTarget e))
                                             mid  (+ (.-left rect) (* (.-width rect) 0.5))]
                                         (if (< (.-clientX e) mid) :left :right)))
        btn-base                     "flex h-16 w-16 items-center justify-center rounded-2xl border backdrop-blur-xs transition-all duration-75 select-none touch-none "
        btn-idle                     "border-white/25 bg-slate-950/35 text-white/85 shadow-md"
        btn-pressed                  "border-lime-300/80 bg-lime-400/25 text-lime-200 scale-95 shadow-lg"]
    (use-effect
     (fn []
       (fn []
         (game/clear-virtual-keys!)))
     [])
    ($ :<>
       ;; Left thumb zone: ← and → with smooth thumb sliding across both arrows
       ($ :div
          {:class "fixed bottom-16 left-4 z-20 flex items-center gap-3 select-none touch-none"
           :style {:WebkitTouchCallout "none"}
           :on-context-menu (fn [^js e] (.preventDefault e))
           :on-pointer-down (fn [^js e]
                              (.preventDefault e)
                              (reset! dir-ptr (.-pointerId e))
                              (try (.setPointerCapture (.-currentTarget e) (.-pointerId e)) (catch :default _ nil))
                              (apply-dir! (dir-from-event e)))
           :on-pointer-move (fn [^js e]
                              (when (= @dir-ptr (.-pointerId e))
                                (.preventDefault e)
                                (apply-dir! (dir-from-event e))))
           :on-pointer-up (fn [^js e]
                            (when (= @dir-ptr (.-pointerId e))
                              (reset! dir-ptr nil)
                              (apply-dir! nil)))
           :on-pointer-cancel (fn [^js e]
                                (when (= @dir-ptr (.-pointerId e))
                                  (reset! dir-ptr nil)
                                  (apply-dir! nil)))
           :on-lost-pointer-capture (fn [^js e]
                                      (when (= @dir-ptr (.-pointerId e))
                                        (reset! dir-ptr nil)
                                        (apply-dir! nil)))}
          ($ :div {:role "button"
                   :aria-label "Liiku vasemmalle"
                   :class (str btn-base (if (= active-dir :left) btn-pressed btn-idle))}
             ($ arrow-svg {:dir :left}))
          ($ :div {:role "button"
                   :aria-label "Liiku oikealle"
                   :class (str btn-base (if (= active-dir :right) btn-pressed btn-idle))}
             ($ arrow-svg {:dir :right})))

       ;; Right thumb zone: ↓ (crouch/car/rifle/dumpster) and ↑ (jump/grab/throw/switch/restart)
       ($ :div
          {:class "fixed bottom-16 right-4 z-20 flex items-center gap-3 select-none touch-none"
           :style {:WebkitTouchCallout "none"}
           :on-context-menu (fn [^js e] (.preventDefault e))}
          ($ :div {:role "button"
                   :aria-label "Kyykisty tai käytä"
                   :class (str btn-base (if down-down? btn-pressed btn-idle))
                   :on-pointer-down (fn [^js e]
                                      (.preventDefault e)
                                      (reset! down-ptr (.-pointerId e))
                                      (try (.setPointerCapture (.-currentTarget e) (.-pointerId e)) (catch :default _ nil))
                                      (game/set-virtual-key! :down true)
                                      (set-down-down! true))
                   :on-pointer-up (fn [^js e]
                                    (when (= @down-ptr (.-pointerId e))
                                      (reset! down-ptr nil)
                                      (game/set-virtual-key! :down false)
                                      (set-down-down! false)))
                   :on-pointer-cancel (fn [^js e]
                                        (when (= @down-ptr (.-pointerId e))
                                          (reset! down-ptr nil)
                                          (game/set-virtual-key! :down false)
                                          (set-down-down! false)))
                   :on-lost-pointer-capture (fn [^js e]
                                              (when (= @down-ptr (.-pointerId e))
                                                (reset! down-ptr nil)
                                                (game/set-virtual-key! :down false)
                                                (set-down-down! false)))}
             ($ arrow-svg {:dir :down}))
          ($ :div {:role "button"
                   :aria-label "Hyppää tai nappaa"
                   :class (str btn-base (if up-down? btn-pressed btn-idle))
                   :on-pointer-down (fn [^js e]
                                      (.preventDefault e)
                                      (reset! up-ptr (.-pointerId e))
                                      (try (.setPointerCapture (.-currentTarget e) (.-pointerId e)) (catch :default _ nil))
                                      (game/set-virtual-key! :up true)
                                      (set-up-down! true))
                   :on-pointer-up (fn [^js e]
                                    (when (= @up-ptr (.-pointerId e))
                                      (reset! up-ptr nil)
                                      (game/set-virtual-key! :up false)
                                      (set-up-down! false)))
                   :on-pointer-cancel (fn [^js e]
                                        (when (= @up-ptr (.-pointerId e))
                                          (reset! up-ptr nil)
                                          (game/set-virtual-key! :up false)
                                          (set-up-down! false)))
                   :on-lost-pointer-capture (fn [^js e]
                                              (when (= @up-ptr (.-pointerId e))
                                                (reset! up-ptr nil)
                                                (game/set-virtual-key! :up false)
                                                (set-up-down! false)))}
             ($ arrow-svg {:dir :up}))))))

(def ^:private worlds
  [{:id "city"    :label "Kaupunki"  :icon "🏙️" :desc "Yökaupunki, poliisiautot ja roskakorit"}
   {:id "winter"  :label "Talvi"     :icon "❄️" :desc "Revontulet, poliisireet, tonttulakit ja lumikasat"}
   {:id "drawing" :label "Piirustus" :icon "✏️" :desc "Piirustuspaperi, töherrykset ja piirretyt neliöt"}
   {:id "desert"  :label "Aavikko"   :icon "🐪" :desc "Hiekkadyynit, poliisikamelit, aavikkopuvut ja muumio"}])

(def ^:private map-pieces-meta
  [{:kind "excavator" :quad "Luode"  :world "Kaupunki"  :boss "Iso kauhakaivuri" :icon "🚜"
    :path "M8 46 Q24 38 42 40 T76 26 L92 26"}
   {:kind "snowman"   :quad "Koillinen" :world "Talvi"  :boss "Iso lumiukko"     :icon "⛄"
    :path "M4 26 Q28 24 46 38 T80 50 L92 50"}
   {:kind "stickman"  :quad "Lounas" :world "Piirustus" :boss "Iso tikku-ukko"   :icon "✏️"
    :path "M10 14 Q28 34 52 28 T88 42"}
   {:kind "mummy"     :quad "Kaakko" :world "Aavikko"   :boss "Suuri muumio"     :icon "🏺"
    :path "M6 42 Q34 40 54 24 L76 24"}])

(defui secret-map-modal [{:keys [map-pieces on-close! on-start-story!]}]
  (let [collected-cnt (count map-pieces)
        complete?     (>= collected-cnt 4)]
    ($ :div {:class "pointer-events-auto fixed inset-0 z-40 flex items-center justify-center bg-slate-950/75 p-4 backdrop-blur-xs"
             :on-pointer-down (fn [^js e]
                                (when (= (.-target e) (.-currentTarget e))
                                  (on-close!)))}
       ($ :div {:role "dialog"
                :aria-modal "true"
                :aria-label "Salainen kartta"
                :class (str "w-full max-w-md rounded-2xl border bg-slate-950/95 p-4 text-slate-100 shadow-2xl "
                            (if complete? "border-emerald-400/75" "border-amber-400/50"))}
          ;; Modal header
          ($ :div {:class "mb-3 flex items-center justify-between gap-2"}
             ($ :div {:class "flex items-center gap-2"}
                ($ :span {:aria-hidden "true" :class "text-xl"} "🗺️")
                ($ :div
                   ($ :h2 {:class "text-sm font-extrabold tracking-wide text-amber-200"}
                      (if complete? "Salainen kartta — VALMIS!" "Salainen kartta"))
                   ($ :p {:class "text-[11px] text-slate-400"}
                      (str "Kerätyt kartan palaset: " collected-cnt " / 4"))))
             ($ :button
                {:type "button"
                 :aria-label "Sulje kartta"
                 :on-click (fn [^js e]
                             (.stopPropagation e)
                             (on-close!))
                 :class "cursor-pointer rounded-lg px-2 py-1 text-xs font-bold text-slate-400 hover:bg-slate-800 hover:text-slate-100"}
                "✕"))
          ;; 2x2 assembled parchment map puzzle grid
          ($ :div {:class (str "relative grid grid-cols-2 gap-1.5 rounded-xl border p-2 "
                               (if complete?
                                 "border-emerald-400/60 bg-amber-950/35"
                                 "border-slate-700/80 bg-slate-900/90"))}
             (for [{:keys [kind world boss icon path]} map-pieces-meta]
               (let [owned? (contains? map-pieces kind)]
                 ($ :div
                    {:key kind
                     :class (str "relative overflow-hidden rounded-lg border p-2.5 transition-all "
                                 (if owned?
                                   "border-amber-300/70 bg-amber-900/40 text-amber-50 shadow-inner"
                                   "border-dashed border-slate-700 bg-slate-950/80 text-slate-500"))}
                    ;; Subtle parchment trail SVG inside collected map pieces
                    (when owned?
                      ($ :svg {:viewBox "0 0 96 60"
                               :fill "none"
                               :aria-hidden "true"
                               :class "pointer-events-none absolute inset-0 h-full w-full opacity-35"}
                         ($ :path {:d path
                                   :stroke "#fde68a"
                                   :strokeWidth "2.5"
                                   :strokeDasharray "5 4"
                                   :strokeLinecap "round"})
                         (when (= kind "mummy")
                           ($ :g
                              ($ :circle {:cx 76 :cy 24 :r 7 :stroke "#34d399" :strokeWidth "2"})
                              ($ :path {:d "M72 20 L80 28 M80 20 L72 28" :stroke "#34d399" :strokeWidth "2"})))))
                    ($ :div {:class "relative z-10 flex items-start justify-between gap-1"}
                       ($ :span {:aria-hidden "true" :class "text-lg leading-none"} (if owned? icon "❓"))
                       ($ :span {:class (str "rounded-full px-1.5 py-0.5 text-[10px] font-bold "
                                             (if owned?
                                               "bg-emerald-500/25 text-emerald-300"
                                               "bg-slate-800 text-slate-400"))}
                          (if owned? "✓ Saatu" "Puuttuu")))
                    ($ :p {:class (str "relative z-10 mt-1.5 text-xs font-bold "
                                       (if owned? "text-amber-100" "text-slate-300"))}
                       world)
                    ($ :p {:class (str "relative z-10 text-[11px] "
                                       (if owned? "text-amber-200/85" "text-slate-500"))}
                       (if owned? boss (str "Kukista: " boss))))))
             ;; Center secret factory pin glowing once all 4 pieces connect!
             (when complete?
               ($ :div {:class "pointer-events-none absolute left-1/2 top-1/2 z-20 -translate-x-1/2 -translate-y-1/2 rounded-full border-2 border-emerald-300 bg-slate-950/95 px-2.5 py-1 text-xs font-extrabold text-cyan-200 shadow-lg"}
                  "👻 Tehdas")))
          ;; Footer: either launch Story Mode or explain how to gather the remaining pieces
          (if complete?
            ($ :div {:class "mt-3 flex flex-col gap-2"}
               ($ :p {:class "text-center text-xs font-semibold text-emerald-300"}
                  "Kaikki 4 kartan palasta koossa! Salaisen kummitustehtaan reitti paljastui!")
               ($ :button
                  {:type "button"
                   :on-click (fn [^js e]
                               (.stopPropagation e)
                               (on-start-story! e))
                   :class "flex w-full cursor-pointer items-center justify-center gap-2 rounded-xl border border-cyan-300/80 bg-cyan-900/80 px-4 py-2.5 text-sm font-extrabold text-cyan-100 shadow-lg transition-colors hover:bg-cyan-800/90"}
                  ($ :span {:aria-hidden "true"} "👻")
                  ($ :span "Aloita Tarinamoodi")))
            ($ :p {:class "mt-3 text-center text-[11px] leading-relaxed text-slate-300"}
               "Kukista kunkin maailman pomo saadaksesi sen kartan palasen. Pois lähteneeltä pomolta palaa ei saa — kerää kaikki 4 avataksesi Tarinamoodin!"))))))

(def ^:private teleporter-pieces-meta
  [{:kind "apartment" :world "Kaupunki"  :boss "Iso kerrostalo"    :part "Energiaydin"   :icon "🏢"}
   {:kind "yeti"      :world "Talvi"     :boss "Jeti"              :part "Jääkela"       :icon "🐾"}
   {:kind "blob"      :world "Piirustus" :boss "Iso pallurahahmo"  :part "Piirrospiiri"  :icon "🎨"}
   {:kind "maharaja"  :world "Aavikko"   :boss "Mahtava maharadža" :part "Kultaportaali" :icon "👑"}])

(defui teleporter-modal [{:keys [tp-pieces on-close! on-start-teleport!]}]
  (let [collected-cnt (count tp-pieces)
        complete?     (>= collected-cnt 4)]
    ($ :div {:class "pointer-events-auto fixed inset-0 z-40 flex items-center justify-center bg-slate-950/78 p-4 backdrop-blur-xs"
             :on-pointer-down (fn [^js e]
                                (when (= (.-target e) (.-currentTarget e))
                                  (on-close!)))}
       ($ :div {:role "dialog"
                :aria-modal "true"
                :aria-label "Teleportti"
                :class (str "w-full max-w-md rounded-2xl border bg-slate-950/95 p-4 text-slate-100 shadow-2xl "
                            (if complete? "border-fuchsia-400/80" "border-violet-400/55"))}
          ;; Modal header
          ($ :div {:class "mb-3 flex items-center justify-between gap-2"}
             ($ :div {:class "flex items-center gap-2"}
                ($ :span {:aria-hidden "true" :class "text-xl"} "🌀")
                ($ :div
                   ($ :h2 {:class "text-sm font-extrabold tracking-wide text-fuchsia-200"}
                      (if complete? "Teleportti — VALMIS!" "Teleportti"))
                   ($ :p {:class "text-[11px] text-slate-400"}
                      (str "Kerätyt teleportin palaset: " collected-cnt " / 4"))))
             ($ :button
                {:type "button"
                 :aria-label "Sulje teleportti"
                 :on-click (fn [^js e]
                             (.stopPropagation e)
                             (on-close!))
                 :class "cursor-pointer rounded-lg px-2 py-1 text-xs font-bold text-slate-400 hover:bg-slate-800 hover:text-slate-100"}
                "✕"))
          ;; 2x2 glowing sci-fi Teleporter assembly grid
          ($ :div {:class (str "relative grid grid-cols-2 gap-1.5 rounded-xl border p-2 "
                               (if complete?
                                 "border-fuchsia-400/65 bg-violet-950/40"
                                 "border-slate-700/80 bg-slate-900/90"))}
             (for [{:keys [kind world boss part icon]} teleporter-pieces-meta]
               (let [owned? (contains? tp-pieces kind)]
                 ($ :div
                    {:key kind
                     :class (str "relative overflow-hidden rounded-lg border p-2.5 transition-all "
                                 (if owned?
                                   "border-fuchsia-300/70 bg-violet-900/45 text-fuchsia-50 shadow-inner"
                                   "border-dashed border-slate-700 bg-slate-950/80 text-slate-500"))}
                    ($ :div {:class "relative z-10 flex items-start justify-between gap-1"}
                       ($ :span {:aria-hidden "true" :class "text-lg leading-none"} (if owned? icon "❓"))
                       ($ :span {:class (str "rounded-full px-1.5 py-0.5 text-[10px] font-bold "
                                             (if owned?
                                               "bg-cyan-400/25 text-cyan-200"
                                               "bg-slate-800 text-slate-400"))}
                          (if owned? "✓ Saatu" "Puuttuu")))
                    ($ :p {:class (str "relative z-10 mt-1.5 text-xs font-bold "
                                       (if owned? "text-fuchsia-100" "text-slate-300"))}
                       (str world " — " part))
                    ($ :p {:class (str "relative z-10 text-[11px] "
                                       (if owned? "text-cyan-200/85" "text-slate-500"))}
                       (if owned? boss (str "Kukista: " boss))))))
             ;; Center swirling portal badge once all 4 pieces connect!
             (when complete?
               ($ :div {:class "pointer-events-none absolute left-1/2 top-1/2 z-20 -translate-x-1/2 -translate-y-1/2 rounded-full border-2 border-cyan-300 bg-violet-950/95 px-2.5 py-1 text-xs font-extrabold text-fuchsia-200 shadow-lg"}
                  "🌀 Tehdas")))
          ;; Footer: either launch Teleporter Cutscene + Chapter 6, or explain how to gather the remaining pieces
          (if complete?
            ($ :div {:class "mt-3 flex flex-col gap-2"}
               ($ :p {:class "text-center text-xs font-semibold text-fuchsia-300"}
                  "Kaikki 4 teleportin palasta koossa! Portaali kammottavalle tehtaalle on käynnistynyt!")
               ($ :button
                  {:type "button"
                   :on-click (fn [^js e]
                               (.stopPropagation e)
                               (on-start-teleport! e))
                   :class "flex w-full cursor-pointer items-center justify-center gap-2 rounded-xl border border-fuchsia-300/85 bg-violet-800/90 px-4 py-2.5 text-sm font-extrabold text-white shadow-lg transition-colors hover:bg-violet-700"}
                  ($ :span {:aria-hidden "true"} "🌀")
                  ($ :span "Astu teleporttiin! (Jatka tarinaa)")))
            ($ :p {:class "mt-3 text-center text-[11px] leading-relaxed text-slate-300"}
               "Kukista kaikkien 4 maailman uudet pomot saadaksesi niiden teleportin palaset — kun teleportti on valmis (4/4), Tarinamoodi saa jatkoa!"))))))

(def ^:private story-chapters-meta
  [{:ch 1 :part 1 :req nil :icon "👻" :title "Luku 1: Kammottava tehdas"
    :desc "Pakene lasikapseleiden tehtaalta väistellen lasereita ja drooneja."}
   {:ch 2 :part 1 :req 1   :icon "🌲" :title "Luku 2: Pimeä yömetsä"
    :desc "Kulje pimeän kuutamoisen metsän läpi takaisin tehtaan sivuovelle."}
   {:ch 3 :part 1 :req 2   :icon "⚡" :title "Luku 3: Paluu tehtaalle"
    :desc "Hiivi takaisin tehtaan sisälle ja vapauta vangitut kummitukset."}
   {:ch 5 :part 1 :req 3   :icon "🤖" :title "Luku 4: Tuhodroidit"
    :desc "Johdata kummitukset ulkona isokätisten pyörätuhodroidien ohi kummitustaloon."}
   {:ch 6 :part 1 :req 5   :icon "🏚️" :title "Luku 5: Ilkeät ihmiset uhkaavat kummitustalon hirviöitä"
    :desc "Väistele hidastavia seittejä sekä taskulampuilla ja nukutuskivääreillä varustettuja ihmisiä kummitustalossa."}
   {:ch 9 :part 2 :req :tp :icon "🌀" :title "Luku 6: Takaisin kammottavalla tehtaalla"
    :desc "Teleportti veti Kummituksen takaisin tehtaalle! Selviä violeteista lasereista ja drooneista tehtaan uloskäynnille."}
   {:ch 10 :part 2 :req 9  :icon "🦉" :title "Luku 7: Huuhkajien yömetsä"
    :desc "Palaa omin neuvoin pimeän yömetsän läpi! Varo piikkioksia, violetteja ansoja ja drooneja sekä puiden oksilta syöksyviä huuhkajia."}])

(defui story-chapters-modal [{:keys [completed-set tp-complete? current-ch in-story? on-select! on-close!]}]
  (let [initial-part (if (and in-story? (or (= current-ch 8) (= current-ch 9) (= current-ch 10) (= current-ch 11))) 2 1)
        [active-part set-active-part!] (use-state initial-part)
        part1-chs    (filter #(= (:part %) 1) story-chapters-meta)
        part2-chs    (filter #(= (:part %) 2) story-chapters-meta)
        part1-done   (count (filter #(contains? completed-set (:ch %)) part1-chs))
        part2-done   (count (filter #(contains? completed-set (:ch %)) part2-chs))
        done-count   (+ part1-done part2-done)
        visible-chs  (if (= active-part 2) part2-chs part1-chs)
        cut12-open?  (contains? completed-set 1)
        cut-open?    (contains? completed-set 3)
        cut7-open?   (contains? completed-set 6)
        cut11-open?  (and tp-complete? (contains? completed-set 10))]
    ($ :div {:class "pointer-events-auto fixed inset-0 z-40 flex items-center justify-center bg-slate-950/78 p-4 backdrop-blur-xs"
             :on-pointer-down (fn [^js e]
                                (when (= (.-target e) (.-currentTarget e))
                                  (on-close!)))}
       ($ :div {:role "dialog"
                :aria-modal "true"
                :aria-label "Tarinamoodin tasovalikko"
                :class (str "max-h-[86vh] w-full max-w-md overflow-y-auto rounded-2xl border bg-slate-950/96 p-4 text-slate-100 shadow-2xl "
                            (if (= active-part 2) "border-fuchsia-400/70" "border-cyan-400/65"))}
          ;; Modal header
          ($ :div {:class "mb-3 flex items-center justify-between gap-2"}
             ($ :div {:class "flex items-center gap-2"}
                ($ :span {:aria-hidden "true" :class "text-xl"} "📖")
                ($ :div
                   ($ :h2 {:class "text-sm font-extrabold tracking-wide text-cyan-200"}
                      "Tarinamoodi — Tasovalikko")
                   ($ :p {:class "text-[11px] text-slate-400"}
                      (str "Läpäistyt tasot: " done-count " / " (count story-chapters-meta)))))
             ($ :button
                {:type "button"
                 :aria-label "Sulje tasovalikko"
                 :on-click (fn [^js e]
                             (.stopPropagation e)
                             (on-close!))
                 :class "cursor-pointer rounded-lg px-2 py-1 text-xs font-bold text-slate-400 hover:bg-slate-800 hover:text-slate-100"}
                "✕"))
          ;; Part 1 / Part 2 section tabs
          ($ :div {:role "tablist"
                   :aria-label "Tarinamoodin osat"
                   :class "mb-3 grid grid-cols-2 gap-2 rounded-xl border border-slate-800 bg-slate-900/75 p-1"}
             ($ :button
                {:type "button"
                 :role "tab"
                 :aria-selected (= active-part 1)
                 :on-click (fn [^js e]
                             (.stopPropagation e)
                             (set-active-part! 1))
                 :class (str "flex cursor-pointer items-center justify-center gap-2 rounded-lg border px-3 py-2 text-xs font-extrabold transition-colors "
                             (if (= active-part 1)
                               "border-cyan-300/85 bg-cyan-950/90 text-cyan-100 shadow-md"
                               "border-transparent bg-transparent text-slate-400 hover:bg-slate-800/70 hover:text-slate-200"))}
                ($ :span {:aria-hidden "true"} "👻")
                ($ :span "Osa 1")
                ($ :span {:class (str "rounded-full px-1.5 py-0.5 text-[10px] font-bold "
                                      (if (= active-part 1) "bg-cyan-400/25 text-cyan-200" "bg-slate-800 text-slate-400"))}
                   (str part1-done "/" (count part1-chs))))
             ($ :button
                {:type "button"
                 :role "tab"
                 :aria-selected (= active-part 2)
                 :on-click (fn [^js e]
                             (.stopPropagation e)
                             (set-active-part! 2))
                 :class (str "flex cursor-pointer items-center justify-center gap-2 rounded-lg border px-3 py-2 text-xs font-extrabold transition-colors "
                             (if (= active-part 2)
                               "border-fuchsia-300/85 bg-violet-950/90 text-fuchsia-100 shadow-md"
                               "border-transparent bg-transparent text-slate-400 hover:bg-slate-800/70 hover:text-slate-200"))}
                ($ :span {:aria-hidden "true"} (if tp-complete? "🌀" "🔒"))
                ($ :span "Osa 2")
                ($ :span {:class (str "rounded-full px-1.5 py-0.5 text-[10px] font-bold "
                                      (if (= active-part 2) "bg-fuchsia-400/25 text-fuchsia-200" "bg-slate-800 text-slate-400"))}
                   (if tp-complete? (str part2-done "/" (count part2-chs)) "Lukittu"))))
          ;; Active Part chapter & cutscene cards
          ($ :div {:class "flex flex-col gap-2"}
             (for [{:keys [ch req icon title desc]} visible-chs]
               (let [done?     (contains? completed-set ch)
                     unlocked? (cond
                                 (nil? req) true
                                 (= req :tp) tp-complete?
                                 :else (contains? completed-set req))
                     active?   (and in-story? (= current-ch ch))]
                 ($ :div {:key ch :class "flex flex-col gap-1.5"}
                    ;; Optional replayable Forest Rest Cutscene right before Luku 2 when Luku 1 is completed
                    (when (and (= ch 2) cut12-open?)
                      ($ :button
                         {:type "button"
                          :on-click (fn [^js e]
                                      (.stopPropagation e)
                                      (on-select! 12 e))
                          :class "flex w-full cursor-pointer items-center justify-between gap-2 rounded-lg border border-cyan-400/50 bg-cyan-950/40 px-3 py-1.5 text-left transition-colors hover:border-cyan-300/80 hover:bg-cyan-900/50"}
                         ($ :div {:class "flex items-center gap-2"}
                            ($ :span {:aria-hidden "true" :class "text-sm"} "🎬")
                            ($ :span {:class "text-xs font-bold text-cyan-200"}
                               "Välianimaatio: Lepotauko metsässä"))
                         ($ :span {:class "rounded-full bg-cyan-400/20 px-2 py-0.5 text-[10px] font-bold text-cyan-200"}
                            "Katso")))
                    ;; Optional replayable Villain Cutscene banner right before Luku 4 when Luku 3 is completed
                    (when (and (= ch 5) cut-open?)
                      ($ :button
                         {:type "button"
                          :on-click (fn [^js e]
                                      (.stopPropagation e)
                                      (on-select! 4 e))
                          :class "flex w-full cursor-pointer items-center justify-between gap-2 rounded-lg border border-amber-400/50 bg-amber-950/40 px-3 py-1.5 text-left transition-colors hover:border-amber-300/80 hover:bg-amber-900/50"}
                         ($ :div {:class "flex items-center gap-2"}
                            ($ :span {:aria-hidden "true" :class "text-sm"} "🎬")
                            ($ :span {:class "text-xs font-bold text-amber-200"}
                               "Välianimaatio: Pahiksen sali"))
                         ($ :span {:class "rounded-full bg-amber-400/20 px-2 py-0.5 text-[10px] font-bold text-amber-200"}
                            "Katso")))
                    ;; Part 2 opens with the Teleporter Cutscene right before Luku 6!
                    (when (and (= ch 9) tp-complete?)
                      ($ :button
                         {:type "button"
                          :on-click (fn [^js e]
                                      (.stopPropagation e)
                                      (on-select! 8 e))
                          :class "flex w-full cursor-pointer items-center justify-between gap-2 rounded-lg border border-fuchsia-400/65 bg-violet-950/50 px-3 py-1.5 text-left transition-colors hover:border-fuchsia-300/90 hover:bg-violet-900/60"}
                         ($ :div {:class "flex items-center gap-2"}
                            ($ :span {:aria-hidden "true" :class "text-sm"} "🌀")
                            ($ :span {:class "text-xs font-bold text-fuchsia-200"}
                               "Välianimaatio: Teleportti tehtaalle"))
                         ($ :span {:class "rounded-full bg-fuchsia-400/20 px-2 py-0.5 text-[10px] font-bold text-fuchsia-200"}
                            "Katso")))
                    ($ :button
                       {:type "button"
                        :disabled (not unlocked?)
                        :on-click (fn [^js e]
                                    (.stopPropagation e)
                                    (when unlocked?
                                      (on-select! ch e)))
                        :class (str "flex w-full items-center gap-3 rounded-xl border px-3.5 py-2.5 text-left transition-all "
                                    (cond
                                      (not unlocked?)
                                      "cursor-not-allowed border-dashed border-slate-700/80 bg-slate-900/50 opacity-55"

                                      (and active? (= active-part 2))
                                      "cursor-pointer border-fuchsia-300 bg-violet-950/85 text-white shadow-md"

                                      active?
                                      "cursor-pointer border-cyan-300 bg-cyan-950/80 text-white shadow-md"

                                      done?
                                      "cursor-pointer border-emerald-400/55 bg-emerald-950/35 text-slate-100 hover:border-emerald-300 hover:bg-emerald-950/60"

                                      (= active-part 2)
                                      "cursor-pointer border-fuchsia-400/70 bg-violet-950/45 text-white hover:border-fuchsia-300 hover:bg-violet-900/65"

                                      :else
                                      "cursor-pointer border-cyan-400/70 bg-cyan-950/45 text-white hover:border-cyan-300 hover:bg-cyan-900/65"))}
                       ($ :span {:aria-hidden "true" :class "text-2xl leading-none"}
                          (if unlocked? icon "🔒"))
                       ($ :div {:class "min-w-0 flex-1"}
                          ($ :div {:class "flex items-center justify-between gap-2"}
                             ($ :span {:class "text-sm font-bold"} title)
                             ($ :span {:class (str "shrink-0 rounded-full px-2 py-0.5 text-[10px] font-extrabold "
                                                   (cond
                                                     done?             "bg-emerald-500/25 text-emerald-300"
                                                     (and unlocked? (= active-part 2)) "bg-fuchsia-400/25 text-fuchsia-200"
                                                     unlocked?         "bg-cyan-400/25 text-cyan-200"
                                                     :else             "bg-slate-800 text-slate-400"))}
                                (cond
                                  done?     "✓ Läpäisty"
                                  unlocked? "▶ Pelaa"
                                  :else     "Lukittu")))
                          ($ :p {:class "mt-0.5 text-[11px] leading-snug text-slate-300/85"}
                             (cond
                               unlocked?   desc
                               (= req :tp) "Kerää kaikki 4 teleportin palasta uusilta pomoilta avataksesi tämän tason."
                               :else       "Läpäise edellinen luku avataksesi tämän tason.")))))))
             ;; Part 1 ends with the Finale Cutscene (Kummitus meets Zombie, Vampire & Slime!)
             (when (and (= active-part 1) cut7-open?)
               ($ :button
                  {:type "button"
                   :on-click (fn [^js e]
                               (.stopPropagation e)
                               (on-select! 7 e))
                   :class "flex w-full cursor-pointer items-center justify-between gap-2 rounded-lg border border-emerald-400/65 bg-emerald-950/45 px-3 py-2 text-left transition-colors hover:border-emerald-300/90 hover:bg-emerald-900/55"}
                  ($ :div {:class "flex items-center gap-2"}
                     ($ :span {:aria-hidden "true" :class "text-sm"} "🎬")
                     ($ :span {:class "text-xs font-bold text-emerald-200"}
                        "Loppuvälianimaatio: Kummitus tapaa hirviötiimin!"))
                  ($ :span {:class "rounded-full bg-emerald-400/20 px-2 py-0.5 text-[10px] font-bold text-emerald-200"}
                     "Katso")))
             ;; Part 2 continues after Luku 7 with the Squad Search Cutscene!
             (when (and (= active-part 2) cut11-open?)
               ($ :button
                  {:type "button"
                   :on-click (fn [^js e]
                               (.stopPropagation e)
                               (on-select! 11 e))
                   :class "flex w-full cursor-pointer items-center justify-between gap-2 rounded-lg border border-amber-400/65 bg-amber-950/45 px-3 py-2 text-left transition-colors hover:border-amber-300/90 hover:bg-amber-900/55"}
                  ($ :div {:class "flex items-center gap-2"}
                     ($ :span {:aria-hidden "true" :class "text-sm"} "🔦")
                     ($ :span {:class "text-xs font-bold text-amber-200"}
                        "Välianimaatio: Hirviötiimi etsii Kummitusta!"))
                  ($ :span {:class "rounded-full bg-amber-400/20 px-2 py-0.5 text-[10px] font-bold text-amber-200"}
                     "Katso"))))
          ($ :p {:class (str "mt-3 text-center text-[11px] "
                             (cond
                               (= active-part 2) "font-semibold text-fuchsia-300"
                               cut7-open?        "font-semibold text-cyan-300"
                               :else             "text-slate-400"))}
             (cond
               (and (= active-part 2) (not tp-complete?))
               "🌀 Kukista kaikkien 4 maailman uudet pomot saadaksesi 4/4 teleportin palasta ja avataksesi Osa 2:n!"

               (= active-part 2)
               "🌀 Osa 2 — Teleportti veti Kummituksen takaisin violetin tehtaan syövereihin!"

               cut7-open?
               "👻 Osa 1 läpäisty! Kummitus on nyt mukana kaikissa tavallisissa maailmoissa — katso Osa 2 yläotsikosta!"

               :else
               "Klikkaa mitä tahansa läpäistyä tai avattua tasoa pelataksesi suoraan siitä!"))))))

(defui news-anchor-svg [{:keys [talking? urgent?]}]
  ($ :svg {:viewBox "0 0 28 28"
           :shapeRendering "crispEdges"
           :class "h-14 w-14 shrink-0"}
     ;; Studio backdrop & subtle world map dots
     ($ :rect {:x 0 :y 0 :width 28 :height 28 :fill (if urgent? "#261224" "#10203d")})
     ($ :rect {:x 0 :y 0 :width 28 :height 19 :fill (if urgent? "#3b1730" "#163059")})
     ($ :rect {:x 2 :y 4 :width 5 :height 2 :fill (if urgent? "#6e2646" "#254c85")})
     ($ :rect {:x 3 :y 6 :width 3 :height 2 :fill (if urgent? "#6e2646" "#254c85")})
     ($ :rect {:x 20 :y 5 :width 6 :height 2 :fill (if urgent? "#6e2646" "#254c85")})
     ($ :rect {:x 21 :y 7 :width 4 :height 2 :fill (if urgent? "#6e2646" "#254c85")})
     ($ :rect {:x 19 :y 11 :width 5 :height 2 :fill (if urgent? "#6e2646" "#254c85")})
     ;; Reporter shoulders, suit jacket, crisp white shirt & bright red tie
     ($ :rect {:x 6 :y 15 :width 16 :height 7 :fill "#1f293d"})
     ($ :rect {:x 7 :y 15 :width 14 :height 2 :fill "#2d3b57"})
     ($ :rect {:x 11 :y 15 :width 6 :height 6 :fill "#f1f5f9"})
     ($ :rect {:x 13 :y 16 :width 2 :height 5 :fill "#e11d48"})
     ;; Neck & head
     ($ :rect {:x 12 :y 13 :width 4 :height 2 :fill "#d4a17e"})
     ($ :rect {:x 9 :y 5 :width 10 :height 9 :fill "#f2c6a0"})
     ($ :rect {:x 9 :y 5 :width 2 :height 9 :fill "#d9ab84"})
     ;; Smart news-anchor hair
     ($ :rect {:x 8 :y 3 :width 12 :height 3 :fill "#38251a"})
     ($ :rect {:x 8 :y 6 :width 2 :height 4 :fill "#38251a"})
     ($ :rect {:x 18 :y 5 :width 2 :height 3 :fill "#38251a"})
     ($ :rect {:x 10 :y 4 :width 6 :height 1 :fill "#593d2b"})
     ;; Expressive eyes & eyebrows
     ($ :rect {:x 11 :y 7 :width 2 :height 1 :fill "#2b1d14"})
     ($ :rect {:x 15 :y 7 :width 2 :height 1 :fill "#2b1d14"})
     ($ :rect {:x 11 :y 8 :width 2 :height 2 :fill "#141824"})
     ($ :rect {:x 15 :y 8 :width 2 :height 2 :fill "#141824"})
     ($ :rect {:x 11 :y 8 :width 1 :height 1 :fill "#ffffff"})
     ($ :rect {:x 15 :y 8 :width 1 :height 1 :fill "#ffffff"})
     ;; Broadcast headset mic
     ($ :rect {:x 8 :y 8 :width 1 :height 3 :fill "#1e293b"})
     ($ :rect {:x 9 :y 11 :width 3 :height 1 :fill "#64748b"})
     ($ :rect {:x 11 :y 11 :width 1 :height 1 :fill "#38bdf8"})
     ;; Animated talking mouth!
     (if talking?
       ($ :<>
          ($ :rect {:x 12 :y 11 :width 4 :height 2 :fill "#5e1c24"})
          ($ :rect {:x 13 :y 11 :width 2 :height 1 :fill "#ffffff"}))
       ($ :rect {:x 12 :y 12 :width 4 :height 1 :fill "#7c3232"}))
     ;; Sleek TV news desk + red accent stripe + miniature papers
     ($ :rect {:x 0 :y 20 :width 28 :height 8 :fill "#1e3a8a"})
     ($ :rect {:x 0 :y 20 :width 28 :height 2 :fill "#3b82f6"})
     ($ :rect {:x 0 :y 22 :width 28 :height 2 :fill "#e11d48"})
     ($ :rect {:x 3 :y 19 :width 5 :height 1 :fill "#f8fafc"})
     ($ :rect {:x 20 :y 19 :width 4 :height 1 :fill "#f8fafc"})
     ($ :rect {:x 7 :y 25 :width 14 :height 2 :fill "#f8fafc"})))

(defui news-broadcast [{:keys [news has-police-alert?]}]
  (let [[mouth-open? set-mouth-open!] (use-state true)
        news-id (:id news)]
    (use-effect
     (fn []
       (when news-id
         (let [iv (js/setInterval #(set-mouth-open! not) 170)]
           (fn [] (js/clearInterval iv)))))
     [news-id])
    (when news
      (let [{:keys [tag text urgent?]} news]
        ($ :div {:class (str "pointer-events-none absolute right-4 z-20 flex max-w-[330px] items-start gap-2.5 rounded-xl border p-2 shadow-2xl backdrop-blur-xs transition-all duration-200 "
                             (if has-police-alert? "top-16 " "top-4 ")
                             (if urgent?
                               "border-rose-500/80 bg-slate-950/90"
                               "border-sky-400/60 bg-slate-950/88"))}
           ;; Mini TV studio screen + LIVE badge
           ($ :div {:class "flex shrink-0 flex-col items-center"}
              ($ :div {:class (str "mb-1 flex w-full items-center justify-center gap-1 rounded px-1.5 py-0.5 text-[9px] font-extrabold tracking-wider uppercase "
                                   (if urgent? "bg-rose-600 text-white" "bg-red-600 text-white"))}
                 ($ :span {:class "inline-block h-1.5 w-1.5 animate-pulse rounded-full bg-white"})
                 ($ :span (or tag "SUORA")))
              ($ :div {:class "overflow-hidden rounded-md border border-slate-600/80 shadow-inner"}
                 ($ news-anchor-svg {:talking? mouth-open? :urgent? urgent?})))
           ;; Crisp white comic speech bubble pointing at the news anchor!
           ($ :div {:class "relative mt-0.5 flex-1 rounded-xl border border-slate-300 bg-white px-2.5 py-2 text-xs font-semibold leading-snug text-slate-900 shadow-md"}
              ;; Left-pointing speech bubble triangle tail
              ($ :span {:aria-hidden "true"
                        :class "absolute -left-1.5 top-4 h-3 w-3 rotate-45 border-b border-l border-slate-300 bg-white"})
              ($ :p {:class "relative z-10"} text)))))))

(defui app [{:keys [reload]}]
  (let [[hud set-hud!] (use-state {:police-alert nil :police-count 0 :sleeping false :exploded false :crushed false :crushed-by nil :boss nil :news nil :map-pieces [] :map-toast nil :teleporter-pieces [] :teleporter-toast nil :story-chapter 1 :story-cutscene-phase nil :story-caught false :story-won false :story-progress 0 :story-completed [] :driving false :car-hp nil :has-rifle false :monster "zombie" :level "city"})
        [muted? set-muted!] (use-state (sfx/muted?))
        [touch-ui? set-touch-ui!] (use-state detect-touch?)
        [worlds-open? set-worlds-open!] (use-state false)
        [map-open? set-map-open!] (use-state false)
        [story-menu-open? set-story-menu-open!] (use-state false)
        cur-level     (or (:level hud) "city")
        winter?       (= cur-level "winter")
        drawing?      (= cur-level "drawing")
        desert?       (= cur-level "desert")
        story?        (= cur-level "story")
        map-pieces    (set (:map-pieces hud))
        map-count     (count map-pieces)
        map-complete? (>= map-count 4)
        story-done    (set (:story-completed hud))
        ghost-unlocked? (contains? story-done 6)
        tp-pieces     (set (:teleporter-pieces hud))
        tp-count      (count tp-pieces)
        tp-complete?  (>= tp-count 4)
        {:keys [label gen pill]} (if story?
                                   {:label "Kummitus" :gen "Kummituksen" :pill "border-cyan-300/65 bg-cyan-950/85 text-cyan-200"}
                                   (monster-meta (:monster hud)))
        open-story-menu! (fn [^js e]
                           (when e (.stopPropagation e))
                           (set-worlds-open! false)
                           (set-map-open! false)
                           (set-story-menu-open! true)
                           (when-let [ct (and e (.-currentTarget e))]
                             (.blur ct)))
        start-story-ch!  (fn [ch ^js e]
                           (when e (.stopPropagation e))
                           (game/select-story-chapter! ch)
                           (set-worlds-open! false)
                           (set-map-open! false)
                           (set-story-menu-open! false)
                           (when-let [ct (and e (.-currentTarget e))]
                             (.blur ct)))
        choose-world! (fn [id ^js e]
                        (.stopPropagation e)
                        (if (= id "story")
                          (open-story-menu! e)
                          (do
                            (game/select-level! id)
                            (set-worlds-open! false)
                            (set-map-open! false)
                            (set-story-menu-open! false)
                            (when-let [ct (.-currentTarget e)]
                              (.blur ct)))))]
    (use-effect
     (fn []
       (game/set-story-paused! story-menu-open?)
       js/undefined)
     [story-menu-open?])
    (use-effect
     (fn []
       (let [on-touch (fn [] (set-touch-ui! true))]
         (.addEventListener js/window "touchstart" on-touch #js {:passive true :once true})
         (fn []
           (.removeEventListener js/window "touchstart" on-touch))))
     [])
    ($ :main {:class "fixed inset-0 overflow-hidden bg-slate-950 select-none touch-none"}
       ($ world {:key reload :on-hud! set-hud!})
       (when touch-ui?
         ($ touch-controls))
       ;; Transparent backdrop to dismiss the Maailmat list on outside tap/click
       (when worlds-open?
         ($ :div {:class "fixed inset-0 z-20"
                  :on-pointer-down (fn [] (set-worlds-open! false))}))
       ;; Secret Map Puzzle Modal OR Teleporter Assembly Modal (once upgraded bosses / Ghost are unlocked!)
       (when map-open?
         (if ghost-unlocked?
           ($ teleporter-modal {:tp-pieces tp-pieces
                                :on-close! #(set-map-open! false)
                                :on-start-teleport! #(start-story-ch! 8 %)})
           ($ secret-map-modal {:map-pieces map-pieces
                                :on-close! #(set-map-open! false)
                                :on-start-story! open-story-menu!})))
       ;; Story Mode Chapter Select Modal
       (when story-menu-open?
         ($ story-chapters-modal {:completed-set story-done
                                  :tp-complete?  tp-complete?
                                  :current-ch    (or (:story-chapter hud) 1)
                                  :in-story?     story?
                                  :on-select!    start-story-ch!
                                  :on-close!     #(set-story-menu-open! false)}))
       ($ :div {:class "pointer-events-none absolute left-4 top-4 z-30 flex flex-col items-start"}
          ($ :div {:class "rounded-lg border border-slate-700/70 bg-slate-950/75 px-3 py-2 text-slate-100 shadow-lg backdrop-blur-xs"}
             ($ :div {:class "flex flex-wrap items-center gap-1.5"}
                ($ :h1 {:class "text-base font-bold tracking-wide text-lime-300"} "Monster Boss")
                ($ :span {:class (str "rounded-full border px-2 py-0.5 text-[11px] font-semibold " pill)}
                   (if story? "👻 Kummitus" label))
                ($ :button
                   {:type "button"
                    :aria-expanded worlds-open?
                    :aria-label "Valitse maailma"
                    :on-click (fn [^js e]
                                (.stopPropagation e)
                                (set-map-open! false)
                                (set-story-menu-open! false)
                                (set-worlds-open! (not worlds-open?))
                                (.blur (.-currentTarget e)))
                    :class (str "pointer-events-auto inline-flex cursor-pointer items-center gap-1 rounded-full border px-2 py-0.5 text-[11px] font-semibold transition-colors "
                                (cond
                                  worlds-open?
                                  "border-lime-300/80 bg-lime-950/85 text-lime-200"

                                  story?
                                  "border-cyan-300/70 bg-cyan-950/85 text-cyan-200 hover:border-cyan-200"

                                  winter?
                                  "border-sky-300/60 bg-sky-950/80 text-sky-200 hover:border-sky-200/80"

                                  drawing?
                                  "border-amber-300/65 bg-amber-950/80 text-amber-200 hover:border-amber-200/85"

                                  desert?
                                  "border-yellow-400/65 bg-amber-950/80 text-yellow-200 hover:border-yellow-300/85"

                                  :else
                                  "border-slate-600/80 bg-slate-800/80 text-slate-200 hover:border-lime-400/60 hover:text-lime-200"))}
                   ($ :span {:aria-hidden "true"} (case cur-level "winter" "❄️" "drawing" "✏️" "desert" "🐪" "story" "👻" "🏙️"))
                   ($ :span "Maailmat")
                   ($ :span {:aria-hidden "true" :class "text-[9px] opacity-80"} (if worlds-open? "▲" "▼")))
                ($ :button
                   {:type "button"
                    :aria-label (if ghost-unlocked?
                                  (str "Avaa teleportti (" tp-count "/4 palasta)")
                                  (str "Avaa kartta (" map-count "/4 palasta)"))
                    :on-click (fn [^js e]
                                (.stopPropagation e)
                                (set-worlds-open! false)
                                (set-story-menu-open! false)
                                (set-map-open! (not map-open?))
                                (.blur (.-currentTarget e)))
                    :class (str "pointer-events-auto inline-flex cursor-pointer items-center gap-1 rounded-full border px-2 py-0.5 text-[11px] font-semibold transition-colors "
                                (if ghost-unlocked?
                                  (cond
                                    map-open?       "border-fuchsia-300 bg-violet-950/90 text-fuchsia-200"
                                    tp-complete?    "border-fuchsia-400/85 bg-violet-950/85 text-fuchsia-200 hover:border-cyan-300"
                                    (pos? tp-count) "border-violet-400/70 bg-violet-950/75 text-violet-200 hover:border-fuchsia-300"
                                    :else           "border-violet-500/60 bg-slate-800/85 text-violet-200 hover:border-fuchsia-400/80")
                                  (cond
                                    map-open?
                                    "border-amber-300 bg-amber-950/90 text-amber-200"

                                    map-complete?
                                    "border-emerald-400/80 bg-emerald-950/80 text-emerald-200 hover:border-emerald-300"

                                    (pos? map-count)
                                    "border-amber-400/65 bg-amber-950/75 text-amber-200 hover:border-amber-300"

                                    :else
                                    "border-slate-600/80 bg-slate-800/80 text-slate-200 hover:border-amber-400/60 hover:text-amber-200")))}
                   ($ :span {:aria-hidden "true"} (if ghost-unlocked? "🌀" "🗺️"))
                   ($ :span (if ghost-unlocked?
                              (str "Teleportti " tp-count "/4")
                              (str "Kartta " map-count "/4"))))
                (when story?
                  ($ :button
                     {:type "button"
                      :aria-label "Avaa Tarinamoodin tasovalikko"
                      :on-click open-story-menu!
                      :class (str "pointer-events-auto inline-flex cursor-pointer items-center gap-1 rounded-full border px-2 py-0.5 text-[11px] font-semibold transition-colors "
                                  (if story-menu-open?
                                    "border-cyan-300 bg-cyan-950/90 text-cyan-100"
                                    "border-cyan-400/65 bg-cyan-950/75 text-cyan-200 hover:border-cyan-300"))}
                     ($ :span {:aria-hidden "true"} "📖")
                     ($ :span "Luvut")))
                (when (and (not story?) (:has-rifle hud))
                  ($ :span {:class "rounded-full border border-cyan-400/50 bg-cyan-950/80 px-2 py-0.5 text-[11px] font-semibold text-cyan-300"}
                     "Nukutuskivääri"))
                ($ :button
                   {:type "button"
                    :aria-label (if muted? "Laita äänet päälle" "Mykistä äänet")
                    :on-click (fn [^js e]
                                (.stopPropagation e)
                                (set-muted! (sfx/toggle-muted!))
                                (.blur (.-currentTarget e)))
                    :class (str "pointer-events-auto ml-0.5 inline-flex cursor-pointer items-center gap-1 rounded-full border px-2 py-0.5 text-[11px] font-semibold transition-colors "
                                (if muted?
                                  "border-rose-400/50 bg-rose-950/75 text-rose-300 hover:bg-rose-900/80"
                                  "border-slate-600/80 bg-slate-800/80 text-slate-200 hover:border-lime-400/60 hover:text-lime-200"))}
                   ($ :span {:aria-hidden "true"} (if muted? "🔇" "🔊"))
                   ($ :span (if muted? "Mykistetty" "Äänet"))))
             ($ :p {:class "mt-0.5 text-xs text-slate-300"}
                (cond
                  (and story? (= (or (:story-chapter hud) 1) 7))
                  "🎬 Loppuvälianimaatio  •  👻 Kummitus liittyy hirviötiimiin!"

                  (and story? (= (or (:story-chapter hud) 1) 11))
                  "🔦 Välianimaatio  •  Hirviötiimi lähtee etsimään Kummitusta!"

                  (and story? (or (= (or (:story-chapter hud) 1) 4)
                                  (= (or (:story-chapter hud) 1) 12)
                                  (= (or (:story-chapter hud) 1) 8)))
                  "🎬 Välianimaatio  •  ↓ Siirry tasoon"

                  (and story? (:story-won hud) (let [c (or (:story-chapter hud) 1)] (or (< c 7) (= c 9) (= c 10))))
                  "↓ Jatka tarinaa  •  ↑ Pelaa luku uudelleen"

                  (and story? (:story-caught hud))
                  "↑ Yritä uudelleen"

                  (and story? (= (or (:story-chapter hud) 1) 5))
                  "← → Leiju  •  ↑ Hyppää tuhodroidien yli / pomppaa pään päältä"

                  (and story? (= (or (:story-chapter hud) 1) 6))
                  "← → Leiju  •  ↓ Läpinäkyvä kumarrus (väistä valokeilat ja nuolet)  •  ↑ Hyppää seitin yli"

                  (and story? (= (or (:story-chapter hud) 1) 10))
                  "← → Leiju  •  ↓ Kumarrus (piikkioksat & huuhkajat)  •  ↑ Hyppää violetin ansan yli"

                  story?
                  "← → Leiju  •  ↓ Läpinäkyvä kumarrus  •  ↑ Leijuva hyppy"

                  (or (:sleeping hud) (:exploded hud) (:crushed hud))
                  "← → Katsele katua  •  ↑ Aloita alusta"

                  (and (:driving hud) winter?)
                  "← → Aja poliisireellä  •  ↓ Poistu reestä"

                  (and (:driving hud) desert?)
                  "← → Ratsasta poliisikamelilla  •  ↓ Poistu kamelin selästä"

                  (:driving hud)
                  "← → Aja poliisiautolla  •  ↓ Poistu autosta"

                  winter?
                  "← → Kävele  •  ↓ Kyykisty / reki / nukutuskivääri / lumikasa  •  ↑ Hyppää / nappaa / vaihda"

                  drawing?
                  "← → Kävele  •  ↓ Kyykisty / auto / nukutuskivääri / neliö  •  ↑ Hyppää / nappaa / vaihda"

                  desert?
                  "← → Kävele  •  ↓ Kyykisty / kameli / nukutuskivääri / hiekkakasa  •  ↑ Hyppää / nappaa / vaihda"

                  :else
                  "← → Kävele  •  ↓ Kyykisty / auto / nukutuskivääri / roskis  •  ↑ Hyppää / nappaa / vaihda")))
          ;; Clickable & touchable "Maailmat" world-selection list
          (when worlds-open?
            ($ :div {:role "menu"
                     :aria-label "Maailmat"
                     :class "pointer-events-auto mt-2 w-72 rounded-xl border border-slate-700/85 bg-slate-950/92 p-2.5 text-slate-100 shadow-2xl backdrop-blur-sm"}
               ($ :div {:class "mb-2 flex items-center justify-between px-1"}
                  ($ :h2 {:class "text-xs font-bold tracking-wider uppercase text-lime-300"} "Maailmat")
                  ($ :button
                     {:type "button"
                      :aria-label "Sulje maailmalista"
                      :on-click (fn [^js e]
                                  (.stopPropagation e)
                                  (set-worlds-open! false))
                      :class "cursor-pointer rounded-md px-1.5 py-0.5 text-xs text-slate-400 hover:bg-slate-800 hover:text-slate-100"}
                     "✕"))
               ($ :div {:class "flex flex-col gap-1.5"}
                  (for [{:keys [id label icon desc]} worlds]
                    (let [active? (= cur-level id)]
                      ($ :button
                         {:key id
                          :type "button"
                          :role "menuitem"
                          :on-click #(choose-world! id %)
                          :class (str "flex w-full cursor-pointer items-center gap-2.5 rounded-lg border px-3 py-2.5 text-left transition-colors "
                                      (if active?
                                        "border-lime-400/65 bg-lime-950/55 text-white"
                                        "border-slate-700/70 bg-slate-900/75 text-slate-200 hover:border-sky-400/60 hover:bg-slate-800/90 active:bg-slate-800"))}
                         ($ :span {:aria-hidden "true" :class "text-xl leading-none"} icon)
                         ($ :div {:class "min-w-0 flex-1"}
                            ($ :div {:class "flex items-center justify-between gap-2"}
                               ($ :span {:class "text-sm font-bold"} label)
                               (when active?
                                 ($ :span {:class "rounded-full bg-lime-400/20 px-1.5 py-0.5 text-[10px] font-semibold text-lime-300"}
                                    "Nykyinen")))
                            ($ :p {:class "mt-0.5 truncate text-[11px] text-slate-400"} desc)))))
                  ;; Story Mode entry (unlocked once all 4 boss map pieces are collected)
                  ($ :div {:class "my-0.5 border-t border-slate-700/70"})
                  (if map-complete?
                    ($ :button
                       {:type "button"
                        :role "menuitem"
                        :on-click #(choose-world! "story" %)
                        :class (str "flex w-full cursor-pointer items-center gap-2.5 rounded-lg border px-3 py-2.5 text-left transition-colors "
                                    (if story?
                                      "border-cyan-300/80 bg-cyan-950/75 text-white"
                                      "border-cyan-500/50 bg-cyan-950/45 text-cyan-100 hover:border-cyan-300/80 hover:bg-cyan-900/65"))}
                       ($ :span {:aria-hidden "true" :class "text-xl leading-none"} "👻")
                       ($ :div {:class "min-w-0 flex-1"}
                          ($ :div {:class "flex items-center justify-between gap-2"}
                             ($ :span {:class "text-sm font-bold text-cyan-200"} "Tarinamoodi")
                             ($ :span {:class (str "rounded-full px-1.5 py-0.5 text-[10px] font-semibold "
                                                   (if story? "bg-cyan-400/25 text-cyan-200" "bg-emerald-400/20 text-emerald-300"))}
                                (if story? "Nykyinen" "Avattu!")))
                          ($ :p {:class "mt-0.5 truncate text-[11px] text-cyan-200/75"}
                             "Pakene kammottavalta kummitustehtaalta!")))
                    ($ :button
                       {:type "button"
                        :role "menuitem"
                        :on-click (fn [^js e]
                                    (.stopPropagation e)
                                    (set-worlds-open! false)
                                    (set-map-open! true))
                        :class "flex w-full cursor-pointer items-center gap-2.5 rounded-lg border border-dashed border-slate-700/80 bg-slate-900/55 px-3 py-2.5 text-left text-slate-400 transition-colors hover:border-amber-400/50 hover:text-slate-200"}
                       ($ :span {:aria-hidden "true" :class "text-xl leading-none"} "🔒")
                       ($ :div {:class "min-w-0 flex-1"}
                          ($ :div {:class "flex items-center justify-between gap-2"}
                             ($ :span {:class "text-sm font-bold"} "Tarinamoodi")
                             ($ :span {:class "rounded-full bg-slate-800 px-1.5 py-0.5 text-[10px] font-semibold text-amber-300"}
                                (str map-count "/4")))
                          ($ :p {:class "mt-0.5 truncate text-[11px] text-slate-500"}
                             "Kerää kaikki 4 kartan palasta avataksesi"))))))))
       ;; Map piece collected toast banner
       (when-let [{:keys [kind count complete?]} (:map-toast hud)]
         (let [{:keys [label icon]} (boss-meta kind)]
           ($ :div {:class "pointer-events-none absolute left-1/2 bottom-6 z-30 -translate-x-1/2"}
              ($ :div {:class (str "flex items-center gap-2.5 rounded-xl border px-4 py-2.5 shadow-2xl backdrop-blur-xs "
                                   (if complete?
                                     "border-emerald-300/85 bg-emerald-950/95 text-emerald-100"
                                     "border-amber-300/80 bg-slate-950/92 text-amber-100"))}
                 ($ :span {:aria-hidden "true" :class "text-xl"} (if complete? "🗺️" icon))
                 ($ :div
                    ($ :p {:class "text-xs font-extrabold tracking-wide"}
                       (if complete?
                         "KARTTA VALMIS (4/4)! Tarinamoodi avautui!"
                         (str "Uusi kartan palanen saatu! (" count "/4)")))
                    ($ :p {:class "text-[11px] opacity-85"}
                       (if complete?
                         "Avaa Kartta tai Maailmat-valikko aloittaaksesi Tarinamoodin!"
                         (str label " pudotti palasen salaiseen karttaan."))))))))
       ;; Teleporter piece collected toast banner
       (when-let [{:keys [kind count complete?]} (:teleporter-toast hud)]
         (let [{:keys [label icon]} (boss-meta kind)]
           ($ :div {:class "pointer-events-none absolute left-1/2 bottom-6 z-30 -translate-x-1/2"}
              ($ :div {:class (str "flex items-center gap-2.5 rounded-xl border px-4 py-2.5 shadow-2xl backdrop-blur-xs "
                                   (if complete?
                                     "border-fuchsia-300/90 bg-violet-950/95 text-fuchsia-100"
                                     "border-violet-400/80 bg-slate-950/92 text-violet-100"))}
                 ($ :span {:aria-hidden "true" :class "text-xl"} (if complete? "🌀" icon))
                 ($ :div
                    ($ :p {:class "text-xs font-extrabold tracking-wide"}
                       (if complete?
                         "TELEPORTTI VALMIS (4/4)! Tarinamoodin jatko avautui!"
                         (str "Uusi teleportin palanen saatu! (" count "/4)")))
                    ($ :p {:class "text-[11px] opacity-85"}
                       (if complete?
                         "Avaa Teleportti yläpalkista astuaksesi portaaliin!"
                         (str label " pudotti palasen teleporttiin."))))))))
       ;; Story Mode HUD: Chapter progress bar, Cutscenes speech bubbles, Caught & Victory banners
       (when story?
         (let [ch           (or (:story-chapter hud) 1)
               cut-phase    (:story-cutscene-phase hud)
               forest-cut?  (= ch 12)
               villain-cut? (= ch 4)
               finale-cut?  (= ch 7)
               tp-cut?      (= ch 8)
               search-cut?  (= ch 11)
               cutscene?    (or forest-cut? villain-cut? finale-cut? tp-cut? search-cut?)
               caught?      (:story-caught hud)
               won?         (:story-won hud)
               prog         (or (:story-progress hud) 0)
               ch-title     (case ch
                              12 "🌲 Lepotauko metsässä"
                              2  "🌲 Luku 2: Pimeä yömetsä"
                              3  "⚡ Luku 3: Paluu tehtaalle"
                              4  "🎩 Pahiksen sali"
                              5  "🤖 Luku 4: Tuhodroidit"
                              6  "🏚️ Luku 5: Ilkeät ihmiset uhkaavat kummitustalon hirviöitä"
                              7  "🎉 Loppuvälianimaatio: Uusi ystävä"
                              8  "🌀 Teleportti tehtaalle"
                              9  "🌀 Luku 6: Takaisin kammottavalla tehtaalla"
                              10 "🦉 Luku 7: Huuhkajien yömetsä"
                              11 "🔦 Hirviötiimi etsii Kummitusta"
                              "👻 Luku 1: Kammottava tehdas")
               ch-goal      (case ch
                              12 "Animaatio"
                              2  "Tehdas"
                              3  "Pääkytkin"
                              4  "Animaatio"
                              5  "Kummitustalo"
                              6  "Uloskäynti"
                              7  "Animaatio"
                              8  "Animaatio"
                              9  "Uloskäynti"
                              10 "Metsän reuna"
                              11 "Animaatio"
                              "Uloskäynti")]
           ($ :<>
              (when-not (or caught? won? cutscene?)
                ($ :div {:class "pointer-events-none absolute right-4 top-4 z-20 rounded-xl border border-cyan-400/45 bg-slate-950/85 px-3.5 py-2 shadow-xl backdrop-blur-xs"}
                   ($ :div {:class "flex items-center justify-between gap-4 text-xs font-bold text-cyan-200"}
                      ($ :span ch-title)
                      ($ :span {:class "text-emerald-300"} (str ch-goal " " prog "%")))
                   ($ :div {:class "mt-1.5 h-2 w-48 overflow-hidden rounded-full bg-slate-800"}
                      ($ :div {:class "h-full rounded-full bg-gradient-to-r from-cyan-400 to-emerald-400 transition-all duration-150"
                               :style {:width (str prog "%")}}))))
              ;; Chapter 1->2 Forest Rest Cutscene dialogue & skip/continue button
              (when forest-cut?
                ($ :<>
                   ($ :div {:class "pointer-events-none absolute left-1/2 top-16 z-30 w-full max-w-lg -translate-x-1/2 px-4"}
                      ($ :div {:class "relative rounded-2xl border-2 border-cyan-400/85 bg-slate-950/92 px-5 py-3.5 text-center shadow-2xl backdrop-blur-xs"}
                         ($ :p {:class "text-[11px] font-extrabold tracking-wider uppercase text-cyan-300"}
                            (if (= cut-phase 0)
                              "👻 Kummitus (pimeässä metsässä)"
                              "👻 Kummitus"))
                         ($ :p {:class "mt-1 text-base font-black leading-snug text-white"}
                            (case cut-phase
                              0 "\"Hmm... Mitenhän muut kummitukset voivat?\""
                              1 "\"Ääk!! Muut kummitukset on pelastettava!!\""
                              "\"Nyt takaisin tehtaalle — pidän kiirettä!\""))))
                   ($ :div {:class "pointer-events-none absolute bottom-6 left-1/2 z-30 -translate-x-1/2"}
                      ($ :button
                         {:type "button"
                          :on-click (fn [^js e]
                                      (.stopPropagation e)
                                      (game/advance-story-now!))
                          :class "pointer-events-auto cursor-pointer rounded-xl border border-cyan-300/80 bg-slate-950/90 px-4 py-2 text-xs font-extrabold text-cyan-200 shadow-xl transition-colors hover:bg-cyan-950/90"}
                         "↓ Siirry tasoon (Luku 2: Pimeä yömetsä)"))))
              ;; Dramatic Ornate Hall Villain Cutscene dialogue & skip/continue button
              (when villain-cut?
                ($ :<>
                   ($ :div {:class "pointer-events-none absolute left-1/2 top-16 z-30 w-full max-w-lg -translate-x-1/2 px-4"}
                      ($ :div {:class "relative rounded-2xl border-2 border-amber-400/90 bg-slate-950/92 px-5 py-3.5 text-center shadow-2xl backdrop-blur-xs"}
                         ($ :p {:class "text-[11px] font-extrabold tracking-wider uppercase text-amber-300"}
                            "🎩 Tehtaan omistaja (raivoissaan)")
                         ($ :p {:class "mt-1 text-base font-black leading-snug text-white"}
                            (if (= cut-phase 1)
                              "\"Lähettäkää tuhodroidit nappaamaan ne!!\""
                              "\"ARG!! Kaikki kummitukset ovat kadonneet!!\""))))
                   ($ :div {:class "pointer-events-none absolute bottom-6 left-1/2 z-30 -translate-x-1/2"}
                      ($ :button
                         {:type "button"
                          :on-click (fn [^js e]
                                      (.stopPropagation e)
                                      (game/advance-story-now!))
                          :class "pointer-events-auto cursor-pointer rounded-xl border border-amber-300/80 bg-slate-950/90 px-4 py-2 text-xs font-extrabold text-amber-200 shadow-xl transition-colors hover:bg-amber-950/90"}
                         "↓ Siirry tasoon (Luku 4: Tuhodroidit)"))))
              ;; Chapter 5 Finale Cutscene: Ghost meets Zombie, Vampire & Slime!
              (when (and finale-cut? (not won?))
                ($ :<>
                   ($ :div {:class "pointer-events-none absolute left-1/2 top-16 z-30 w-full max-w-lg -translate-x-1/2 px-4"}
                      ($ :div {:class (str "relative rounded-2xl border-2 bg-slate-950/92 px-5 py-3.5 text-center shadow-2xl backdrop-blur-xs "
                                           (if (= cut-phase 0)
                                             "border-cyan-400/85"
                                             "border-emerald-400/90"))}
                         ($ :p {:class (str "text-[11px] font-extrabold tracking-wider uppercase "
                                            (if (= cut-phase 0) "text-cyan-300" "text-emerald-300"))}
                            (if (= cut-phase 0)
                              "👻 Kummitus"
                              "🧟 Zombi, 🧛 Vampyyri & 🟢 Limapallo"))
                         ($ :p {:class "mt-1 text-base font-black leading-snug text-white"}
                            (if (= cut-phase 0)
                              "\"Hei! Oletteko tekin hirviöitä? Minä pakenin kammottavalta tehtaalta!\""
                              "\"Tervetuloa tiimiin, Kummitus!! Nyt meitä on neljä!\""))))
                   ($ :div {:class "pointer-events-none absolute bottom-6 left-1/2 z-30 -translate-x-1/2"}
                      ($ :button
                         {:type "button"
                          :on-click #(choose-world! "city" %)
                          :class "pointer-events-auto cursor-pointer rounded-xl border border-cyan-300/80 bg-slate-950/90 px-4 py-2 text-xs font-extrabold text-cyan-200 shadow-xl transition-colors hover:bg-cyan-950/90"}
                         "👻 Kokeile Kummitusta kaupungissa!"))))
              ;; Teleporter Cutscene: Swirling portal pulls Ghost straight back to the creepy factory!
              (when tp-cut?
                ($ :<>
                   ($ :div {:class "pointer-events-none absolute left-1/2 top-16 z-30 w-full max-w-lg -translate-x-1/2 px-4"}
                      ($ :div {:class "relative rounded-2xl border-2 border-fuchsia-400/90 bg-slate-950/92 px-5 py-3.5 text-center shadow-2xl backdrop-blur-xs"}
                         ($ :p {:class "text-[11px] font-extrabold tracking-wider uppercase text-fuchsia-300"}
                            (if (= cut-phase 0)
                              "🌀 Kummitus (teleportin imussa)"
                              "👻 Kummitus (kammottavalla tehtaalla)"))
                         ($ :p {:class "mt-1 text-base font-black leading-snug text-white"}
                            (if (= cut-phase 0)
                              "\"Apua!! Teleportti käynnistyi ja imaisee minut sisään!!\""
                              "\"Ei!! Jouduin teleportin kautta takaisin kammottavalle tehtaalle!!\""))))
                   ($ :div {:class "pointer-events-none absolute bottom-6 left-1/2 z-30 -translate-x-1/2"}
                      ($ :button
                         {:type "button"
                          :on-click (fn [^js e]
                                      (.stopPropagation e)
                                      (game/advance-story-now!))
                          :class "pointer-events-auto cursor-pointer rounded-xl border border-fuchsia-300/80 bg-slate-950/90 px-4 py-2 text-xs font-extrabold text-fuchsia-200 shadow-xl transition-colors hover:bg-violet-950/90"}
                         "↓ Siirry tasoon (Luku 6: Takaisin kammottavalla tehtaalla)"))))
              ;; Squad Search Cutscene (after Chapter 7): Zombie, Vampire & Slime worry about Ghost and set off!
              (when (and search-cut? (not won?))
                ($ :div {:class "pointer-events-none absolute left-1/2 top-16 z-30 w-full max-w-lg -translate-x-1/2 px-4"}
                   ($ :div {:class (str "relative rounded-2xl border-2 bg-slate-950/92 px-5 py-3.5 text-center shadow-2xl backdrop-blur-xs "
                                        (if (= cut-phase 0)
                                          "border-amber-400/85"
                                          "border-cyan-400/90"))}
                      ($ :p {:class (str "text-[11px] font-extrabold tracking-wider uppercase "
                                         (if (= cut-phase 0) "text-amber-300" "text-cyan-300"))}
                         "🧟 Zombi, 🧛 Vampyyri & 🟢 Limapallo")
                      ($ :p {:class "mt-1 text-base font-black leading-snug text-white"}
                         (case cut-phase
                           0 "\"Missä ihmeessä Kummitus on?! Hän katosi ihan äkkiä!\""
                           1 "\"Kummitus on varmasti pulassa — lähdetään yhdessä etsimään häntä!!\""
                           "\"Älä huoli Kummitus, me tulemme auttamaan!\"")))))
              (when caught?
                ($ :div {:class "pointer-events-none absolute left-1/2 top-20 z-30 -translate-x-1/2"}
                   ($ :div {:class "pointer-events-auto rounded-2xl border border-rose-500/80 bg-slate-950/92 px-6 py-4 text-center shadow-2xl backdrop-blur-xs"}
                      ($ :p {:class "text-base font-extrabold text-rose-400"}
                         (case ch
                           2  "🌲 Pimeä metsä pysäytti kummituksen!"
                           5  "🤖 Tuhodroidi nappasi kummituksen!"
                           6  "💤 Ilkeä ihminen nukutti kummituksen!"
                           10 "🦉 Huuhkajien yömetsä pysäytti kummituksen!"
                           "⚡ Vartijajärjestelmä pysäytti kummituksen!"))
                      ($ :p {:class "mt-1 text-xs text-slate-300"}
                         (case ch
                           2  "Väistele piikkioksia (↓ kumarrus), sähköansoja (↑ hyppy) ja droonien lasersäteitä."
                           5  "Hyppää tuhodroidien isojen käsien yli (↑) — voit myös pompata droidin päälle vapauttaaksesi kaverikummitukset!"
                           6  "Varo hidastavia seittejä (↑ hyppy), ja paina ↓ kumartuaksesi läpinäkyväksi taskulamppujen ja nukutusnuolten ali!"
                           9  "Väistele violetteja lasereita ja droonien säteitä — paina ↓ kumartuaksesi matalien säteiden ali."
                           10 "Varo puiden oksilta syöksyviä huuhkajia, piikkioksia (↓ kumarrus) sekä violetteja sähköansoja (↑ hyppy) ja drooneja!"
                           "Väistele punaisia lasereita ja droonien säteitä — paina ↓ kumartuaksesi matalien säteiden ali."))
                      ($ :div {:class "mt-3 flex items-center justify-center gap-2"}
                         ($ :button
                            {:type "button"
                             :on-click (fn [^js e]
                                         (.stopPropagation e)
                                         (game/reset-story-now!))
                             :class "cursor-pointer rounded-lg border border-cyan-400/70 bg-cyan-950/80 px-4 py-1.5 text-xs font-bold text-cyan-100 hover:bg-cyan-900/85"}
                            "↑ Yritä uudelleen")
                         ($ :button
                            {:type "button"
                             :on-click open-story-menu!
                             :class "cursor-pointer rounded-lg border border-cyan-400/50 bg-slate-900/85 px-3 py-1.5 text-xs font-bold text-cyan-200 hover:bg-slate-800"}
                            "📖 Luvut")
                         ($ :button
                            {:type "button"
                             :on-click (fn [^js e]
                                         (.stopPropagation e)
                                         (set-worlds-open! true))
                             :class "cursor-pointer rounded-lg border border-slate-600/80 bg-slate-800/85 px-3 py-1.5 text-xs font-bold text-slate-200 hover:bg-slate-700"}
                            "Maailmat")))))
              (when won?
                ($ :div {:class "pointer-events-none absolute left-1/2 top-16 z-30 -translate-x-1/2"}
                   ($ :div {:class "pointer-events-auto max-w-md rounded-2xl border border-emerald-400/80 bg-slate-950/94 px-6 py-4 text-center shadow-2xl backdrop-blur-xs"}
                      ($ :p {:class "text-lg font-extrabold text-emerald-300"}
                         (case ch
                           1  "🎉 Pääsit pakoon kammottavalta tehtaalta!"
                           2  "🌲 Selvisit pimeän yömetsän läpi!"
                           3  "🎉 Vapautit kaikki kummitukset!"
                           5  "🏚️ Pääsitte sisälle kummitustaloon!"
                           7  "🎉 Kummitus liittyi hirviötiimiin!"
                           9  "🎉 Pääsit ulos kammottavalta tehtaalta!"
                           10 "🦉 Selvisit huuhkajien yömetsän läpi!"
                           11 "🔦 Hirviötiimi lähti etsimään Kummitusta!"
                           "🎉 Pääsit kummitustalosta ilkeiden ihmisten ohi!"))
                      ($ :p {:class "mt-1.5 text-xs leading-relaxed text-slate-200"}
                         (case ch
                           1  "Kummitus selvisi ulos pimeään öiseen metsään — mutta muut kummitukset jäivät vielä tehtaan lasikapseleihin. Palaa takaisin tehtaalle vapauttamaan heidät!"
                           2  "Pääsit takaisin kammottavan tehtaan sivuovelle! Nyt on aika livahtaa sisään ja vapauttaa kaikki lasikapseleihin vangitut kummitukset."
                           3  "Pääkytkin mursi kaikki lasikapselit auki — kaikki vangitut kummitukset leijuvat nyt vapaina yöhön! Mutta tehtaan omistaja huomaa paon..."
                           5  "Pääsit tuhodroidien ohi vanhaan kummitustaloon — mutta sisälle on tunkeutunut ilkeitä ihmisiä taskulamppujen ja nukutuskiväärien kanssa!"
                           7  "Zombi, Vampyyri ja Limapallo toivottivat Kummituksen iloisesti mukaan tiimiin! Kummitus on nyt pysyvästi mukana kaikissa tavallisissa maailmoissa (Kaupunki, Talvi, Piirustus ja Aavikko) — voit vaihtaa Kummitukseksi ↑-näppäimellä!"
                           9  "Selvisit violeteista lasereista ja vartijadrooneista tehtaan uloskäynnille! Kotimatka on kuitenkin vielä kesken — Kummituksen on selvittävä pimeän yömetsän läpi omin neuvoin!"
                           10 "Väistelit puiden oksilta syöksyvät huuhkajat, piikkioksat sekä violetit sähköansat ja droonit! Samaan aikaan kaupungissa muut hirviöt huomaavat Kummituksen kadonneen..."
                           11 "Zombi, Vampyyri ja Limapallo lähtivät yhdessä yöhön etsimään kadonnutta Kummitusta! Tarinamoodin Osa 2 jatkuu pian..."
                           "Selvisit tahmeiden seittien, taskulamppujen ja nukutuskiväärien ohi ulos kummitustalosta!"))
                      ($ :div {:class "mt-3.5 flex flex-wrap items-center justify-center gap-2"}
                         (when (or (< ch 7) (= ch 9) (= ch 10))
                           ($ :button
                              {:type "button"
                               :on-click (fn [^js e]
                                           (.stopPropagation e)
                                           (game/advance-story-now!)
                                           (when-let [ct (.-currentTarget e)]
                                             (.blur ct)))
                               :class "cursor-pointer rounded-lg border border-cyan-300/85 bg-cyan-800/90 px-4 py-2 text-xs font-extrabold text-white shadow-lg transition-colors hover:bg-cyan-700"}
                              "↓ Jatka tarinaa"))
                         (when (= ch 7)
                           ($ :button
                              {:type "button"
                               :on-click #(choose-world! "city" %)
                               :class "cursor-pointer rounded-lg border border-cyan-300/90 bg-cyan-800/95 px-4 py-2 text-xs font-extrabold text-white shadow-lg transition-colors hover:bg-cyan-700"}
                              "👻 Pelaa Kummituksella kaupungissa!"))
                         ($ :button
                            {:type "button"
                             :on-click (fn [^js e]
                                         (.stopPropagation e)
                                         (game/reset-story-now!))
                             :class "cursor-pointer rounded-lg border border-emerald-400/70 bg-emerald-950/80 px-3.5 py-1.5 text-xs font-bold text-emerald-100 hover:bg-emerald-900/85"}
                            (if (or (= ch 7) (= ch 11)) "🎬 Katso uudelleen" "↑ Pelaa uudelleen"))
                         ($ :button
                            {:type "button"
                             :on-click open-story-menu!
                             :class "cursor-pointer rounded-lg border border-cyan-400/55 bg-slate-900/85 px-3 py-1.5 text-xs font-bold text-cyan-200 hover:bg-slate-800"}
                            "📖 Luvut")
                         (when (not= ch 7)
                           ($ :button
                              {:type "button"
                               :on-click #(choose-world! "city" %)
                               :class "cursor-pointer rounded-lg border border-slate-600/80 bg-slate-800/85 px-3.5 py-1.5 text-xs font-bold text-slate-200 hover:bg-slate-700"}
                              "🏙️ Takaisin kaupunkiin")))))))))
       (when (and (not story?) (:car-hp hud))
         (let [hp (:car-hp hud)
               bar-color (cond
                           (> hp 60) "bg-emerald-400"
                           (> hp 30) "bg-amber-400"
                           :else     "bg-rose-500 animate-pulse")]
           ($ :div {:class "pointer-events-none absolute left-1/2 top-4 -translate-x-1/2 rounded-lg border border-slate-700/80 bg-slate-950/80 px-4 py-2 shadow-lg backdrop-blur-xs"}
              ($ :div {:class "flex items-center justify-between gap-4 text-xs font-semibold text-slate-200"}
                 ($ :span (cond winter? "Poliisireki" desert? "Poliisikameli" :else "Poliisiauto"))
                 ($ :span (str hp "%")))
              ($ :div {:class "mt-1.5 h-2.5 w-44 overflow-hidden rounded-full bg-slate-800"}
                 ($ :div {:class (str "h-full rounded-full transition-all duration-150 " bar-color)
                          :style {:width (str (max 0 (min 100 hp)) "%")}})))))
       (when (and (not story?) (:police-alert hud))
         (let [alert (:police-alert hud)]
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
                   "Poliisi hälytetty!")))))
       (when-not story?
         ($ news-broadcast {:news (:news hud) :has-police-alert? (some? (:police-alert hud))}))
       (when (and (not story?) (:boss hud) (not (or (:sleeping hud) (:exploded hud) (:crushed hud))))
         (let [{:keys [kind hp max-hp defeated?]} (:boss hud)
               {:keys [label icon]} (boss-meta kind)
               pct (if (pos? (or max-hp 1)) (* 100 (/ (max 0 hp) max-hp)) 0)]
           ($ :div {:class (str "pointer-events-none absolute left-1/2 -translate-x-1/2 rounded-lg border bg-slate-950/85 px-4 py-2 shadow-xl backdrop-blur-xs "
                                (if (:car-hp hud) "top-20 " "top-4 ")
                                (if defeated? "border-emerald-400/75" "border-rose-500/80"))}
              ($ :div {:class "flex items-center justify-between gap-3 text-xs font-bold"}
                 ($ :span {:class (if defeated? "text-emerald-300" "text-rose-300")}
                    (str icon " " (if defeated? (str label " kukistettu!") (str "POMO: " label))))
                 ($ :span {:class "text-slate-300"} (str hp "/" max-hp)))
              ($ :div {:class "mt-1.5 h-2.5 w-52 overflow-hidden rounded-full bg-slate-800"}
                 ($ :div {:class (str "h-full rounded-full transition-all duration-150 "
                                      (if defeated? "bg-emerald-400" "bg-rose-500"))
                          :style {:width (str pct "%")}})))))
       (when (and (not story?) (or (:sleeping hud) (:exploded hud) (:crushed hud)))
         (let [exp?     (:exploded hud)
               crushed? (:crushed hud)
               b-label  (:label (boss-meta (:crushed-by hud)))]
           ($ :div {:class "pointer-events-none absolute left-1/2 top-4 z-20 -translate-x-1/2"}
              ($ :div {:class (str "pointer-events-auto rounded-xl border bg-slate-950/90 px-5 py-2.5 text-center shadow-2xl backdrop-blur-xs "
                                   (cond
                                     crushed? "border-rose-500/80"
                                     exp?     "border-orange-400/70"
                                     :else    "border-cyan-400/60"))}
                 ($ :p {:class (str "text-base font-bold "
                                    (cond
                                      crushed? "text-rose-400"
                                      exp?     "text-orange-400"
                                      :else    "text-cyan-300"))}
                    (cond
                      crushed? (str b-label " murskasi " gen "!")
                      exp?     (cond winter? "Poliisireki räjähti!" desert? "Poliisikameli kaatui!" :else "Poliisiauto räjähti!")
                      :else    (str label " nukutettiin!")))
                 ($ :p {:class "mt-0.5 text-xs text-slate-300"} "← → Katsele katua  •  ↑ Aloita alusta")
                 ($ :div {:class "mt-2 border-t border-slate-700/70 pt-2"}
                    ($ :p {:class "mb-1.5 text-[10px] font-bold tracking-wider uppercase text-slate-400"} "Maailmat")
                    ($ :div {:class "flex flex-wrap items-center justify-center gap-2"}
                       (for [{:keys [id label icon]} worlds]
                         (let [active? (= cur-level id)]
                           ($ :button
                              {:key id
                               :type "button"
                               :on-click #(choose-world! id %)
                               :class (str "inline-flex cursor-pointer items-center gap-1.5 rounded-lg border px-3 py-1.5 text-xs font-bold transition-colors "
                                           (if active?
                                             "border-lime-400/70 bg-lime-950/60 text-lime-200 hover:bg-lime-900/70"
                                             "border-slate-600/80 bg-slate-800/85 text-slate-100 hover:border-sky-400/70 hover:bg-slate-700/90"))}
                              ($ :span {:aria-hidden "true"} icon)
                              ($ :span label))))
                       (when map-complete?
                         ($ :button
                            {:type "button"
                             :on-click #(choose-world! "story" %)
                             :class "inline-flex cursor-pointer items-center gap-1.5 rounded-lg border border-cyan-400/75 bg-cyan-950/70 px-3 py-1.5 text-xs font-bold text-cyan-200 transition-colors hover:bg-cyan-900/85"}
                            ($ :span {:aria-hidden "true"} "👻")
                            ($ :span "Tarinamoodi"))))))))))))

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
