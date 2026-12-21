(ns uml-viewer.adapters.svg
  "Paint a compiled scene as SVG, for the browser viewer.
  scene->hiccup builds the picture as data; render serializes it."
  (:require [clojure.string :as str]
            [uml-viewer.adapters.style :as style]
            [uml-viewer.domain.geom :as geom]
            [uml-viewer.engine.layout :as layout]))

(def ^:private font "Helvetica, Arial, sans-serif")

(def ^:private package-fill-opacity (/ 80 255.0))

(defn rgb [[r g b]]
  (str "rgb(" r "," g "," b ")"))

(defn id-attr
  "The id a browser element carries; keyword-of reverses it."
  [id]
  (subs (str id) 1))

(defn- num-str
  "A coordinate rounded to hundredths, without a trailing .0."
  [v]
  (if (integer? v)
    (str v)
    (let [r (/ (Math/round (* (double v) 100.0)) 100.0)]
      (if (== r (Math/floor r)) (str (long r)) (str r)))))

(defn- pts [points]
  (str/join " " (map (fn [[x y]] (str (num-str x) "," (num-str y))) points)))

(defn- ink-attrs [[c w]]
  {:stroke (rgb c) :stroke-width w})

(defn- text [attrs s]
  [:text (merge {:font-size 12} attrs) (str s)])

;; Packages

(defn- package-node [p selected]
  (let [r (:rect p)
        g (style/grade-of p)]
    [:g {:class "package" :data-id (id-attr (:id p))}
     [:rect (merge {:x (:x r) :y (:y r) :width (:w r) :height (:h r) :rx 8
                    :fill (rgb (style/fill-for g))
                    :fill-opacity package-fill-opacity}
                   (ink-attrs (style/package-ink g (= selected (:id p)))))]
     (text {:x (+ (:x r) layout/pad)
            :y (+ (:y r) (/ layout/banner-h 2))
            :dominant-baseline "middle"
            :font-size 14
            :font-style "italic"
            :fill (rgb style/gold)}
           (:title p))]))

;; Edges

(defn- hot? [e selected]
  (and selected (or (= selected (:from e)) (= selected (:to e)))))

(defn- head-node [e [c w]]
  (let [{:keys [shape fill points]} (style/arrowhead-shape (:head e) (:tip e) (:behind e))
        attrs {:class "head" :points (pts points) :stroke (rgb c)}]
    (if (= :polygon shape)
      [:polygon (assoc attrs :fill (rgb fill) :stroke-width 1.5)]
      [:polyline (assoc attrs :fill "none" :stroke-width w :stroke-linecap "round")])))

(defn- edge-node [e selected]
  (let [ink (style/edge-ink e (hot? e selected))]
    (cond-> (into [:g {:class "edge"
                       :data-from (id-attr (:from e))
                       :data-to (id-attr (:to e))}]
                  (map (fn [stroke]
                         [:polyline (merge {:class "stroke" :points (pts stroke) :fill "none"
                                            :stroke-linecap "round" :stroke-linejoin "round"}
                                           (ink-attrs ink))]))
                  (:strokes e))
      (and (:head e) (:tip e)) (conj (head-node e ink)))))

(defn- edges-node [scene selected]
  (into [:g {:class "edges"}]
        (map #(edge-node % selected))
        (when-not (get-in scene [:diagram :hide-edges])
          (:edges scene))))

;; Classes

(defn- line-node [r g italic? line y]
  (if (= :rule (:kind line))
    [:line (merge {:x1 (+ (:x r) 6) :y1 (+ y 4)
                   :x2 (- (geom/right r) 6) :y2 (+ y 4)}
                  (ink-attrs [(style/stroke-for g) 1]))]
    (let [name? (= :name (:kind line))]
      (text (cond-> {:x (geom/cx r) :y y
                     :text-anchor "middle"
                     :dominant-baseline "hanging"
                     :font-size (if name? 14 12)
                     :fill (rgb (style/line-ink (:kind line)))}
              (and name? italic?) (assoc :font-style "italic"))
            (:text line)))))

(defn- line-step [line]
  (if (= :rule (:kind line)) layout/pad layout/line-h))

(defn- line-nodes [c g]
  (let [r (:rect c)
        italic? (style/italic-name? c)]
    (first
      (reduce (fn [[nodes y] line]
                [(conj nodes (line-node r g italic? line y))
                 (+ y (line-step line))])
              [[] (+ (:y r) layout/pad 4)]
              (:lines c)))))

(defn- level-node [c]
  (let [r (:rect c)]
    (text {:x (+ (:x r) 5) :y (+ (:y r) 3)
           :dominant-baseline "hanging"
           :font-size 11
           :fill (rgb style/muted)}
          (:level c))))

(defn- box-node [c g ink]
  (let [r (:rect c)]
    [:rect (merge {:x (:x r) :y (:y r) :width (:w r) :height (:h r) :rx 4
                   :fill (rgb (style/fill-for g))}
                  (ink-attrs ink))]))

(defn- oval-nodes [c ink]
  (let [r (:rect c)]
    [[:ellipse (merge {:cx (geom/cx r) :cy (geom/cy r)
                       :rx (/ (:w r) 2) :ry (/ (:h r) 2)
                       :fill (rgb (style/fill-for nil))}
                      (ink-attrs ink))]
     (text {:x (geom/cx r) :y (geom/cy r)
            :text-anchor "middle"
            :dominant-baseline "middle"
            :font-size 14
            :fill (rgb style/ink)}
           (:name c))]))

(defn- rect-nodes [c ink]
  (let [g (style/grade-of c)]
    (cond-> [(box-node c g ink)]
      (some? (:level c)) (conj (level-node c))
      :always (into (line-nodes c g)))))

(defn- class-node [c selected]
  (let [oval? (= :oval (:shape c))
        g (when-not oval? (style/grade-of c))
        ink (style/box-ink g (= selected (:id c)) false)]
    (into [:g (cond-> {:class "class" :data-id (id-attr (:id c))}
                (:drill? c) (assoc :data-drill "true"))]
          (if oval? (oval-nodes c ink) (rect-nodes c ink)))))

;; Scene

(defn- section-node [sec]
  (text {:x layout/pad :y (:title-y sec)
         :dominant-baseline "hanging"
         :font-size 20
         :fill (rgb style/gold)}
        (or (:title sec) "")))

(defn- view-box [{:keys [w h min-x min-y]}]
  (let [x (or min-x 0)
        y (or min-y 0)]
    (str/join " " (map num-str [x y (- w x) (- h y)]))))

(defn scene->hiccup
  "The scene as hiccup data. `opts` may name the :selected element id."
  ([scene] (scene->hiccup scene {}))
  ([scene {:keys [selected]}]
   (let [size (:size scene)]
     (-> [:svg {:xmlns "http://www.w3.org/2000/svg"
                :viewBox (view-box size)
                :font-family font}
          [:rect {:x (or (:min-x size) 0) :y (or (:min-y size) 0)
                  :width "100%" :height "100%"
                  :fill (rgb style/bg)}]]
         (into (map #(package-node % selected)) (:packages scene))
         (conj (edges-node scene selected))
         (into (map section-node) (:sections scene))
         (into (comp (remove :dummy?) (map #(class-node % selected)))
               (:classes scene))))))

;; Serialization

(defn- esc [s]
  (str/escape (str s) {\& "&amp;" \< "&lt;" \> "&gt;" \" "&quot;"}))

(defn- attr-value [v]
  (if (number? v) (num-str v) (esc v)))

(defn- attrs-str [attrs]
  (apply str
         (for [[k v] attrs
               :when (some? v)]
           (str " " (name k) "=\"" (attr-value v) "\""))))

(defn- markup [node]
  (if (vector? node)
    (let [[tag attrs & kids] node]
      (str "<" (name tag) (attrs-str attrs) ">"
           (apply str (map markup kids))
           "</" (name tag) ">"))
    (esc node)))

(defn render
  "The scene as a standalone SVG document string."
  ([scene] (render scene {}))
  ([scene opts] (markup (scene->hiccup scene opts))))
