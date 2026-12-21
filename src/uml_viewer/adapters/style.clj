(ns uml-viewer.adapters.style
  "How a diagram looks, independent of the canvas that paints it:
  colours, metric grades and arrowhead geometry."
  (:require [uml-viewer.domain.config :as config]
            [uml-viewer.engine.layout :as layout]))

(def bg [22 28 32])
(def panel [26 36 40])
(def ink [236 236 228])
(def white [255 255 255])
(def muted [157 184 168])
(def gold [232 196 72])
(def line [42 61 54])
(def good [95 181 138])
(def violation [196 42 36])
(def violation-hot [255 64 48])

(defn- mix [a b t]
  (int (+ a (* t (- b a)) 0.5)))

(defn- mix-rgb [c1 c2 t]
  [(mix (nth c1 0) (nth c2 0) t)
   (mix (nth c1 1) (nth c2 1) t)
   (mix (nth c1 2) (nth c2 2) t)])

(defn- grade-ramp [g none red mid green]
  (cond
    (nil? g) none
    (<= g 5.0) (mix-rgb red mid (/ (double g) 5.0))
    :else (mix-rgb mid green (min 1.0 (/ (- (double g) 5.0) 5.0)))))

(defn fill-for
  "RGB fill for a 0–10 red–green grade."
  [grade]
  (grade-ramp grade [36 52 48] [74 40 24] [61 58 24] [30 74 56]))

(defn stroke-for
  "RGB stroke for a 0–10 red–green grade."
  [grade]
  (grade-ramp grade [90 110 100] [224 122 74] [212 192 90] [95 181 138]))

(defn crap-grade-of [m]
  (config/crap-grade (config/crap-risk (:crap m))))

(defn mutation-grade-of [m]
  (config/mutation-grade (config/mutation-ratio m)))

(defn grade-of
  "Average of CRAP and mutation 1–10 grades on `m`."
  [m]
  (config/combined-grade (crap-grade-of m) (mutation-grade-of m)))

(defn coverage-ink [p]
  (cond
    (nil? p) muted
    (>= p 0.8) [95 181 138]
    (>= p 0.5) gold
    :else [224 122 74]))

(defn- wing [[x y] ang size]
  [(- x (* size (Math/cos ang)))
   (- y (* size (Math/sin ang)))])

(defn arrowhead-shape
  "Mermaid class markers: a long shallow chevron (half-angle ~19°) at `tip`,
  pointing away from `behind`. Returns {:shape :polygon|:chevron :points [...]}
  and, for a polygon, its :fill."
  [kind [x y :as tip] [px py]]
  (let [ang (Math/atan2 (- y py) (- x px))
        size layout/head-size
        half (/ Math/PI 9)
        left (wing tip (+ ang half) size)
        right (wing tip (- ang half) size)
        back (wing tip ang size)]
    (case kind
      :triangle {:shape :polygon :fill bg :points [tip left right]}
      :diamond {:shape :polygon :fill bg :points [tip left back right]}
      :diamond-fill {:shape :polygon :fill ink :points [tip left back right]}
      {:shape :chevron :points [left tip right]})))

(defn edge-ink
  "Colour and stroke weight of an edge."
  [e selected?]
  (cond
    (and (:violating e) selected?) [violation-hot 3.2]
    (:violating e) [violation 2.0]
    selected? [gold 2.2]
    :else [muted 1.4]))

(defn line-ink
  "Colour of a text line in a class box, by its :kind."
  [kind]
  (case kind
    :crap gold
    :stereo muted
    :child ink
    ink))

(defn italic-name?
  "True for component/layer boxes and non-class classifiers (interface, enum, …)."
  [c]
  (boolean
    (or (seq (:contents c))
        (:drill? c)
        (let [st (some-> (:stereotype c) name)]
          (and st (not= "class" st))))))

(defn box-ink
  "Stroke colour and weight of a class box with grade `g`."
  [g selected? hovered?]
  [(cond
     selected? gold
     hovered? ink
     :else (stroke-for g))
   (if selected? 2.6 1.3)])

(defn package-ink
  "Stroke colour and weight of a package with grade `g`."
  [g selected?]
  [(if selected? gold (stroke-for g))
   (if selected? 2.5 1.4)])
