(ns uml-viewer.adapters.svg-spec
  (:require [clojure.string :as str]
            [speclj.core :refer :all]
            [uml-viewer.adapters.style :as style]
            [uml-viewer.adapters.svg :as svg]
            [uml-viewer.domain.geom :as geom]))

(defn- nodes
  "Every element in a hiccup tree, depth first."
  [tree]
  (tree-seq vector? #(filter vector? (drop 2 %)) tree))

(defn- tagged [tag tree]
  (filter #(= tag (first %)) (nodes tree)))

(defn- by-id [tree id]
  (first (filter #(= (name id) (get-in % [1 :data-id])) (nodes tree))))

(defn- classed [cls tree]
  (filter #(= cls (get-in % [1 :class])) (nodes tree)))

(defn- texts [tree]
  (map #(nth % 2) (tagged :text tree)))

(defn- a-class [id & {:as more}]
  (merge {:id id
          :name (name id)
          :rect (geom/rect 10 20 120 60)
          :lines [{:kind :name :text (name id)}
                  {:kind :rule}
                  {:kind :op :text "run()"}]}
         more))

(defn- an-edge [from to & {:as more}]
  (merge {:from from :to to :head :open
          :strokes [[[0 0] [50 50]] [[60 60] [100 100]]]
          :tip [100 100] :behind [90 90]}
         more))

(defn- a-scene [& {:as more}]
  (merge {:packages [{:id :view :title "UML viewer"
                      :rect (geom/rect 0 0 400 300)}]
          :classes [(a-class :main) (a-class :hidden :dummy? true)]
          :edges [(an-edge :main :other)]
          :size {:w 400 :h 300 :min-x -10 :min-y 0}}
         more))

(describe "scene->hiccup"
  (it "frames the whole scene in the view box"
    (let [[tag attrs] (svg/scene->hiccup (a-scene))]
      (should= :svg tag)
      (should= "-10 0 410 300" (:viewBox attrs))))

  (it "paints the background first"
    (let [[_ _ bg] (svg/scene->hiccup (a-scene))]
      (should= :rect (first bg))
      (should= (svg/rgb style/bg) (get-in bg [1 :fill]))))

  (it "draws each package as a titled, clickable box"
    (let [p (by-id (svg/scene->hiccup (a-scene)) :view)]
      (should= "package" (get-in p [1 :class]))
      (should= 1 (count (tagged :rect p)))
      (should= ["UML viewer"] (texts p))))

  (it "draws each class with its text lines and rules, skipping layout dummies"
    (let [tree (svg/scene->hiccup (a-scene))
          c (by-id tree :main)]
      (should= "class" (get-in c [1 :class]))
      (should= ["main" "run()"] (texts c))
      (should= 1 (count (tagged :line c)))
      (should-be-nil (by-id tree :hidden))))

  (it "marks a class the user can drill into"
    (let [c (by-id (svg/scene->hiccup (a-scene :classes [(a-class :main :drill? true)])) :main)]
      (should= "true" (get-in c [1 :data-drill]))))

  (it "shows a class's level in its corner"
    (let [c (by-id (svg/scene->hiccup (a-scene :classes [(a-class :main :level 3)])) :main)]
      (should-contain "3" (texts c))))

  (it "draws an oval class as an ellipse"
    (let [c (by-id (svg/scene->hiccup (a-scene :classes [(a-class :actor :shape :oval)])) :actor)]
      (should= 1 (count (tagged :ellipse c)))
      (should= ["actor"] (texts c))))

  (it "draws every stroke of an edge and its arrowhead"
    (let [tree (svg/scene->hiccup (a-scene))]
      (should= 2 (count (classed "stroke" tree)))
      (should= 1 (count (classed "head" tree)))))

  (it "fills a triangle head for inheritance"
    (let [tree (svg/scene->hiccup (a-scene :edges [(an-edge :main :other :head :triangle)]))]
      (should= 1 (count (tagged :polygon tree)))))

  (it "lights up the selected class and the edges that touch it"
    (let [tree (svg/scene->hiccup (a-scene) {:selected :main})
          box (first (tagged :rect (by-id tree :main)))
          stroke (first (classed "stroke" tree))]
      (should= (svg/rgb style/gold) (get-in box [1 :stroke]))
      (should= (svg/rgb style/gold) (get-in stroke [1 :stroke]))))

  (it "paints a violating edge red"
    (let [tree (svg/scene->hiccup (a-scene :edges [(an-edge :main :other :violating true)]))
          stroke (first (classed "stroke" tree))]
      (should= (svg/rgb style/violation) (get-in stroke [1 :stroke]))))

  (it "titles each section of a stacked document"
    (let [tree (svg/scene->hiccup (a-scene :sections [{:title "Library" :title-y 24}]))]
      (should-contain "Library" (texts tree))))

  (it "leaves edges out when the diagram hides them"
    (let [tree (svg/scene->hiccup (a-scene :diagram {:hide-edges true}))]
      (should= [] (tagged :polyline tree)))))

(describe "render"
  (it "produces a standalone SVG document"
    (let [out (svg/render (a-scene))]
      (should (str/starts-with? out "<svg "))
      (should-contain "xmlns=\"http://www.w3.org/2000/svg\"" out)
      (should (str/ends-with? out "</svg>"))))

  (it "escapes text and attributes"
    (let [out (svg/render (a-scene :classes [(a-class :main :lines [{:kind :name :text "<T> & \"q\""}])]))]
      (should-contain "&lt;T&gt; &amp; &quot;q&quot;" out)
      (should-not-contain "<T>" out))))
