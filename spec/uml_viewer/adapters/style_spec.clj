(ns uml-viewer.adapters.style-spec
  (:require [speclj.core :refer :all]
            [uml-viewer.adapters.style :as style]
            [uml-viewer.engine.layout :as layout]))

(defn- close? [[ax ay] [bx by]]
  (and (< (Math/abs (- (double ax) bx)) 1e-9)
       (< (Math/abs (- (double ay) by)) 1e-9)))

(describe "arrowhead-shape"
  (it "fills a background triangle for inheritance, tip first"
    (let [{:keys [shape fill points]} (style/arrowhead-shape :triangle [10 0] [0 0])]
      (should= :polygon shape)
      (should= style/bg fill)
      (should= 3 (count points))
      (should (close? [10 0] (first points)))))

  (it "sweeps the wings back by the head size"
    (let [[_ [lx _] [rx _]] (:points (style/arrowhead-shape :triangle [10 0] [0 0]))
          back (* layout/head-size (Math/cos (/ Math/PI 9)))]
      (should (close? [(- 10 back) 0] [lx 0]))
      (should (close? [(- 10 back) 0] [rx 0]))))

  (it "closes an open diamond one head length behind the tip"
    (let [{:keys [shape fill points]} (style/arrowhead-shape :diamond [10 0] [0 0])]
      (should= :polygon shape)
      (should= style/bg fill)
      (should= 4 (count points))
      (should (close? [(- 10 layout/head-size) 0] (nth points 2)))))

  (it "fills a composition diamond with ink"
    (should= style/ink (:fill (style/arrowhead-shape :diamond-fill [10 0] [0 0]))))

  (it "draws an open chevron for any other kind"
    (let [{:keys [shape points]} (style/arrowhead-shape :open [10 0] [0 0])]
      (should= :chevron shape)
      (should= 3 (count points))
      (should (close? [10 0] (second points))))))

(describe "line-ink"
  (it "maps line kinds onto theme inks"
    (should= style/gold (style/line-ink :crap))
    (should= style/muted (style/line-ink :stereo))
    (should= style/ink (style/line-ink :name))
    (should= style/ink (style/line-ink :field))
    (should= style/ink (style/line-ink :op))))
