;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns frontend-tests.plugins.context-menu-test
  (:require
   [app.plugins.context-menu :as menu]
   [cljs.test :as t :include-macros true]))

(def state {:current-file-id "file" :current-page-id "page"})
(def point {:x -1.25 :y 32.75})
(def thread {:file-id "file" :page-id "page" :position point :id "thread" :content "private"})

(t/deftest explicit-actions
  (let [id       (js/Symbol)
        allowed  (atom true)
        results  (atom [])
        props    #js {:label "Send" :contexts #js ["comment" "thread"]}
        target   (menu/discussion-target thread {:id "reply" :content "private"})
        dispatch #(menu/invoke id target %)]
    (try
      (menu/register id "Plugin" props #(swap! results conj (js->clj %)) (fn [_] @allowed))
      (t/is (= 1 (count (menu/get-actions @menu/actions target state))))
      (t/is (empty? @results))
      (dispatch state)
      (t/is (= [{"kind" "comment" "threadId" "thread" "commentId" "reply"
                 "fileId" "file" "pageId" "page" "position" {"x" -1.25 "y" 32.75}}]
               @results))
      (menu/invoke id (menu/discussion-target thread nil) state)
      (t/is (= "thread" (get (last @results) "kind")))
      (t/is (not (contains? (last @results) "commentId")))
      (dispatch (assoc state :current-page-id "other"))
      (dispatch (assoc state :current-file-id "other"))
      (reset! allowed false)
      (dispatch state)
      (t/is (empty? (menu/get-actions @menu/actions target state)))
      (reset! allowed true)
      (menu/unregister id)
      (dispatch state)
      (t/is (= 2 (count @results)))
      (finally (menu/unregister id)))))

(t/deftest canvas-actions
  (let [id      (js/Symbol)
        results (atom [])
        canvas  {:file-id "file" :page-id "page" :canvas-position point :position {:x 42 :y 36}}
        props   #js {:label "Send" :contexts #js ["viewport" "shape"]}]
    (try
      (menu/register id "Plugin" props #(swap! results conj (js->clj %)) (constantly true))
      (menu/invoke id (menu/canvas-target canvas) state)
      (menu/invoke id (menu/canvas-target (assoc canvas :kind :shape :selected ["a" nil "b"])) state)
      (menu/invoke id (menu/discussion-target thread nil) state)
      (menu/invoke id (menu/canvas-target (dissoc canvas :canvas-position)) state)
      (t/is (= ["viewport" "shape"] (mapv #(get % "kind") @results)))
      (t/is (= {"x" -1.25 "y" 32.75} (get (first @results) "position")))
      (t/is (= ["a" "b"] (get (last @results) "shapeIds")))
      (finally (menu/unregister id)))))
