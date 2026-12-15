;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns app.plugins.context-menu)

;; Keep actions independent of workspace state watches. A menu can outlive
;; its listener (plugin close) or its target (navigation).
(defonce actions (atom {}))

(defn register
  [id plugin-name props callback allowed?]
  (let [label    (aget props "label")
        contexts (set (aget props "contexts"))]
    (when (and (string? label) (<= 1 (count label) 64)
               (seq contexts) (every? #{"shape" "viewport" "thread" "comment"} contexts))
      (swap! actions assoc id
             {:id id
              :key (str (random-uuid))
              :title (str plugin-name " · " label)
              :contexts contexts
              :callback callback
              :allowed? allowed?}))))

(defn unregister
  [id]
  (when (contains? @actions id)
    (swap! actions dissoc id)))

(defn canvas-target
  [{:keys [canvas-position file-id page-id kind selected]}]
  (when canvas-position
    (cond-> {:kind (if (= :shape kind) "shape" "viewport")
             :file-id file-id :page-id page-id :position canvas-position}
      (= :shape kind) (assoc :shape-ids (vec (remove nil? selected))))))

(defn discussion-target
  [thread comment]
  (when thread
    (cond-> {:kind (if comment "comment" "thread")
             :file-id (:file-id thread) :page-id (:page-id thread)
             :position (:position thread) :thread-id (:id thread)}
      comment (assoc :comment-id (:id comment)))))

(defn- available?
  [{:keys [contexts allowed?]} {:keys [kind file-id page-id position] :as target} state]
  (and (contains? contexts kind)
       file-id (= file-id (:current-file-id state))
       page-id (= page-id (:current-page-id state))
       (js/Number.isFinite (:x position))
       (js/Number.isFinite (:y position))
       (case kind
         "shape" (seq (:shape-ids target))
         "thread" (:thread-id target)
         "comment" (and (:thread-id target) (:comment-id target))
         "viewport" true
         false)
       (allowed? kind)))

(defn get-actions
  [registry target state]
  (when target
    (filterv #(available? % target state) (vals registry))))

(defn invoke
  [id {:keys [kind file-id page-id position shape-ids thread-id comment-id] :as target} state]
  (when-let [action (get @actions id)]
    (when (available? action target state)
      ((:callback action)
       (clj->js
        (cond-> {:kind kind
                 :fileId (str file-id)
                 :pageId (str page-id)
                 :position {:x (:x position) :y (:y position)}}
          shape-ids (assoc :shapeIds (mapv str shape-ids))
          thread-id (assoc :threadId (str thread-id))
          comment-id (assoc :commentId (str comment-id))))))))
