;;; org-relay-vikunja-test.el --- ERT tests for org-relay-vikunja -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Keywords: outlines, comm
;; URL: https://github.com/cashpw/org-relay-vikunja
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Literate ERT suite for `org-relay-vikunja' covering Vikunja v2.8.0
;; wire mapping, pagination, merge-patch semantics, label sync, error
;; classification, end-to-end `org-relay-sync-source' integration, and
;; gated `plz' adapter behavior.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'url-parse)
(require 'url-util)
(require 'org-relay)
(require 'org-relay-vikunja)
(require 'org-relay-test-helpers)

(declare-function make-plz-response "plz" (&rest rest))
(declare-function make-plz-error "plz" (&rest rest))

;;; Section 1: Inline Vikunja v2.8.0 JSON builders and scripted HTTP harness

(defconst org-relay-vikunja-test--recorded-task-json
  "{\"id\":42,\"title\":\"Renew passport\",\"description\":\"Bring **photos**\\n\\n- old passport\",\"done\":false,\"done_at\":\"0001-01-01T00:00:00Z\",\"due_date\":\"2026-12-28T00:00:00Z\",\"start_date\":\"0001-01-01T00:00:00Z\",\"end_date\":\"2026-12-29T15:45:00Z\",\"priority\":4,\"project_id\":23,\"percent_done\":0,\"hex_color\":\"\",\"identifier\":\"WRK-42\",\"index\":42,\"is_favorite\":false,\"is_unread\":false,\"repeat_after\":0,\"repeat_mode\":0,\"bucket_id\":1,\"position\":65536,\"created\":\"2026-12-01T12:00:00Z\",\"updated\":\"2026-12-20T18:30:00Z\",\"labels\":[{\"id\":3,\"title\":\"errands\",\"hex_color\":\"#ff0000\"},{\"id\":7,\"title\":\"urgent\",\"hex_color\":\"#00ff00\"}],\"assignees\":null,\"attachments\":null,\"reminders\":null}"
  "Verbatim recorded Vikunja v2.8.0 TaskReadOneBody JSON payload.")

(cl-defun org-relay-vikunja-test--task-obj
    (&key (id 42) (project-id 23) (title "Task") (description "")
          (done :false) (priority 0)
          (start-date "0001-01-01T00:00:00Z")
          (due-date "0001-01-01T00:00:00Z")
          (end-date "0001-01-01T00:00:00Z")
          (labels nil labels-p))
  "Build a Vikunja v2 Task hash table suitable for `json-serialize'."
  (let ((ht (make-hash-table :test #'equal)))
    (pcase-dolist
        (`(,k . ,v)
         `(("id" . ,id) ("project_id" . ,project-id) ("title" . ,title)
           ("description" . ,description)
           ("done" . ,(if (eq done t) t :false))
           ("priority" . ,priority)
           ("start_date" . ,start-date) ("due_date" . ,due-date)
           ("end_date" . ,end-date)
           ("labels" . ,(cond
                         ((or (not labels-p) (eq labels :null)) :null)
                         ((null labels) (vector))
                         (t (vconcat
                             (mapcar (lambda (l)
                                       `((id . ,(car l)) (title . ,(cdr l))))
                                     labels)))))))
      (puthash k v ht))
    ht))

(defun org-relay-vikunja-test--task-json (&rest args)
  "Serialize a Vikunja Task JSON string from keyword ARGS."
  (json-serialize (apply #'org-relay-vikunja-test--task-obj args)))

(cl-defun org-relay-vikunja-test--project-obj
    (&key (id 1) (title "Inbox") (parent-project-id 0) (is-archived :false))
  "Build a Vikunja v2 Project alist suitable for `json-serialize'."
  `((id . ,id)
    (title . ,title)
    (parent_project_id . ,parent-project-id)
    (is_archived . ,(if (eq is-archived t) t :false))))

(defun org-relay-vikunja-test--label-obj (id title)
  "Build a Vikunja v2 Label alist with ID and TITLE."
  `((id . ,id) (title . ,title)))

(cl-defun org-relay-vikunja-test--page-json
    (items &key (page 1) (per-page 50) total total-pages)
  "Serialize a Vikunja v2 paginated envelope JSON string for ITEMS."
  (json-serialize
   `((items . ,(vconcat items))
     (page . ,page)
     (per_page . ,per-page)
     (total . ,(or total (length items)))
     (total_pages . ,(or total-pages (if items 1 0))))))

(cl-defun org-relay-vikunja-test--mock-backend
    (handler &key (url "https://todo.cashpw.com/")
             (token "test-token") (filter "done = false"))
  "Create `(BACKEND . GET-CALLS)' wired to recording HTTP HANDLER.
HANDLER receives `(METHOD PATH QUERY HEADERS BODY JSON)' and returns a
response plist `(:status INT :headers ALIST :body STRING)'.  Calling
GET-CALLS returns chronological call plists for `org-relay-test-calls-p'."
  (let ((calls nil))
    (cons
     (org-relay-vikunja-create
      :url url :token token :filter filter
      :http-fn
      (lambda (method req-url headers body)
        (let* ((pq (url-path-and-query (url-generic-parse-url req-url)))
               (path (car pq))
               (qs (cdr pq))
               (query (when (and qs (not (string-empty-p qs)))
                        (mapcar (lambda (p) (cons (car p) (cadr p)))
                                (url-parse-query-string qs))))
               (json (org-relay-vikunja--parse-json body))
               (fmt-cell (assoc "X-Vikunja-Format" headers)))
          (push (list :method method
                      :url req-url
                      :path path
                      :query query
                      :headers headers
                      :content-type (cdr (assoc "Content-Type" headers))
                      :if-match (cdr (assoc "If-Match" headers))
                      :vikunja-format (when fmt-cell
                                        (or (cdr fmt-cell) :present-nil))
                      :authorization (cdr (assoc "Authorization" headers))
                      :body body
                      :json json
                      :json-keys (when (hash-table-p json)
                                   (hash-table-keys json)))
                calls)
          (funcall handler method path query headers body json))))
     (lambda () (reverse calls)))))

;;; Section 2: Pure wire mappers and timezone invariance

(ert-deftest org-relay-vikunja-maps-recorded-task-json ()
  "Verbatim Vikunja v2.8.0 TaskReadOneBody JSON maps to canonical item fields."
  (let* ((raw (org-relay-vikunja--parse-json
               org-relay-vikunja-test--recorded-task-json))
         (item (org-relay-vikunja--task->item raw "W/\"v9\"" "UTC")))
    (should (org-relay-test-item-p item
              :remote-id "42"
              :revision "W/\"v9\""
              :container-id "23"
              :title "Renew passport"
              :status :open
              :priority 4
              :tags '("errands" "urgent")
              :start nil
              :due (org-relay-test-date "2026-12-28")
              :end (org-relay-test-time 2026 12 29 15 45)
              :body "Bring **photos**\n\n- old passport"))))

(ert-deftest org-relay-vikunja-maps-zero-priority-null-labels-and-offsets ()
  "Priority 0, empty/null labels, empty body, done=true, and offset RFC3339 map cleanly."
  (let* ((json-null-labels
          (org-relay-vikunja-test--task-json
           :id 7 :project-id 0 :title "Finished" :description ""
           :done t :priority 0 :labels :null
           :due-date "2026-12-28T10:15:30.500-05:00"))
         (json-empty-labels
          (org-relay-vikunja-test--task-json
           :id 8 :project-id 5 :title "Empty labels" :labels nil))
         (item1 (org-relay-vikunja--task->item
                 (org-relay-vikunja--parse-json json-null-labels) nil "UTC"))
         (item2 (org-relay-vikunja--task->item
                 (org-relay-vikunja--parse-json json-empty-labels) nil "UTC")))
    (should (org-relay-test-item-p item1
              :remote-id "7"
              :container-id nil
              :status :done
              :priority nil
              :tags nil
              :due (org-relay-test-time 2026 12 28 15 15 30)
              :body nil))
    (should (org-relay-test-item-p item2
              :remote-id "8"
              :container-id "5"
              :tags nil))))

(ert-deftest org-relay-vikunja-date-only-invariant-across-host-tz ()
  "Date-only format/parse uses `:date-timezone' at 00:00:00 independent of host TZ."
  (let ((tokyo-fmt nil)
        (ny-fmt nil)
        (tokyo-parsed nil)
        (ny-parsed nil)
        (la-fmt nil)
        (timed-parsed nil))
    (let ((process-environment (cons "TZ=Asia/Tokyo" process-environment)))
      (setq tokyo-fmt (org-relay-vikunja--format-date
                       (org-relay-test-date "2026-12-28") "-07:00")
            tokyo-parsed (org-relay-vikunja--parse-date
                          "2026-12-28T07:00:00Z" "-07:00")
            la-fmt (org-relay-vikunja--format-date
                    (org-relay-test-date "2026-12-28") "America/Los_Angeles")))
    (let ((process-environment (cons "TZ=America/New_York" process-environment)))
      (setq ny-fmt (org-relay-vikunja--format-date
                    (org-relay-test-date "2026-12-28") "-07:00")
            ny-parsed (org-relay-vikunja--parse-date
                       "2026-12-28T07:00:00Z" "-07:00")
            timed-parsed (org-relay-vikunja--parse-date
                          "2026-12-28T15:30:00Z" "-07:00")))
    (should (equal tokyo-fmt "2026-12-28T07:00:00Z"))
    (should (equal ny-fmt "2026-12-28T07:00:00Z"))
    (should (equal la-fmt "2026-12-28T08:00:00Z"))
    (should (equal tokyo-parsed (org-relay-test-date "2026-12-28")))
    (should (equal ny-parsed (org-relay-test-date "2026-12-28")))
    (should (equal timed-parsed (org-relay-test-time 2026 12 28 15 30)))))

;;; Section 3: `pull' pagination and `get'

(ert-deftest org-relay-vikunja-pull-paginates-three-pages-partial ()
  "Pull paginates 3 asymmetric pages (2 + 2 + 1) and returns `:partial' with filter."
  (pcase-let*
      ((`(,backend . ,calls)
        (org-relay-vikunja-test--mock-backend
         (lambda (_method path query _headers _body _json)
           (should (equal path "/api/v2/tasks"))
           (should (equal (cdr (assoc "format" query)) "markdown"))
           (should (equal (cdr (assoc "filter" query)) "done = false"))
           (let ((page (string-to-number (cdr (assoc "page" query)))))
             (list :status 200
                   :headers nil
                   :body
                   (pcase page
                     (1 (org-relay-vikunja-test--page-json
                         (list (org-relay-vikunja-test--task-obj :id 10 :title "T1")
                               (org-relay-vikunja-test--task-obj :id 11 :title "T2"))
                         :page 1 :per-page 2 :total 5 :total-pages 3))
                     (2 (org-relay-vikunja-test--page-json
                         (list (org-relay-vikunja-test--task-obj :id 12 :title "T3")
                               (org-relay-vikunja-test--task-obj :id 13 :title "T4"))
                         :page 2 :per-page 2 :total 5 :total-pages 3))
                     (3 (org-relay-vikunja-test--page-json
                         (list (org-relay-vikunja-test--task-obj :id 14 :title "T5"))
                         :page 3 :per-page 2 :total 5 :total-pages 3))
                     (_ (error "Unexpected page %S" page))))))))
       (res (org-relay-backend-pull backend nil)))
    (should (eq (plist-get res :kind) :partial))
    (should (null (plist-get res :deleted-ids)))
    (should (null (plist-get res :next-cursor)))
    (should (equal (mapcar #'org-relay-item-remote-id (plist-get res :items))
                   '("10" "11" "12" "13" "14")))
    (should (org-relay-test-calls-p (funcall calls)
              :count 3
              :sequence '(get get get)))))

(ert-deftest org-relay-vikunja-pull-unfiltered-is-full-and-handles-empty ()
  "Setting `:filter nil' omits filter param, returns `:full', and stops on total_pages=0."
  (pcase-let*
      ((`(,backend . ,calls)
        (org-relay-vikunja-test--mock-backend
         (lambda (&rest _)
           (list :status 200
                 :headers nil
                 :body (org-relay-vikunja-test--page-json
                        nil :page 1 :per-page 50 :total 0 :total-pages 0)))
         :filter nil))
       (res (org-relay-backend-pull backend nil)))
    (should (eq (plist-get res :kind) :full))
    (should (null (plist-get res :items)))
    (should (org-relay-test-calls-p (funcall calls)
              :count 1
              :nth '(0 :method get
                       :path "/api/v2/tasks"
                       :query (:set (("page" . "1") ("per_page" . "50")
                                     ("format" . "markdown"))))))))

(ert-deftest org-relay-vikunja-get-extracts-etag-and-handles-404 ()
  "Get fetches `?format=markdown', extracts downcased `etag', and maps 404 to `:not-found'."
  (pcase-let*
      ((`(,backend . ,_calls)
        (org-relay-vikunja-test--mock-backend
         (lambda (_method path query _headers _body _json)
           (should (equal (cdr (assoc "format" query)) "markdown"))
           (if (equal path "/api/v2/tasks/42")
               (list :status 200
                     :headers '((etag . "W/\"etag-42\"")
                                (content-type . "application/json"))
                     :body org-relay-vikunja-test--recorded-task-json)
             (list :status 404 :headers nil :body "{\"message\":\"not found\"}")))))
       (item (org-relay-backend-get backend "42"))
       (missing (org-relay-backend-get backend "999")))
    (should (org-relay-test-item-p item
              :remote-id "42"
              :revision "W/\"etag-42\""
              :title "Renew passport"))
    (should (eq missing :not-found))))

;;; Section 4: `create' with labels, cache reuse, and missing container

(ert-deftest org-relay-vikunja-create-syncs-labels-caches-and-preserves-utf8 ()
  "Create posts to `/projects/{id}/tasks?format=markdown', creates missing labels, and caches labels."
  (pcase-let*
      ((next-task-id 99)
       (`(,backend . ,calls)
        (org-relay-vikunja-test--mock-backend
         (lambda (method path _query _headers body json)
           (pcase (list method path)
             ('(post "/api/v2/projects/23/tasks")
              (let ((id next-task-id))
                (setq next-task-id (1+ next-task-id))
                (list :status 201
                      :headers nil
                      :body (org-relay-vikunja-test--task-json
                             :id id :project-id 23
                             :title (gethash "title" json)
                             :description (or (gethash "description" json) "")
                             :priority (or (gethash "priority" json) 0)
                             :due-date (or (gethash "due_date" json)
                                           "0001-01-01T00:00:00Z")))))
             ('(get "/api/v2/labels")
              (list :status 200
                    :headers nil
                    :body (org-relay-vikunja-test--page-json
                           (list (org-relay-vikunja-test--label-obj 1 "work")))))
             ('(post "/api/v2/labels")
              (should (equal (gethash "title" json) "fresh"))
              (list :status 201
                    :headers nil
                    :body (json-serialize
                           (org-relay-vikunja-test--label-obj 7 "fresh"))))
             (`(put ,(pred (string-suffix-p "/labels/bulk")))
              (list :status 200 :headers nil :body body))
             ('(get "/api/v2/tasks/99")
              (list :status 200
                    :headers '((etag . "W/\"v99\""))
                    :body (org-relay-vikunja-test--task-json
                           :id 99 :project-id 23
                           :title "Café review"
                           :description "Line 1\nLine 2"
                           :priority 4
                           :due-date "2026-12-30T00:00:00Z"
                           :labels '((1 . "work") (7 . "fresh")))))
             ('(get "/api/v2/tasks/100")
              (list :status 200
                    :headers '((etag . "W/\"v100\""))
                    :body (org-relay-vikunja-test--task-json
                           :id 100 :project-id 23
                           :title "Second task"
                           :labels '((1 . "work") (7 . "fresh")))))
             (_ (error "Unexpected call %S %S" method path))))))
       (saved1 (org-relay-backend-create
                backend
                (org-relay-item-create
                 :container-id "23"
                 :title "Café review"
                 :status :open
                 :priority 4
                 :due (org-relay-test-date "2026-12-30")
                 :tags '("work" "fresh")
                 :body "Line 1\nLine 2")))
       (saved2 (org-relay-backend-create
                backend
                (org-relay-item-create
                 :container-id "23"
                 :title "Second task"
                 :status :open
                 :tags '("work" "fresh")))))
    (should (org-relay-test-item-p saved1
              :remote-id "99"
              :revision "W/\"v99\""
              :container-id "23"
              :title "Café review"
              :body "Line 1\nLine 2"
              :tags '("work" "fresh")))
    (should (org-relay-test-item-p saved2
              :remote-id "100"
              :revision "W/\"v100\""
              :tags '("work" "fresh")))
    ;; Second create reused cached labels (only 1 GET /labels and 1 POST /labels).
    (should (org-relay-test-calls-p (funcall calls)
              :sequence '(post get post put get post put get)
              :nth '(0 :path "/api/v2/projects/23/tasks"
                       :query (("format" . "markdown"))
                       :content-type "application/json; charset=utf-8"
                       :body (:substr "Line 1\\nLine 2"))
              :nth '(3 :path "/api/v2/tasks/99/labels/bulk"
                       :body "{\"labels\":[{\"id\":1},{\"id\":7}]}")
              :nth '(5 :path "/api/v2/projects/23/tasks"
                       :query (("format" . "markdown"))
                       :content-type "application/json; charset=utf-8")
              :nth '(6 :path "/api/v2/tasks/100/labels/bulk"
                       :body "{\"labels\":[{\"id\":1},{\"id\":7}]}")))))

(ert-deftest org-relay-vikunja-create-without-container-signals-item-error ()
  "Create signals `org-relay-item-error' when `container-id' is nil."
  (pcase-let* ((`(,backend . ,calls)
                (org-relay-vikunja-test--mock-backend
                 (lambda (&rest _) (error "Should not call HTTP")))))
    (should-error
     (org-relay-backend-create backend (org-relay-item-create :title "Orphan"))
     :type 'org-relay-item-error)
    (should (org-relay-test-calls-p (funcall calls) :count 0))))

;;; Section 5: `update' merge-patch semantics, labels, 412/404, and recurring tasks

(ert-deftest org-relay-vikunja-update-title-body-sends-merge-patch-and-format-header ()
  "Updating `title' + `body' sends merge-patch Content-Type, If-Match, and X-Vikunja-Format."
  (pcase-let*
      ((`(,backend . ,calls)
        (org-relay-vikunja-test--mock-backend
         (lambda (_method _path _query _headers _body json)
           (list :status 200
                 :headers '((etag . "W/\"v10\""))
                 :body (org-relay-vikunja-test--task-json
                        :id 42 :project-id 23
                        :title (gethash "title" json)
                        :description (gethash "description" json))))))
       (remote (org-relay-item-create
                :remote-id "42" :revision "W/\"v9\"" :container-id "23"
                :title "Old" :status :open :body "Old body"))
       (updated (org-relay-item-create
                 :remote-id "42" :revision "W/\"v9\"" :container-id "23"
                 :title "New title" :status :open :body "New **md**"))
       (saved (org-relay-backend-update backend updated remote '(title body))))
    (should (org-relay-test-item-p saved
              :remote-id "42"
              :revision "W/\"v10\""
              :title "New title"
              :body "New **md**"))
    (should (org-relay-test-calls-p (funcall calls)
              :count 1
              :nth '(0 :method patch
                       :path "/api/v2/tasks/42"
                       :query nil
                       :content-type "application/merge-patch+json; charset=utf-8"
                       :if-match "W/\"v9\""
                       :vikunja-format "markdown"
                       :json-keys (:set ("title" "description")))))))

(ert-deftest org-relay-vikunja-update-non-body-omits-format-header-and-preserves-md ()
  "Updating `priority' + `due' omits X-Vikunja-Format and shields body from HTML response."
  (pcase-let*
      ((`(,backend . ,calls)
        (org-relay-vikunja-test--mock-backend
         (lambda (&rest _)
           ;; Simulate Vikunja returning HTML when X-Vikunja-Format is omitted.
           (list :status 200
                 :headers '((etag . "W/\"v10\""))
                 :body (org-relay-vikunja-test--task-json
                        :id 42 :project-id 23 :title "Keep"
                        :description "<p><u>Rich HTML</u></p>"
                        :priority 5
                        :due-date "2026-12-31T00:00:00Z")))))
       (remote (org-relay-item-create
                :remote-id "42" :revision "W/\"v9\"" :container-id "23"
                :title "Keep" :status :open :priority 2
                :due (org-relay-test-date "2026-12-20")
                :body "Rich HTML"))
       (updated (org-relay-item-create
                 :remote-id "42" :revision "W/\"v9\"" :container-id "23"
                 :title "Keep" :status :open :priority 5
                 :due (org-relay-test-date "2026-12-31")
                 :body "Rich HTML"))
       (saved (org-relay-backend-update backend updated remote '(priority due))))
    (should (org-relay-test-item-p saved
              :revision "W/\"v10\""
              :priority 5
              :due (org-relay-test-date "2026-12-31")
              :body "Rich HTML"))
    (should (org-relay-test-calls-p (funcall calls)
              :count 1
              :nth '(0 :method patch
                       :path "/api/v2/tasks/42"
                       :query nil
                       :content-type "application/merge-patch+json; charset=utf-8"
                       :if-match "W/\"v9\""
                       :vikunja-format nil
                       :json-keys (:set ("priority" "due_date")))))))

(ert-deftest org-relay-vikunja-update-clears-due-moves-project-and-refreshes-missing-etag ()
  "Clearing due sends zero-time, moving project sends integer project_id, missing ETag triggers GET."
  (pcase-let*
      ((`(,backend . ,calls)
        (org-relay-vikunja-test--mock-backend
         (lambda (method path _query _headers _body json)
           (pcase (list method path)
             ('(patch "/api/v2/tasks/42")
              (should (equal (gethash "due_date" json) "0001-01-01T00:00:00Z"))
              (should (equal (gethash "project_id" json) 31))
              (should (equal (gethash "priority" json) 0))
              ;; Omit ETag header to force follow-up GET refresh.
              (list :status 200
                    :headers nil
                    :body (org-relay-vikunja-test--task-json
                           :id 42 :project-id 31 :title "Moved" :priority 0)))
             ('(get "/api/v2/tasks/42")
              (list :status 200
                    :headers '((etag . "W/\"v11\""))
                    :body (org-relay-vikunja-test--task-json
                           :id 42 :project-id 31 :title "Moved" :priority 0)))
             (_ (error "Unexpected call %S %S" method path))))))
       (remote (org-relay-item-create
                :remote-id "42" :revision nil :container-id "23"
                :title "Moved" :status :open :priority 3
                :due (org-relay-test-date "2026-12-20")))
       (updated (org-relay-item-create
                 :remote-id "42" :container-id "31"
                 :title "Moved" :status :open :priority nil :due nil))
       (saved (org-relay-backend-update
               backend updated remote '(due container-id priority))))
    (should (org-relay-test-item-p saved
              :revision "W/\"v11\""
              :container-id "31"
              :priority nil
              :due nil))
    (should (org-relay-test-calls-p (funcall calls)
              :sequence '(patch get)
              :nth '(0 :json-keys (:set ("due_date" "project_id" "priority")))))))

(ert-deftest org-relay-vikunja-update-tags-only-skips-patch-and-supports-clear ()
  "Tags-only update skips PATCH, uses labels/bulk, and sends empty array `[]' when clearing."
  (pcase-let*
      ((current-labels '((1 . "alpha") (2 . "beta")))
       (`(,backend . ,calls)
        (org-relay-vikunja-test--mock-backend
         (lambda (method path _query _headers body _json)
           (pcase (list method path)
             ('(get "/api/v2/labels")
              (list :status 200
                    :headers nil
                    :body (org-relay-vikunja-test--page-json
                           (list (org-relay-vikunja-test--label-obj 1 "alpha")
                                 (org-relay-vikunja-test--label-obj 2 "beta")))))
             ('(put "/api/v2/tasks/42/labels/bulk")
              (when (equal body "{\"labels\":[]}")
                (setq current-labels nil))
              (list :status 200 :headers nil :body body))
             ('(get "/api/v2/tasks/42")
              (list :status 200
                    :headers '((etag . "W/\"v12\""))
                    :body (org-relay-vikunja-test--task-json
                           :id 42 :project-id 23 :title "Tagged"
                           :labels current-labels)))
             (_ (error "Unexpected call %S %S" method path))))))
       (remote (org-relay-item-create
                :remote-id "42" :revision "W/\"v9\"" :container-id "23"
                :title "Tagged" :status :open :tags nil))
       (with-tags (org-relay-item-create
                   :remote-id "42" :container-id "23"
                   :title "Tagged" :status :open :tags '("alpha" "beta")))
       (saved1 (org-relay-backend-update backend with-tags remote '(tags)))
       (cleared (org-relay-item-create
                 :remote-id "42" :container-id "23"
                 :title "Tagged" :status :open :tags nil))
       (saved2 (org-relay-backend-update backend cleared saved1 '(tags))))
    (should (org-relay-test-item-p saved1
              :revision "W/\"v12\"" :tags '("alpha" "beta")))
    (should (org-relay-test-item-p saved2
              :revision "W/\"v12\"" :tags nil))
    (should (org-relay-test-calls-p (funcall calls)
              :none '(patch)
              :sequence '(get put get put get)
              :nth '(1 :body "{\"labels\":[{\"id\":1},{\"id\":2}]}")
              :nth '(3 :body "{\"labels\":[]}")))))

(ert-deftest org-relay-vikunja-update-title-and-tags-aborts-labels-on-412 ()
  "Combined `title' + `tags' update skips label writes on 412 and refreshes on 200."
  (pcase-let*
      ((patch-status 412)
       (`(,backend . ,calls)
        (org-relay-vikunja-test--mock-backend
         (lambda (method path _query _headers body json)
           (pcase (list method path)
             ('(patch "/api/v2/tasks/42")
              (if (= patch-status 412)
                  (list :status 412 :headers nil
                        :body "{\"message\":\"etag mismatch\"}")
                (list :status 200
                      :headers '((etag . "W/\"v13\""))
                      :body (org-relay-vikunja-test--task-json
                             :id 42 :project-id 23
                             :title (gethash "title" json)))))
             ('(get "/api/v2/labels")
              (list :status 200 :headers nil
                    :body (org-relay-vikunja-test--page-json
                           (list (org-relay-vikunja-test--label-obj 1 "ops")))))
             ('(put "/api/v2/tasks/42/labels/bulk")
              (list :status 200 :headers nil :body body))
             ('(get "/api/v2/tasks/42")
              (list :status 200
                    :headers '((etag . "W/\"v14\""))
                    :body (org-relay-vikunja-test--task-json
                           :id 42 :project-id 23 :title "Renamed"
                           :labels '((1 . "ops")))))
             (_ (error "Unexpected call %S %S" method path))))))
       (remote (org-relay-item-create
                :remote-id "42" :revision "W/\"v12\"" :container-id "23"
                :title "Old" :status :open :tags nil))
       (updated (org-relay-item-create
                 :remote-id "42" :container-id "23"
                 :title "Renamed" :status :open :tags '("ops"))))
    (should (eq (org-relay-backend-update backend updated remote '(title tags))
                :conflict))
    (should (org-relay-test-calls-p (funcall calls)
              :count 1
              :sequence '(patch)))
    (setq patch-status 200)
    (let ((saved (org-relay-backend-update backend updated remote '(title tags))))
      (should (org-relay-test-item-p saved
                :revision "W/\"v14\"" :title "Renamed" :tags '("ops")))
      (should (org-relay-test-calls-p (funcall calls)
                :sequence '(patch patch get put get))))))

(ert-deftest org-relay-vikunja-update-412-404-and-recurring-reset ()
  "Update maps 412 -> `:conflict', 404 -> `:not-found', and recurring done reset."
  (pcase-let*
      ((mode :conflict)
       (`(,backend . ,_calls)
        (org-relay-vikunja-test--mock-backend
         (lambda (_method _path _query _headers _body json)
           (pcase mode
             (:conflict
              (list :status 412 :headers nil :body "{\"message\":\"etag mismatch\"}"))
             (:not-found
              (list :status 404 :headers nil :body "{\"message\":\"not found\"}"))
             (:recurring
              (should (eq (gethash "done" json) t))
              (list :status 200
                    :headers '((etag . "W/\"v15\""))
                    :body (org-relay-vikunja-test--task-json
                           :id 42 :project-id 23 :title "Water plants"
                           :done :false
                           :due-date "2027-01-04T00:00:00Z")))))))
       (remote (org-relay-item-create
                :remote-id "42" :revision "W/\"v9\"" :container-id "23"
                :title "Water plants" :status :open
                :due (org-relay-test-date "2026-12-28")))
       (done-item (org-relay-item-create
                   :remote-id "42" :container-id "23"
                   :title "Water plants" :status :done
                   :due (org-relay-test-date "2026-12-28"))))
    (should (eq (org-relay-backend-update backend done-item remote '(status))
                :conflict))
    (setq mode :not-found)
    (should (eq (org-relay-backend-update backend done-item remote '(status))
                :not-found))
    (setq mode :recurring)
    (should (org-relay-test-item-p
             (org-relay-backend-update backend done-item remote '(status))
             :revision "W/\"v15\""
             :status :open
             :due (org-relay-test-date "2027-01-04")))))

;;; Section 6: `delete', `list-containers', auth, and error classification

(ert-deftest org-relay-vikunja-delete-idempotent-on-204-404-410 ()
  "Delete treats 204, 404, and 410 as `:ok'."
  (pcase-let*
      ((statuses (list 204 404 410))
       (`(,backend . ,_calls)
        (org-relay-vikunja-test--mock-backend
         (lambda (method path _query _headers _body _json)
           (should (eq method 'delete))
           (should (equal path "/api/v2/tasks/42"))
           (list :status (pop statuses) :headers nil :body "")))))
    (should (eq (org-relay-backend-delete backend "42") :ok))
    (should (eq (org-relay-backend-delete backend "42") :ok))
    (should (eq (org-relay-backend-delete backend "42") :ok))))

(ert-deftest org-relay-vikunja-list-containers-paginates-and-maps-hierarchy ()
  "List-containers queries `is_archived=false', paginates, and maps `parent_project_id'."
  (pcase-let*
      ((`(,backend . ,_calls)
        (org-relay-vikunja-test--mock-backend
         (lambda (method path query _headers _body _json)
           (should (eq method 'get))
           (should (equal path "/api/v2/projects"))
           (should (equal (cdr (assoc "is_archived" query)) "false"))
           (let ((page (string-to-number (cdr (assoc "page" query)))))
             (list :status 200
                   :headers nil
                   :body
                   (pcase page
                     (1 (org-relay-vikunja-test--page-json
                         (list (org-relay-vikunja-test--project-obj
                                :id 10 :title "Work" :parent-project-id 0)
                               (org-relay-vikunja-test--project-obj
                                :id 23 :title "Backend" :parent-project-id 10))
                         :page 1 :per-page 2 :total 4 :total-pages 2))
                     (2 (org-relay-vikunja-test--page-json
                         (list (org-relay-vikunja-test--project-obj
                                :id 47 :title "API" :parent-project-id 23)
                               (org-relay-vikunja-test--project-obj
                                :id 88 :title "Old" :parent-project-id 0
                                :is-archived t)
                               ;; Vikunja returns saved filters as negative-ID pseudo-projects.
                               (org-relay-vikunja-test--project-obj
                                :id -2 :title "Mine" :parent-project-id 0))
                         :page 2 :per-page 2 :total 5 :total-pages 2))
                     (_ (error "Unexpected page %S" page))))))))
       (containers (org-relay-backend-list-containers backend)))
    (should (equal containers
                   '((:id "10" :name "Work" :parent-id nil)
                     (:id "23" :name "Backend" :parent-id "10")
                     (:id "47" :name "API" :parent-id "23"))))
    (should (equal (org-relay-container-path "47" (list :containers containers))
                   '("Work" "Backend" "API")))))

(ert-deftest org-relay-vikunja-lazy-token-and-error-classification ()
  "Lazy token sends Bearer auth without leaking secret; HTTP errors map to source/item errors."
  (pcase-let*
      ((status-to-return 200)
       (process-environment
        (cons "ORG_RELAY_VIKUNJA_TEST_SECRET=top-secret-xyz"
              process-environment))
       (`(,backend . ,calls)
        (org-relay-vikunja-test--mock-backend
         (lambda (&rest _)
           (if (= status-to-return 200)
               (list :status 200 :headers nil
                     :body (org-relay-vikunja-test--task-json :id 42 :title "Ok"))
             (list :status status-to-return :headers nil
                   :body "{\"message\":\"rejected\"}")))
         :token (lambda () (getenv "ORG_RELAY_VIKUNJA_TEST_SECRET")))))
    (should-not (string-search "top-secret-xyz" (prin1-to-string backend)))
    (should (org-relay-item-p (org-relay-backend-get backend "42")))
    (should (org-relay-test-calls-p (funcall calls)
              :nth '(0 :authorization "Bearer top-secret-xyz")))
    (dolist (code '(401 403 429 500))
      (setq status-to-return code)
      (let ((err (should-error (org-relay-backend-get backend "42")
                               :type 'org-relay-source-error)))
        (should (equal (plist-get (cddr err) :status) code))))
    (dolist (code '(400 422))
      (setq status-to-return code)
      (let ((err (should-error (org-relay-backend-get backend "42")
                               :type 'org-relay-item-error)))
        (should (equal (plist-get (cddr err) :status) code))))))

;;; Section 7: End-to-end `org-relay-sync-source' integration smoke test

(ert-deftest org-relay-vikunja-e2e-sync-import-push-and-noop ()
  "End-to-end sync imports nested project task, pushes priority+body edit, then stays noop."
  (pcase-let*
      ((server-task (org-relay-vikunja-test--task-obj
                     :id 42 :project-id 23 :title "Ship v2 plugin"
                     :description "Initial notes" :priority 2
                     :due-date "2026-12-28T00:00:00Z"
                     :labels '((1 . "backend"))))
       (server-etag "W/\"e1\"")
       (`(,vikunja-be . ,calls)
        (org-relay-vikunja-test--mock-backend
         (lambda (method path _query _headers _body json)
           (pcase (list method path)
             ('(get "/api/v2/projects")
              (list :status 200 :headers nil
                    :body (org-relay-vikunja-test--page-json
                           (list (org-relay-vikunja-test--project-obj
                                  :id 10 :title "Work" :parent-project-id 0)
                                 (org-relay-vikunja-test--project-obj
                                  :id 23 :title "Backend" :parent-project-id 10)))))
             ('(get "/api/v2/tasks")
              (list :status 200 :headers nil
                    :body (org-relay-vikunja-test--page-json
                           (list server-task))))
             ('(get "/api/v2/tasks/42")
              (list :status 200
                    :headers (list (cons 'etag server-etag))
                    :body (json-serialize server-task)))
             ('(patch "/api/v2/tasks/42")
              (maphash (lambda (k v) (puthash k v server-task)) json)
              (setq server-etag "W/\"e2\"")
              (list :status 200
                    :headers (list (cons 'etag server-etag))
                    :body (json-serialize server-task)))
             (_ (error "Unexpected call %S %S" method path)))))))
    (org-relay-test-with-scenario
        (:files '(("inbox.org" ""))
         :source-name 'vikunja
         :backend vikunja-be
         :map '(:priority ((5 . 0) (4 . 1) (3 . 2) (2 . 3) (1 . 4))))
      (let* ((inbox (org-relay-test-vault-file vault "inbox.org")))
        (setf (org-relay-source-target source)
              (lambda (item ctx)
                (list :file inbox
                      :outline-path (org-relay-container-path
                                     (org-relay-item-container-id item) ctx)
                      :create-missing t)))
        ;; Sync 1: import under * Work / ** Backend.
        (let ((r1 (org-relay-sync-source 'vikunja)))
          (should (org-relay-test-report-p r1
                    :source-name 'vikunja
                    :clean t
                    :op-counts '(:import 1)
                    :applied-count 1)))
        (should (org-relay-test-heading-p (list inbox :title "Ship v2 plugin")
                  :outline-path '("Work" "Backend")
                  :todo "TODO"
                  :priority 3
                  :deadline "<2026-12-28 Mon>"
                  :tags '("backend")
                  :body "Initial notes"
                  :relay-ref "vikunja/42"))
        ;; Local edit: bump priority 3 -> 1 (Vikunja 4) and update body.
        (with-current-buffer (find-file-noselect inbox)
          (goto-char (point-min))
          (re-search-forward "\\[#3\\] Ship v2 plugin")
          (replace-match "[#1] Ship v2 plugin")
          (re-search-forward "Initial notes")
          (replace-match "Updated notes")
          (save-buffer))
        (let ((r2 (org-relay-sync-source 'vikunja)))
          (should (org-relay-test-report-p r2
                    :source-name 'vikunja
                    :clean t
                    :op-counts '(:update 1)
                    :applied-count 1))
          (should (equal (gethash "priority" server-task) 4))
          (should (equal (gethash "description" server-task) "Updated notes"))
          (should (org-relay-test-calls-p
                   (org-relay-test-calls-for (funcall calls) 'patch)
                   :count 1
                   :nth '(0 :path "/api/v2/tasks/42"
                            :content-type "application/merge-patch+json; charset=utf-8"
                            :vikunja-format "markdown"
                            :json-keys (:set ("priority" "description"))))))
        ;; Single-item edit (title only): GET supplies ETag, PATCH sends If-Match
        ;; and omits X-Vikunja-Format since body is untouched.
        (with-current-buffer (find-file-noselect inbox)
          (goto-char (point-min))
          (re-search-forward "Ship v2 plugin")
          (replace-match "Ship v2.8 plugin")
          (let ((r-item (org-relay-sync-item-at-point)))
            (should (org-relay-test-report-p r-item
                      :source-name 'vikunja
                      :clean t
                      :op-counts '(:update 1)
                      :applied-count 1)))
          (save-buffer))
        (should (org-relay-test-calls-p
                 (org-relay-test-calls-for (funcall calls) 'patch)
                 :count 2
                 :nth '(1 :path "/api/v2/tasks/42"
                          :if-match "W/\"e2\""
                          :vikunja-format nil
                          :json-keys (:set ("title")))))
        ;; Final batch sync: clean noop with zero additional PATCH calls.
        (let ((r3 (org-relay-sync-source 'vikunja)))
          (should (org-relay-test-report-p r3
                    :source-name 'vikunja
                    :clean t
                    :op-counts '(:noop 1)
                    :applied-count 0))
          (should (org-relay-test-calls-p
                   (org-relay-test-calls-for (funcall calls) 'patch)
                   :count 2)))))))

;;; Section 8: Gated real-`plz' adapter tests

(ert-deftest org-relay-vikunja-plz-adapter-binary-utf8-and-etag ()
  "Real `plz' adapter encodes UTF-8 bytes as `:body-type binary' and extracts `etag'."
  (skip-unless (require 'plz nil t))
  (let* ((captured nil)
         (payload-str "{\n  \"title\": \"Café\",\n  \"description\": \"line1\\nline2\"\n}"))
    (cl-letf (((symbol-function 'plz)
               (lambda (method url &rest args)
                 (setq captured (list :method method :url url :args args))
                 (make-plz-response
                  :version 1.1
                  :status 200
                  :headers '((etag . "W/\"plz-1\"")
                             (content-type . "application/json"))
                  :body "{\"id\":42,\"title\":\"Café\"}"))))
      (let* ((resp (org-relay-vikunja--plz-request
                    'patch "https://todo.cashpw.com/api/v2/tasks/42"
                    '(("Content-Type" . "application/merge-patch+json; charset=utf-8"))
                    payload-str))
             (args (plist-get captured :args))
             (sent-body (plist-get args :body)))
        (should (eq (plist-get args :as) 'response))
        (should (eq (plist-get args :then) 'sync))
        (should (eq (plist-get args :body-type) 'binary))
        (should-not (multibyte-string-p sent-body))
        (should (string-search "\n" sent-body))
        (should (equal (decode-coding-string sent-body 'utf-8) payload-str))
        (should (equal (plist-get resp :status) 200))
        (should (equal (org-relay-vikunja--header
                        (plist-get resp :headers) 'etag)
                       "W/\"plz-1\"")))
      ;; Body-less GET omits `:body' and `:body-type'.
      (org-relay-vikunja--plz-request
       'get "https://todo.cashpw.com/api/v2/tasks/42" nil nil)
      (let ((get-args (plist-get captured :args)))
        (should-not (plist-member get-args :body))
        (should-not (plist-member get-args :body-type))))))

(ert-deftest org-relay-vikunja-plz-adapter-maps-http-and-curl-errors ()
  "Real `plz' adapter extracts HTTP response from `plz-http-error' and maps curl errors."
  (skip-unless (require 'plz nil t))
  (let ((backend (org-relay-vikunja-create
                  :url "https://todo.cashpw.com"
                  :token "tok"))
        (remote (org-relay-item-create
                 :remote-id "42" :revision "W/\"old\"" :title "Task" :status :open)))
    ;; HTTP 412 via `plz-http-error' -> cleanly returns `:conflict' on update.
    (cl-letf (((symbol-function 'plz)
               (lambda (&rest _)
                 (signal 'plz-http-error
                         (list "HTTP error"
                               (make-plz-error
                                :response (make-plz-response
                                           :status 412
                                           :headers nil
                                           :body "{\"message\":\"precondition failed\"}")))))))
      (should (eq (org-relay-backend-update
                   backend
                   (org-relay-item-create :remote-id "42" :title "New" :status :open)
                   remote '(title))
                  :conflict)))
    ;; Curl transport failure via `plz-curl-error' -> `org-relay-source-error'.
    (cl-letf (((symbol-function 'plz)
               (lambda (&rest _)
                 (signal 'plz-curl-error
                         (list "Curl error"
                               (make-plz-error
                                :curl-error '(7 . "Failed to connect to host.")))))))
      (let ((err (should-error (org-relay-backend-get backend "42")
                               :type 'org-relay-source-error)))
        (should (eq (plist-get (cddr err) :reason) :transport))
        (should (equal (plist-get (cddr err) :curl-error)
                       '(7 . "Failed to connect to host.")))))))

;;; Section 9: Canonical HTTP reasons, token safety, run caching, and async API

(ert-deftest org-relay-vikunja-http-status-reasons ()
  "HTTP error classifier assigns canonical `:reason' while preserving metadata."
  (pcase-let*
      ((status-to-return 401)
       (`(,backend . ,_calls)
        (org-relay-vikunja-test--mock-backend
         (lambda (&rest _)
           (list :status status-to-return
                 :headers nil
                 :body "{\"message\":\"rejected\"}")))))
    (pcase-dolist (`(,code ,err-type ,expected-reason)
                   '((401 org-relay-source-error :auth)
                     (403 org-relay-source-error :forbidden)
                     (429 org-relay-source-error :rate-limited)
                     (400 org-relay-item-error :validation)
                     (422 org-relay-item-error :validation)
                     (500 org-relay-source-error :server-error)
                     (503 org-relay-source-error :server-error)
                     (599 org-relay-source-error :server-error)
                     (418 org-relay-source-error :http-error)))
      (setq status-to-return code)
      (let* ((err (should-error (org-relay-backend-get backend "42")
                                :type err-type))
             (plist (cddr err)))
        (should (eq (plist-get plist :reason) expected-reason))
        (should (equal (plist-get plist :status) code))
        (should (eq (plist-get plist :method) 'get))
        (should (equal (plist-get plist :path) "/tasks/42"))
        (should (equal (plist-get plist :body) "{\"message\":\"rejected\"}"))))))

(ert-deftest org-relay-vikunja-token-validation-crlf-and-thunk-error-no-leak ()
  "Token resolver trims outer whitespace, rejects CR/LF, and wraps thunk errors safely."
  (let ((tok-val "  trimmed-secret-1\n"))
    (pcase-let*
        ((`(,backend . ,calls)
          (org-relay-vikunja-test--mock-backend
           (lambda (&rest _)
             (list :status 200 :headers nil
                   :body (org-relay-vikunja-test--task-json :id 42 :title "Ok")))
           :token (lambda ()
                    (if (eq tok-val :throw)
                        (error "Vault read failed for secret-tok-XYZ")
                      tok-val)))))
      ;; Trailing newline and outer spaces are trimmed cleanly.
      (should (org-relay-item-p (org-relay-backend-get backend "42")))
      (should (org-relay-test-calls-p (funcall calls)
                :nth '(0 :authorization "Bearer trimmed-secret-1")))
      ;; Embedded CR or LF triggers header-injection rejection without secret echo.
      (dolist (bad '("tok-secret-A\r\nX-Evil: 1"
                     "tok-secret-B\nX-Evil: 1"
                     "tok-secret-C\rX-Evil: 1"))
        (setq tok-val bad)
        (let ((err (should-error (org-relay-backend-get backend "42")
                                 :type 'org-relay-source-error)))
          (should (eq (plist-get (cddr err) :reason) :invalid-token))
          (should-not (string-search "tok-secret-" (prin1-to-string err)))))
      ;; Blank or nil token signals `:missing-token'.
      (dolist (empty '(nil "" "   \n\t "))
        (setq tok-val empty)
        (let ((err (should-error (org-relay-backend-get backend "42")
                                 :type 'org-relay-source-error)))
          (should (eq (plist-get (cddr err) :reason) :missing-token))))
      ;; Generic thunk error wraps into `:missing-token' without echoing secret text.
      (setq tok-val :throw)
      (let ((err (should-error (org-relay-backend-get backend "42")
                               :type 'org-relay-source-error)))
        (should (eq (plist-get (cddr err) :reason) :missing-token))
        (should-not (string-search "secret-tok-XYZ" (prin1-to-string err)))))))

(ert-deftest org-relay-vikunja-run-token-caching-and-standalone-lifecycle ()
  "Run-scoped token cache evaluates `:token' once per run without struct leaks."
  (let ((tok-calls 0)
        (tok-seq '("secret-run-1" "secret-run-2" "secret-standalone-1"
                   "secret-standalone-2" "secret-get-1" "secret-get-2"))
        (fail-page2 nil))
    (pcase-let*
        ((`(,backend . ,calls)
          (org-relay-vikunja-test--mock-backend
           (lambda (_method path query _headers _body _json)
             (let ((page (string-to-number (or (cdr (assoc "page" query)) "1"))))
               (cond
                ((and fail-page2 (= page 2))
                 (list :status 500 :headers nil :body "{\"message\":\"boom\"}"))
                ((equal path "/api/v2/projects")
                 (list :status 200 :headers nil
                       :body (org-relay-vikunja-test--page-json
                              (list (org-relay-vikunja-test--project-obj
                                     :id page :title (format "P%d" page)))
                              :page page :per-page 1 :total 2 :total-pages 2)))
                ((equal path "/api/v2/tasks")
                 (list :status 200 :headers nil
                       :body (org-relay-vikunja-test--page-json
                              (list (org-relay-vikunja-test--task-obj
                                     :id (+ 10 page) :title (format "T%d" page)))
                              :page page :per-page 1 :total 2 :total-pages 2)))
                (t
                 (list :status 200 :headers nil
                       :body (org-relay-vikunja-test--task-json :id 42 :title "Ok"))))))
           :token (lambda ()
                    (setq tok-calls (1+ tok-calls))
                    (pop tok-seq)))))
      ;; Explicit begin-run / end-run shares 1 token across containers + pull + get.
      (org-relay-backend-begin-run backend)
      (unwind-protect
          (progn
            (should (= (length (org-relay-backend-list-containers backend)) 2))
            (should (= (length (plist-get (org-relay-backend-pull backend nil) :items)) 2))
            (should (org-relay-item-p (org-relay-backend-get backend "42")))
            (should (= tok-calls 1)))
        (org-relay-backend-end-run backend))
      (should-not (gethash backend org-relay-vikunja--run-tokens))
      ;; Secret purity while cached in `org-relay-vikunja--run-tokens':
      ;; a backend whose `:token' reads an env var and whose `:http-fn' does
      ;; not close over recorded headers never exposes the token in
      ;; `prin1-to-string', even mid-run while cached.
      (let* ((process-environment
              (cons "ORG_RELAY_VIKUNJA_RUN_SECRET=cached-secret-never-printed"
                    process-environment))
             (clean-be (org-relay-vikunja-create
                        :url "https://todo.cashpw.com"
                        :token (lambda ()
                                 (getenv "ORG_RELAY_VIKUNJA_RUN_SECRET"))
                        :http-fn (lambda (&rest _)
                                   (list :status 200 :headers nil
                                         :body (org-relay-vikunja-test--task-json
                                                :id 42 :title "Ok"))))))
        (org-relay-backend-begin-run clean-be)
        (unwind-protect
            (progn
              (should (org-relay-item-p (org-relay-backend-get clean-be "42")))
              (should (equal (gethash clean-be org-relay-vikunja--run-tokens)
                             "cached-secret-never-printed"))
              (should-not (string-search "cached-secret-never-printed"
                                         (prin1-to-string clean-be))))
          (org-relay-backend-end-run clean-be))
        (should-not (gethash clean-be org-relay-vikunja--run-tokens)))
      ;; Second run evaluates a fresh token.
      (org-relay-backend-begin-run backend)
      (unwind-protect
          (progn
            (should (org-relay-item-p (org-relay-backend-get backend "42")))
            (should (= tok-calls 2)))
        (org-relay-backend-end-run backend))
      (should-not (gethash backend org-relay-vikunja--run-tokens))
      ;; Standalone multi-page pull caches across pages and cleans up on success.
      (should (= (length (plist-get (org-relay-backend-pull backend nil) :items)) 2))
      (should (= tok-calls 3))
      (should-not (gethash backend org-relay-vikunja--run-tokens))
      ;; Standalone multi-page list-containers cleans up even on error.
      (setq fail-page2 t)
      (should-error (org-relay-backend-list-containers backend)
                    :type 'org-relay-source-error)
      (should (= tok-calls 4))
      (should-not (gethash backend org-relay-vikunja--run-tokens))
      ;; Standalone `get' outside a run rotates fresh each call and leaves no cache.
      (setq fail-page2 nil)
      (should (org-relay-item-p (org-relay-backend-get backend "42")))
      (should (org-relay-item-p (org-relay-backend-get backend "42")))
      (should (= tok-calls 6))
      (should-not (gethash backend org-relay-vikunja--run-tokens))
      ;; Confirm authorizations actually used the expected rotated tokens.
      (let ((auths (mapcar (lambda (c) (plist-get c :authorization))
                           (funcall calls))))
        (should (equal (cl-subseq auths (- (length auths) 2))
                       '("Bearer secret-get-1" "Bearer secret-get-2")))))))

(ert-deftest org-relay-vikunja-async-list-containers-pull-and-get-deferred ()
  "Async `list-containers', `pull', and `get' work with deferred `:async-http-fn'."
  (let* ((pending nil)
         (tok-calls 0)
         (backend
          (org-relay-vikunja-create
           :url "https://todo.cashpw.com"
           :token (lambda ()
                    (setq tok-calls (1+ tok-calls))
                    (format "async-tok-%d" tok-calls))
           :async-http-fn
           (lambda (method url headers body on-ok on-err)
             (let ((req (list :method method :url url :headers headers
                              :body body :ok on-ok :err on-err
                              :cancelled nil)))
               (push req pending)
               (lambda () (plist-put req :cancelled t)))))))
    ;; 1. Standalone list-containers-async across 2 pages (1 token resolution).
    (let ((containers nil)
          (got-err nil))
      (org-relay-backend-list-containers-async
       backend
       (lambda (res) (setq containers res))
       (lambda (err) (setq got-err err)))
      (should (= (length pending) 1))
      (should (string-search "page=1" (plist-get (car pending) :url)))
      (let ((r1 (pop pending)))
        (funcall (plist-get r1 :ok)
                 (list :status 200 :headers nil
                       :body (org-relay-vikunja-test--page-json
                              (list (org-relay-vikunja-test--project-obj
                                     :id 10 :title "Work" :parent-project-id 0))
                              :page 1 :per-page 1 :total 2 :total-pages 2))))
      (should (= (length pending) 1))
      (should (string-search "page=2" (plist-get (car pending) :url)))
      (let ((r2 (pop pending)))
        (should (equal (cdr (assoc "Authorization" (plist-get r2 :headers)))
                       "Bearer async-tok-1"))
        (funcall (plist-get r2 :ok)
                 (list :status 200 :headers nil
                       :body (org-relay-vikunja-test--page-json
                              (list (org-relay-vikunja-test--project-obj
                                     :id 23 :title "API" :parent-project-id 10)
                                    (org-relay-vikunja-test--project-obj
                                     :id 99 :title "Archived" :is-archived t)
                                    (org-relay-vikunja-test--project-obj
                                     :id -1 :title "Filter"))
                              :page 2 :per-page 1 :total 2 :total-pages 2))))
      (should-not got-err)
      (should (= tok-calls 1))
      (should-not (gethash backend org-relay-vikunja--run-tokens))
      (should (equal containers
                     '((:id "10" :name "Work" :parent-id nil)
                       (:id "23" :name "API" :parent-id "10")))))
    ;; 2. Standalone pull-async across 2 pages clears label-cache and cleans token.
    (setf (org-relay-vikunja-label-cache backend) (make-hash-table :test #'equal))
    (let ((pull-res nil)
          (got-err nil))
      (org-relay-backend-pull-async
       backend nil
       (lambda (res) (setq pull-res res))
       (lambda (err) (setq got-err err)))
      (should-not (org-relay-vikunja-label-cache backend))
      (let ((r1 (pop pending)))
        (funcall (plist-get r1 :ok)
                 (list :status 200 :headers nil
                       :body (org-relay-vikunja-test--page-json
                              (list (org-relay-vikunja-test--task-obj :id 1 :title "One"))
                              :page 1 :per-page 1 :total 2 :total-pages 2))))
      (let ((r2 (pop pending)))
        (funcall (plist-get r2 :ok)
                 (list :status 200 :headers nil
                       :body (org-relay-vikunja-test--page-json
                              (list (org-relay-vikunja-test--task-obj :id 2 :title "Two"))
                              :page 2 :per-page 1 :total 2 :total-pages 2))))
      (should-not got-err)
      (should (= tok-calls 2))
      (should-not (gethash backend org-relay-vikunja--run-tokens))
      (should (eq (plist-get pull-res :kind) :partial))
      (should (equal (mapcar #'org-relay-item-remote-id (plist-get pull-res :items))
                     '("1" "2"))))
    ;; 3. get-async: 200 with ETag, 404 -> :not-found, 401 -> :auth, 422 -> :validation.
    (let ((item nil) (missing nil) (err401 nil) (err422 nil))
      (org-relay-backend-get-async backend "42"
                                   (lambda (v) (setq item v))
                                   (lambda (e) (error "Unexpected err %S" e)))
      (funcall (plist-get (pop pending) :ok)
               (list :status 200
                     :headers '((etag . "W/\"async-42\""))
                     :body org-relay-vikunja-test--recorded-task-json))
      (should (org-relay-test-item-p item
                :remote-id "42" :revision "W/\"async-42\"" :title "Renew passport"))
      (org-relay-backend-get-async backend "999"
                                   (lambda (v) (setq missing v))
                                   (lambda (e) (error "Unexpected err %S" e)))
      (funcall (plist-get (pop pending) :ok)
               (list :status 404 :headers nil :body "{\"message\":\"not found\"}"))
      (should (eq missing :not-found))
      (org-relay-backend-get-async backend "42"
                                   (lambda (_) (error "Expected 401 error"))
                                   (lambda (e) (setq err401 e)))
      (funcall (plist-get (pop pending) :ok)
               (list :status 401 :headers nil :body "{\"message\":\"expired\"}"))
      (should (eq (car err401) 'org-relay-source-error))
      (should (eq (plist-get (cddr err401) :reason) :auth))
      (org-relay-backend-get-async backend "42"
                                   (lambda (_) (error "Expected 422 error"))
                                   (lambda (e) (setq err422 e)))
      (funcall (plist-get (pop pending) :ok)
               (list :status 422 :headers nil :body "{\"message\":\"bad\"}"))
      (should (eq (car err422) 'org-relay-item-error))
      (should (eq (plist-get (cddr err422) :reason) :validation)))))

(ert-deftest org-relay-vikunja-async-cancel-cleans-token-scope-and-suppresses-late ()
  "Cancelling standalone async pull/containers runs `end-run' and drops late replies."
  (let* ((pending nil)
         (backend
          (org-relay-vikunja-create
           :url "https://todo.cashpw.com"
           :token (lambda () "cancel-secret")
           :async-http-fn
           (lambda (_method url _headers _body on-ok on-err)
             (let ((req (list :url url :ok on-ok :err on-err :cancelled nil)))
               (push req pending)
               (lambda () (plist-put req :cancelled t)))))))
    ;; Cancel mid-way through standalone pull-async (page 2 in flight).
    (let* ((cb-called nil)
           (cancel (org-relay-backend-pull-async
                    backend nil
                    (lambda (_) (setq cb-called :ok))
                    (lambda (_) (setq cb-called :err)))))
      (should (functionp cancel))
      (let ((r1 (pop pending)))
        (funcall (plist-get r1 :ok)
                 (list :status 200 :headers nil
                       :body (org-relay-vikunja-test--page-json
                              (list (org-relay-vikunja-test--task-obj :id 1 :title "P1"))
                              :page 1 :per-page 1 :total 3 :total-pages 3))))
      (should (equal (gethash backend org-relay-vikunja--run-tokens) "cancel-secret"))
      (let ((r2 (pop pending)))
        (funcall cancel)
        (should (plist-get r2 :cancelled))
        (should-not (gethash backend org-relay-vikunja--run-tokens))
        ;; Late responses after cancel must not invoke callbacks.
        (funcall (plist-get r2 :ok)
                 (list :status 200 :headers nil
                       :body (org-relay-vikunja-test--page-json nil :page 2 :total-pages 2)))
        (funcall (plist-get r2 :err)
                 (list 'org-relay-source-error "late" :reason :transport))
        (should-not cb-called)
        ;; Repeated cancel is idempotent.
        (funcall cancel)))
    ;; Cancel mid-way through standalone list-containers-async also clears token.
    (let* ((cb-called nil)
           (cancel (org-relay-backend-list-containers-async
                    backend
                    (lambda (_) (setq cb-called :ok))
                    (lambda (_) (setq cb-called :err)))))
      (should (equal (gethash backend org-relay-vikunja--run-tokens) "cancel-secret"))
      (let ((r1 (pop pending)))
        (funcall cancel)
        (should (plist-get r1 :cancelled))
        (should-not (gethash backend org-relay-vikunja--run-tokens))
        (funcall (plist-get r1 :ok)
                 (list :status 200 :headers nil
                       :body (org-relay-vikunja-test--page-json nil :page 1 :total-pages 1)))
        (should-not cb-called)))
    ;; Standalone error clears token cache too.
    (let ((got-err nil))
      (org-relay-backend-pull-async
       backend nil
       (lambda (_) (error "Expected error"))
       (lambda (e) (setq got-err e)))
      (should (equal (gethash backend org-relay-vikunja--run-tokens) "cancel-secret"))
      (funcall (plist-get (pop pending) :err)
               (list 'org-relay-source-error "offline" :reason :transport))
      (should (eq (plist-get (cddr got-err) :reason) :transport))
      (should-not (gethash backend org-relay-vikunja--run-tokens)))
    ;; Outer begin-run owns token scope: cancelling inner pull-async preserves it.
    (org-relay-backend-begin-run backend)
    (unwind-protect
        (let ((cancel (org-relay-backend-pull-async
                       backend nil #'ignore #'ignore)))
          (pop pending)
          (funcall cancel)
          (should (equal (gethash backend org-relay-vikunja--run-tokens)
                         "cancel-secret")))
      (org-relay-backend-end-run backend))
    (should-not (gethash backend org-relay-vikunja--run-tokens))))

(ert-deftest org-relay-vikunja-async-paginate-trampoline-constant-stack ()
  "Async pagination trampoline handles 300 sync-callback pages in constant stack."
  (let* ((total-pages 300)
         (backend
          (org-relay-vikunja-create
           :url "https://todo.cashpw.com"
           :token "tok"
           :filter nil
           :async-http-fn
           (lambda (_method url _headers _body on-ok _on-err)
             (let* ((pq (url-path-and-query (url-generic-parse-url url)))
                    (q (url-parse-query-string (cdr pq)))
                    (page (string-to-number (cadr (assoc "page" q)))))
               (funcall on-ok
                        (list :status 200 :headers nil
                              :body (org-relay-vikunja-test--page-json
                                     (list (org-relay-vikunja-test--task-obj
                                            :id page
                                            :title (format "T%d" page)))
                                     :page page :per-page 1
                                     :total total-pages
                                     :total-pages total-pages))))
             nil)))
         (result nil)
         (got-err nil))
    (let ((max-lisp-eval-depth 250))
      (org-relay-backend-pull-async
       backend nil
       (lambda (res) (setq result res))
       (lambda (err) (setq got-err err))))
    (should-not got-err)
    (should (= (length (plist-get result :items)) total-pages))
    (should (equal (org-relay-item-remote-id (car (plist-get result :items))) "1"))
    (should (equal (org-relay-item-remote-id
                    (car (last (plist-get result :items))))
                   "300"))
    ;; Exceeding `org-relay-vikunja--max-pages' reports `:pagination-limit'.
    (let* ((over-be
            (org-relay-vikunja-create
             :url "https://todo.cashpw.com"
             :token "tok"
             :filter nil
             :async-http-fn
             (lambda (_method _url _headers _body on-ok _on-err)
               (funcall on-ok
                        (list :status 200 :headers nil
                              :body (org-relay-vikunja-test--page-json
                                     nil :page 1 :per-page 1
                                     :total 9999 :total-pages 9999)))
               nil)))
           (limit-err nil))
      (let ((org-relay-vikunja--max-pages 5))
        (org-relay-backend-pull-async
         over-be nil
         (lambda (_) (error "Expected pagination-limit error"))
         (lambda (err) (setq limit-err err))))
      (should (eq (car limit-err) 'org-relay-source-error))
      (should (eq (plist-get (cddr limit-err) :reason) :pagination-limit)))))

(ert-deftest org-relay-vikunja-async-fallback-sync-http-fn-and-e2e-run-source-async ()
  "Custom sync `:http-fn' falls back cleanly and works end-to-end with async sync."
  (let ((tok-calls 0))
    (pcase-let*
        ((`(,backend . ,calls)
          (org-relay-vikunja-test--mock-backend
           (lambda (method path _query _headers _body _json)
             (pcase (list method path)
               ('(get "/api/v2/projects")
                (list :status 200 :headers nil
                      :body (org-relay-vikunja-test--page-json
                             (list (org-relay-vikunja-test--project-obj
                                    :id 10 :title "Inbox")))))
               ('(get "/api/v2/tasks")
                (list :status 200 :headers nil
                      :body (org-relay-vikunja-test--page-json
                             (list (org-relay-vikunja-test--task-obj
                                    :id 42 :project-id 10 :title "Async task")))))
               ('(get "/api/v2/tasks/42")
                (list :status 200 :headers '((etag . "W/\"e1\""))
                      :body (org-relay-vikunja-test--task-json
                             :id 42 :project-id 10 :title "Async task")))
               (_ (error "Unexpected %S %S" method path))))
           :token (lambda ()
                    (setq tok-calls (1+ tok-calls))
                    "fallback-tok"))))
      (org-relay-test-with-scenario
          (:files '(("inbox.org" ""))
           :source-name 'vikunja
           :backend backend)
        (let ((inbox (org-relay-test-vault-file vault "inbox.org"))
              (report nil))
          (setf (org-relay-source-target source)
                (list :file inbox :create-missing t))
          (org-relay--run-source-async
           source
           :on-done (lambda (r) (setq report r)))
          (should (org-relay-test-report-p report
                    :source-name 'vikunja
                    :clean t
                    :op-counts '(:import 1)
                    :applied-count 1))
          (should (= tok-calls 1))
          (should-not (gethash backend org-relay-vikunja--run-tokens))
          (should (org-relay-test-calls-p (funcall calls)
                    :sequence '(get get)))
          (should (org-relay-test-heading-p (list inbox :title "Async task")
                    :todo "TODO"
                    :relay-ref "vikunja/42")))))))

(ert-deftest org-relay-vikunja-plz-adapter-timeouts-noquery-and-sanitized-error ()
  "Sync `plz' adapter sets timeouts/`:noquery' and sanitizes generic `plz' errors."
  (skip-unless (require 'plz nil t))
  (let ((captured nil))
    (cl-letf (((symbol-function 'plz)
               (lambda (method url &rest args)
                 (setq captured (list :method method :url url :args args))
                 (make-plz-response :version 1.1 :status 200
                                    :headers nil :body "{}"))))
      (org-relay-vikunja--plz-request
       'get "https://todo.cashpw.com/api/v2/tasks"
       '(("Authorization" . "Bearer secret-sync-1")) nil)
      (let ((args (plist-get captured :args)))
        (should (equal (plist-get args :connect-timeout)
                       org-relay-vikunja--connect-timeout))
        (should (equal (plist-get args :timeout)
                       org-relay-vikunja--http-timeout))
        (should (eq (plist-get args :noquery) t)))))
  ;; Generic `(error ...)' (such as `plz' sentinel no-result error) must never
  ;; leak the `Authorization' header or bearer token.
  (let ((backend (org-relay-vikunja-create
                  :url "https://todo.cashpw.com"
                  :token "super-secret-sync-token-999")))
    (cl-letf (((symbol-function 'plz)
               (lambda (_method _url &rest args)
                 (error "Plz: NO RESULT FROM PROCESS:p ARGS:%S" args))))
      (let ((err (should-error (org-relay-backend-get backend "42")
                               :type 'org-relay-source-error)))
        (should (eq (plist-get (cddr err) :reason) :transport))
        (should-not (string-search "Authorization" (prin1-to-string err)))
        (should-not (string-search "super-secret-sync-token-999"
                                   (prin1-to-string err)))))))

(ert-deftest org-relay-vikunja-plz-request-async-callbacks-and-errors ()
  "Async `plz' adapter sets timeouts/`:noquery', handles `:else' responses, and sanitizes errors."
  (skip-unless (require 'plz nil t))
  (let ((captured nil)
        (backend (org-relay-vikunja-create
                  :url "https://todo.cashpw.com"
                  :token "super-secret-async-token-888")))
    ;; 1. Verify `:connect-timeout', `:timeout', `:noquery', `:then', `:else'.
    (cl-letf (((symbol-function 'plz)
               (lambda (method url &rest args)
                 (setq captured (list :method method :url url :args args))
                 (funcall (plist-get args :then)
                          (make-plz-response
                           :version 1.1 :status 200
                           :headers '((etag . "W/\"p-async\""))
                           :body (org-relay-vikunja-test--task-json
                                  :id 42 :title "Async Ok")))
                 nil)))
      (let ((got nil))
        (org-relay-backend-get-async
         backend "42"
         (lambda (item) (setq got item))
         (lambda (err) (error "Unexpected error: %S" err)))
        (should (org-relay-test-item-p got
                  :remote-id "42" :revision "W/\"p-async\"" :title "Async Ok"))
        (let ((args (plist-get captured :args)))
          (should (eq (plist-get args :as) 'response))
          (should (equal (plist-get args :connect-timeout) 5))
          (should (equal (plist-get args :timeout) 30))
          (should (eq (plist-get args :noquery) t))
          (should (functionp (plist-get args :then)))
          (should (functionp (plist-get args :else))))))
    ;; 2. `:else' with `plz-error-response' (404 -> :not-found, 401 -> :auth).
    (cl-letf (((symbol-function 'plz)
               (lambda (_method _url &rest args)
                 (funcall (plist-get args :else)
                          (make-plz-error
                           :response (make-plz-response
                                      :status 404 :headers nil
                                      :body "{\"message\":\"missing\"}")))
                 nil)))
      (let ((got nil))
        (org-relay-backend-get-async
         backend "999"
         (lambda (v) (setq got v))
         (lambda (e) (error "Unexpected error: %S" e)))
        (should (eq got :not-found))))
    (cl-letf (((symbol-function 'plz)
               (lambda (_method _url &rest args)
                 (funcall (plist-get args :else)
                          (make-plz-error
                           :response (make-plz-response
                                      :status 401 :headers nil
                                      :body "{\"message\":\"unauthorized\"}")))
                 nil)))
      (let ((got-err nil))
        (org-relay-backend-get-async
         backend "42"
         (lambda (_) (error "Expected auth error"))
         (lambda (e) (setq got-err e)))
        (should (eq (car got-err) 'org-relay-source-error))
        (should (eq (plist-get (cddr got-err) :reason) :auth))
        (should (equal (plist-get (cddr got-err) :status) 401))))
    ;; 3. `:else' with curl transport error -> `:reason :transport'.
    (cl-letf (((symbol-function 'plz)
               (lambda (_method _url &rest args)
                 (funcall (plist-get args :else)
                          (make-plz-error
                           :curl-error '(28 . "Operation timeout.")))
                 nil)))
      (let ((got-err nil))
        (org-relay-backend-get-async
         backend "42"
         (lambda (_) (error "Expected transport error"))
         (lambda (e) (setq got-err e)))
        (should (eq (car got-err) 'org-relay-source-error))
        (should (eq (plist-get (cddr got-err) :reason) :transport))
        (should (equal (plist-get (cddr got-err) :curl-error)
                       '(28 . "Operation timeout.")))))
    ;; 4. Generic `(error ...)' during launch is sanitized (zero secret leak).
    (cl-letf (((symbol-function 'plz)
               (lambda (_method _url &rest args)
                 (error "Plz launch failed ARGS:%S" args))))
      (let ((got-err nil))
        (org-relay-backend-get-async
         backend "42"
         (lambda (_) (error "Expected transport error"))
         (lambda (e) (setq got-err e)))
        (should (eq (car got-err) 'org-relay-source-error))
        (should (eq (plist-get (cddr got-err) :reason) :transport))
        (should-not (string-search "Authorization" (prin1-to-string got-err)))
        (should-not (string-search "super-secret-async-token-888"
                                   (prin1-to-string got-err)))))))

(ert-deftest org-relay-vikunja-plz-request-async-cancel-live-and-exited ()
  "Async `plz' cancel kills live proc+buffer with sentinel ignored, and spares dead proc buffer."
  (skip-unless (require 'plz nil t))
  ;; Case 1: Live process -> sentinel set to `ignore', process deleted, pbuf killed.
  (let* ((pbuf (generate-new-buffer " *vikunja-test-plz-live*"))
         (sentinel-ran nil)
         (proc nil)
         (captured-then nil)
         (captured-else nil)
         (cb-called nil))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'plz)
                     (lambda (_method _url &rest args)
                       (setq captured-then (plist-get args :then)
                             captured-else (plist-get args :else)
                             proc (make-process
                                   :name "vikunja-test-live"
                                   :buffer pbuf
                                   :command '("sleep" "60")
                                   :noquery t
                                   :sentinel (lambda (_p _s)
                                               (setq sentinel-ran t))))
                       proc)))
            (let ((cancel (org-relay-vikunja--plz-request-async
                           'get "https://todo.cashpw.com/api/v2/tasks" nil nil
                           (lambda (_) (setq cb-called :ok))
                           (lambda (_) (setq cb-called :err)))))
              (should (functionp cancel))
              (should (process-live-p proc))
              (funcall cancel)
              (should (eq (process-sentinel proc) #'ignore))
              (should-not (process-live-p proc))
              (should-not (buffer-live-p pbuf))
              (should-not sentinel-ran)
              ;; Late callbacks are suppressed.
              (funcall captured-then (make-plz-response :status 200 :body "{}"))
              (funcall captured-else (make-plz-error :message "late"))
              (should-not cb-called))))
      (when (and proc (process-live-p proc))
        (set-process-sentinel proc #'ignore)
        (delete-process proc))
      (when (buffer-live-p pbuf)
        (let (kill-buffer-query-functions) (kill-buffer pbuf)))))
  ;; Case 2: Already-exited process -> pbuf left intact for queued `plz--respond'.
  (let* ((pbuf (generate-new-buffer " *vikunja-test-plz-exited*"))
         (proc nil)
         (captured-then nil)
         (cb-called nil))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'plz)
                     (lambda (_method _url &rest args)
                       (setq captured-then (plist-get args :then)
                             proc (make-process
                                   :name "vikunja-test-done"
                                   :buffer pbuf
                                   :command '("true")
                                   :noquery t
                                   :sentinel #'ignore))
                       (while (process-live-p proc)
                         (accept-process-output proc 0.05))
                       proc)))
            (let ((cancel (org-relay-vikunja--plz-request-async
                           'get "https://todo.cashpw.com/api/v2/tasks" nil nil
                           (lambda (_) (setq cb-called :ok))
                           (lambda (_) (setq cb-called :err)))))
              (should (functionp cancel))
              (should-not (process-live-p proc))
              (funcall cancel)
              ;; Buffer was NOT killed while process was already exited.
              (should (buffer-live-p pbuf))
              ;; Queued callback still suppressed cleanly.
              (funcall captured-then (make-plz-response :status 200 :body "{}"))
              (should-not cb-called))))
      (when (buffer-live-p pbuf)
        (let (kill-buffer-query-functions) (kill-buffer pbuf))))))

(provide 'org-relay-vikunja-test)

;;; org-relay-vikunja-test.el ends here
