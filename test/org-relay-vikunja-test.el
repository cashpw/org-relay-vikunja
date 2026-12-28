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
    (puthash "id" id ht)
    (puthash "project_id" project-id ht)
    (puthash "title" title ht)
    (puthash "description" description ht)
    (puthash "done" (if (eq done t) t :false) ht)
    (puthash "priority" priority ht)
    (puthash "start_date" start-date ht)
    (puthash "due_date" due-date ht)
    (puthash "end_date" end-date ht)
    (puthash "labels"
             (cond
              ((not labels-p) :null)
              ((eq labels :null) :null)
              ((null labels) (vector))
              (t (vconcat
                  (mapcar (lambda (lbl)
                            (let ((lht (make-hash-table :test #'equal)))
                              (puthash "id" (car lbl) lht)
                              (puthash "title" (cdr lbl) lht)
                              lht))
                          labels))))
             ht)
    ht))

(defun org-relay-vikunja-test--task-json (&rest args)
  "Serialize a Vikunja Task JSON string from keyword ARGS."
  (json-serialize (apply #'org-relay-vikunja-test--task-obj args)))

(cl-defun org-relay-vikunja-test--project-obj
    (&key (id 1) (title "Inbox") (parent-project-id 0) (is-archived :false))
  "Build a Vikunja v2 Project hash table suitable for `json-serialize'."
  (let ((ht (make-hash-table :test #'equal)))
    (puthash "id" id ht)
    (puthash "title" title ht)
    (puthash "parent_project_id" parent-project-id ht)
    (puthash "is_archived" (if (eq is-archived t) t :false) ht)
    ht))

(defun org-relay-vikunja-test--label-obj (id title)
  "Build a Vikunja v2 Label hash table with ID and TITLE."
  (let ((ht (make-hash-table :test #'equal)))
    (puthash "id" id ht)
    (puthash "title" title ht)
    ht))

(cl-defun org-relay-vikunja-test--page-json
    (items &key (page 1) (per-page 50) total total-pages)
  "Serialize a Vikunja v2 paginated envelope JSON string for ITEMS."
  (let ((ht (make-hash-table :test #'equal)))
    (puthash "items" (vconcat items) ht)
    (puthash "page" page ht)
    (puthash "per_page" per-page ht)
    (puthash "total" (or total (length items)) ht)
    (puthash "total_pages" (or total-pages (if items 1 0)) ht)
    (json-serialize ht)))

(defun org-relay-vikunja-test--parse-url (url)
  "Parse URL into `(PATH . QUERY-ALIST)' where QUERY-ALIST maps key to value."
  (let* ((parsed (url-generic-parse-url url))
         (pq (url-path-and-query parsed))
         (path (car pq))
         (qs (cdr pq))
         (qpairs (when (and qs (not (string-empty-p qs)))
                   (mapcar (lambda (pair)
                             (cons (car pair) (cadr pair)))
                           (url-parse-query-string qs)))))
    (cons path qpairs)))

(defun org-relay-vikunja-test--make-http (handler)
  "Create a recording HTTP harness wrapping HANDLER.
HANDLER receives `(METHOD PATH QUERY HEADERS BODY JSON)' and returns a
response plist `(:status INT :headers ALIST :body STRING)'.
Return `(HTTP-FN . CALLS-BOX)' where `(reverse (car CALLS-BOX))' yields
chronological call plists compatible with `org-relay-test-calls-p'."
  (let ((calls-box (list nil)))
    (cons
     (lambda (method url headers body)
       (let* ((pq (org-relay-vikunja-test--parse-url url))
              (path (car pq))
              (query (cdr pq))
              (json (when (and (stringp body) (not (string-blank-p body)))
                      (json-parse-string body
                                         :object-type 'hash-table
                                         :array-type 'list
                                         :null-object nil
                                         :false-object :false)))
              (keys (when (hash-table-p json)
                      (hash-table-keys json))))
         (push (list :method method
                     :url url
                     :path path
                     :query query
                     :headers headers
                     :body body
                     :json json
                     :json-keys keys)
               (car calls-box))
         (funcall handler method path query headers body json)))
     calls-box)))

(defun org-relay-vikunja-test--calls (calls-box)
  "Return chronological call list recorded in CALLS-BOX."
  (reverse (car calls-box)))

(defun org-relay-vikunja-test--make-backend (http-fn &rest args)
  "Create an `org-relay-vikunja' backend wired to HTTP-FN with ARGS."
  (apply #'org-relay-vikunja-create
         :url "https://todo.cashpw.com/"
         :token "test-token"
         :http-fn http-fn
         args))

;;; Section 2: Pure wire mappers and timezone invariance

(ert-deftest org-relay-vikunja-maps-recorded-task-json ()
  "Verbatim Vikunja v2.8.0 TaskReadOneBody JSON maps to canonical item fields."
  (let* ((raw (json-parse-string org-relay-vikunja-test--recorded-task-json
                                 :object-type 'hash-table
                                 :array-type 'list
                                 :null-object nil
                                 :false-object :false))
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
  (let* ((harness
          (org-relay-vikunja-test--make-http
           (lambda (_method path query _headers _body _json)
             (should (equal path "/api/v2/tasks"))
             (should (equal (alist-get "format" query nil nil #'equal) "markdown"))
             (should (equal (alist-get "filter" query nil nil #'equal)
                            "done = false"))
             (let ((page (string-to-number
                          (alist-get "page" query nil nil #'equal))))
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
         (backend (org-relay-vikunja-test--make-backend (car harness)))
         (res (org-relay-backend-pull backend nil)))
    (should (eq (plist-get res :kind) :partial))
    (should (null (plist-get res :deleted-ids)))
    (should (null (plist-get res :next-cursor)))
    (should (equal (mapcar #'org-relay-item-remote-id (plist-get res :items))
                   '("10" "11" "12" "13" "14")))
    (should (org-relay-test-calls-p (org-relay-vikunja-test--calls (cdr harness))
              :count 3
              :sequence '(get get get)))))

(ert-deftest org-relay-vikunja-pull-unfiltered-is-full-and-handles-empty ()
  "Setting `:filter nil' omits filter param, returns `:full', and stops on total_pages=0."
  (let* ((harness
          (org-relay-vikunja-test--make-http
           (lambda (_method _path query _headers _body _json)
             (should (null (assoc "filter" query)))
             (should (equal (alist-get "format" query nil nil #'equal) "markdown"))
             (list :status 200
                   :headers nil
                   :body (org-relay-vikunja-test--page-json
                          nil :page 1 :per-page 50 :total 0 :total-pages 0)))))
         (backend (org-relay-vikunja-test--make-backend (car harness) :filter nil))
         (res (org-relay-backend-pull backend nil)))
    (should (eq (plist-get res :kind) :full))
    (should (null (plist-get res :items)))
    (should (org-relay-test-calls-p (org-relay-vikunja-test--calls (cdr harness))
              :count 1))))

(ert-deftest org-relay-vikunja-get-extracts-etag-and-handles-404 ()
  "Get fetches `?format=markdown', extracts downcased `etag', and maps 404 to `:not-found'."
  (let* ((harness
          (org-relay-vikunja-test--make-http
           (lambda (_method path query _headers _body _json)
             (should (equal (alist-get "format" query nil nil #'equal) "markdown"))
             (if (equal path "/api/v2/tasks/42")
                 (list :status 200
                       :headers '((etag . "W/\"etag-42\"")
                                  (content-type . "application/json"))
                       :body org-relay-vikunja-test--recorded-task-json)
               (list :status 404 :headers nil :body "{\"message\":\"not found\"}")))))
         (backend (org-relay-vikunja-test--make-backend (car harness)))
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
  (let* ((next-task-id 99)
         (harness
          (org-relay-vikunja-test--make-http
           (lambda (method path query headers body json)
             (pcase (list method path)
               ('(post "/api/v2/projects/23/tasks")
                (should (equal (alist-get "format" query nil nil #'equal) "markdown"))
                (should (equal (alist-get "Content-Type" headers nil nil #'equal)
                               "application/json; charset=utf-8"))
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
         (backend (org-relay-vikunja-test--make-backend (car harness)))
         (item1 (org-relay-item-create
                 :container-id "23"
                 :title "Café review"
                 :status :open
                 :priority 4
                 :due (org-relay-test-date "2026-12-30")
                 :tags '("work" "fresh")
                 :body "Line 1\nLine 2"))
         (saved1 (org-relay-backend-create backend item1))
         (saved2 (org-relay-backend-create
                  backend
                  (org-relay-item-create
                   :container-id "23"
                   :title "Second task"
                   :status :open
                   :tags '("work" "fresh"))))
         (calls (org-relay-vikunja-test--calls (cdr harness)))
         (bulk-calls (org-relay-test-calls-for calls 'put)))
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
    (should (org-relay-test-calls-p calls
              :sequence '(post get post put get post put get)
              :nth '(0 :path "/api/v2/projects/23/tasks"
                       :body (:substr "Line 1\\nLine 2"))
              :nth '(3 :path "/api/v2/tasks/99/labels/bulk"
                       :body "{\"labels\":[{\"id\":1},{\"id\":7}]}")))
    (should (= (length bulk-calls) 2))))

(ert-deftest org-relay-vikunja-create-without-container-signals-item-error ()
  "Create signals `org-relay-item-error' when `container-id' is nil."
  (let* ((harness (org-relay-vikunja-test--make-http
                   (lambda (&rest _) (error "Should not call HTTP"))))
         (backend (org-relay-vikunja-test--make-backend (car harness))))
    (should-error
     (org-relay-backend-create backend (org-relay-item-create :title "Orphan"))
     :type 'org-relay-item-error)
    (should (org-relay-test-calls-p (org-relay-vikunja-test--calls (cdr harness))
              :count 0))))

;;; Section 5: `update' merge-patch semantics, labels, 412/404, and recurring tasks

(ert-deftest org-relay-vikunja-update-title-body-sends-merge-patch-and-format-header ()
  "Updating `title' + `body' sends merge-patch Content-Type, If-Match, and X-Vikunja-Format."
  (let* ((harness
          (org-relay-vikunja-test--make-http
           (lambda (method path query headers _body json)
             (should (eq method 'patch))
             (should (equal path "/api/v2/tasks/42"))
             (should (null query))
             (should (equal (alist-get "Content-Type" headers nil nil #'equal)
                            "application/merge-patch+json; charset=utf-8"))
             (should (equal (alist-get "If-Match" headers nil nil #'equal)
                            "W/\"v9\""))
             (should (equal (alist-get "X-Vikunja-Format" headers nil nil #'equal)
                            "markdown"))
             (list :status 200
                   :headers '((etag . "W/\"v10\""))
                   :body (org-relay-vikunja-test--task-json
                          :id 42 :project-id 23
                          :title (gethash "title" json)
                          :description (gethash "description" json))))))
         (backend (org-relay-vikunja-test--make-backend (car harness)))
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
    (should (org-relay-test-calls-p (org-relay-vikunja-test--calls (cdr harness))
              :count 1
              :nth '(0 :method patch
                       :json-keys (:set ("title" "description")))))))

(ert-deftest org-relay-vikunja-update-non-body-omits-format-header-and-preserves-md ()
  "Updating `priority' + `due' omits X-Vikunja-Format and shields body from HTML response."
  (let* ((harness
          (org-relay-vikunja-test--make-http
           (lambda (method path query headers _body _json)
             (should (eq method 'patch))
             (should (equal path "/api/v2/tasks/42"))
             (should (null query))
             (should (equal (alist-get "Content-Type" headers nil nil #'equal)
                            "application/merge-patch+json; charset=utf-8"))
             (should (equal (alist-get "If-Match" headers nil nil #'equal)
                            "W/\"v9\""))
             (should (null (assoc "X-Vikunja-Format" headers)))
             ;; Simulate Vikunja returning HTML when X-Vikunja-Format is omitted.
             (list :status 200
                   :headers '((etag . "W/\"v10\""))
                   :body (org-relay-vikunja-test--task-json
                          :id 42 :project-id 23 :title "Keep"
                          :description "<p><u>Rich HTML</u></p>"
                          :priority 5
                          :due-date "2026-12-31T00:00:00Z")))))
         (backend (org-relay-vikunja-test--make-backend (car harness)))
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
    (should (org-relay-test-calls-p (org-relay-vikunja-test--calls (cdr harness))
              :count 1
              :nth '(0 :method patch
                       :json-keys (:set ("priority" "due_date")))))))

(ert-deftest org-relay-vikunja-update-clears-due-moves-project-and-refreshes-missing-etag ()
  "Clearing due sends zero-time, moving project sends integer project_id, missing ETag triggers GET."
  (let* ((harness
          (org-relay-vikunja-test--make-http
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
         (backend (org-relay-vikunja-test--make-backend (car harness)))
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
    (should (org-relay-test-calls-p (org-relay-vikunja-test--calls (cdr harness))
              :sequence '(patch get)
              :nth '(0 :json-keys (:set ("due_date" "project_id" "priority")))))))

(ert-deftest org-relay-vikunja-update-tags-only-skips-patch-and-supports-clear ()
  "Tags-only update skips PATCH, uses labels/bulk, and sends empty array `[]' when clearing."
  (let* ((current-labels '((1 . "alpha") (2 . "beta")))
         (harness
          (org-relay-vikunja-test--make-http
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
         (backend (org-relay-vikunja-test--make-backend (car harness)))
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
         (saved2 (org-relay-backend-update backend cleared saved1 '(tags)))
         (calls (org-relay-vikunja-test--calls (cdr harness))))
    (should (org-relay-test-item-p saved1
              :revision "W/\"v12\"" :tags '("alpha" "beta")))
    (should (org-relay-test-item-p saved2
              :revision "W/\"v12\"" :tags nil))
    (should (org-relay-test-calls-p calls
              :none '(patch)
              :sequence '(get put get put get)
              :nth '(1 :body "{\"labels\":[{\"id\":1},{\"id\":2}]}")
              :nth '(3 :body "{\"labels\":[]}")))))

(ert-deftest org-relay-vikunja-update-title-and-tags-aborts-labels-on-412 ()
  "Combined `title' + `tags' update skips label writes on 412 and refreshes on 200."
  (let* ((patch-status 412)
         (harness
          (org-relay-vikunja-test--make-http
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
         (backend (org-relay-vikunja-test--make-backend (car harness)))
         (remote (org-relay-item-create
                  :remote-id "42" :revision "W/\"v12\"" :container-id "23"
                  :title "Old" :status :open :tags nil))
         (updated (org-relay-item-create
                   :remote-id "42" :container-id "23"
                   :title "Renamed" :status :open :tags '("ops"))))
    (should (eq (org-relay-backend-update backend updated remote '(title tags))
                :conflict))
    (should (org-relay-test-calls-p (org-relay-vikunja-test--calls (cdr harness))
              :count 1
              :sequence '(patch)))
    (setq patch-status 200)
    (let ((saved (org-relay-backend-update backend updated remote '(title tags))))
      (should (org-relay-test-item-p saved
                :revision "W/\"v14\"" :title "Renamed" :tags '("ops")))
      (should (org-relay-test-calls-p (org-relay-vikunja-test--calls (cdr harness))
                :sequence '(patch patch get put get))))))

(ert-deftest org-relay-vikunja-update-412-404-and-recurring-reset ()
  "Update maps 412 -> `:conflict', 404 -> `:not-found', and recurring done reset."
  (let* ((mode :conflict)
         (harness
          (org-relay-vikunja-test--make-http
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
         (backend (org-relay-vikunja-test--make-backend (car harness)))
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
  (let* ((statuses (list 204 404 410))
         (harness
          (org-relay-vikunja-test--make-http
           (lambda (method path _query _headers _body _json)
             (should (eq method 'delete))
             (should (equal path "/api/v2/tasks/42"))
             (list :status (pop statuses) :headers nil :body ""))))
         (backend (org-relay-vikunja-test--make-backend (car harness))))
    (should (eq (org-relay-backend-delete backend "42") :ok))
    (should (eq (org-relay-backend-delete backend "42") :ok))
    (should (eq (org-relay-backend-delete backend "42") :ok))))

(ert-deftest org-relay-vikunja-list-containers-paginates-and-maps-hierarchy ()
  "List-containers queries `is_archived=false', paginates, and maps `parent_project_id'."
  (let* ((harness
          (org-relay-vikunja-test--make-http
           (lambda (method path query _headers _body _json)
             (should (eq method 'get))
             (should (equal path "/api/v2/projects"))
             (should (equal (alist-get "is_archived" query nil nil #'equal) "false"))
             (let ((page (string-to-number
                          (alist-get "page" query nil nil #'equal))))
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
                                  :is-archived t))
                           :page 2 :per-page 2 :total 4 :total-pages 2))
                       (_ (error "Unexpected page %S" page))))))))
         (backend (org-relay-vikunja-test--make-backend (car harness)))
         (containers (org-relay-backend-list-containers backend)))
    (should (equal containers
                   '((:id "10" :name "Work" :parent-id nil)
                     (:id "23" :name "Backend" :parent-id "10")
                     (:id "47" :name "API" :parent-id "23"))))
    (should (equal (org-relay-container-path "47" (list :containers containers))
                   '("Work" "Backend" "API")))))

(ert-deftest org-relay-vikunja-lazy-token-and-error-classification ()
  "Lazy token sends Bearer auth without leaking secret; HTTP errors map to source/item errors."
  (let* ((status-to-return 200)
         (seen-auth nil)
         (harness
          (org-relay-vikunja-test--make-http
           (lambda (_method _path _query headers _body _json)
             (setq seen-auth (alist-get "Authorization" headers nil nil #'equal))
             (if (= status-to-return 200)
                 (list :status 200 :headers nil
                       :body (org-relay-vikunja-test--task-json :id 42 :title "Ok"))
               (list :status status-to-return :headers nil
                     :body "{\"message\":\"rejected\"}")))))
         (process-environment
          (cons "ORG_RELAY_VIKUNJA_TEST_SECRET=top-secret-xyz"
                process-environment))
         (backend (org-relay-vikunja-create
                   :url "https://todo.cashpw.com"
                   :token (lambda () (getenv "ORG_RELAY_VIKUNJA_TEST_SECRET"))
                   :http-fn (car harness))))
    (should-not (string-search "top-secret-xyz" (prin1-to-string backend)))
    (should (org-relay-item-p (org-relay-backend-get backend "42")))
    (should (equal seen-auth "Bearer top-secret-xyz"))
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
  (let* ((server-task (org-relay-vikunja-test--task-obj
                       :id 42 :project-id 23 :title "Ship v2 plugin"
                       :description "Initial notes" :priority 2
                       :due-date "2026-12-28T00:00:00Z"
                       :labels '((1 . "backend"))))
         (server-etag "W/\"e1\"")
         (harness
          (org-relay-vikunja-test--make-http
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
               (_ (error "Unexpected call %S %S" method path))))))
         (vikunja-be (org-relay-vikunja-test--make-backend (car harness))))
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
          (let* ((patches (org-relay-test-calls-for
                           (org-relay-vikunja-test--calls (cdr harness)) 'patch))
                 (p0 (car patches))
                 (p0-headers (plist-get p0 :headers)))
            (should (org-relay-test-calls-p patches
                      :count 1
                      :nth '(0 :path "/api/v2/tasks/42"
                               :json-keys (:set ("priority" "description")))))
            (should (equal (alist-get "Content-Type" p0-headers nil nil #'equal)
                           "application/merge-patch+json; charset=utf-8"))
            (should (equal (alist-get "X-Vikunja-Format" p0-headers nil nil #'equal)
                           "markdown"))))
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
        (let* ((patches (org-relay-test-calls-for
                         (org-relay-vikunja-test--calls (cdr harness)) 'patch))
               (p1-headers (plist-get (nth 1 patches) :headers)))
          (should (org-relay-test-calls-p patches
                    :count 2
                    :nth '(1 :path "/api/v2/tasks/42"
                             :json-keys (:set ("title")))))
          (should (equal (alist-get "If-Match" p1-headers nil nil #'equal)
                         "W/\"e2\""))
          (should (null (assoc "X-Vikunja-Format" p1-headers))))
        ;; Final batch sync: clean noop with zero additional PATCH calls.
        (let ((r3 (org-relay-sync-source 'vikunja)))
          (should (org-relay-test-report-p r3
                    :source-name 'vikunja
                    :clean t
                    :op-counts '(:noop 1)
                    :applied-count 0))
          (should (= (length (org-relay-test-calls-for
                              (org-relay-vikunja-test--calls (cdr harness))
                              'patch))
                     2)))))))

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

(provide 'org-relay-vikunja-test)

;;; org-relay-vikunja-test.el ends here
