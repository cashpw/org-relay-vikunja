;;; org-relay-vikunja.el --- Vikunja v2 backend for org-relay -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (org-relay "0.1.0") (plz "0.9"))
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

;; Vikunja v2 backend plugin for `org-relay', targeting Vikunja
;; `/api/v2/' (verified against Vikunja v2.8.0).
;;
;; Construct a backend with `org-relay-vikunja-create' and pass it as
;; `:backend' to `org-relay-source-create'.  This package uses only
;; `org-relay''s public API and `plz' for HTTP transport.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url-util)
(require 'org-relay-backend)
(require 'org-relay-model)

(declare-function plz "plz" (method url &rest rest))
(declare-function plz-error-p "plz" (object))
(declare-function plz-error-response "plz" (cl-x))
(declare-function plz-error-message "plz" (cl-x))
(declare-function plz-error-curl-error "plz" (cl-x))
(declare-function plz-response-status "plz" (cl-x))
(declare-function plz-response-headers "plz" (cl-x))
(declare-function plz-response-body "plz" (cl-x))

;;; Section 1: Constants and backend struct

(defconst org-relay-vikunja--per-page 50
  "Page size sent in `per_page' pagination queries.")

(defconst org-relay-vikunja--max-pages 1000
  "Safety cap on pagination iterations per request sequence.")

(defconst org-relay-vikunja--zero-time "0001-01-01T00:00:00Z"
  "Go zero-time sentinel Vikunja uses to represent and clear unset dates.")

(defconst org-relay-vikunja--rfc3339-regexp
  (rx bos
      (group (= 4 digit)) "-" (group (= 2 digit)) "-" (group (= 2 digit))
      (in "Tt ")
      (group (= 2 digit)) ":" (group (= 2 digit)) ":" (group (= 2 digit))
      (opt "." (+ digit))
      (group (or "Z" "z"
                 (seq (in "+-") (= 2 digit) (opt ":") (= 2 digit))))
      eos)
  "Regexp matching RFC3339 timestamps returned by Vikunja.")

(defconst org-relay-vikunja--date-regexp
  (rx bos
      (group (= 4 digit)) "-" (group (= 2 digit)) "-" (group (= 2 digit))
      eos)
  "Regexp matching canonical all-day date strings.")

(cl-defstruct (org-relay-vikunja
               (:constructor org-relay-vikunja--make)
               (:copier org-relay-vikunja-copy))
  "Vikunja v2 backend struct for `org-relay'."
  url
  token
  filter
  date-timezone
  http-fn
  label-cache)

(cl-defun org-relay-vikunja-create
    (&key url token (filter "done = false") (date-timezone "UTC")
          (http-fn #'org-relay-vikunja--plz-request))
  "Create a Vikunja v2 `org-relay-vikunja' backend.
URL is the instance base URL (for example \"https://todo.example.com\").
TOKEN is an API token string or a zero-argument function returning one.
FILTER is an optional Vikunja task filter expression (default
\"done = false\", yielding `:partial' pulls; pass nil for `:full').
DATE-TIMEZONE is the timezone used to map date-only timestamps at
00:00:00 (default \"UTC\").  HTTP-FN overrides the transport adapter
for testing."
  (unless (and (stringp url) (not (string-blank-p url)))
    (error "Option `:url' must be a non-empty string"))
  (unless (or (functionp token)
              (and (stringp token) (not (string-blank-p token))))
    (error "Option `:token' must be a non-empty string or 0-arg function"))
  (unless (functionp http-fn)
    (error "Option `:http-fn' must be a function"))
  (org-relay-vikunja--make
   :url (string-trim-right (string-trim url) "/+")
   :token token
   :filter filter
   :date-timezone (or date-timezone "UTC")
   :http-fn http-fn
   :label-cache nil))

;;; Section 2: Pure date and timezone helpers

(defun org-relay-vikunja--normalize-zone (zone)
  "Normalize ZONE for `encode-time' and `decode-time'.
Converts \"UTC\"/\"Z\" to t and numeric offset strings like \"+0530\"
or \"-07:00\" into integer seconds east of UTC."
  (cond
   ((or (null zone) (eq zone t) (equal zone "UTC") (equal zone "Z")
        (equal zone "z"))
    t)
   ((and (stringp zone)
         (string-match
          (rx bos (group (in "+-"))
              (group (= 2 digit)) (opt ":") (group (= 2 digit)) eos)
          zone))
    (let ((sign (if (string= (match-string 1 zone) "-") -1 1))
          (hours (string-to-number (match-string 2 zone)))
          (mins (string-to-number (match-string 3 zone))))
      (* sign (+ (* hours 3600) (* mins 60)))))
   (t zone)))

(defun org-relay-vikunja--parse-date (str date-timezone)
  "Parse Vikunja RFC3339 timestamp STR using DATE-TIMEZONE.
Return nil for nil, empty, or Go zero-time values.  Return
`(:date . \"YYYY-MM-DD\")' when the instant falls on 00:00:00 in
DATE-TIMEZONE, otherwise `(:time . EPOCH)'."
  (when (and (stringp str)
             (not (string-empty-p str))
             (not (string-prefix-p "0001-01-01" str))
             (string-match org-relay-vikunja--rfc3339-regexp str))
    (let ((year (string-to-number (match-string 1 str)))
          (month (string-to-number (match-string 2 str)))
          (day (string-to-number (match-string 3 str)))
          (hour (string-to-number (match-string 4 str)))
          (minute (string-to-number (match-string 5 str)))
          (second (string-to-number (match-string 6 str)))
          (offset (org-relay-vikunja--normalize-zone (match-string 7 str))))
      (when (> year 1)
        (let* ((instant (encode-time
                         (list second minute hour day month year
                               nil -1 offset)))
               (epoch (time-convert instant 'integer))
               (tz (org-relay-vikunja--normalize-zone date-timezone))
               (dec (decode-time (seconds-to-time epoch) tz)))
          (if (and (zerop (nth 0 dec))
                   (zerop (nth 1 dec))
                   (zerop (nth 2 dec)))
              (cons :date (format "%04d-%02d-%02d"
                                  (nth 5 dec) (nth 4 dec) (nth 3 dec)))
            (cons :time epoch)))))))

(defun org-relay-vikunja--format-date (ts date-timezone)
  "Format canonical `org-relay' timestamp TS for Vikunja in DATE-TIMEZONE.
Nil maps to the Go zero-time sentinel; `(:date . \"YYYY-MM-DD\")' maps
to 00:00:00 in DATE-TIMEZONE rendered as UTC RFC3339; `(:time . N)'
maps to UTC RFC3339."
  (cond
   ((null ts) org-relay-vikunja--zero-time)
   ((and (consp ts) (eq (car ts) :date) (stringp (cdr ts))
         (string-match org-relay-vikunja--date-regexp (cdr ts)))
    (let* ((year (string-to-number (match-string 1 (cdr ts))))
           (month (string-to-number (match-string 2 (cdr ts))))
           (day (string-to-number (match-string 3 (cdr ts))))
           (tz (org-relay-vikunja--normalize-zone date-timezone))
           (instant (encode-time (list 0 0 0 day month year nil -1 tz))))
      (format-time-string "%Y-%m-%dT%H:%M:%SZ" instant t)))
   ((and (consp ts) (eq (car ts) :time) (integerp (cdr ts)))
    (format-time-string "%Y-%m-%dT%H:%M:%SZ" (seconds-to-time (cdr ts)) t))
   (t
    (signal 'org-relay-item-error
            (list (format "Invalid Vikunja timestamp value: %S" ts)
                  :reason :invalid-timestamp
                  :value ts)))))

;;; Section 3: Pure JSON wire mappers

(defun org-relay-vikunja--parse-int-id (value field-name)
  "Parse positive integer ID from VALUE for FIELD-NAME.
Signal `org-relay-item-error' when VALUE is absent or non-numeric."
  (let ((parsed
         (cond
          ((integerp value) value)
          ((and (stringp value)
                (string-match-p (rx bos (+ digit) eos) value))
           (string-to-number value))
          (t nil))))
    (unless (and (integerp parsed) (> parsed 0))
      (signal 'org-relay-item-error
              (list (format "Invalid Vikunja %s: %S" field-name value)
                    :reason :invalid-id
                    :field field-name
                    :value value)))
    parsed))

(defun org-relay-vikunja--task->item (task etag date-timezone)
  "Convert parsed Vikunja TASK hash table into an `org-relay-item'.
ETAG populates `revision' when non-empty.  DATE-TIMEZONE controls
date-only parsing."
  (let* ((id (gethash "id" task))
         (pid (gethash "project_id" task))
         (prio (gethash "priority" task))
         (desc (gethash "description" task))
         (raw-labels (gethash "labels" task))
         (tags (delq nil
                     (mapcar (lambda (lbl)
                               (when (hash-table-p lbl)
                                 (let ((title (gethash "title" lbl)))
                                   (when (and (stringp title)
                                              (not (string-empty-p title)))
                                     title))))
                             raw-labels))))
    (org-relay-item-create
     :remote-id (when id (format "%s" id))
     :revision (when (and (stringp etag) (not (string-empty-p etag))) etag)
     :container-id (when (and (integerp pid) (> pid 0))
                     (number-to-string pid))
     :title (gethash "title" task)
     :status (if (eq (gethash "done" task) t) :done :open)
     :priority (when (and (integerp prio) (> prio 0)) prio)
     :tags tags
     :start (org-relay-vikunja--parse-date
             (gethash "start_date" task) date-timezone)
     :due (org-relay-vikunja--parse-date
           (gethash "due_date" task) date-timezone)
     :end (org-relay-vikunja--parse-date
           (gethash "end_date" task) date-timezone)
     :body (when (and (stringp desc) (not (string-empty-p desc))) desc))))

(defun org-relay-vikunja--item->payload (item fields date-timezone &optional for-create)
  "Build a Vikunja JSON payload hash table from ITEM for FIELDS.
DATE-TIMEZONE formats date values.  When FOR-CREATE is non-nil,
emit fields appropriate for `POST /api/v2/projects/{project}/tasks'
instead of a `PATCH' merge-patch restricted to FIELDS."
  (let ((ht (make-hash-table :test #'equal)))
    (if for-create
        (progn
          (puthash "title" (or (org-relay-item-title item) "") ht)
          (when-let* ((st (org-relay-item-status item)))
            (puthash "done" (if (eq st :done) t :false) ht))
          (when-let* ((prio (org-relay-item-priority item)))
            (puthash "priority" prio ht))
          (when-let* ((start (org-relay-item-start item)))
            (puthash "start_date"
                     (org-relay-vikunja--format-date start date-timezone) ht))
          (when-let* ((due (org-relay-item-due item)))
            (puthash "due_date"
                     (org-relay-vikunja--format-date due date-timezone) ht))
          (when-let* ((end (org-relay-item-end item)))
            (puthash "end_date"
                     (org-relay-vikunja--format-date end date-timezone) ht))
          (when-let* ((body (org-relay-item-body item)))
            (puthash "description" body ht)))
      (dolist (field fields)
        (pcase field
          ('title
           (puthash "title" (or (org-relay-item-title item) "") ht))
          ('status
           (puthash "done"
                    (if (eq (org-relay-item-status item) :done) t :false) ht))
          ('priority
           (puthash "priority" (or (org-relay-item-priority item) 0) ht))
          ('start
           (puthash "start_date"
                    (org-relay-vikunja--format-date
                     (org-relay-item-start item) date-timezone)
                    ht))
          ('due
           (puthash "due_date"
                    (org-relay-vikunja--format-date
                     (org-relay-item-due item) date-timezone)
                    ht))
          ('end
           (puthash "end_date"
                    (org-relay-vikunja--format-date
                     (org-relay-item-end item) date-timezone)
                    ht))
          ('body
           (puthash "description" (or (org-relay-item-body item) "") ht))
          ('container-id
           (puthash "project_id"
                    (org-relay-vikunja--parse-int-id
                     (org-relay-item-container-id item) 'container-id)
                    ht)))))
    ht))

;;; Section 4: HTTP transport, pagination, and label synchronization

(defun org-relay-vikunja--plz-request (method url headers body)
  "Execute synchronous HTTP METHOD to URL via `plz'.
HEADERS is an alist of request headers.  BODY is nil or a string
encoded to UTF-8 bytes and sent with `:body-type' set to `binary'.
Return `(:status INT :headers ALIST :body STRING)' or signal
`org-relay-source-error' on curl transport failure."
  (unless (or (fboundp 'plz) (require 'plz nil t))
    (signal 'org-relay-source-error
            (list "Package `plz' is required for `org-relay-vikunja' HTTP calls"
                  :reason :missing-dependency)))
  (let ((args (list :headers headers :as 'response :then 'sync)))
    (when body
      (let ((bytes (if (multibyte-string-p body)
                       (encode-coding-string body 'utf-8)
                     body)))
        (setq args (append args (list :body bytes :body-type 'binary)))))
    (condition-case err
        (let ((resp (apply #'plz method url args)))
          (list :status (plz-response-status resp)
                :headers (plz-response-headers resp)
                :body (plz-response-body resp)))
      (plz-error
       (let* ((err-obj (cl-find-if #'plz-error-p (cdr err)))
              (resp (and err-obj (plz-error-response err-obj))))
         (if resp
             (list :status (plz-response-status resp)
                   :headers (plz-response-headers resp)
                   :body (plz-response-body resp))
           (let* ((curl-err (and err-obj (plz-error-curl-error err-obj)))
                  (msg (or (and curl-err
                                (format "curl error %s: %s"
                                        (car curl-err) (cdr curl-err)))
                           (and err-obj (plz-error-message err-obj))
                           (error-message-string err))))
             (signal 'org-relay-source-error
                     (list (format "Vikunja HTTP transport error (%s %s): %s"
                                   (upcase (symbol-name method)) url msg)
                           :reason :transport
                           :method method
                           :url url
                           :curl-error curl-err)))))))))

(defun org-relay-vikunja--resolve-token (backend)
  "Return trimmed bearer token string for BACKEND."
  (let* ((raw (org-relay-vikunja-token backend))
         (tok (if (functionp raw) (funcall raw) raw)))
    (unless (and (stringp tok) (not (string-blank-p tok)))
      (signal 'org-relay-source-error
              (list "Vikunja API token is missing or empty"
                    :reason :missing-token)))
    (string-trim tok)))

(defun org-relay-vikunja--header (headers name)
  "Look up header NAME (a downcased symbol such as `etag') in HEADERS."
  (let ((val (or (alist-get name headers)
                 (let ((target (downcase (symbol-name name))))
                   (cdr (cl-find-if
                         (lambda (pair)
                           (let ((k (car pair)))
                             (string= target
                                      (downcase (if (symbolp k)
                                                    (symbol-name k)
                                                  (format "%s" k))))))
                         headers))))))
    (when (and (stringp val) (not (string-empty-p val)))
      val)))

(defun org-relay-vikunja--parse-json (body)
  "Parse JSON string BODY into hash tables and lists, or return nil if blank."
  (when (and (stringp body) (not (string-blank-p body)))
    (condition-case err
        (json-parse-string body
                           :object-type 'hash-table
                           :array-type 'list
                           :null-object nil
                           :false-object :false)
      (error
       (signal 'org-relay-source-error
               (list (format "Invalid JSON response from Vikunja: %s"
                             (error-message-string err))
                     :reason :invalid-json
                     :body body))))))

(defun org-relay-vikunja--extract-error-message (body)
  "Extract concise error message from HTTP error BODY."
  (let* ((parsed (when (and (stringp body) (not (string-blank-p body)))
                   (ignore-errors
                     (json-parse-string body
                                        :object-type 'hash-table
                                        :array-type 'list
                                        :null-object nil
                                        :false-object :false))))
         (msg (and (hash-table-p parsed) (gethash "message" parsed))))
    (cond
     ((and (stringp msg) (not (string-blank-p msg))) msg)
     ((and (stringp body) (not (string-blank-p body)))
      (let ((trimmed (string-trim body)))
        (if (> (length trimmed) 200)
            (substring trimmed 0 200)
          trimmed)))
     (t "No error details"))))

(cl-defun org-relay-vikunja--request
    (backend method path &key query headers payload content-type allow-statuses)
  "Send an authenticated API v2 request on BACKEND.
METHOD is an HTTP verb symbol; PATH starts with \"/\".  QUERY is a
list of `(KEY VALUE)' lists for `url-build-query-string'.  HEADERS
are extra request headers.  PAYLOAD is an Elisp JSON object serialized
with `json-serialize' using CONTENT-TYPE (default JSON UTF-8).
ALLOW-STATUSES lists non-2xx status codes returned directly instead of
signaling."
  (let* ((base (concat (org-relay-vikunja-url backend) "/api/v2" path))
         (qs (when query (url-build-query-string query)))
         (url (if (and qs (not (string-empty-p qs)))
                  (concat base "?" qs)
                base))
         (token (org-relay-vikunja--resolve-token backend))
         (body (when payload (json-serialize payload)))
         (req-headers
          (append (list (cons "Authorization" (concat "Bearer " token))
                        (cons "Accept" "application/json"))
                  (when body
                    (list (cons "Content-Type"
                                (or content-type
                                    "application/json; charset=utf-8"))))
                  headers))
         (resp (funcall (org-relay-vikunja-http-fn backend)
                        method url req-headers body))
         (status (plist-get resp :status))
         (resp-headers (plist-get resp :headers))
         (resp-body (plist-get resp :body)))
    (cond
     ((and (integerp status) (memq status allow-statuses))
      (list :status status :headers resp-headers :body resp-body :data nil))
     ((and (integerp status) (<= 200 status 299))
      (list :status status
            :headers resp-headers
            :body resp-body
            :data (unless (= status 204)
                    (org-relay-vikunja--parse-json resp-body))))
     ((memq status '(400 422))
      (signal 'org-relay-item-error
              (list (format "Vikunja rejected %s %s (%d): %s"
                            (upcase (symbol-name method)) path status
                            (org-relay-vikunja--extract-error-message resp-body))
                    :status status
                    :method method
                    :path path
                    :body resp-body)))
     (t
      (signal 'org-relay-source-error
              (list (format "Vikunja HTTP error %S on %s %s: %s"
                            status (upcase (symbol-name method)) path
                            (org-relay-vikunja--extract-error-message resp-body))
                    :status status
                    :method method
                    :path path
                    :body resp-body))))))

(defun org-relay-vikunja--paginate (backend path &optional query)
  "Fetch all pages from Vikunja v2 paginated endpoint PATH on BACKEND.
QUERY is appended to pagination parameters on every page request."
  (let ((page 1)
        (all-items nil)
        (done nil))
    (while (not done)
      (when (> page org-relay-vikunja--max-pages)
        (signal 'org-relay-source-error
                (list (format "Vikunja pagination exceeded %d pages on %s"
                              org-relay-vikunja--max-pages path)
                      :reason :pagination-limit
                      :path path)))
      (let* ((resp (org-relay-vikunja--request
                    backend 'get path
                    :query (append
                            (list (list "page" (number-to-string page))
                                  (list "per_page"
                                        (number-to-string
                                         org-relay-vikunja--per-page)))
                            query)))
             (data (plist-get resp :data)))
        (cond
         ((hash-table-p data)
          (let ((items (gethash "items" data))
                (total-pages (or (gethash "total_pages" data) 1)))
            (dolist (it items)
              (push it all-items))
            (if (>= page total-pages)
                (setq done t)
              (setq page (1+ page)))))
         ((listp data)
          (dolist (it data)
            (push it all-items))
          (setq done t))
         (t
          (setq done t)))))
    (nreverse all-items)))

(defun org-relay-vikunja--ensure-label-cache (backend)
  "Return BACKEND's label title-to-ID hash table, fetching it if uncached."
  (or (org-relay-vikunja-label-cache backend)
      (let ((cache (make-hash-table :test #'equal)))
        (dolist (lbl (org-relay-vikunja--paginate backend "/labels"))
          (when (hash-table-p lbl)
            (let ((title (gethash "title" lbl))
                  (id (gethash "id" lbl)))
              (when (and (stringp title) (integerp id))
                (puthash title id cache)))))
        (setf (org-relay-vikunja-label-cache backend) cache)
        cache)))

(defun org-relay-vikunja--sync-labels (backend task-id tags)
  "Replace all labels on Vikunja TASK-ID with TAGS using BACKEND.
Resolves existing labels via cached `GET /api/v2/labels', creates
missing labels via `POST /api/v2/labels', and writes via
`PUT /api/v2/tasks/{task}/labels/bulk'.  Return `:ok' or `:not-found'."
  (let* ((clean-tags (cl-delete-duplicates
                      (cl-remove-if-not
                       (lambda (tag)
                         (and (stringp tag) (not (string-empty-p tag))))
                       tags)
                      :test #'equal :from-end t))
         (label-objs
          (if (null clean-tags)
              (vector)
            (let ((cache (org-relay-vikunja--ensure-label-cache backend))
                  (objs nil))
              (dolist (tag clean-tags)
                (let ((id (or (gethash tag cache)
                              (let* ((body (let ((ht (make-hash-table :test #'equal)))
                                             (puthash "title" tag ht)
                                             ht))
                                     (resp (org-relay-vikunja--request
                                            backend 'post "/labels"
                                            :payload body))
                                     (created (plist-get resp :data))
                                     (new-id (and (hash-table-p created)
                                                  (gethash "id" created))))
                                (unless (integerp new-id)
                                  (signal 'org-relay-item-error
                                          (list (format "Vikunja label create returned invalid id for `%s'" tag)
                                                :reason :invalid-label-response)))
                                (puthash tag new-id cache)
                                new-id))))
                  (let ((entry (make-hash-table :test #'equal)))
                    (puthash "id" id entry)
                    (push entry objs))))
              (vconcat (nreverse objs)))))
         (payload (let ((ht (make-hash-table :test #'equal)))
                    (puthash "labels" label-objs ht)
                    ht))
         (resp (org-relay-vikunja--request
                backend 'put
                (format "/tasks/%s/labels/bulk" (url-hexify-string task-id))
                :payload payload
                :allow-statuses '(404))))
    (if (= (plist-get resp :status) 404)
        :not-found
      :ok)))

;;; Section 5: `org-relay-backend' protocol methods

(cl-defmethod org-relay-backend-pull ((backend org-relay-vikunja) _cursor)
  "Pull tasks from Vikunja BACKEND using `/api/v2/tasks'."
  (setf (org-relay-vikunja-label-cache backend) nil)
  (let* ((filter (org-relay-vikunja-filter backend))
         (has-filter (and (stringp filter) (not (string-blank-p filter))))
         (tz (org-relay-vikunja-date-timezone backend))
         (query (append '(("format" "markdown"))
                        (when has-filter (list (list "filter" filter)))))
         (raw-tasks (org-relay-vikunja--paginate backend "/tasks" query))
         (items (mapcar (lambda (task)
                          (org-relay-vikunja--task->item task nil tz))
                        raw-tasks)))
    (list :kind (if has-filter :partial :full)
          :items items
          :deleted-ids nil
          :next-cursor nil)))

(cl-defmethod org-relay-backend-get ((backend org-relay-vikunja) remote-id)
  "Fetch one task REMOTE-ID from Vikunja BACKEND with Markdown and ETag."
  (let* ((resp (org-relay-vikunja--request
                backend 'get
                (format "/tasks/%s" (url-hexify-string remote-id))
                :query '(("format" "markdown"))
                :allow-statuses '(404)))
         (status (plist-get resp :status)))
    (if (= status 404)
        :not-found
      (org-relay-vikunja--task->item
       (plist-get resp :data)
       (org-relay-vikunja--header (plist-get resp :headers) 'etag)
       (org-relay-vikunja-date-timezone backend)))))

(cl-defmethod org-relay-backend-create ((backend org-relay-vikunja) item)
  "Create ITEM in Vikunja BACKEND under ITEM's `container-id'."
  (let* ((cid (org-relay-item-container-id item))
         (project-id (if (and (stringp cid) (not (string-blank-p cid)))
                         (org-relay-vikunja--parse-int-id cid 'container-id)
                       (signal 'org-relay-item-error
                               (list "Vikunja task creation requires a non-nil `container-id'"
                                     :reason :missing-container))))
         (tz (org-relay-vikunja-date-timezone backend))
         (payload (org-relay-vikunja--item->payload item nil tz t))
         (resp (org-relay-vikunja--request
                backend 'post
                (format "/projects/%d/tasks" project-id)
                :query '(("format" "markdown"))
                :payload payload))
         (saved (org-relay-vikunja--task->item
                 (plist-get resp :data)
                 (org-relay-vikunja--header (plist-get resp :headers) 'etag)
                 tz))
         (new-id (org-relay-item-remote-id saved))
         (tags (org-relay-item-tags item)))
    (when (and tags new-id)
      (org-relay-vikunja--sync-labels backend new-id tags))
    (if (and new-id (or tags (null (org-relay-item-revision saved))))
        (let ((refreshed (org-relay-backend-get backend new-id)))
          (if (org-relay-item-p refreshed) refreshed saved))
      saved)))

(cl-defmethod org-relay-backend-update
    ((backend org-relay-vikunja) item remote-item changed-fields)
  "Push CHANGED-FIELDS from ITEM onto REMOTE-ITEM in Vikunja BACKEND."
  (let* ((remote-id (org-relay-item-remote-id remote-item))
         (tz (org-relay-vikunja-date-timezone backend))
         (tags-changed-p (memq 'tags changed-fields))
         (patch-fields (remq 'tags changed-fields))
         (saved (org-relay-item-copy remote-item))
         (patched-p nil)
         (abort-result nil))
    (when patch-fields
      (let ((payload (org-relay-vikunja--item->payload
                      item patch-fields tz nil)))
        (when (> (hash-table-count payload) 0)
          (let* ((rev (org-relay-item-revision remote-item))
                 (body-changed-p (memq 'body patch-fields))
                 (headers (append
                           (when (and (stringp rev) (not (string-empty-p rev)))
                             (list (cons "If-Match" rev)))
                           (when body-changed-p
                             (list (cons "X-Vikunja-Format" "markdown")))))
                 (resp (org-relay-vikunja--request
                        backend 'patch
                        (format "/tasks/%s" (url-hexify-string remote-id))
                        :headers headers
                        :payload payload
                        :content-type "application/merge-patch+json; charset=utf-8"
                        :allow-statuses '(404 412)))
                 (status (plist-get resp :status)))
            (cond
             ((= status 412) (setq abort-result :conflict))
             ((= status 404) (setq abort-result :not-found))
             (t
              (setq saved (org-relay-vikunja--task->item
                           (plist-get resp :data)
                           (org-relay-vikunja--header
                            (plist-get resp :headers) 'etag)
                           tz)
                    patched-p t)
              ;; Without `X-Vikunja-Format: markdown', PATCH returns HTML in
              ;; `description'.  Keep REMOTE-ITEM's Markdown body so post-write
              ;; reconciliation never overwrites Org with raw HTML.
              (unless body-changed-p
                (setf (org-relay-item-body saved)
                      (org-relay-item-body remote-item)))))))))
    (cond
     (abort-result abort-result)
     (t
      (when tags-changed-p
        (when (eq (org-relay-vikunja--sync-labels
                   backend remote-id (org-relay-item-tags item))
                  :not-found)
          (setq abort-result :not-found)))
      (cond
       (abort-result abort-result)
       ((or tags-changed-p
            (and patched-p (null (org-relay-item-revision saved))))
        (org-relay-backend-get backend remote-id))
       (t saved))))))

(cl-defmethod org-relay-backend-delete
    ((backend org-relay-vikunja) remote-id &optional _revision)
  "Delete task REMOTE-ID from Vikunja BACKEND, treating 404/410 as `:ok'."
  (org-relay-vikunja--request
   backend 'delete
   (format "/tasks/%s" (url-hexify-string remote-id))
   :allow-statuses '(404 410))
  :ok)

(cl-defmethod org-relay-backend-list-containers ((backend org-relay-vikunja))
  "List active non-archived Vikunja projects on BACKEND as container plists."
  (let ((projects (org-relay-vikunja--paginate
                   backend "/projects" '(("is_archived" "false"))))
        (containers nil))
    (dolist (proj projects)
      (when (and (hash-table-p proj)
                 (not (eq (gethash "is_archived" proj) t)))
        (let ((id (gethash "id" proj))
              (title (or (gethash "title" proj) ""))
              (parent-id (gethash "parent_project_id" proj)))
          (when id
            (push (list :id (format "%s" id)
                        :name title
                        :parent-id (when (and (integerp parent-id)
                                              (> parent-id 0))
                                     (number-to-string parent-id)))
                  containers)))))
    (nreverse containers)))

(provide 'org-relay-vikunja)

;;; org-relay-vikunja.el ends here
