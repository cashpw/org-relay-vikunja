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

(defconst org-relay-vikunja--connect-timeout 5
  "TCP/TLS connect timeout in seconds passed to `plz'.")

(defconst org-relay-vikunja--http-timeout 30
  "Maximum HTTP request duration in seconds passed to `plz'.")

(defconst org-relay-vikunja--per-page 50
  "Page size sent in `per_page' pagination queries.")

(defconst org-relay-vikunja--max-pages 1000
  "Safety cap on pagination iterations per request sequence.")

(defvar org-relay-vikunja--run-tokens
  (make-hash-table :test #'eq :weakness 'key)
  "Run-scoped cache mapping `org-relay-vikunja' backends to resolved tokens.
Entries hold `:pending' between `org-relay-backend-begin-run' and the
first token resolution, or a trimmed token string until
`org-relay-backend-end-run'.  Stored outside the struct so
`prin1-to-string' never leaks resolved secrets.")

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
  async-http-fn
  label-cache)

(cl-defun org-relay-vikunja-create
    (&key url token (filter "done = false") (date-timezone "UTC")
          (http-fn #'org-relay-vikunja--plz-request)
          async-http-fn)
  "Create a Vikunja v2 `org-relay-vikunja' backend.
URL is the instance base URL (for example \"https://todo.example.com\").
TOKEN is an API token string or a zero-argument function returning one.
FILTER is an optional Vikunja task filter expression (default
\"done = false\", yielding `:partial' pulls; pass nil for `:full').
DATE-TIMEZONE is the timezone used to map date-only timestamps at
00:00:00 (default \"UTC\").  HTTP-FN overrides the synchronous
transport adapter for testing.  ASYNC-HTTP-FN optionally overrides
the asynchronous transport adapter for testing."
  (unless (and (stringp url) (not (string-blank-p url)))
    (error "Option `:url' must be a non-empty string"))
  (unless (or (functionp token)
              (and (stringp token) (not (string-blank-p token))))
    (error "Option `:token' must be a non-empty string or 0-arg function"))
  (unless (functionp http-fn)
    (error "Option `:http-fn' must be a function"))
  (unless (or (null async-http-fn) (functionp async-http-fn))
    (error "Option `:async-http-fn' must be nil or a function"))
  (org-relay-vikunja--make
   :url (string-trim-right (string-trim url) "/+")
   :token token
   :filter filter
   :date-timezone (or date-timezone "UTC")
   :http-fn http-fn
   :async-http-fn async-http-fn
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
               (tz (org-relay-vikunja--normalize-zone date-timezone))
               (dec (decode-time instant tz)))
          (if (and (zerop (nth 0 dec))
                   (zerop (nth 1 dec))
                   (zerop (nth 2 dec)))
              (cons :date (format "%04d-%02d-%02d"
                                  (nth 5 dec) (nth 4 dec) (nth 3 dec)))
            (cons :time (time-convert instant 'integer))))))))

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

(defun org-relay-vikunja--item->payload (item fields date-timezone)
  "Build a Vikunja JSON payload hash table from ITEM for FIELDS.
DATE-TIMEZONE formats date values."
  (let ((ht (make-hash-table :test #'equal)))
    (dolist (field fields)
      (pcase field
        ('title
         (puthash "title" (or (org-relay-item-title item) "") ht))
        ('status
         (puthash "done"
                  (if (eq (org-relay-item-status item) :done) t :false) ht))
        ('priority
         (puthash "priority" (or (org-relay-item-priority item) 0) ht))
        ((or 'start 'due 'end)
         (puthash (format "%s_date" field)
                  (org-relay-vikunja--format-date
                   (org-relay-item-field item field) date-timezone)
                  ht))
        ('body
         (puthash "description" (or (org-relay-item-body item) "") ht))
        ('container-id
         (puthash "project_id"
                  (org-relay-vikunja--parse-int-id
                   (org-relay-item-container-id item) 'container-id)
                  ht))))
    ht))

;;; Section 4: HTTP transport, pagination, and label synchronization

(defun org-relay-vikunja--plz-args (headers body &rest extra)
  "Build keyword argument list for `plz' from HEADERS, BODY, and EXTRA."
  (append (list :headers headers
                :as 'response
                :connect-timeout org-relay-vikunja--connect-timeout
                :timeout org-relay-vikunja--http-timeout
                :noquery t)
          (when body
            (let ((bytes (if (multibyte-string-p body)
                             (encode-coding-string body 'utf-8)
                           body)))
              (list :body bytes :body-type 'binary)))
          extra))

(defun org-relay-vikunja--transport-error-data (method url msg &optional curl-err)
  "Build `org-relay-source-error' data for a transport failure.
METHOD and URL identify the request; MSG summarizes the failure;
optional CURL-ERR holds the `(CODE . TEXT)' pair from `plz'."
  (list 'org-relay-source-error
        (format "Vikunja HTTP transport error (%s %s): %s"
                (upcase (symbol-name method)) url msg)
        :reason :transport
        :method method
        :url url
        :curl-error curl-err))

(defun org-relay-vikunja--plz-error->error-data (method url err-obj)
  "Build `org-relay-source-error' data from `plz-error' ERR-OBJ.
METHOD and URL identify the request."
  (let* ((curl-err (and err-obj (plz-error-curl-error err-obj)))
         (msg (or (and curl-err
                       (format "curl error %s: %s"
                               (car curl-err) (cdr curl-err)))
                  (and err-obj (plz-error-message err-obj))
                  "plz transport error")))
    (org-relay-vikunja--transport-error-data method url msg curl-err)))

(defun org-relay-vikunja--plz-request (method url headers body)
  "Execute synchronous HTTP METHOD to URL via `plz'.
HEADERS is an alist of request headers.  BODY is nil or a string
encoded to UTF-8 bytes and sent with `:body-type' set to `binary'.
Return `(:status INT :headers ALIST :body STRING)' or signal
`org-relay-source-error' on transport failure."
  (unless (or (fboundp 'plz) (require 'plz nil t))
    (signal 'org-relay-source-error
            (list "Package `plz' is required for `org-relay-vikunja' HTTP calls"
                  :reason :missing-dependency)))
  (let* ((args (org-relay-vikunja--plz-args headers body :then 'sync))
         (resp
          (condition-case err
              (apply #'plz method url args)
            (plz-error
             (let ((err-obj (cl-find-if #'plz-error-p (cdr err))))
               (or (and err-obj (plz-error-response err-obj))
                   (let ((data (org-relay-vikunja--plz-error->error-data
                                method url err-obj)))
                     (signal (car data) (cdr data))))))
            (org-relay-error
             (signal (car err) (cdr err)))
            (error
             ;; Never echo raw error args: `plz' generic errors include the
             ;; request plist containing the `Authorization' header.
             (let ((data (org-relay-vikunja--transport-error-data
                          method url
                          (format "unexpected transport failure (%s)"
                                  (car err)))))
               (signal (car data) (cdr data)))))))
    (list :status (plz-response-status resp)
          :headers (plz-response-headers resp)
          :body (plz-response-body resp))))

(defun org-relay-vikunja--plz-request-async
    (method url headers body on-success on-error)
  "Execute asynchronous HTTP METHOD to URL via `plz'.
HEADERS is an alist of request headers.  BODY is nil or a string
encoded to UTF-8 bytes and sent with `:body-type' set to `binary'.
Invoke ON-SUCCESS with `(:status INT :headers ALIST :body STRING)' or
ON-ERROR with `org-relay-source-error' error data.  Return a
zero-argument cancel thunk or nil."
  (if (not (or (fboundp 'plz) (require 'plz nil t)))
      (progn
        (funcall on-error
                 (list 'org-relay-source-error
                       "Package `plz' is required for `org-relay-vikunja' HTTP calls"
                       :reason :missing-dependency))
        nil)
    (let ((cancelled nil)
          (settled nil)
          (proc nil))
      (cl-labels
          ((deliver-response (resp)
             (unless (or cancelled settled)
               (setq settled t)
               (funcall on-success
                        (list :status (plz-response-status resp)
                              :headers (plz-response-headers resp)
                              :body (plz-response-body resp)))))
           (deliver-plz-error (plz-err)
             (unless (or cancelled settled)
               (let ((resp (and (plz-error-p plz-err)
                                (plz-error-response plz-err))))
                 (if resp
                     (deliver-response resp)
                   (setq settled t)
                   (funcall on-error
                            (org-relay-vikunja--plz-error->error-data
                             method url plz-err)))))))
        (let ((args (org-relay-vikunja--plz-args
                     headers body
                     :then (lambda (resp)
                             (if (plz-error-p resp)
                                 (deliver-plz-error resp)
                               (deliver-response resp)))
                     :else #'deliver-plz-error)))
          (condition-case err
              (setq proc (apply #'plz method url args))
            (plz-error
             (when settled
               (signal (car err) (cdr err)))
             (deliver-plz-error (cl-find-if #'plz-error-p (cdr err))))
            (org-relay-error
             (when settled
               (signal (car err) (cdr err)))
             (setq settled t)
             (funcall on-error err))
            (error
             (when settled
               (signal (car err) (cdr err)))
             (setq settled t)
             (funcall on-error
                      (org-relay-vikunja--transport-error-data
                       method url
                       (format "unexpected transport failure (%s)"
                               (car err))))))))
      (unless settled
        (lambda ()
          (unless (or cancelled settled)
            (setq cancelled t)
            (when (and (processp proc) (process-live-p proc))
              (let ((pbuf (process-buffer proc)))
                (set-process-sentinel proc #'ignore)
                (delete-process proc)
                (when (buffer-live-p pbuf)
                  (let (kill-buffer-query-functions)
                    (kill-buffer pbuf)))))))))))

(defun org-relay-vikunja--resolve-token (backend)
  "Return trimmed bearer token string for BACKEND.
Reuses the per-run cached token while `org-relay-backend-begin-run'
is active, wraps token thunk errors into `org-relay-source-error'
without echoing secrets, and rejects empty or CR/LF tokens."
  (let ((cached (gethash backend org-relay-vikunja--run-tokens)))
    (if (stringp cached)
        cached
      (let* ((raw (org-relay-vikunja-token backend))
             (tok (if (functionp raw)
                      (condition-case err
                          (funcall raw)
                        (org-relay-source-error
                         (signal (car err) (cdr err)))
                        (error
                         (signal
                          'org-relay-source-error
                          (list (format "Vikunja API token resolution failed (%s)"
                                        (car err))
                                :reason :missing-token))))
                    raw)))
        (unless (and (stringp tok) (not (string-blank-p tok)))
          (signal 'org-relay-source-error
                  (list "Vikunja API token is missing or empty"
                        :reason :missing-token)))
        (let ((trimmed (string-trim tok)))
          (when (string-match-p "[\r\n]" trimmed)
            (signal 'org-relay-source-error
                    (list "Vikunja API token contains invalid newline characters"
                          :reason :invalid-token)))
          (when (eq cached :pending)
            (puthash backend trimmed org-relay-vikunja--run-tokens))
          trimmed)))))

(defmacro org-relay-vikunja--with-run-token-scope (backend &rest body)
  "Run BODY with run-scoped token caching on BACKEND if not already active."
  (declare (indent 1))
  (let ((be (make-symbol "backend"))
        (own (make-symbol "own-run")))
    `(let* ((,be ,backend)
            (,own (null (gethash ,be org-relay-vikunja--run-tokens))))
       (when ,own
         (org-relay-backend-begin-run ,be))
       (unwind-protect
           (progn ,@body)
         (when ,own
           (org-relay-backend-end-run ,be))))))

(defun org-relay-vikunja--run-async-with-token-scope
    (backend start-fn on-success on-error)
  "Run async START-FN on BACKEND inside a standalone token scope when needed.
START-FN receives `(WRAP-OK WRAP-ERR)' and returns a cancel thunk or
nil.  ON-SUCCESS and ON-ERROR receive the final result or error after
cleaning up any owned run scope."
  (let* ((own (null (gethash backend org-relay-vikunja--run-tokens)))
         (settled nil)
         (inner-cancel nil))
    (cl-flet
        ((end-if-owned ()
           (when own
             (setq own nil)
             (org-relay-backend-end-run backend))))
      (when own
        (org-relay-backend-begin-run backend))
      (let ((started nil))
        (unwind-protect
            (progn
              (setq inner-cancel
                    (funcall
                     start-fn
                     (lambda (val)
                       (unless settled
                         (setq settled t)
                         (end-if-owned)
                         (funcall on-success val)))
                     (lambda (err)
                       (unless settled
                         (setq settled t)
                         (end-if-owned)
                         (funcall on-error err)))))
              (setq started t))
          (unless started
            (setq settled t)
            (end-if-owned))))
      (unless settled
        (lambda ()
          (unless settled
            (setq settled t)
            (unwind-protect
                (when (functionp inner-cancel)
                  (funcall inner-cancel))
              (end-if-owned))))))))

(defun org-relay-vikunja--header (headers name)
  "Look up header NAME (a downcased symbol such as `etag') in HEADERS."
  (let ((val (cdr (assoc-string name headers t))))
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
  (let* ((parsed (ignore-errors (org-relay-vikunja--parse-json body)))
         (msg (and (hash-table-p parsed) (gethash "message" parsed))))
    (cond
     ((and (stringp msg) (not (string-blank-p msg))) msg)
     ((and (stringp body) (not (string-blank-p body)))
      (let ((trimmed (string-trim body)))
        (substring trimmed 0 (min (length trimmed) 200))))
     (t "No error details"))))

(defun org-relay-vikunja--http-status-reason (status)
  "Map HTTP STATUS code to canonical `org-relay' error `:reason'."
  (pcase status
    (401 :auth)
    (403 :forbidden)
    (429 :rate-limited)
    ((or 400 422) :validation)
    ((and (pred integerp) (guard (<= 500 status 599))) :server-error)
    (_ :http-error)))

(defun org-relay-vikunja--prepare-request
    (backend path query headers payload content-type)
  "Build `(URL REQ-HEADERS BODY)' for BACKEND request to PATH.
QUERY, HEADERS, PAYLOAD, and CONTENT-TYPE match
`org-relay-vikunja--request'."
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
                  headers)))
    (list url req-headers body)))

(defun org-relay-vikunja--handle-response (method path resp allow-statuses)
  "Classify HTTP response RESP for METHOD on PATH honoring ALLOW-STATUSES.
Return `(:status INT :headers ALIST :body STRING :data PARSED)' on
allowed or 2xx responses, or signal `org-relay-item-error' /
`org-relay-source-error' with a canonical `:reason'."
  (let ((status (plist-get resp :status))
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
     (t
      (signal (if (memq status '(400 422))
                  'org-relay-item-error
                'org-relay-source-error)
              (list (format "Vikunja HTTP error %S on %s %s: %s"
                            status (upcase (symbol-name method)) path
                            (org-relay-vikunja--extract-error-message resp-body))
                    :reason (org-relay-vikunja--http-status-reason status)
                    :status status
                    :method method
                    :path path
                    :body resp-body))))))

(cl-defun org-relay-vikunja--request
    (backend method path &key query headers payload content-type allow-statuses)
  "Send an authenticated API v2 request on BACKEND.
METHOD is an HTTP verb symbol; PATH starts with \"/\".  QUERY is a
list of `(KEY VALUE)' lists for `url-build-query-string'.  HEADERS
are extra request headers.  PAYLOAD is an Elisp JSON object serialized
with `json-serialize' using CONTENT-TYPE (default JSON UTF-8).
ALLOW-STATUSES lists non-2xx status codes returned directly instead of
signaling."
  (pcase-let* ((`(,url ,req-headers ,body)
                (org-relay-vikunja--prepare-request
                 backend path query headers payload content-type))
               (resp (funcall (org-relay-vikunja-http-fn backend)
                              method url req-headers body)))
    (org-relay-vikunja--handle-response method path resp allow-statuses)))

(cl-defun org-relay-vikunja--request-async
    (backend method path
             &key query headers payload content-type allow-statuses
             on-success on-error)
  "Send an asynchronous authenticated API v2 request on BACKEND.
METHOD, PATH, QUERY, HEADERS, PAYLOAD, CONTENT-TYPE, and
ALLOW-STATUSES match `org-relay-vikunja--request'.  Invoke ON-SUCCESS
with the classified response plist or ON-ERROR with error data.
Return a zero-argument cancel thunk or nil."
  (let ((prepared nil)
        (prep-err nil))
    (condition-case err
        (setq prepared (org-relay-vikunja--prepare-request
                        backend path query headers payload content-type))
      (error (setq prep-err err)))
    (if prep-err
        (progn
          (funcall on-error prep-err)
          nil)
      (pcase-let* ((`(,url ,req-headers ,body) prepared)
                   (async-fn (org-relay-vikunja-async-http-fn backend))
                   (http-fn (org-relay-vikunja-http-fn backend))
                   (handle-ok
                    (lambda (resp)
                      (let ((classified nil)
                            (cls-err nil))
                        (condition-case err
                            (setq classified
                                  (org-relay-vikunja--handle-response
                                   method path resp allow-statuses))
                          (error (setq cls-err err)))
                        (if cls-err
                            (funcall on-error cls-err)
                          (funcall on-success classified))))))
        (cond
         (async-fn
          (let ((cancelled nil)
                (settled nil)
                (launch-err nil)
                (inner-cancel nil))
            (condition-case err
                (setq inner-cancel
                      (funcall async-fn method url req-headers body
                               (lambda (resp)
                                 (unless (or cancelled settled)
                                   (setq settled t)
                                   (funcall handle-ok resp)))
                               (lambda (err-data)
                                 (unless (or cancelled settled)
                                   (setq settled t)
                                   (funcall on-error err-data)))))
              (error
               (if settled
                   (signal (car err) (cdr err))
                 (setq settled t
                       launch-err err))))
            (cond
             (launch-err
              (funcall on-error launch-err)
              nil)
             (settled nil)
             (t
              (lambda ()
                (unless (or cancelled settled)
                  (setq cancelled t)
                  (when (functionp inner-cancel)
                    (funcall inner-cancel))))))))
         ((eq http-fn #'org-relay-vikunja--plz-request)
          (org-relay-vikunja--plz-request-async
           method url req-headers body handle-ok on-error))
         (t
          ;; Clean fallback for backends configured with a custom sync `:http-fn'.
          (let ((resp nil)
                (call-err nil))
            (condition-case err
                (setq resp (funcall http-fn method url req-headers body))
              (error (setq call-err err)))
            (if call-err
                (funcall on-error call-err)
              (funcall handle-ok resp)))
          nil))))))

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
             (data (plist-get resp :data))
             (items (cond ((hash-table-p data) (gethash "items" data))
                          ((listp data) data)))
             (total-pages (if (hash-table-p data)
                              (or (gethash "total_pages" data) 1)
                            page)))
        (dolist (it items)
          (push it all-items))
        (if (>= page total-pages)
            (setq done t)
          (setq page (1+ page)))))
    (nreverse all-items)))

(defun org-relay-vikunja--paginate-async
    (backend path query on-success on-error)
  "Asynchronously fetch all pages from Vikunja endpoint PATH on BACKEND.
QUERY is appended to pagination parameters on every page request.
Invoke ON-SUCCESS with all concatenated items or ON-ERROR with error
data.  Uses an iterative trampoline so synchronous mock callbacks run
in constant stack space.  Return a zero-argument cancel thunk or nil."
  (let ((page 1)
        (all-items nil)
        (done nil)
        (cancelled nil)
        (current-cancel nil)
        (in-step nil)
        (pending-next nil))
    (cl-labels
        ((step ()
           (if in-step
               (setq pending-next t)
             (setq in-step t
                   pending-next t)
             (unwind-protect
                 (while (and pending-next (not done) (not cancelled))
                   (setq pending-next nil)
                   (if (> page org-relay-vikunja--max-pages)
                       (progn
                         (setq done t
                               current-cancel nil)
                         (funcall
                          on-error
                          (list 'org-relay-source-error
                                (format "Vikunja pagination exceeded %d pages on %s"
                                        org-relay-vikunja--max-pages path)
                                :reason :pagination-limit
                                :path path)))
                     (let ((step-done nil)
                           (cur-page page))
                       (let ((c (org-relay-vikunja--request-async
                                 backend 'get path
                                 :query (append
                                         (list (list "page"
                                                     (number-to-string cur-page))
                                               (list "per_page"
                                                     (number-to-string
                                                      org-relay-vikunja--per-page)))
                                         query)
                                 :on-success
                                 (lambda (resp)
                                   (unless (or cancelled done step-done)
                                     (setq step-done t
                                           current-cancel nil)
                                     (let* ((data (plist-get resp :data))
                                            (items (cond
                                                    ((hash-table-p data)
                                                     (gethash "items" data))
                                                    ((listp data) data)))
                                            (total-pages
                                             (if (hash-table-p data)
                                                 (or (gethash "total_pages" data) 1)
                                               cur-page)))
                                       (dolist (it items)
                                         (push it all-items))
                                       (if (>= cur-page total-pages)
                                           (progn
                                             (setq done t)
                                             (funcall on-success
                                                      (nreverse all-items)))
                                         (setq page (1+ cur-page))
                                         (step)))))
                                 :on-error
                                 (lambda (err)
                                   (unless (or cancelled done step-done)
                                     (setq step-done t
                                           done t
                                           current-cancel nil)
                                     (funcall on-error err))))))
                         (cond
                          ((or done step-done) nil)
                          (cancelled (when (functionp c) (funcall c)))
                          (t (setq current-cancel c)))))))
               (setq in-step nil)))))
      (step)
      (unless done
        (lambda ()
          (unless (or cancelled done)
            (setq cancelled t)
            (let ((c current-cancel))
              (setq current-cancel nil)
              (when (functionp c)
                (funcall c)))))))))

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
            (let ((cache (org-relay-vikunja--ensure-label-cache backend)))
              (vconcat
               (mapcar
                (lambda (tag)
                  (let ((id (or (gethash tag cache)
                                (let* ((resp (org-relay-vikunja--request
                                              backend 'post "/labels"
                                              :payload `((title . ,tag))))
                                       (created (plist-get resp :data))
                                       (new-id (and (hash-table-p created)
                                                    (gethash "id" created))))
                                  (unless (integerp new-id)
                                    (signal 'org-relay-item-error
                                            (list (format "Vikunja label create returned invalid id for `%s'" tag)
                                                  :reason :invalid-label-response)))
                                  (puthash tag new-id cache)
                                  new-id))))
                    `((id . ,id))))
                clean-tags)))))
         (resp (org-relay-vikunja--request
                backend 'put
                (format "/tasks/%s/labels/bulk" (url-hexify-string task-id))
                :payload `((labels . ,label-objs))
                :allow-statuses '(404))))
    (if (= (plist-get resp :status) 404)
        :not-found
      :ok)))

;;; Section 5: `org-relay-backend' protocol methods

(defun org-relay-vikunja--tasks->pull-result (raw-tasks has-filter tz)
  "Build a pull result plist from RAW-TASKS using HAS-FILTER and TZ."
  (list :kind (if has-filter :partial :full)
        :items (mapcar (lambda (task)
                         (org-relay-vikunja--task->item task nil tz))
                       raw-tasks)
        :deleted-ids nil
        :next-cursor nil))

(defun org-relay-vikunja--get-response->item (resp tz)
  "Convert a `/tasks/{id}' response plist RESP into an item or `:not-found'.
TZ is the backend's date timezone."
  (if (= (plist-get resp :status) 404)
      :not-found
    (org-relay-vikunja--task->item
     (plist-get resp :data)
     (org-relay-vikunja--header (plist-get resp :headers) 'etag)
     tz)))

(defun org-relay-vikunja--projects->containers (projects)
  "Convert parsed Vikunja PROJECTS list into container plists.
Skips archived projects and negative-ID saved-filter pseudo-projects."
  (let ((containers nil))
    (dolist (proj projects)
      (when (and (hash-table-p proj)
                 (not (eq (gethash "is_archived" proj) t)))
        (let ((id (gethash "id" proj))
              (title (or (gethash "title" proj) ""))
              (parent-id (gethash "parent_project_id" proj)))
          (when (and (integerp id) (> id 0))
            (push (list :id (number-to-string id)
                        :name title
                        :parent-id (when (and (integerp parent-id)
                                              (> parent-id 0))
                                     (number-to-string parent-id)))
                  containers)))))
    (nreverse containers)))

(cl-defmethod org-relay-backend-begin-run ((backend org-relay-vikunja))
  "Arm run-scoped token caching for Vikunja BACKEND."
  (puthash backend :pending org-relay-vikunja--run-tokens)
  nil)

(cl-defmethod org-relay-backend-end-run ((backend org-relay-vikunja))
  "Clear run-scoped token cache for Vikunja BACKEND."
  (remhash backend org-relay-vikunja--run-tokens)
  nil)

(cl-defmethod org-relay-backend-pull ((backend org-relay-vikunja) _cursor)
  "Pull tasks from Vikunja BACKEND using `/api/v2/tasks'."
  (org-relay-vikunja--with-run-token-scope backend
    (setf (org-relay-vikunja-label-cache backend) nil)
    (let* ((filter (org-relay-vikunja-filter backend))
           (has-filter (and (stringp filter) (not (string-blank-p filter))))
           (tz (org-relay-vikunja-date-timezone backend))
           (query (append '(("format" "markdown"))
                          (when has-filter (list (list "filter" filter)))))
           (raw-tasks (org-relay-vikunja--paginate backend "/tasks" query)))
      (org-relay-vikunja--tasks->pull-result raw-tasks has-filter tz))))

(cl-defmethod org-relay-backend-pull-async
    ((backend org-relay-vikunja) _cursor on-success on-error)
  "Asynchronously pull tasks from Vikunja BACKEND using `/api/v2/tasks'.
Invoke ON-SUCCESS with the pull result plist or ON-ERROR with error
data.  Return a zero-argument cancel thunk or nil."
  (setf (org-relay-vikunja-label-cache backend) nil)
  (let* ((filter (org-relay-vikunja-filter backend))
         (has-filter (and (stringp filter) (not (string-blank-p filter))))
         (tz (org-relay-vikunja-date-timezone backend))
         (query (append '(("format" "markdown"))
                        (when has-filter (list (list "filter" filter))))))
    (org-relay-vikunja--run-async-with-token-scope
     backend
     (lambda (ok err)
       (org-relay-vikunja--paginate-async
        backend "/tasks" query
        (lambda (raw-tasks)
          (let ((result nil)
                (map-err nil))
            (condition-case e
                (setq result (org-relay-vikunja--tasks->pull-result
                              raw-tasks has-filter tz))
              (error (setq map-err e)))
            (if map-err
                (funcall err map-err)
              (funcall ok result))))
        err))
     on-success on-error)))

(cl-defmethod org-relay-backend-get ((backend org-relay-vikunja) remote-id)
  "Fetch one task REMOTE-ID from Vikunja BACKEND with Markdown and ETag."
  (let ((resp (org-relay-vikunja--request
               backend 'get
               (format "/tasks/%s" (url-hexify-string remote-id))
               :query '(("format" "markdown"))
               :allow-statuses '(404))))
    (org-relay-vikunja--get-response->item
     resp (org-relay-vikunja-date-timezone backend))))

(cl-defmethod org-relay-backend-get-async
    ((backend org-relay-vikunja) remote-id on-success on-error)
  "Asynchronously fetch task REMOTE-ID from Vikunja BACKEND.
Invoke ON-SUCCESS with an `org-relay-item' or `:not-found', or
ON-ERROR with error data.  Return a zero-argument cancel thunk or nil."
  (let ((tz (org-relay-vikunja-date-timezone backend)))
    (org-relay-vikunja--request-async
     backend 'get
     (format "/tasks/%s" (url-hexify-string remote-id))
     :query '(("format" "markdown"))
     :allow-statuses '(404)
     :on-success
     (lambda (resp)
       (let ((item nil)
             (map-err nil))
         (condition-case e
             (setq item (org-relay-vikunja--get-response->item resp tz))
           (error (setq map-err e)))
         (if map-err
             (funcall on-error map-err)
           (funcall on-success item))))
     :on-error on-error)))

(cl-defmethod org-relay-backend-create ((backend org-relay-vikunja) item)
  "Create ITEM in Vikunja BACKEND under ITEM's `container-id'."
  (let* ((project-id (org-relay-vikunja--parse-int-id
                      (org-relay-item-container-id item) 'container-id))
         (tz (org-relay-vikunja-date-timezone backend))
         (create-fields
          (cons 'title
                (cl-remove-if-not (lambda (f) (org-relay-item-field item f))
                                  '(status priority start due end body))))
         (payload (org-relay-vikunja--item->payload item create-fields tz))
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
  (cl-block nil
    (let* ((remote-id (org-relay-item-remote-id remote-item))
           (tz (org-relay-vikunja-date-timezone backend))
           (tags-changed-p (memq 'tags changed-fields))
           (patch-fields (remq 'tags changed-fields))
           (payload (and patch-fields
                         (org-relay-vikunja--item->payload
                          item patch-fields tz)))
           (saved (org-relay-item-copy remote-item))
           (patched-p nil))
      (when (and payload (> (hash-table-count payload) 0))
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
          (when (= status 412) (cl-return :conflict))
          (when (= status 404) (cl-return :not-found))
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
                  (org-relay-item-body remote-item)))))
      (when tags-changed-p
        (when (eq (org-relay-vikunja--sync-labels
                   backend remote-id (org-relay-item-tags item))
                  :not-found)
          (cl-return :not-found)))
      (if (or tags-changed-p
              (and patched-p (null (org-relay-item-revision saved))))
          (org-relay-backend-get backend remote-id)
        saved))))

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
  (org-relay-vikunja--with-run-token-scope backend
    (org-relay-vikunja--projects->containers
     (org-relay-vikunja--paginate
      backend "/projects" '(("is_archived" "false"))))))

(cl-defmethod org-relay-backend-list-containers-async
    ((backend org-relay-vikunja) on-success on-error)
  "Asynchronously list active non-archived Vikunja projects on BACKEND.
Invoke ON-SUCCESS with container plists or ON-ERROR with error data.
Return a zero-argument cancel thunk or nil."
  (org-relay-vikunja--run-async-with-token-scope
   backend
   (lambda (ok err)
     (org-relay-vikunja--paginate-async
      backend "/projects" '(("is_archived" "false"))
      (lambda (projects)
        (let ((containers nil)
              (map-err nil))
          (condition-case e
              (setq containers
                    (org-relay-vikunja--projects->containers projects))
            (error (setq map-err e)))
          (if map-err
              (funcall err map-err)
            (funcall ok containers))))
      err))
   on-success on-error))

(provide 'org-relay-vikunja)

;;; org-relay-vikunja.el ends here
