;;; herdr-hc.el --- Talk to herdr-core (`hc')  -*- lexical-binding:t -*-

;; Copyright (C) 2026 Roman Gonzalez

;; Author: Roman Gonzalez <open-source@roman-gonzalez.info>
;; Homepage: https://github.com/roman/herdr.el
;; Keywords: processes tools

;; Package-Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; A second backend for herdr.el: herdr-core, the terminal runtime behind
;; `hc', and its desktop app.  It is a different program from the herdr
;; multiplexer `herdr-api' speaks to, with a different socket and a
;; different protocol, so nothing here goes through that file's transport.

;; Two sockets feed it.  The core's socket speaks JSON-RPC 2.0, one JSON
;; message per line: `terminal.list' has every terminal (local and
;; mirrored from connected machines) with its cwd, title, status and
;; labels, and `events.subscribe' acknowledges and then pushes
;; notifications.  The app's socket owns the window layout the core does
;; not know about: a single JSON line `{"ls":null}' answers the spaces,
;; their tabs and which terminal sits in each tab, and
;; `{"status":null}' names the focused space, tab and pane.  The snapshot
;; herdr.el's panels read is built from the two together.

;; A terminal that appears in no space of the app (a sub-agent, or a core
;; with no app running at all) still has a row: its `herdr.space',
;; `herdr.tab' and `where' labels are what the app itself writes, and they
;; are all the grouping there is.

;;; Code:

(require 'json)
(require 'seq)
(require 'subr-x)

(require 'herdr-api)

;;; Options

(defcustom herdr-hc-socket nil
  "Path of the herdr-core socket, or nil to discover it.
When nil, HC_SOCKET and then HC_TERMINAL_SOCKET are used, which the
core exports into every terminal it owns.  Failing both, the socket is
looked for under the runtime directory as \"herdr-core/default.sock\",
or under the session name HC_SESSION names."
  :package-version '(herdr . "0.1.0")
  :group 'herdr-api
  :type '(choice (const :tag "Discover" nil) file))

(defcustom herdr-hc-app-socket nil
  "Path of the herdr-app socket, or nil to discover it.
When nil the socket is looked for under HERDR_APP_HOME, or under
\"~/.config/herdr-app\"."
  :package-version '(herdr . "0.1.0")
  :group 'herdr-api
  :type '(choice (const :tag "Discover" nil) file))

(defcustom herdr-hc-timeout 5
  "How many seconds to wait for herdr-core to answer a request."
  :package-version '(herdr . "0.1.0")
  :group 'herdr-api
  :type 'number)

(defcustom herdr-hc-app-timeout 1
  "How many seconds to wait for the herdr app to answer a layout query."
  :package-version '(herdr . "0.1.0")
  :group 'herdr-api
  :type 'number)

(defcustom herdr-backend 'auto
  "Which herdr implementation herdr.el talks to.
`herdr' is the herdr multiplexer that `herdr-api' speaks to.  `hc' is
herdr-core, the runtime behind `hc', with its desktop app for the
window layout.  `auto' uses `hc' when its socket exists and `herdr'
otherwise."
  :package-version '(herdr . "0.1.0")
  :group 'herdr-api
  :type '(choice (const :tag "Detect" auto)
                 (const :tag "herdr multiplexer" herdr)
                 (const :tag "herdr-core (hc)" hc)))

;;; Variables

(defvar herdr-hc--request-counter 0
  "Count of requests made, which makes each request identifier unique.")

;;; Discovery

(defun herdr-hc--getenv (name)
  "Return environment variable NAME, or nil when it is empty."
  (let ((value (getenv name)))
    (and value (not (string-empty-p value)) value)))

(defun herdr-hc-socket-path ()
  "Return the path of the herdr-core socket."
  (or herdr-hc-socket
      (herdr-hc--getenv "HC_SOCKET")
      (herdr-hc--getenv "HC_TERMINAL_SOCKET")
      (let* ((session (or (herdr-hc--getenv "HC_SESSION") "default"))
             (run (or (herdr-hc--getenv "XDG_RUNTIME_DIR")
                      (format "/run/user/%d" (user-uid)))))
        (expand-file-name (format "herdr-core/%s.sock" session) run))))

(defun herdr-hc-app-socket-path ()
  "Return the path of the herdr-app socket."
  (or herdr-hc-app-socket
      (expand-file-name
       "herdr-app.sock"
       (or (herdr-hc--getenv "HERDR_APP_HOME")
           (expand-file-name "~/.config/herdr-app")))))

(defun herdr-hc-available-p ()
  "Return non-nil when a herdr-core socket exists."
  (let ((socket (herdr-hc-socket-path)))
    (and socket (file-exists-p socket))))

(defun herdr-hc-backend-p ()
  "Return non-nil when this back end is the one in use.
See `herdr-backend'."
  (pcase herdr-backend
    ('hc t)
    ('herdr nil)
    (_ (herdr-hc-available-p))))

;;; Transport

(defun herdr-hc--next-id ()
  "Return an identifier no other pending request is using."
  (setq herdr-hc--request-counter (1+ herdr-hc--request-counter))
  (format "emacs-%d" herdr-hc--request-counter))

(defun herdr-hc--connect (name)
  "Open a connection to the herdr-core socket, named NAME.
Signal `herdr-api-unavailable' when there is no socket or it cannot be
reached."
  (let ((socket (herdr-hc-socket-path)))
    (unless (file-exists-p socket)
      (signal 'herdr-api-unavailable
              (list (format "No herdr-core socket at %s; is `hc' running?"
                            socket))))
    (condition-case err
        (make-network-process :name name
                              :family 'local
                              :service socket
                              :coding 'utf-8-unix
                              :noquery t
                              :buffer nil
                              :filter #'ignore
                              :sentinel #'ignore)
      (error
       (signal 'herdr-api-unavailable
               (list (format "Cannot reach herdr-core at %s: %s" socket
                             (error-message-string err))))))))

(defun herdr-hc--encode (id method params)
  "Return the request line for METHOD with PARAMS, tagged ID."
  (let ((request (make-hash-table :test #'equal)))
    (puthash "jsonrpc" "2.0" request)
    (puthash "id" id request)
    (puthash "method" method request)
    ;; herdr-core requires the params object even when empty.
    (puthash "params" (or params (make-hash-table)) request)
    (concat (json-serialize request) "\n")))

(defun herdr-hc--parse (line)
  "Return LINE decoded from JSON, or nil when it is not JSON."
  (condition-case nil
      (json-parse-string line :false-object nil :null-object nil)
    (error nil)))

(defun herdr-hc--decode (line id method)
  "Return the result in reply LINE to request ID calling METHOD.
Signal `herdr-api-rejected' when herdr-core answers with an error, and
`herdr-api-error' for a reply this client cannot read."
  (let ((reply (herdr-hc--parse line)))
    (unless (hash-table-p reply)
      (signal 'herdr-api-error
              (list (format "herdr-core answered %s with invalid JSON" method))))
    (when-let* ((body (gethash "error" reply)))
      (unless (hash-table-p body)
        (signal 'herdr-api-error
                (list (format "herdr-core answered %s with a malformed error"
                              method))))
      (signal 'herdr-api-rejected
              (list (format "%s: %s (%s)"
                            method (gethash "message" body)
                            (gethash "code" body)))))
    (unless (equal (gethash "id" reply) id)
      (signal 'herdr-api-error
              (list (format "herdr-core answered %s under another id" method))))
    (let ((result (gethash "result" reply 'missing)))
      (when (eq result 'missing)
        (signal 'herdr-api-error
                (list (format "herdr-core answered %s without a result" method))))
      result)))

(defun herdr-hc-request (method &optional params)
  "Call METHOD on herdr-core with PARAMS and return the result.
PARAMS is a hash table or a plist serialized as the request's `params'
object.  Blocking; see `herdr-api-request' for why a process filter
must not call it."
  (let* ((id (herdr-hc--next-id))
         (process (herdr-hc--connect "herdr-hc-request"))
         (pending "")
         (closed nil)
         (result nil)
         (failure nil))
    (unwind-protect
        (progn
          (set-process-filter
           process (lambda (_process chunk) (setq pending (concat pending chunk))))
          (set-process-sentinel
           process (lambda (_process _event) (setq closed t)))
          (process-send-string process (herdr-hc--encode id method params))
          (let ((deadline (+ (float-time) herdr-hc-timeout)))
            (while (and (not (string-match-p "\n" pending))
                        (not closed)
                        (< (float-time) deadline))
              (accept-process-output process 0.05))
            (cond
              ((string-match "\n" pending)
               (setq result (herdr-hc--decode
                             (substring pending 0 (match-beginning 0))
                             id method)))
              (closed
               (setq failure (format "herdr-core closed the connection answering %s"
                                     method)))
              (t
               (setq failure (format "herdr-core did not answer %s within %s seconds"
                                     method herdr-hc-timeout))))))
      (delete-process process))
    (when failure
      (signal 'herdr-api-unavailable (list failure)))
    result))

(defun herdr-hc-request-async (method params on-success on-error)
  "Call METHOD with PARAMS without blocking Emacs.
Call ON-SUCCESS with the result and process, or ON-ERROR with the
condition and process.  Return PROCESS."
  (let* ((id (herdr-hc--next-id))
         (process (herdr-hc--connect "herdr-hc-async"))
         (finished nil))
    (process-put process 'herdr-hc-id id)
    (process-put process 'herdr-hc-method method)
    (process-put process 'herdr-hc-on-success on-success)
    (process-put process 'herdr-hc-on-error on-error)
    (process-put process 'herdr-hc-pending "")
    (cl-labels
        ((finish
          (thunk)
          (unless finished
            (setq finished t)
            (process-put process 'herdr-hc-finished t)
            (when-let* ((timer (process-get process 'herdr-hc-timer)))
              (cancel-timer timer))
            (when (process-live-p process)
              (delete-process process))
            (run-at-time 0 nil thunk))))
      (set-process-filter
       process
       (lambda (_process chunk)
         (process-put process 'herdr-hc-pending
                      (concat (process-get process 'herdr-hc-pending) chunk))
         (when-let* ((pending (process-get process 'herdr-hc-pending))
                     ((string-match "\n" pending)))
           (let ((line (substring pending 0 (match-beginning 0))))
             (finish (lambda ()
                       (condition-case condition
                           (funcall on-success
                                    (herdr-hc--decode line id method)
                                    process)
                         (herdr-api-error
                          (funcall on-error condition process)))))))))
      (set-process-sentinel
       process
       (lambda (_process event)
         (unless (or finished (process-live-p process))
           (finish (lambda ()
                     (funcall on-error
                              (list 'herdr-api-unavailable
                                    (format "herdr-core closed the connection answering %s: %s"
                                            method (string-trim event)))
                              process))))))
      (process-put process 'herdr-hc-timer
                   (run-at-time
                    herdr-hc-timeout nil
                    (lambda ()
                      (finish (lambda ()
                                (funcall on-error
                                         (list 'herdr-api-unavailable
                                               (format "herdr-core did not answer %s within %s seconds"
                                                       method herdr-hc-timeout))
                                         process))))))
      (process-send-string process (herdr-hc--encode id method params)))
    process))

(defun herdr-hc-cancel-request (process)
  "Cancel the outstanding request carried by PROCESS."
  (when (processp process)
    (process-put process 'herdr-hc-finished t)
    (when-let* ((timer (process-get process 'herdr-hc-timer)))
      (cancel-timer timer)
      (process-put process 'herdr-hc-timer nil))
    (when (process-live-p process)
      (delete-process process))))

;;; herdr-app Layout

(defun herdr-hc--app-request (payload)
  "Send PAYLOAD line to the herdr-app socket and return its parsed reply.
Return nil when no app answers."
  (let ((socket (herdr-hc-app-socket-path)))
    (when (file-exists-p socket)
      (condition-case nil
          (let* ((pending "")
                 (closed nil)
                 (process (make-network-process
                           :name "herdr-hc-app"
                           :family 'local
                           :service socket
                           :coding 'utf-8-unix
                           :noquery t
                           :buffer nil
                           :filter (lambda (_process chunk)
                                     (setq pending (concat pending chunk)))
                           :sentinel (lambda (_process _event)
                                       (setq closed t)))))
            (unwind-protect
                (progn
                  (process-send-string process (concat payload "\n"))
                  (let ((deadline (+ (float-time) herdr-hc-app-timeout)))
                    (while (and (not (string-match-p "\n" pending))
                                (not closed)
                                (< (float-time) deadline))
                      (accept-process-output process 0.05))
                    (when (string-match "\n" pending)
                      (let ((reply (herdr-hc--parse
                                    (substring pending 0 (match-beginning 0)))))
                        (and (hash-table-p reply)
                             (not (gethash "error" reply))
                             reply)))))
              (delete-process process)))
        (error nil)))))

(defun herdr-hc-app-ls ()
  "Return the herdr-app layout reply, or nil when the app is not running."
  (herdr-hc--app-request "{\"ls\":null}"))

(defun herdr-hc-app-status ()
  "Return the herdr-app status reply, or nil when the app is not running."
  (herdr-hc--app-request "{\"status\":null}"))

;;; Snapshot

(defun herdr-hc--agent-status (terminal)
  "Return the agent status state TERMINAL reports, or nil."
  (when-let* ((status (gethash "status" terminal))
              ((hash-table-p status)))
    (gethash "state" status)))

(defun herdr-hc--agent-kind (terminal app-entry)
  "Return the kind of agent running in TERMINAL, or nil."
  (or (when-let* ((status (gethash "status" terminal))
                  ((hash-table-p status)))
        (gethash "app" status))
      (and app-entry (gethash "app" app-entry))))

(defun herdr-hc--pane-node (terminal app-entry space-id tab-id focused-pane)
  "Return a snapshot pane node for TERMINAL.
APP-ENTRY is its entry in the app layout, or nil.  SPACE-ID and TAB-ID
place it in the tree.  FOCUSED-PANE is the app's focused pane id."
  (let* ((address (gethash "address" terminal))
         (status (herdr-hc--agent-status terminal))
         (kind (herdr-hc--agent-kind terminal app-entry))
         (title (gethash "title" terminal))
         (created (gethash "created_ms" terminal))
         (app-pane (and app-entry (gethash "pane" app-entry)))
         (node (make-hash-table :test #'equal)))
    (puthash "pane_id" address node)
    (puthash "workspace_id" space-id node)
    (puthash "tab_id" tab-id node)
    (puthash "cwd" (gethash "cwd" terminal) node)
    (puthash "title" title node)
    (puthash "terminal_title_stripped" title node)
    (puthash "name" (gethash "name" terminal) node)
    (puthash "agent" kind node)
    (puthash "display_agent" kind node)
    (puthash "agent_status" status node)
    (puthash "focused" (and app-pane focused-pane
                            (equal app-pane focused-pane))
             node)
    (when created
      ;; `herdr-session-node-age' reads the creation time from thirteen
      ;; hex digits of microseconds after "term_".
      (puthash "terminal_id" (format "term_%013x" (* 1000 created)) node))
    node))

(defconst herdr-hc--status-priority
  '(("blocked" . 4) ("done" . 3) ("working" . 2)
    ("idle" . 1) ("unknown" . 0))
  "How loudly each agent status asks for attention.
Matches `herdr-session-status-priority' without needing that file.")

(defun herdr-hc--status-max (statuses)
  "Return the loudest of STATUSES, or \"unknown\" when there are none.
STATUSES may hold nil entries, which are ignored."
  (let ((best nil) (best-score -1))
    (dolist (status statuses)
      (when status
        (let ((score (or (cdr (assoc status herdr-hc--status-priority)) 0)))
          (when (> score best-score)
            (setq best status best-score score)))))
    (or best "unknown")))

(defun herdr-hc--tab-node (tab-id workspace-id panes focused)
  "Return a snapshot tab node for TAB-ID in WORKSPACE-ID.
PANES are its pane nodes.  FOCUSED says the app has this tab focused.
Its name is the app's tab name; a purely numeric one is the tab's
number rather than a label, which is how itherdr draws it too."
  (let* ((name (gethash "name" tab-id))
         (numeric (and (stringp name) (string-match-p "\\`[0-9]+\\'" name)))
         (node (make-hash-table :test #'equal)))
    (puthash "tab_id" (gethash "id" tab-id) node)
    (puthash "workspace_id" workspace-id node)
    (when (and (stringp name) (not (string-empty-p name)) (not numeric))
      (puthash "label" name node))
    (puthash "number" (if numeric (string-to-number name) 1) node)
    (puthash "focused" (and focused t) node)
    (puthash "agent_status"
             (herdr-hc--status-max (mapcar (lambda (pane)
                                                     (gethash "agent_status" pane))
                                                   panes))
             node)
    node))

(defun herdr-hc--workspace-node (space-id label focused active-tab tab-count
                                          panes)
  "Return a snapshot workspace node for SPACE-ID.
LABEL names it.  FOCUSED says the app has this workspace focused.
ACTIVE-TAB is its focused or last active tab id.  TAB-COUNT counts its
tabs.  PANES are all its pane nodes."
  (let ((node (make-hash-table :test #'equal)))
    (puthash "workspace_id" space-id node)
    (puthash "label" label node)
    (puthash "focused" (and focused t) node)
    (puthash "active_tab_id" active-tab node)
    (puthash "tab_count" tab-count node)
    (puthash "cwd"
             (or (seq-some (lambda (pane)
                             (gethash "cwd" pane))
                           panes)
                 (gethash "folder" nil))
             node)
    (puthash "agent_status"
             (herdr-hc--status-max (mapcar (lambda (pane)
                                                     (gethash "agent_status" pane))
                                                   panes))
             node)
    node))

(defun herdr-hc--agents-of (panes)
  "Return the agent nodes among PANES."
  (seq-filter (lambda (pane)
                (and (gethash "agent" pane)
                     (gethash "agent_status" pane)))
              panes))

(defun herdr-hc--build-from-layout (terminals layout app-status)
  "Return (WORKSPACES TABS PANES AGENTS) built from LAYOUT.
TERMINALS is an address-keyed hash table of core terminals.  LAYOUT and
APP-STATUS are herdr-app replies."
  (let* ((by-address (make-hash-table :test #'equal))
         (focused-space (and app-status (gethash "space" app-status)))
         (focused-tab (and app-status (gethash "tab" app-status)))
         (focused-pane (and app-status (gethash "focused_pane" app-status)))
         (workspaces nil)
         (tabs nil)
         (panes nil)
         (seen (make-hash-table :test #'equal)))
    (dolist (terminal terminals)
      (puthash (gethash "address" terminal) terminal by-address))
    (dolist (space (append (gethash "spaces" layout) nil))
      (let* ((space-id (gethash "id" space))
             (space-tabs (append (gethash "tabs" space) nil))
             (active-tab (or (and (equal space-id focused-space) focused-tab)
                             (seq-some (lambda (tab)
                                         (and (gethash "active" tab)
                                              (gethash "id" tab)))
                                       space-tabs)
                             (gethash "id" (car space-tabs))))
             (space-panes nil))
        (dolist (tab space-tabs)
          (let* ((tab-id (gethash "id" tab))
                 (entries (append (gethash "terminals" tab) nil))
                 (tab-panes nil))
            (dolist (entry entries)
              (let* ((address (gethash "terminal" entry))
                     (terminal (gethash address by-address)))
                (when terminal
                  (puthash address t seen)
                  (push (herdr-hc--pane-node terminal entry space-id tab-id
                                             focused-pane)
                        tab-panes))))
            (dolist (entry entries)
              (dolist (sub (append (gethash "sub_agents" entry) nil))
                (let ((terminal (gethash sub by-address)))
                  (when terminal
                    (puthash sub t seen)
                    (push (herdr-hc--pane-node terminal nil space-id tab-id
                                               focused-pane)
                          tab-panes)))))
            (setq tab-panes (nreverse tab-panes))
            (setq space-panes (append space-panes tab-panes))
            (push (herdr-hc--tab-node tab space-id tab-panes
                                      (equal tab-id focused-tab))
                  tabs)))
        (push (herdr-hc--workspace-node
               space-id
               (or (gethash "name" space) space-id)
               (equal space-id focused-space)
               active-tab
               (length space-tabs)
               space-panes)
              workspaces)
        (setq panes (append panes space-panes))))
    ;; Terminals the app laid out nowhere (a finished layout entry, or an
    ;; agent's helper that never got a pane) still deserve a row.
    (let ((leftover nil))
      (dolist (terminal terminals)
        (unless (gethash (gethash "address" terminal) seen)
          (push terminal leftover)))
      (when leftover
        (pcase-let* ((`(,ws ,tb ,ps)
                      (herdr-hc--build-from-labels
                       (nreverse leftover) nil)))
          (setq workspaces (append workspaces ws)
                tabs (append tabs tb)
                panes (append panes ps)))))
    (list (nreverse workspaces) (nreverse tabs) panes
          (herdr-hc--agents-of panes))))

(defun herdr-hc--where-parts (terminal)
  "Return (SPACE-NAME TAB-NAME) from TERMINAL's `where' label.
The label has the shape \"NAME / N\"; either part may be nil."
  (let ((where (and (hash-table-p (gethash "labels" terminal))
                    (gethash "where" (gethash "labels" terminal)))))
    (when (stringp where)
      (let ((parts (split-string where " / ")))
        (list (car parts) (cadr parts))))))

(defun herdr-hc--label-of (terminal key)
  "Return TERMINAL's label KEY, or nil."
  (let ((labels (gethash "labels" terminal)))
    (and (hash-table-p labels) (gethash key labels))))

(defun herdr-hc--build-from-labels (terminals _layout)
  "Return (WORKSPACES TABS PANES AGENTS) built from TERMINAL labels.
Used when herdr-app is not running and for terminals it did not place."
  (let ((workspaces (make-hash-table :test #'equal))
        (tabs (make-hash-table :test #'equal))
        (panes nil)
        (order-w nil)
        (order-t nil))
    (dolist (terminal terminals)
      (let* ((where (herdr-hc--where-parts terminal))
             (space-id (or (herdr-hc--label-of terminal "herdr.space")
                           (concat "cwd:" (or (gethash "cwd" terminal) ""))))
             (tab-id (or (herdr-hc--label-of terminal "herdr.tab")
                         (concat space-id ":tab")))
             (pane (herdr-hc--pane-node terminal nil space-id tab-id nil)))
        (push pane panes)
        (unless (gethash space-id workspaces)
          (puthash space-id
                   (herdr-hc--workspace-node
                    space-id
                    (or (car where)
                        (and (gethash "cwd" terminal)
                             (file-name-nondirectory
                              (directory-file-name (gethash "cwd" terminal))))
                        space-id)
                    nil nil 1 nil)
                   workspaces)
          (push space-id order-w))
        (unless (gethash tab-id tabs)
          (let ((tab (make-hash-table :test #'equal)))
            (puthash "tab_id" tab-id tab)
            (puthash "workspace_id" space-id tab)
            (when-let* ((name (cadr where))
                        ((string-match-p "\\`[0-9]+\\'" name)))
              (puthash "number" (string-to-number name) tab))
            (when-let* ((name (cadr where))
                        ((not (string-match-p "\\`[0-9]+\\'" name))))
              (puthash "label" name tab))
            (puthash tab-id tab tabs)
            (push tab-id order-t))
          (when-let* ((ws (gethash space-id workspaces)))
            (puthash "tab_count" (1+ (or (gethash "tab_count" ws) 0)) ws)
            (puthash "active_tab_id" tab-id ws)))))
    ;; Roll the statuses up now that every pane is known.
    (dolist (pane panes)
      (let* ((space-id (gethash "workspace_id" pane))
             (tab-id (gethash "tab_id" pane))
             (ws (gethash space-id workspaces))
             (tb (gethash tab-id tabs)))
        (when ws
          (puthash "agent_status"
                   (herdr-hc--status-max
                    (append (list (gethash "agent_status" ws)
                                  (gethash "agent_status" pane))
                            nil))
                   ws)
          (unless (gethash "cwd" ws)
            (puthash "cwd" (gethash "cwd" pane) ws)))
        (when tb
          (puthash "agent_status"
                   (herdr-hc--status-max
                    (list (gethash "agent_status" tb)
                          (gethash "agent_status" pane)))
                   tb))))
    (list (mapcar (lambda (id) (gethash id workspaces)) (nreverse order-w))
          (mapcar (lambda (id) (gethash id tabs)) (nreverse order-t))
          (nreverse panes)
          (herdr-hc--agents-of (nreverse panes)))))

(defun herdr-hc--snapshot-from-list (listed)
  "Return a snapshot hash table built from a `terminal.list' LISTED."
  (let* ((terminals (append (gethash "terminals" listed) nil))
         (layout (herdr-hc-app-ls))
         (app-status (and layout (herdr-hc-app-status)))
         (built (if layout
                    (herdr-hc--build-from-layout terminals layout app-status)
                  (herdr-hc--build-from-labels terminals nil)))
         (snapshot (make-hash-table :test #'equal)))
    (puthash "workspaces" (nth 0 built) snapshot)
    (puthash "tabs" (nth 1 built) snapshot)
    (puthash "panes" (nth 2 built) snapshot)
    (puthash "agents" (nth 3 built) snapshot)
    (puthash "protocol" (herdr-hc--core-version) snapshot)
    snapshot))

(defun herdr-hc-snapshot ()
  "Return a herdr-session snapshot built from herdr-core and herdr-app."
  (herdr-hc--snapshot-from-list (herdr-hc-request "terminal.list")))

(defun herdr-hc--core-version ()
  "Return the core's version string, or nil."
  (ignore-errors
    (gethash "version" (herdr-hc-request "hello"))))

;;; Events

(defun herdr-hc-subscribe (callback &optional on-close)
  "Subscribe to herdr-core's terminal events.
Call CALLBACK with each event notification, and ON-CLOSE with a reason
string when the connection ends without being unsubscribed.  Return
the process."
  (let ((process (herdr-hc--connect "herdr-hc-events")))
    (process-put process 'herdr-hc-callback callback)
    (process-put process 'herdr-hc-on-close on-close)
    (process-put process 'herdr-hc-pending "")
    (process-put process 'herdr-hc-queue nil)
    (set-process-filter process #'herdr-hc--event-filter)
    (set-process-sentinel process #'herdr-hc--event-sentinel)
    (process-send-string
     process
     (herdr-hc--encode (herdr-hc--next-id) "events.subscribe"
                       (make-hash-table :test #'equal)))
    process))

(defun herdr-hc-unsubscribe (process)
  "End the herdr-core subscription held by PROCESS."
  (when (processp process)
    (process-put process 'herdr-hc-on-close nil)
    (when (process-live-p process)
      (set-process-filter process #'ignore)
      (set-process-sentinel process #'ignore)
      (delete-process process))))

(defun herdr-hc--event-filter (process chunk)
  "Queue every complete line in CHUNK from PROCESS, then deliver them."
  (let* ((pending (concat (process-get process 'herdr-hc-pending) chunk))
         (parts (split-string pending "\n")))
    (process-put process 'herdr-hc-pending (car (last parts)))
    (process-put process 'herdr-hc-queue
                 (append (process-get process 'herdr-hc-queue)
                         (butlast parts))))
  (unless (process-get process 'herdr-hc-draining)
    (process-put process 'herdr-hc-draining t)
    (unwind-protect
        (while (process-get process 'herdr-hc-queue)
          (let ((line (car (process-get process 'herdr-hc-queue))))
            (process-put process 'herdr-hc-queue
                         (cdr (process-get process 'herdr-hc-queue)))
            (herdr-hc--deliver process line)))
      (process-put process 'herdr-hc-draining nil))))

(defun herdr-hc--deliver (process line)
  "Hand the notification on LINE to the callback of PROCESS.
An error reply means the subscription was refused; anything else that
is not a JSON-RPC message is ignored."
  (when (and (not (string-empty-p line))
             (process-live-p process))
    (let ((message (herdr-hc--parse line)))
      (when (hash-table-p message)
        (cond
          ((gethash "error" message)
           (herdr-hc--closed
            process
            (format "subscription refused: %s"
                    (gethash "message" (gethash "error" message)))))
          ((not (equal (gethash "method" message) "event"))
           ;; The acknowledgement, and heartbeats.
           nil)
          (t
           (when-let* ((callback (process-get process 'herdr-hc-callback)))
             (funcall callback (gethash "params" message)))))))))

(defun herdr-hc--event-sentinel (process _event)
  "Tell PROCESS's handler that its connection ended."
  (unless (process-live-p process)
    (herdr-hc--closed process (string-trim (or (process-exit-status process) "closed")))))

(defun herdr-hc--closed (process reason)
  "End PROCESS's subscription, telling its handler REASON exactly once."
  (let ((on-close (process-get process 'herdr-hc-on-close)))
    (herdr-hc-unsubscribe process)
    (when on-close
      (funcall on-close reason))))

;;; Async Snapshot

(defun herdr-hc-snapshot-async (on-success on-error)
  "Take a snapshot without blocking Emacs.
Call ON-SUCCESS with a result hash table in the shape
`herdr-api-request' gives \"session.snapshot\" and the process, or
ON-ERROR with a condition and the process.  Return the process."
  (let* ((token (make-hash-table :test #'equal))
         process)
    (setq process
          (herdr-hc-request-async
           "terminal.list" nil
           (lambda (result p)
             (let ((snapshot (condition-case condition
                                 (herdr-hc--snapshot-from-list result)
                               (herdr-api-error condition)
                               (progn (funcall on-error condition p) nil))))
               (when (and snapshot
                          (not (process-get p 'herdr-hc-cancelled)))
                 (let ((wrapped (make-hash-table :test #'equal)))
                   (puthash "snapshot" snapshot wrapped)
                   (funcall on-success wrapped p)))))
           (lambda (condition p)
             (unless (process-get p 'herdr-hc-cancelled)
               (funcall on-error condition p)))))
    (process-put process 'herdr-hc-token token)
    process))

;;; Machines

(defun herdr-hc-machines ()
  "Return the machines herdr-core knows, as machine profile hash tables.
Each has the keys `herdr-machines--profiles' reads from the herdr CLI:
`id', `label' and `enabled'."
  (let ((result (ignore-errors (herdr-hc-request "machine.list"))))
    (mapcar
     (lambda (machine)
       (let ((profile (make-hash-table :test #'equal)))
         (puthash "id" (gethash "id" machine) profile)
         (puthash "label" (or (gethash "name" machine)
                              (gethash "id" machine))
                  profile)
         (puthash "enabled" t profile)
         (puthash "state" (gethash "state" machine) profile)
         (puthash "target" (gethash "target" machine) profile)
         (puthash "session" (gethash "session" machine) profile)
         profile))
     (append (and result (gethash "machines" result)) nil))))

;;; _
(provide 'herdr-hc)
;; Local Variables:
;; indent-tabs-mode: nil
;; End:
;;; herdr-hc.el ends here
