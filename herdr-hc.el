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

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)

(require 'herdr-api)

(declare-function herdr-term--maybe-resize "herdr-term" (rows cols))
(declare-function herdr-term--note-closed "herdr-term" (object))
(declare-function herdr-term--paint "herdr-term" (bytes))
(declare-function herdr-term--sentinel "herdr-term" (process event))
(declare-function herdr-term--update-mode-line "herdr-term" ())

(defvar herdr-term--close-reason)
(defvar herdr-term--cols)
(defvar herdr-term--last-seq)
(defvar herdr-term--pane)
(defvar herdr-term--process)
(defvar herdr-term--rows)
(defvar herdr-term--writable)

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

(defvar herdr-hc--machines nil
  "Machine profile hash tables from the latest herdr-core snapshot.")

(defvar herdr-hc--machine-snapshots (make-hash-table :test #'equal)
  "Remote session snapshots keyed by machine name.")

(defvar herdr-hc--machine-fingerprint nil
  "Fingerprint of the remote machine states and snapshots last announced.")

(defvar herdr-hc-machines-change-hook nil
  "Hook run after herdr-core's remote machines or their snapshots change.")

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
See `herdr-backend'.  Under `auto', an explicit `herdr-api-socket' or
HERDR_SOCKET_PATH selects the multiplexer back end; otherwise `hc' is
used when its socket exists."
  (pcase herdr-backend
    ('hc t)
    ('herdr nil)
    (_ (and (null herdr-api-socket)
            (null (herdr-hc--getenv "HERDR_SOCKET_PATH"))
            (herdr-hc-available-p)))))

(defun herdr-hc-connection-p (&optional connection)
  "Return non-nil when CONNECTION, or the default back end, uses `hc'.
An `hc' remote connection carries `:hc t'; a multiplexer SSH tunnel
connection does not."
  (if connection
      (and (plist-get connection :hc) t)
    (herdr-hc-backend-p)))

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

(defun herdr-hc--app-exchange (payload timeout)
  "Send PAYLOAD line to the herdr-app socket and return its parsed reply.
Wait up to TIMEOUT seconds.  Signal `herdr-api-unavailable' when the
app is unreachable or does not answer, and `herdr-api-error' when the
reply is not JSON."
  (let ((socket (herdr-hc-app-socket-path)))
    (unless (file-exists-p socket)
      (signal 'herdr-api-unavailable
              (list (format "No herdr-app socket at %s; is Herdr running?"
                            socket))))
    (let* ((pending "")
           (closed nil)
           (process
            (condition-case err
                (make-network-process
                 :name "herdr-hc-app"
                 :family 'local
                 :service socket
                 :coding 'utf-8-unix
                 :noquery t
                 :buffer nil
                 :filter (lambda (_process chunk)
                           (setq pending (concat pending chunk)))
                 :sentinel (lambda (_process _event)
                             (setq closed t)))
              (error
               (signal 'herdr-api-unavailable
                       (list (format "Cannot reach herdr-app at %s: %s"
                                     socket (error-message-string err))))))))
      (unwind-protect
          (progn
            (process-send-string process (concat payload "\n"))
            (let ((deadline (+ (float-time) timeout)))
              (while (and (not (string-match-p "\n" pending))
                          (not closed)
                          (< (float-time) deadline))
                (accept-process-output process 0.05)))
            (cond
             ((string-match "\n" pending)
              (let ((reply (herdr-hc--parse
                            (substring pending 0 (match-beginning 0)))))
                (unless (hash-table-p reply)
                  (signal 'herdr-api-error
                          (list "herdr-app answered with invalid JSON")))
                reply))
             (closed
              (signal 'herdr-api-unavailable
                      (list "herdr-app closed the connection without replying")))
             (t
              (signal 'herdr-api-unavailable
                      (list (format "herdr-app did not answer within %s seconds"
                                    timeout))))))
        (delete-process process)))))

(defun herdr-hc--app-request (payload)
  "Send PAYLOAD line to the herdr-app socket and return its parsed reply.
Return nil when no app answers or the reply is an error."
  (condition-case nil
      (let ((reply (herdr-hc--app-exchange payload herdr-hc-app-timeout)))
        (and (not (gethash "error" reply)) reply))
    (herdr-api-error nil)))

(defun herdr-hc-app-ls ()
  "Return the herdr-app layout reply, or nil when the app is not running."
  (herdr-hc--app-request "{\"ls\":null}"))

(defun herdr-hc-app-status ()
  "Return the herdr-app status reply, or nil when the app is not running."
  (herdr-hc--app-request "{\"status\":null}"))

(defun herdr-hc-app-do (command &optional args)
  "Run COMMAND on the herdr-app socket with ARGS hash table.
Return the parsed reply, or signal `herdr-api-rejected' on error."
  (let ((request (make-hash-table :test #'equal)))
    (puthash "do" command request)
    (when args
      (puthash "args" args request))
    (let ((reply (herdr-hc--app-exchange (json-serialize request)
                                         herdr-hc-timeout)))
      (when-let* ((err (gethash "error" reply)))
        (signal 'herdr-api-rejected
                (list (format "%s: %s" command err))))
      reply)))

(defun herdr-hc--app-pane-id (terminal)
  "Return the herdr-app pane identifier holding TERMINAL, or nil."
  (when-let* ((layout (herdr-hc-app-ls)))
    (catch 'found
      (dolist (space (append (gethash "spaces" layout) nil))
        (dolist (tab (append (gethash "tabs" space) nil))
          (dolist (entry (append (gethash "terminals" tab) nil))
            (when (equal (gethash "terminal" entry) terminal)
              (throw 'found (gethash "pane" entry))))))
      nil)))

;;; Structural Actions

(defun herdr-hc-panes ()
  "Return every live pane node across local and remote herdr-core machines."
  (let* ((local (herdr-hc-snapshot))
         (all (append (gethash "panes" local) nil)))
    (maphash (lambda (_name snapshot)
               (setq all (append all (gethash "panes" snapshot))))
             herdr-hc--machine-snapshots)
    all))

(defun herdr-hc-pane (pane-id)
  "Return the fresh pane node for PANE-ID, or nil."
  (seq-find (lambda (pane) (equal (gethash "pane_id" pane) pane-id))
            (herdr-hc-panes)))

(defun herdr-hc-tabs (workspace-id)
  "Return every fresh tab node belonging to WORKSPACE-ID."
  (let* ((local (herdr-hc-snapshot))
         (all (append (gethash "tabs" local) nil)))
    (maphash (lambda (_name snapshot)
               (setq all (append all (gethash "tabs" snapshot))))
             herdr-hc--machine-snapshots)
    (seq-filter (lambda (tab)
                  (equal (gethash "workspace_id" tab) workspace-id))
                all)))

(defun herdr-hc-workspace-create (&optional directory machine)
  "Create a space or terminal in DIRECTORY and return its terminal address.
MACHINE, when non-nil, names the remote machine to create it on.  Uses
`herdr-app' when it is reachable, leaving window focus where it is;
otherwise starts a shell directly through herdr-core."
  (let ((fallback t)
        (terminal nil))
    (when (file-exists-p (herdr-hc-app-socket-path))
      (condition-case nil
          (let ((args (make-hash-table :test #'equal)))
            (puthash "focus" :false args)
            (when directory
              (puthash "folder" directory args))
            (when machine
              (puthash "machine" machine args))
            (setq terminal (gethash "terminal"
                                    (herdr-hc-app-do "space.new" args))
                  fallback nil))
        (herdr-api-unavailable nil)))
    (if fallback
        (let ((params (make-hash-table :test #'equal)))
          (when directory
            (puthash "cwd" directory params))
          (when machine
            (puthash "on" machine params))
          (gethash "address" (herdr-hc-request "terminal.run" params)))
      terminal)))

(defun herdr-hc-pane-split (pane direction)
  "Split PANE in DIRECTION (\"right\" or \"down\") and return the new address."
  (if-let* ((app-pane (herdr-hc--app-pane-id pane)))
      (let ((args (make-hash-table :test #'equal)))
        (puthash "direction" direction args)
        (puthash "pane" app-pane args)
        (gethash "terminal" (herdr-hc-app-do "pane.split" args)))
    (let* ((info (ignore-errors
                   (let ((p (make-hash-table :test #'equal)))
                     (puthash "terminal" pane p)
                     (herdr-hc-request "terminal.get" p))))
           (params (make-hash-table :test #'equal)))
      (when-let* ((cwd (and (hash-table-p info) (gethash "cwd" info))))
        (puthash "cwd" cwd params))
      (gethash "address" (herdr-hc-request "terminal.run" params)))))

(defun herdr-hc-pane-close (pane)
  "Close PANE and end its program."
  (if-let* ((app-pane (herdr-hc--app-pane-id pane)))
      (let ((args (make-hash-table :test #'equal)))
        (puthash "pane" app-pane args)
        (herdr-hc-app-do "pane.close" args))
    (let ((params (make-hash-table :test #'equal)))
      (puthash "terminal" pane params)
      (herdr-hc-request "terminal.kill" params))))

(defun herdr-hc-tab-create (workspace-id &optional label)
  "Create a tab in WORKSPACE-ID, optionally named LABEL, returning its address."
  (let ((args (make-hash-table :test #'equal)))
    (puthash "space" workspace-id args)
    (puthash "focus" :false args)
    (when label
      (puthash "name" label args))
    (gethash "terminal" (herdr-hc-app-do "tab.new" args))))

(defun herdr-hc-tab-close (tab-id)
  "Close TAB-ID and end every terminal in it."
  (let ((args (make-hash-table :test #'equal)))
    (puthash "id" tab-id args)
    (puthash "confirmed" t args)
    (herdr-hc-app-do "tab.close" args)))

(defun herdr-hc-tab-rename (tab-id label)
  "Rename TAB-ID to LABEL."
  (let ((args (make-hash-table :test #'equal)))
    (puthash "id" tab-id args)
    (puthash "name" label args)
    (herdr-hc-app-do "tab.rename" args)))

;;; Snapshot

(defun herdr-hc--agent-status (terminal)
  "Return the agent status state TERMINAL reports, or nil."
  (when-let* ((status (gethash "status" terminal))
              ((hash-table-p status)))
    (gethash "state" status)))

(defun herdr-hc--agent-kind (terminal app-entry)
  "Return the kind of agent running in TERMINAL, or nil.
APP-ENTRY is its layout entry from herdr-app, used when TERMINAL has
no status object."
  (or (when-let* ((status (gethash "status" terminal))
                  ((hash-table-p status)))
        (gethash "app" status))
      (and app-entry (gethash "app" app-entry))))

(defun herdr-hc--pane-node (terminal app-entry space-id tab-id focused-pane
                                     &optional parent-pane)
  "Return a snapshot pane node for TERMINAL.
APP-ENTRY is its entry in the app layout, or nil.  SPACE-ID and TAB-ID
place it in the tree.  FOCUSED-PANE is the app's focused pane id.
PARENT-PANE, when non-nil, names the parent terminal address when
TERMINAL does not carry one of its own."
  (let* ((address (gethash "address" terminal))
         (status (herdr-hc--agent-status terminal))
         (kind (herdr-hc--agent-kind terminal app-entry))
         (title (gethash "title" terminal))
         (created (gethash "created_ms" terminal))
         (parent (or (gethash "parent" terminal) parent-pane))
         (app-pane (and app-entry (gethash "pane" app-entry)))
         (node (make-hash-table :test #'equal)))
    (puthash "pane_id" address node)
    (puthash "workspace_id" space-id node)
    (puthash "tab_id" tab-id node)
    (when (and (stringp parent) (not (string-empty-p parent)))
      (puthash "parent_pane_id" parent node))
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
             (seq-some (lambda (pane)
                         (gethash "cwd" pane))
                       panes)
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

(defun herdr-hc--terminal-machine (terminal)
  "Return the remote machine name of TERMINAL, or nil when it is local.
Remote addresses have the form \"MACHINE/t7\"."
  (let ((address (gethash "address" terminal)))
    (when (and (stringp address) (string-match "\\`\\([^/]+\\)/" address))
      (match-string 1 address))))

(defun herdr-hc--space-machine (space)
  "Return the remote machine name of app SPACE, or nil when it is local."
  (or (let ((machine (gethash "machine" space)))
        (and (stringp machine) (not (string-empty-p machine)) machine))
      (let ((id (gethash "id" space)))
        (when (and (stringp id) (string-match "\\`\\([^/]+\\)/" id))
          (match-string 1 id)))))

(defun herdr-hc--build-from-spaces (terminals spaces app-status)
  "Return (WORKSPACES TABS PANES AGENTS) built from SPACES and TERMINALS.
TERMINALS is the list of core terminals for one machine.  SPACES is the
list of herdr-app spaces for that machine.  APP-STATUS is the herdr-app
status reply."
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
    (dolist (space spaces)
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
                 (tab-seen (make-hash-table :test #'equal))
                 (tab-panes nil))
            (dolist (entry entries)
              (let* ((address (gethash "terminal" entry))
                     (terminal (gethash address by-address)))
                (when terminal
                  (puthash address t seen)
                  (puthash address t tab-seen)
                  (push (herdr-hc--pane-node terminal entry space-id tab-id
                                             focused-pane)
                        tab-panes))))
            (dolist (entry entries)
              (let ((parent-address (gethash "terminal" entry)))
                (dolist (sub (append (gethash "sub_agents" entry) nil))
                  (let ((terminal (gethash sub by-address)))
                    (when (and terminal (not (gethash sub seen)))
                      (puthash sub t seen)
                      (puthash sub t tab-seen)
                      (push (herdr-hc--pane-node terminal nil space-id tab-id
                                                 focused-pane parent-address)
                            tab-panes))))))
            ;; Place nested child terminals (e.g. grandchildren not listed in
            ;; `sub_agents') alongside their parent in this tab.
            (let ((added t))
              (while added
                (setq added nil)
                (dolist (terminal terminals)
                  (let ((address (gethash "address" terminal))
                        (parent (gethash "parent" terminal)))
                    (when (and (not (gethash address seen))
                               parent
                               (gethash parent tab-seen))
                      (puthash address t seen)
                      (puthash address t tab-seen)
                      (push (herdr-hc--pane-node terminal nil space-id tab-id
                                                 focused-pane parent)
                            tab-panes)
                      (setq added t))))))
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

(defun herdr-hc--ancestor-terminal (terminal by-address predicate)
  "Return TERMINAL or its nearest ancestor in BY-ADDRESS matching PREDICATE."
  (let ((cursor terminal)
        (visited (make-hash-table :test #'equal))
        (found nil))
    (while (and cursor (not found))
      (let ((address (gethash "address" cursor)))
        (if (gethash address visited)
            (setq cursor nil)
          (puthash address t visited)
          (if (funcall predicate cursor)
              (setq found cursor)
            (let ((parent (gethash "parent" cursor)))
              (setq cursor (and parent (gethash parent by-address))))))))
    found))

(defun herdr-hc--build-from-labels (terminals _layout)
  "Return (WORKSPACES TABS PANES AGENTS) built from TERMINALS' labels.
Used when herdr-app is not running and for terminals it did not place."
  (let ((by-address (make-hash-table :test #'equal))
        (workspaces (make-hash-table :test #'equal))
        (tabs (make-hash-table :test #'equal))
        (panes nil)
        (order-w nil)
        (order-t nil))
    (dolist (terminal terminals)
      (puthash (gethash "address" terminal) terminal by-address))
    (dolist (terminal terminals)
      (let* ((space-src (or (herdr-hc--ancestor-terminal
                             terminal by-address
                             (lambda (item)
                               (herdr-hc--label-of item "herdr.space")))
                            terminal))
             (where (or (herdr-hc--where-parts terminal)
                        (herdr-hc--where-parts space-src)))
             (space-id (or (herdr-hc--label-of space-src "herdr.space")
                           (concat "cwd:" (or (gethash "cwd" space-src) ""))))
             (tab-id (or (herdr-hc--label-of terminal "herdr.tab")
                         (herdr-hc--label-of space-src "herdr.tab")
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
    (let ((ordered-panes (nreverse panes)))
      (list (mapcar (lambda (id) (gethash id workspaces)) (nreverse order-w))
            (mapcar (lambda (id) (gethash id tabs)) (nreverse order-t))
            ordered-panes
            (herdr-hc--agents-of ordered-panes)))))

(defun herdr-hc--make-snapshot (built version)
  "Pack BUILT (WORKSPACES TABS PANES AGENTS) and VERSION into a snapshot."
  (let ((snapshot (make-hash-table :test #'equal)))
    (puthash "workspaces" (nth 0 built) snapshot)
    (puthash "tabs" (nth 1 built) snapshot)
    (puthash "panes" (nth 2 built) snapshot)
    (puthash "agents" (nth 3 built) snapshot)
    (puthash "protocol" version snapshot)
    snapshot))

(defun herdr-hc--remote-fingerprint (profiles snapshots)
  "Return a comparable value covering remote PROFILES and SNAPSHOTS."
  (mapcar
   (lambda (profile)
     (let* ((id (gethash "id" profile))
            (snap (gethash id snapshots)))
       (list id
             (gethash "state" profile)
             (and snap
                  (list
                   (mapcar (lambda (w)
                             (list (gethash "workspace_id" w)
                                   (gethash "label" w)
                                   (gethash "agent_status" w)
                                   (gethash "focused" w)))
                           (gethash "workspaces" snap))
                   (mapcar (lambda (tab)
                             (list (gethash "tab_id" tab)
                                   (gethash "label" tab)
                                   (gethash "agent_status" tab)
                                   (gethash "focused" tab)))
                           (gethash "tabs" snap))
                   (mapcar (lambda (a)
                             (list (gethash "pane_id" a)
                                   (gethash "parent_pane_id" a)
                                   (gethash "agent" a)
                                   (gethash "agent_status" a)
                                   (gethash "title" a)
                                   (gethash "focused" a)))
                           (gethash "agents" snap))
                   (mapcar (lambda (p)
                             (list (gethash "pane_id" p)
                                   (gethash "parent_pane_id" p)
                                   (gethash "agent_status" p)
                                   (gethash "focused" p)
                                   (gethash "cwd" p)))
                           (gethash "panes" snap)))))))
   profiles))

(defun herdr-hc--snapshot-from-list (listed)
  "Return the local snapshot hash table built from `terminal.list' LISTED.
Remote machines' terminals and spaces are partitioned into per-machine
snapshots stored in `herdr-hc--machine-snapshots', and
`herdr-hc-machines-change-hook' is run when remote state changes."
  (let* ((terminals (append (gethash "terminals" listed) nil))
         (listed-machines (append (gethash "machines" listed) nil))
         (layout (herdr-hc-app-ls))
         (app-status (and layout (herdr-hc-app-status)))
         (version (herdr-hc--core-version))
         (terms-by-machine (make-hash-table :test #'equal))
         (spaces-by-machine (make-hash-table :test #'equal))
         (seen-machines (make-hash-table :test #'equal))
         (profiles nil)
         (remote-snapshots (make-hash-table :test #'equal)))
    (dolist (terminal terminals)
      (let ((machine (herdr-hc--terminal-machine terminal)))
        (puthash machine
                 (append (gethash machine terms-by-machine) (list terminal))
                 terms-by-machine)))
    (when layout
      (dolist (space (append (gethash "spaces" layout) nil))
        (let ((machine (herdr-hc--space-machine space)))
          (puthash machine
                   (append (gethash machine spaces-by-machine) (list space))
                   spaces-by-machine))))
    (dolist (machine listed-machines)
      (unless (gethash "temporary" machine)
        (let* ((profile (herdr-hc--machine-profile machine))
               (id (gethash "id" profile)))
          (unless (gethash id seen-machines)
            (puthash id t seen-machines)
            (push profile profiles)))))
    ;; Include any remote machine referenced by terminals or spaces even if
    ;; `machines' omitted it (such as a fixture without a machines array).
    (dolist (table (list terms-by-machine spaces-by-machine))
      (maphash (lambda (machine _items)
                 (when (and machine (not (gethash machine seen-machines)))
                   (puthash machine t seen-machines)
                   (let ((profile (make-hash-table :test #'equal)))
                     (puthash "id" machine profile)
                     (puthash "label" machine profile)
                     (puthash "enabled" t profile)
                     (puthash "state" "connected" profile)
                     (push profile profiles))))
               table))
    (setq profiles (nreverse profiles))
    (dolist (profile profiles)
      (let* ((machine (gethash "id" profile))
             (m-terms (gethash machine terms-by-machine))
             (m-spaces (gethash machine spaces-by-machine))
             (built (if layout
                        (herdr-hc--build-from-spaces m-terms m-spaces app-status)
                      (herdr-hc--build-from-labels m-terms nil))))
        (puthash machine (herdr-hc--make-snapshot built version)
                 remote-snapshots)))
    (let* ((local-terms (gethash nil terms-by-machine))
           (local-spaces (gethash nil spaces-by-machine))
           (local-built (if layout
                            (herdr-hc--build-from-spaces
                             local-terms local-spaces app-status)
                          (herdr-hc--build-from-labels local-terms nil)))
           (local-snapshot (herdr-hc--make-snapshot local-built version))
           (fingerprint (herdr-hc--remote-fingerprint
                         profiles remote-snapshots)))
      (setq herdr-hc--machines profiles
            herdr-hc--machine-snapshots remote-snapshots)
      (unless (equal fingerprint herdr-hc--machine-fingerprint)
        (setq herdr-hc--machine-fingerprint fingerprint)
        (run-hooks 'herdr-hc-machines-change-hook))
      local-snapshot)))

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

(defun herdr-hc--machine-profile (machine)
  "Return a machine profile hash table built from herdr-core MACHINE.
Uses the machine's name as its identifier so it matches remote terminal
addresses (`MACHINE/t7') and herdr-app spaces."
  (let* ((name (or (gethash "name" machine) (gethash "id" machine)))
         (profile (make-hash-table :test #'equal)))
    (puthash "id" name profile)
    (puthash "label" name profile)
    (puthash "enabled" t profile)
    (puthash "state" (gethash "state" machine) profile)
    (puthash "target" (gethash "target" machine) profile)
    (puthash "session" (gethash "session" machine) profile)
    profile))

(defun herdr-hc-machines ()
  "Return the machines herdr-core knows, as machine profile hash tables.
Each has the keys `herdr-machines--profiles' reads from the herdr CLI:
`id', `label' and `enabled'."
  (or herdr-hc--machines
      (let ((result (ignore-errors (herdr-hc-request "machine.list"))))
        (delq nil
              (mapcar (lambda (machine)
                        (unless (gethash "temporary" machine)
                          (herdr-hc--machine-profile machine)))
                      (append (and result (gethash "machines" result)) nil))))))

(defun herdr-hc-machine-snapshots ()
  "Return the remote machine snapshots hash table, keyed by machine name."
  herdr-hc--machine-snapshots)

;;; Framed Terminal Stream

;; A terminal buffer mirrors a herdr-core terminal over one framed
;; connection of its own.  The wire format is a 9-byte header (channel
;; u32le, kind u8, length u32le) and a payload.  The connection starts
;; in line mode: a `hello' with framed: true swaps it to frames after
;; its reply line, and `terminal.attach' on channel 0 then names the
;; channel the terminal's bytes arrive on.

(defconst herdr-hc-wire-data 0
  "Frame kind carrying bytes.
JSON on channel 0, terminal bytes on an attach channel.")
(defconst herdr-hc-wire-credit 1
  "Frame kind acknowledging bytes consumed, as a u32 little-endian count.")
(defconst herdr-hc-wire-close 2
  "Frame kind ending a channel, payload a JSON reason.")
(defconst herdr-hc-wire-resize 3
  "Frame kind carrying a size as u16 little-endian columns and rows.")
(defconst herdr-hc-wire-size-control 7
  "Frame kind carrying the core's size and flags.")

(defun herdr-hc--u16-le (value)
  "Return VALUE encoded as two little-endian bytes."
  (unibyte-string (logand value #xff) (logand (ash value -8) #xff)))

(defun herdr-hc--u32-le (value)
  "Return VALUE encoded as four little-endian bytes."
  (unibyte-string (logand value #xff)
                  (logand (ash value -8) #xff)
                  (logand (ash value -16) #xff)
                  (logand (ash value -24) #xff)))

(defun herdr-hc--u16-at (string index)
  "Return the little-endian 16-bit number at INDEX in STRING."
  (+ (aref string index) (ash (aref string (+ index 1)) 8)))

(defun herdr-hc--u32-at (string index)
  "Return the little-endian 32-bit number at INDEX in STRING."
  (+ (aref string index)
     (ash (aref string (+ index 1)) 8)
     (ash (aref string (+ index 2)) 16)
     (ash (aref string (+ index 3)) 24)))

(defun herdr-hc--frame (channel kind payload)
  "Return a framed message on CHANNEL of KIND carrying PAYLOAD."
  (let* ((payload (if (multibyte-string-p payload)
                      (encode-coding-string payload 'utf-8)
                    payload))
         (length (length payload)))
    (concat (herdr-hc--u32-le channel)
            (unibyte-string kind)
            (herdr-hc--u32-le length)
            payload)))

(defun herdr-hc--send-frame (process channel kind payload)
  "Send a frame to herdr-core over PROCESS on CHANNEL of KIND with PAYLOAD."
  (when (and (integerp channel) (process-live-p process))
    (process-send-string process (herdr-hc--frame channel kind payload))))

(defun herdr-hc-term-start-stream (buffer)
  "Connect BUFFER to its herdr-core terminal and attach a viewer.
BUFFER is a terminal buffer whose `herdr-term--pane' names the
terminal.  Return the process, which is stored in `herdr-term--process'."
  (with-current-buffer buffer
    (let* ((socket (herdr-hc-socket-path))
           (process
            (condition-case err
                (make-network-process
                 :name (format "herdr-term:%s" herdr-term--pane)
                 :family 'local
                 :service socket
                 :coding 'binary
                 :noquery t
                 :buffer nil)
              (error
               (signal 'herdr-api-unavailable
                       (list (format "Cannot reach herdr-core at %s: %s"
                                     socket (error-message-string err))))))))
      (process-put process 'herdr-term-buffer buffer)
      (process-put process 'herdr-hc-term t)
      (process-put process 'herdr-hc-term-phase 'hello)
      (process-put process 'herdr-hc-term-pending "")
      (process-put process 'herdr-hc-term-channel nil)
      (process-put process 'herdr-hc-term-queued nil)
      (process-put process 'herdr-hc-term-id "emacs-attach")
      (set-process-filter process #'herdr-hc-term-filter)
      (set-process-sentinel process #'herdr-term--sentinel)
      (setq herdr-term--process process)
      (let ((hello (make-hash-table :test #'equal))
            (params (make-hash-table :test #'equal)))
        (puthash "framed" t params)
        (puthash "jsonrpc" "2.0" hello)
        (puthash "id" "emacs-hello" hello)
        (puthash "method" "hello" hello)
        (puthash "params" params hello)
        (process-send-string process (concat (json-serialize hello) "\n")))
      (herdr-term--update-mode-line)
      process)))

(defun herdr-hc-term-attach-request (process)
  "Send the `terminal.attach' request for PROCESS's terminal buffer."
  (with-current-buffer (process-get process 'herdr-term-buffer)
    (let ((params (make-hash-table :test #'equal))
          (display (make-hash-table :test #'equal))
          (request (make-hash-table :test #'equal)))
      ;; `json-serialize' writes plain nil as {}, so JSON null is `:null'
      ;; and JSON false is `:false'.
      (puthash "fg" :null display)
      (puthash "bg" :null display)
      (puthash "cursor" :null display)
      (puthash "cell" :null display)
      (puthash "terminal" herdr-term--pane params)
      (puthash "cols" (max 1 (or herdr-term--cols 80)) params)
      (puthash "rows" (max 1 (or herdr-term--rows 24)) params)
      (puthash "observe" (if herdr-term--writable :false t) params)
      (puthash "resize_notifications" (if herdr-term--writable :false t) params)
      (puthash "history" 0 params)
      (puthash "size_control" (if herdr-term--writable t :false) params)
      (puthash "display" display params)
      (puthash "jsonrpc" "2.0" request)
      (puthash "id" (process-get process 'herdr-hc-term-id) request)
      (puthash "method" "terminal.attach" request)
      (puthash "params" params request)
      (herdr-hc--send-frame process 0 herdr-hc-wire-data
                            (concat (json-serialize request) "\n")))))

(defun herdr-hc-term-filter (process chunk)
  "Parse framed CHUNK from PROCESS and dispatch each frame."
  (let ((buffer (process-get process 'herdr-term-buffer)))
    (when (buffer-live-p buffer)
      (let ((pending (concat (process-get process 'herdr-hc-term-pending) chunk)))
        (if (eq (process-get process 'herdr-hc-term-phase) 'hello)
            (when (string-match "\n" pending)
              (let ((rest (substring pending (match-end 0))))
                (process-put process 'herdr-hc-term-phase 'framed)
                (herdr-hc-term-attach-request process)
                (process-put process 'herdr-hc-term-pending "")
                (when (> (length rest) 0)
                  (herdr-hc-term-filter process rest))))
          (process-put process 'herdr-hc-term-pending
                       (herdr-hc-term--consume-frames process buffer pending)))))))

(defun herdr-hc-term--consume-frames (process buffer pending)
  "Consume complete frames at the front of PENDING for PROCESS.
BUFFER is PROCESS's terminal buffer.  Return the unconsumed tail."
  (let ((more t))
    (while (and more (>= (length pending) 9)
                (process-live-p process) (buffer-live-p buffer))
      (let* ((channel (herdr-hc--u32-at pending 0))
             (kind (aref pending 4))
             (length (herdr-hc--u32-at pending 5))
             (total (+ 9 length)))
        (if (< (length pending) total)
            (setq more nil)
          (let ((payload (substring pending 9 total)))
            (setq pending (substring pending total))
            (herdr-hc-term--dispatch process buffer channel kind payload))))))
  pending)

(defun herdr-hc-term--dispatch (process buffer channel kind payload)
  "Apply one framed message on CHANNEL of KIND with PAYLOAD.
PROCESS is the framed connection for terminal BUFFER."
  (cond
   ((zerop channel)
    (when (eql kind herdr-hc-wire-data)
      (dolist (line (split-string (decode-coding-string payload 'utf-8)
                                  "\n" t))
        (let ((message (herdr-hc--parse line)))
          (when (hash-table-p message)
            (cond
             ((gethash "error" message)
              (herdr-hc-term--attach-failed
               process buffer (gethash "error" message)))
             ((equal (gethash "id" message)
                     (process-get process 'herdr-hc-term-id))
              (let ((result (gethash "result" message)))
                (when (and (hash-table-p result)
                           (gethash "channel" result))
                  (let ((attached (gethash "channel" result))
                        (terminal (gethash "terminal" result))
                        (queued (nreverse
                                 (process-get process 'herdr-hc-term-queued))))
                    (process-put process 'herdr-hc-term-channel attached)
                    (process-put process 'herdr-hc-term-queued nil)
                    (when (hash-table-p terminal)
                      (with-current-buffer buffer
                        (herdr-term--maybe-resize
                         (gethash "rows" terminal)
                         (gethash "cols" terminal))))
                    (dolist (command queued)
                      (herdr-hc-term-send-command process command))))))))))))
   ((eql channel (process-get process 'herdr-hc-term-channel))
    (with-current-buffer buffer
      (pcase kind
        (0                                  ; DATA
         (unless herdr-term--last-seq
           (setq herdr-term--last-seq 0))
         (setq herdr-term--last-seq (1+ herdr-term--last-seq))
         (herdr-term--paint payload)
         (herdr-term--update-mode-line)
         (herdr-hc--send-frame process channel herdr-hc-wire-credit
                               (herdr-hc--u32-le (length payload))))
        ((or 3 7)                           ; RESIZE / SIZE_CONTROL
         (when (>= (length payload) 4)
           (let ((cols (herdr-hc--u16-at payload 0))
                 (rows (herdr-hc--u16-at payload 2)))
             (herdr-term--maybe-resize rows cols))))
        (2                                  ; CLOSE
         (let* ((text (decode-coding-string payload 'utf-8))
                (parsed (herdr-hc--parse text))
                (raw-reason (or (and (hash-table-p parsed)
                                     (gethash "reason" parsed))
                                (and (not (string-empty-p (string-trim text)))
                                     (string-trim text))
                                "ended"))
                (finished (and (hash-table-p parsed)
                               (or (gethash "finished_ms" parsed)
                                   (member raw-reason '("exited" "killed")))))
                (reason (if finished
                            (format "terminal %s exited" herdr-term--pane)
                          raw-reason))
                (object (make-hash-table :test #'equal)))
           (puthash "reason" reason object)
           (herdr-term--note-closed object)
           (set-process-sentinel process #'herdr-term--sentinel)
           (delete-process process))))))))

(defun herdr-hc-term--attach-failed (process buffer error)
  "Report the attach ERROR for PROCESS's terminal BUFFER.
The buffer is left to its sentinel, which reconnects a transient
failure and ends the buffer for a terminal that has gone.  ERROR is the
JSON-RPC error object."
  (let* ((data (gethash "data" error))
         (kind (and (hash-table-p data) (gethash "kind" data)))
         (pane (buffer-local-value 'herdr-term--pane buffer))
         (detail (pcase kind
                   ("finished" (format "%s exited" pane))
                   ("not_found" (format "terminal %s not found" pane))
                   (_ (or (gethash "message" error) "attach failed")))))
    (with-current-buffer buffer
      (setq herdr-term--close-reason detail))
    (delete-process process)))

(defun herdr-hc-term-send-command (process command)
  "Send COMMAND, a plist, over PROCESS's framed attach channel.
COMMAND is in the vocabulary `herdr-term--send-command' uses: input
bytes, a resize, or a scroll this core does not offer to a viewer.
Commands arriving before the attach reply are queued and sent once the
channel opens."
  (let ((channel (process-get process 'herdr-hc-term-channel)))
    (if (not (integerp channel))
        (process-put process 'herdr-hc-term-queued
                     (cons command
                           (process-get process 'herdr-hc-term-queued)))
      (pcase (plist-get command :type)
        ("terminal.input"
         (let* ((encoded (plist-get command :bytes))
                (bytes (base64-decode-string encoded))
                (unibyte (if (multibyte-string-p bytes)
                             (encode-coding-string bytes 'utf-8)
                           bytes)))
           (herdr-hc--send-frame process channel herdr-hc-wire-data unibyte)))
        ("terminal.resize"
         (herdr-hc--send-frame
          process channel herdr-hc-wire-resize
          (concat (herdr-hc--u16-le (max 1 (plist-get command :cols)))
                  (herdr-hc--u16-le (max 1 (plist-get command :rows))))))
        (_ nil)))))

;;; _
(provide 'herdr-hc)
;; Local Variables:
;; indent-tabs-mode: nil
;; End:
;;; herdr-hc.el ends here

