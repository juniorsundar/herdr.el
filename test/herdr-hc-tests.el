;;; herdr-hc-tests.el --- Tests for herdr-hc  -*- lexical-binding:t -*-

;; Copyright (C) 2026 Roman Gonzalez

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;;
;; This file is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
;; for more details.
;;
;; You should have received a copy of the GNU General Public License along
;; with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Unit tests for the herdr-core (hc) backend: backend selection,
;; JSON-RPC transport, snapshot translation (both from herdr-app layout
;; and label fallback), event delivery, framed attach wire protocol, and
;; structural actions.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'json)

(require 'herdr-hc)
(require 'herdr-machines)
(require 'herdr-term)

;;; Fixtures

(defmacro herdr-hc-tests-with-socket (var handler &rest body)
  "Bind VAR to a mock Unix socket answered by HANDLER and run BODY.
HANDLER is called with (CLIENT LINE) for each complete line received."
  (declare (indent 2) (debug t))
  (let ((dir (make-symbol "dir"))
        (server (make-symbol "server")))
    `(let* ((,dir (make-temp-file "herdr-hc-test-" t))
            (,var (expand-file-name "sock" ,dir))
            (,server
             (make-network-process
              :name "herdr-hc-test-server"
              :family 'local
              :service ,var
              :server t
              :coding 'utf-8-unix
              :noquery t
              :buffer nil
              :filter
              (lambda (client chunk)
                (let* ((pending (concat (or (process-get client 'pending) "")
                                        chunk))
                       (parts (split-string pending "\n")))
                  (process-put client 'pending (car (last parts)))
                  (dolist (line (butlast parts))
                    (unless (string-empty-p line)
                      (funcall ,handler client line))))))))
       (unwind-protect
           (progn ,@body)
         (when (process-live-p ,server)
           (delete-process ,server))
         (delete-directory ,dir t)))))

(defun herdr-hc-tests--json (plist)
  "Convert PLIST into a hash table as `herdr-hc--parse' would produce."
  (json-parse-string (json-serialize plist)
                     :false-object nil :null-object nil))

;;; Backend Selection

(ert-deftest herdr-hc-backend-p:honors-explicit-choice ()
  "Explicit `hc' and `herdr' choices override environment and sockets."
  (let ((herdr-api-socket "/tmp/explicit.sock")
        (herdr-hc-socket "/tmp/nonexistent-hc.sock"))
    (let ((herdr-backend 'hc))
      (should (herdr-hc-backend-p)))
    (let ((herdr-backend 'herdr))
      (should-not (herdr-hc-backend-p)))))

(ert-deftest herdr-hc-backend-p:auto-yields-to-multiplexer-socket ()
  "Under `auto', an explicit multiplexer socket selects `herdr'."
  (let ((herdr-backend 'auto)
        (herdr-hc-socket (make-temp-file "herdr-hc-fake-")))
    (unwind-protect
        (progn
          (let ((herdr-api-socket "/tmp/custom.sock"))
            (should-not (herdr-hc-backend-p)))
          (let ((herdr-api-socket nil)
                (process-environment
                 (cons "HERDR_SOCKET_PATH=/tmp/env.sock" process-environment)))
            (should-not (herdr-hc-backend-p)))
          (let ((herdr-api-socket nil)
                (process-environment
                 (seq-remove (lambda (e)
                               (string-prefix-p "HERDR_SOCKET_PATH=" e))
                             process-environment)))
            (should (herdr-hc-backend-p))))
      (delete-file herdr-hc-socket))))

;;; Transport

(ert-deftest herdr-hc-request:decodes-result-and-rejects-errors ()
  "Requests carry JSON-RPC 2.0 envelopes and surface server errors."
  (herdr-hc-tests-with-socket sock
      (lambda (client line)
        (let* ((req (json-parse-string line :false-object nil :null-object nil))
               (id (gethash "id" req))
               (method (gethash "method" req)))
          (cond
           ((equal method "server.status")
            (process-send-string
             client
             (concat (json-serialize
                      (list :jsonrpc "2.0" :id id
                            :result (list :version "0.1.23")))
                     "\n")))
           (t
            (process-send-string
             client
             (concat (json-serialize
                      (list :jsonrpc "2.0" :id id
                            :error (list :code -32000 :message "boom")))
                     "\n"))))))
    (let ((herdr-hc-socket sock))
      (let ((res (herdr-hc-request "server.status")))
        (should (equal (gethash "version" res) "0.1.23")))
      (should-error (herdr-hc-request "nope") :type 'herdr-api-rejected))))

(ert-deftest herdr-hc-request:signals-unavailable-without-socket ()
  "A missing herdr-core socket signals `herdr-api-unavailable'."
  (let ((herdr-hc-socket "/tmp/herdr-hc-does-not-exist.sock"))
    (should-error (herdr-hc-request "server.status")
                  :type 'herdr-api-unavailable)))

;;; Snapshot Translation

(ert-deftest herdr-hc-snapshot:builds-from-app-layout-and-sub-agents ()
  "Layout spaces, tabs, focus, rollups and sub-agents map to the session tree."
  (let* ((listed
          (herdr-hc-tests--json
           (list :terminals
                 (vector
                  (list :address "t1" :cwd "/code/app" :title "Pi - app"
                        :created_ms 1700000000000
                        :status (list :app "pi" :state "working"))
                  (list :address "t2" :cwd "/code/app" :title ""
                        :created_ms 1700000001000 :status :null)
                  (list :address "t3" :cwd "/code/app" :title "Helper"
                        :created_ms 1700000002000
                        :status (list :app "pi" :state "blocked"))))))
         (layout
          (herdr-hc-tests--json
           (list :spaces
                 (vector
                  (list :id "sp1" :name "app" :folder "/code/app"
                        :active t
                        :tabs
                        (vector
                         (list :id "tb1" :name "1" :active t
                               :terminals
                               (vector
                                (list :terminal "t1" :pane "p1" :app "pi"
                                      :status "working"
                                      :sub_agents (vector "t3"))
                                (list :terminal "t2" :pane "p2"
                                      :sub_agents [])))
                         (list :id "tb2" :name "tests" :active :false
                               :terminals [])))))))
         (status (herdr-hc-tests--json
                  (list :space "sp1" :tab "tb1" :focused_pane "p1"))))
    (cl-letf (((symbol-function 'herdr-hc-app-ls) (lambda () layout))
              ((symbol-function 'herdr-hc-app-status) (lambda () status))
              ((symbol-function 'herdr-hc--core-version) (lambda () "0.1.23")))
      (let* ((snap (herdr-hc--snapshot-from-list listed))
             (ws (car (gethash "workspaces" snap)))
             (tabs (gethash "tabs" snap))
             (panes (gethash "panes" snap))
             (agents (gethash "agents" snap)))
        (should (equal (gethash "workspace_id" ws) "sp1"))
        (should (equal (gethash "label" ws) "app"))
        (should (gethash "focused" ws))
        (should (equal (gethash "active_tab_id" ws) "tb1"))
        (should (eql (gethash "tab_count" ws) 2))
        ;; blocked outranks working in rollup.
        (should (equal (gethash "agent_status" ws) "blocked"))
        ;; Numeric tab name becomes number without label; text name is label.
        (should (null (gethash "label" (nth 0 tabs))))
        (should (eql (gethash "number" (nth 0 tabs)) 1))
        (should (equal (gethash "label" (nth 1 tabs)) "tests"))
        ;; All three terminals including sub-agent t3 are placed in tb1.
        (should (equal (mapcar (lambda (p) (gethash "pane_id" p)) panes)
                       '("t1" "t2" "t3")))
        (should (gethash "focused" (nth 0 panes)))
        (should-not (gethash "focused" (nth 1 panes)))
        (should (string-prefix-p "term_" (gethash "terminal_id" (nth 0 panes))))
        (should (equal (mapcar (lambda (a) (gethash "pane_id" a)) agents)
                       '("t1" "t3")))))))

(ert-deftest herdr-hc-snapshot:falls-back-to-labels-without-app ()
  "Terminals group by `herdr.space', `herdr.tab' and `where' without the app."
  (let ((listed
         (herdr-hc-tests--json
          (list :terminals
                (vector
                 (list :address "t9" :cwd "/srv/api" :title "Claude"
                       :created_ms 1700000000000
                       :status (list :app "claude" :state "done")
                       :labels (list :herdr.space "sp9" :herdr.tab "tb9"
                                     :where "api / 2")))))))
    (cl-letf (((symbol-function 'herdr-hc-app-ls) (lambda () nil))
              ((symbol-function 'herdr-hc--core-version) (lambda () "0.1.23")))
      (let* ((snap (herdr-hc--snapshot-from-list listed))
             (ws (car (gethash "workspaces" snap)))
             (tab (car (gethash "tabs" snap))))
        (should (equal (gethash "workspace_id" ws) "sp9"))
        (should (equal (gethash "label" ws) "api"))
        (should (equal (gethash "agent_status" ws) "done"))
        (should (equal (gethash "tab_id" tab) "tb9"))
        (should (eql (gethash "number" tab) 2))))))

(ert-deftest herdr-hc-snapshot:partitions-remote-machines ()
  "Remote spaces and terminals go under their own machines, not local."
  (let* ((herdr-backend 'hc)
         (herdr-hc--machines nil)
         (herdr-hc--machine-snapshots (make-hash-table :test #'equal))
         (herdr-hc--machine-fingerprint nil)
         (herdr-machines--profiles nil)
         (herdr-machines--statuses (make-hash-table :test #'equal))
         (herdr-machines--snapshots (make-hash-table :test #'equal))
         (listed
          (herdr-hc-tests--json
           (list :machines
                 (vector
                  (list :id "uuid-1" :name "office" :state "connected")
                  (list :id "uuid-2" :name "sandbox" :state "connected"
                        :temporary t))
                 :terminals
                 (vector
                  (list :address "t1" :cwd "/local" :title "Local"
                        :created_ms 1700000000000
                        :status (list :app "pi" :state "idle"))
                  (list :address "office/t2" :cwd "/remote" :title "Remote"
                        :created_ms 1700000001000
                        :status (list :app "pi" :state "done"))))))
         (layout
          (herdr-hc-tests--json
           (list :spaces
                 (vector
                  (list :id "sp-local" :name "local-proj" :machine :null
                        :active t
                        :tabs
                        (vector
                         (list :id "tb-local" :name "1" :active t
                               :terminals
                               (vector (list :terminal "t1" :pane "p1"
                                             :sub_agents [])))))
                  (list :id "office/sp-rem" :name "remote-proj"
                        :machine "office" :active :false
                        :tabs
                        (vector
                         (list :id "office/tb-rem" :name "1" :active t
                               :terminals
                               (vector (list :terminal "office/t2"
                                             :pane "office/p2"
                                             :sub_agents []))))))))))
    (cl-letf (((symbol-function 'herdr-hc-app-ls) (lambda () layout))
              ((symbol-function 'herdr-hc-app-status) (lambda () nil))
              ((symbol-function 'herdr-hc--core-version) (lambda () "0.1.23")))
      (let* ((local (herdr-hc--snapshot-from-list listed))
             (office (gethash "office" herdr-machines--snapshots)))
        ;; Local snapshot only contains local spaces and panes.
        (should (equal (mapcar (lambda (w) (gethash "workspace_id" w))
                               (gethash "workspaces" local))
                       '("sp-local")))
        (should (equal (mapcar (lambda (p) (gethash "pane_id" p))
                               (gethash "panes" local))
                       '("t1")))
        ;; Temporary machines are skipped; office got its own snapshot.
        (should (equal (mapcar (lambda (m) (gethash "id" m))
                               herdr-machines--profiles)
                       '("office")))
        (should (hash-table-p office))
        (should (equal (mapcar (lambda (w) (gethash "workspace_id" w))
                               (gethash "workspaces" office))
                       '("office/sp-rem")))
        (should (equal (mapcar (lambda (p) (gethash "pane_id" p))
                               (gethash "panes" office))
                       '("office/t2")))
        ;; Remote hc connection uses local core rather than SSH tunnels.
        (let ((conn (herdr-machines-connection
                     (list :id "office" :label "office" :status 'online))))
          (should (plist-get conn :hc))
          (should (null (plist-get conn :socket)))
          (should (eq (funcall (plist-get conn :snapshot-function)) office)))))))

(ert-deftest herdr-hc-snapshot:preserves-parent-pane-hierarchy ()
  "Sub-agents and nested grandchildren record `parent_pane_id' in their parent's tab."
  (let* ((listed
          (herdr-hc-tests--json
           (list :terminals
                 (vector
                  (list :address "t1" :cwd "/proj" :title "Parent"
                        :created_ms 1700000000000
                        :status (list :app "pi" :state "done"))
                  (list :address "t2" :cwd "/proj" :title "Child"
                        :parent "t1" :created_ms 1700000001000
                        :status (list :app "pi" :state "working"))
                  (list :address "t3" :cwd "/proj" :title "Grandchild"
                        :parent "t2" :created_ms 1700000002000
                        :status (list :app "pi" :state "working"))))))
         (layout
          (herdr-hc-tests--json
           (list :spaces
                 (vector
                  (list :id "sp1" :name "proj" :active t
                        :tabs
                        (vector
                         (list :id "tb1" :name "1" :active t
                               :terminals
                               (vector (list :terminal "t1" :pane "p1"
                                             :sub_agents (vector "t2")))))))))))
    (cl-letf (((symbol-function 'herdr-hc-app-ls) (lambda () layout))
              ((symbol-function 'herdr-hc-app-status) (lambda () nil))
              ((symbol-function 'herdr-hc--core-version) (lambda () "0.1.23")))
      (let* ((snap (herdr-hc--snapshot-from-list listed))
             (panes (gethash "panes" snap))
             (p2 (seq-find (lambda (p) (equal (gethash "pane_id" p) "t2")) panes))
             (p3 (seq-find (lambda (p) (equal (gethash "pane_id" p) "t3")) panes)))
        (should (eql (length (gethash "workspaces" snap)) 1))
        (should (equal (gethash "parent_pane_id" p2) "t1"))
        (should (equal (gethash "parent_pane_id" p3) "t2"))
        (should (equal (gethash "workspace_id" p3) "sp1"))
        (should (equal (gethash "tab_id" p3) "tb1"))))))

;;; Events

(ert-deftest herdr-hc-subscribe:delivers-only-events ()
  "Acknowledgements and heartbeats are quiet; `event' notifications fire."
  (let ((received nil))
    (herdr-hc-tests-with-socket sock
        (lambda (client line)
          (let* ((req (json-parse-string line :false-object nil :null-object nil))
                 (id (gethash "id" req)))
            (process-send-string
             client
             (concat
              (json-serialize (list :jsonrpc "2.0" :id id
                                    :result (list :seq 1 :terminals [])))
              "\n"
              (json-serialize (list :jsonrpc "2.0" :method "heartbeat"
                                    :params (list :seq 1)))
              "\n"
              (json-serialize (list :jsonrpc "2.0" :method "event"
                                    :params (list :type "status"
                                                  :terminal "t1" :seq 2)))
              "\n"))))
      (let* ((herdr-hc-socket sock)
             (proc (herdr-hc-subscribe
                    (lambda (ev) (push ev received)))))
        (unwind-protect
            (let ((deadline (+ (float-time) 2)))
              (while (and (null received) (< (float-time) deadline))
                (accept-process-output proc 0.05))
              (should (eql (length received) 1))
              (should (equal (gethash "terminal" (car received)) "t1")))
          (herdr-hc-unsubscribe proc))))))

;;; Framed Terminal Stream

(ert-deftest herdr-hc-frame:round-trips-header-and-payload ()
  "Little-endian framing encodes and decodes channel, kind and length."
  (let ((raw (herdr-hc--frame 7 herdr-hc-wire-resize
                              (concat (herdr-hc--u16-le 132)
                                      (herdr-hc--u16-le 43)))))
    (should (eql (herdr-hc--u32-at raw 0) 7))
    (should (eql (aref raw 4) herdr-hc-wire-resize))
    (should (eql (herdr-hc--u32-at raw 5) 4))
    (should (eql (herdr-hc--u16-at raw 9) 132))
    (should (eql (herdr-hc--u16-at raw 11) 43))))

(ert-deftest herdr-hc-term:queues-commands-and-handles-frames ()
  "Queued commands flush on attach, DATA paints with credit, CLOSE finishes."
  (let ((painted "")
        (resized nil)
        (sent nil)
        (buf (generate-new-buffer "*herdr-hc-test-term*")))
    (unwind-protect
        (with-current-buffer buf
          (setq-local herdr-term--pane "t7")
          (setq-local herdr-term--writable t)
          (setq-local herdr-term--last-seq nil)
          (setq-local herdr-term--close-reason nil)
          (let ((proc (make-pipe-process :name "herdr-hc-dummy"
                                         :buffer nil :noquery t)))
            (unwind-protect
                (cl-letf (((symbol-function 'herdr-term--paint)
                           (lambda (bytes) (setq painted (concat painted bytes))))
                          ((symbol-function 'herdr-term--maybe-resize)
                           (lambda (r c) (push (cons r c) resized)))
                          ((symbol-function 'herdr-term--update-mode-line)
                           #'ignore)
                          ((symbol-function 'herdr-term--sentinel) #'ignore)
                          ((symbol-function 'process-send-string)
                           (lambda (_p data) (push data sent))))
                  (process-put proc 'herdr-term-buffer buf)
                  (process-put proc 'herdr-hc-term t)
                  (process-put proc 'herdr-hc-term-phase 'framed)
                  (process-put proc 'herdr-hc-term-pending "")
                  (process-put proc 'herdr-hc-term-id "emacs-attach")
                  ;; Queue an input command before channel is assigned.
                  (herdr-hc-term-send-command
                   proc (list :type "terminal.input"
                              :bytes (base64-encode-string "hi" t)))
                  (should (null sent))
                  ;; Deliver attach reply split across two chunks.
                  (let* ((reply
                          (herdr-hc--frame
                           0 herdr-hc-wire-data
                           (concat
                            (json-serialize
                             (list :jsonrpc "2.0" :id "emacs-attach"
                                   :result (list :channel 3
                                                 :terminal (list :cols 100
                                                                 :rows 30))))
                            "\n")))
                         (half (/ (length reply) 2)))
                    (herdr-hc-term-filter proc (substring reply 0 half))
                    (should (null (process-get proc 'herdr-hc-term-channel)))
                    (herdr-hc-term-filter proc (substring reply half)))
                  (should (eql (process-get proc 'herdr-hc-term-channel) 3))
                  (should (equal resized '((30 . 100))))
                  ;; Queued input was flushed on channel 3.
                  (should (equal (car sent)
                                 (herdr-hc--frame 3 herdr-hc-wire-data "hi")))
                  ;; Deliver DATA frame and verify paint + CREDIT.
                  (setq sent nil)
                  (herdr-hc-term-filter
                   proc (herdr-hc--frame 3 herdr-hc-wire-data "hello"))
                  (should (equal painted "hello"))
                  (should (equal (car sent)
                                 (herdr-hc--frame 3 herdr-hc-wire-credit
                                                  (herdr-hc--u32-le 5))))
                  ;; Deliver CLOSE frame with finished_ms -> pane-gone reason.
                  (herdr-hc-term-filter
                   proc
                   (herdr-hc--frame
                    3 herdr-hc-wire-close
                    (json-serialize (list :reason "exited"
                                          :finished_ms 1700000009000))))
                  (should (herdr-term--pane-gone-p herdr-term--close-reason)))
              (when (process-live-p proc)
                (delete-process proc)))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

;;; Structural Actions

(ert-deftest herdr-hc-actions:app-commands-and-core-fallback ()
  "Structural actions speak to herdr-app when present, else herdr-core."
  (let ((app-calls nil))
    (herdr-hc-tests-with-socket app-sock
        (lambda (client line)
          (let ((req (json-parse-string line :false-object nil :null-object nil)))
            (push req app-calls)
            (let ((cmd (gethash "do" req)))
              (process-send-string
               client
               (concat
                (json-serialize
                 (cond
                  ((not (eq (gethash "ls" req 'missing) 'missing))
                   (list :spaces
                         (vector
                          (list :id "sp1" :name "w" :tabs
                                (vector
                                 (list :id "tb1" :name "1"
                                       :terminals
                                       (vector
                                        (list :terminal "t1" :pane "p1"))))))))
                  ((equal cmd "space.new") (list :terminal "t10"))
                  ((equal cmd "tab.new") (list :terminal "t11"))
                  ((equal cmd "pane.split") (list :terminal "t12"))
                  (t (list :ok t))))
                "\n")))))
      (let ((herdr-hc-app-socket app-sock))
        (should (equal (herdr-hc-workspace-create "/tmp") "t10"))
        (should (equal (herdr-hc-tab-create "sp1" "work") "t11"))
        (should (equal (herdr-hc-pane-split "t1" "right") "t12"))
        (herdr-hc-pane-close "t1")
        (herdr-hc-tab-close "tb1")
        (herdr-hc-tab-rename "tb1" "renamed")
        (let ((split-req (seq-find (lambda (r)
                                     (equal (gethash "do" r) "pane.split"))
                                   app-calls)))
          (should (equal (gethash "pane" (gethash "args" split-req)) "p1"))
          (should (equal (gethash "direction" (gethash "args" split-req))
                         "right"))))))
  ;; Fallback to herdr-core when herdr-app socket does not exist.
  (let ((core-calls nil))
    (herdr-hc-tests-with-socket core-sock
        (lambda (client line)
          (let* ((req (json-parse-string line :false-object nil :null-object nil))
                 (id (gethash "id" req))
                 (method (gethash "method" req)))
            (push method core-calls)
            (process-send-string
             client
             (concat
              (json-serialize
               (list :jsonrpc "2.0" :id id
                     :result (if (equal method "terminal.run")
                                 (list :address "t99")
                               (list :ok t))))
              "\n"))))
      (let ((herdr-hc-socket core-sock)
            (herdr-hc-app-socket "/tmp/herdr-hc-no-app.sock"))
        (should (equal (herdr-hc-workspace-create "/tmp") "t99"))
        (herdr-hc-pane-close "t99")
        (should (member "terminal.run" core-calls))
        (should (member "terminal.kill" core-calls))))))

(ert-deftest herdr-hc-workspace-create-falls-back-on-stale-app-socket ()
  "Fall back to herdr-core when herdr-app.sock exists but refuses connections."
  (let* ((dir (make-temp-file "herdr-hc-stale-" t))
         (core-sock (expand-file-name "core.sock" dir))
         (app-sock (expand-file-name "herdr-app.sock" dir))
         (core-calls nil))
    (unwind-protect
        (progn
          ;; Create a real stale AF_UNIX socket file (bind + listen + close).
          (should (zerop (call-process
                          "python3" nil nil nil "-c"
                          "import socket, sys; s = socket.socket(socket.AF_UNIX); s.bind(sys.argv[1]); s.listen(1); s.close()"
                          app-sock)))
          (should (file-exists-p app-sock))
          (herdr-hc-tests-with-socket core-sock
              (lambda (client line)
                (let* ((req (json-parse-string line :false-object nil :null-object nil))
                       (id (gethash "id" req))
                       (method (gethash "method" req)))
                  (push method core-calls)
                  (process-send-string
                   client
                   (concat
                    (json-serialize
                     (list :jsonrpc "2.0" :id id
                           :result (list :address "t100")))
                    "\n"))))
            (let ((herdr-hc-socket core-sock)
                  (herdr-hc-app-socket app-sock))
              (should (equal (herdr-hc-workspace-create "/tmp" "wh") "t100"))
              (should (equal core-calls '("terminal.run"))))))
      (delete-directory dir t))))

;;; _
(provide 'herdr-hc-tests)
;; Local Variables:
;; indent-tabs-mode: nil
;; End:
;;; herdr-hc-tests.el ends here
