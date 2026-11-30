;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Florian Marrero Liestmann <f.m.liestmann@fx-ttr.de>

(in-package #:nucleotide)

(defstruct (ipc (:constructor make-ipc (path listener)))
  path
  listener
  (clients '())
  (last-events (make-hash-table :test #'equal)))

(defstruct (ipc-client (:constructor make-ipc-client (socket)))
  "A client is closed once its SOCKET is NIL."
  socket
  handler
  (input (make-array 0 :element-type '(unsigned-byte 8)) :type octets)
  subscription)

(defconstant +ipc-max-request+ 65536)

(defconstant +ipc-max-clients+ 32)

(defparameter *ipc-ok* "{\"Ok\":\"Handled\"}")

(defun ipc-socket-path ()
  (let ((dir (or (uiop:getenv "XDG_RUNTIME_DIR")
                 (environment-error "XDG_RUNTIME_DIR is not set"))))
    (check-file-permissions dir #o077)
    (format nil "~A/nucleotide.~A.~D.sock"
            dir (file-namestring (or (uiop:getenv "WAYLAND_DISPLAY") "wayland-0"))
            (sb-posix:getpid))))

(defun shown-workspace (wm win)
  "The workspace WIN appears on: the active one while it is highlighted."
  (if (highlighted-p wm win)
      (wm-active-workspace wm)
      (window-workspace win)))

(defun workspace-json (wm output ws index)
  (let* ((focus (if (eq ws (wm-active-workspace wm))
                    (wm-focus wm)
                    (workspace-focus ws)))
         (active (and focus (eq ws (shown-workspace wm focus)) focus)))
    `(:object ("id" . ,(workspace-id ws))
              ("idx" . ,index)
              ("name" . :null)
              ("output" . ,(output-name output))
              ("is_active" . ,(json:bool (eq ws (output-workspace output))))
              ("is_focused" . ,(json:bool (eq ws (wm-active-workspace wm))))
              ("is_urgent" . :false)
              ("active_window_id" . ,(if active (window-id active) :null)))))

(defun workspaces-json (wm)
  "Only the workspaces that have windows or are shown."
  (loop :for output :in (wm-outputs wm)
        :when (output-name output)
        :append (loop :for ws :in (output-workspaces output)
                      :for index :from 1
                      :when (or (workspace-windows ws) (eq ws (output-workspace output)))
                      :collect (workspace-json wm output ws index))))

(defun timestamp-json (time)
  (if time
      (multiple-value-bind (secs rest) (floor time internal-time-units-per-second)
        `(:object ("secs" . ,secs)
                  ("nanos" . ,(* rest (floor 1000000000 internal-time-units-per-second)))))
      :null))

(defun window-json (wm win focused)
  `(:object ("id" . ,(window-id win))
            ("title" . ,(or (window-title win) :null))
            ("app_id" . ,(or (window-app-id win) :null))
            ("identifier" . ,(or (window-identifier win) :null))
            ("workspace_id" . ,(workspace-id (shown-workspace wm win)))
            ("is_focused" . ,(json:bool (eq win focused)))
            ("focus_timestamp" . ,(timestamp-json (window-focused-at win)))))

(defun windows-json (wm)
  (let ((focused (wm-focus wm)))
    (loop :for win :in (output-windows wm)
          :collect (window-json wm win focused))))

(defun window-events (wm)
  "The overview first, so that opening it resends the windows. Workspaces before
windows: waybar's niri/window module redraws only on window events and then
shows the window that its workspace's active_window_id names."
  (list (json:encode `(:object ("OverviewOpenedOrClosed"
                                :object ("is_open" . ,(json:bool (wm-overview wm))))))
        (json:encode `(:object ("WorkspacesChanged"
                                :object ("workspaces" . ,(workspaces-json wm)))))
        (json:encode `(:object ("WindowsChanged" :object ("windows" . ,(windows-json wm)))))))

(defun key-entry-description (entry)
  (let ((label (key-entry-label entry)))
    (if (functionp label)
        (or (call-reporting-failure
             entry (lambda ()
                     (let ((description (funcall label)))
                       (check-type description string)
                       description))
             nil "which-key description")
            "")
        label)))

(defun which-key-bindings (entries)
  (loop :for entry :in entries
        :collect `(:object ("key" . ,(key-entry-key entry))
                           ,(if (key-entry-prefix-p entry)
                                '("prefix" . :true)
                                `("description" . ,(key-entry-description entry))))))

(defun which-key-events (wm)
  "The pending chord, or else the modifiers which-key shows."
  (let ((submap (wm-active-submap wm))
        (modifiers (which-key-shown (wm-which-key wm))))
    (multiple-value-bind (keys entries)
        (cond (submap (values (submap-keys submap) (submap-entries submap)))
              (modifiers (values (format nil "~{~A~^+~}" (modifier-display-names modifiers))
                                 (alist-get modifiers (wm-modifier-entries wm))))
              (t (values nil '())))
      (list (json:encode `(:object ("WhichKeyChanged"
                                    :object ("keys" . ,(or keys :null))
                                    ,@(when keys
                                        `(("bindings" . ,(which-key-bindings entries)))))))))))

(defparameter *ipc-streams*
  '(("EventStream" . window-events)
    ("WhichKeyStream" . which-key-events)))

(defun ipc-error (message)
  (json:encode `(:object ("Err" . ,message))))

(defmacro without-socket-errors (&body body)
  `(handler-case (progn ,@body)
     (sb-bsd-sockets:socket-error () nil)))

(defun close-client (client)
  (when (ipc-client-socket client)
    (sb-sys:remove-fd-handler (ipc-client-handler client))
    (without-socket-errors (sb-bsd-sockets:socket-close (ipc-client-socket client)))
    (setf (ipc-client-socket client) nil)))

(defun ipc-send (client line)
  "Send LINE, or close CLIENT if it does not take it at once."
  (let ((octets (sb-ext:string-to-octets (format nil "~A~%" line) :external-format :utf-8))
        (socket (ipc-client-socket client)))
    (when (and socket
               (not (eql (length octets)
                         (without-socket-errors
                             (sb-bsd-sockets:socket-send socket octets (length octets)
                                                         :nosignal t :dontwait t)))))
      (close-client client))))

(defun referenced-workspace (wm reference)
  (let ((id (json:lookup reference "Id"))
        (index (json:lookup reference "Index")))
    (cond (id (find id (mappend #'output-workspaces (wm-outputs wm)) :key #'workspace-id))
          ((typep index '(integer 1)) (nth-workspace wm (1- index)))
          (t nil))))

(defun focus-workspace-action (wm arguments)
  (let ((ws (referenced-workspace wm (json:lookup arguments "reference"))))
    (cond (ws (end-highlight wm)
              (switch-to-workspace wm ws)
              *ipc-ok*)
          (t (ipc-error "no such workspace")))))

(defun focus-window-action (wm arguments)
  (let ((win (find (json:lookup arguments "id") (output-windows wm) :key #'window-id)))
    (cond (win (jump-to-window wm win)
               *ipc-ok*)
          (t (ipc-error "no such window")))))

(defun toggle-overview-action (wm arguments)
  (declare (ignore arguments))
  (toggle-overview wm)
  *ipc-ok*)

(defun close-overview-action (wm arguments)
  (declare (ignore arguments))
  (close-overview wm)
  *ipc-ok*)

(defparameter *ipc-actions*
  '(("FocusWorkspace" . focus-workspace-action)
    ("FocusWindow" . focus-window-action)
    ("ToggleOverview" . toggle-overview-action)
    ("CloseOverview" . close-overview-action)))

(defun action-reply (wm action)
  (let* ((entry (and (consp action) (eq (first action) :object) (second action)))
         (handler (cdr (assoc (car entry) *ipc-actions* :test #'equal))))
    (if handler
        (funcall handler wm (cdr entry))
        (ipc-error "unsupported request"))))

(defun handle-ipc-request (wm client request)
  "Act on REQUEST and return the reply lines. The requests of *IPC-STREAMS*
subscribe CLIENT."
  (let ((stream (assoc request *ipc-streams* :test #'equal)))
    (if stream
        (destructuring-bind (name . function) stream
          (setf (ipc-client-subscription client) name)
          (cons *ipc-ok* (funcall function wm)))
        (list (action-reply wm (json:lookup request "Action"))))))

(defun ipc-handle-line (wm client octets)
  (multiple-value-bind (request valid)
      (handler-case (values (json:parse (sb-ext:octets-to-string
                                         octets :external-format '(:utf-8 :replacement #\?)))
                            t)
        (json:json-error () nil))
    (dolist (reply (if valid
                       (handle-ipc-request wm client request)
                       (list (ipc-error "invalid request"))))
      (ipc-send client reply))))

(defun ipc-read (wm client)
  (let* ((buffer (make-array 4096 :element-type '(unsigned-byte 8)))
         (length (nth-value 1 (without-socket-errors
                                  (sb-bsd-sockets:socket-receive (ipc-client-socket client)
                                                                 buffer nil)))))
    (if (member length '(nil 0))
        (close-client client)
        (let ((input (concatenate 'octets (ipc-client-input client) (subseq buffer 0 length))))
          (loop :for newline = (position 10 input)
                :while (and newline (ipc-client-socket client))
                :do (ipc-handle-line wm client (subseq input 0 newline))
                (setf input (subseq input (1+ newline))))
          (if (> (length input) +ipc-max-request+)
              (close-client client)
              (setf (ipc-client-input client) input))))))

(defun watch-fd (fd function)
  "Call FUNCTION when FD is readable. Only the thread that adds the handler
runs it: fd handlers are thread-local in SBCL."
  (sb-sys:add-fd-handler fd :input (lambda (fd)
                                     (declare (ignore fd))
                                     (call-reporting-errors function))))

(defun ipc-accept (wm ipc)
  (let ((socket (sb-bsd-sockets:socket-accept (ipc-listener ipc))))
    (setf (ipc-clients ipc) (remove-if-not #'ipc-client-socket (ipc-clients ipc)))
    (cond ((null socket))
          ((>= (length (ipc-clients ipc)) +ipc-max-clients+)
           (sb-bsd-sockets:socket-close socket))
          (t (let ((client (make-ipc-client socket)))
               (setf (ipc-client-handler client)
                     (watch-fd (sb-bsd-sockets:socket-file-descriptor socket)
                               (lambda () (ipc-read wm client))))
               (push client (ipc-clients ipc)))))))

(defun ipc-listen (wm ipc)
  (watch-fd (sb-bsd-sockets:socket-file-descriptor (ipc-listener ipc))
            (lambda () (ipc-accept wm ipc))))

(defun open-ipc (path)
  "An IPC listening on PATH, only for its owner. Clients queue up until
IPC-LISTEN."
  (let ((listener (make-instance 'sb-bsd-sockets:local-socket :type :stream))
        (umask (sb-posix:umask #o177)))
    (unwind-protect
         (progn (when (probe-file path)
                  (delete-file path))
                (sb-bsd-sockets:socket-bind listener path))
      (sb-posix:umask umask))
    (sb-bsd-sockets:socket-listen listener 8)
    (make-ipc path listener)))

(defun close-ipc (ipc)
  (mapc #'close-client (ipc-clients ipc))
  (without-socket-errors (sb-bsd-sockets:socket-close (ipc-listener ipc)))
  (handler-case (delete-file (ipc-path ipc))
    (file-error () nil)))

(defun start-ipc (wm)
  (let ((ipc (open-ipc (ipc-socket-path))))
    (setf (wm-ipc wm) ipc)
    (sb-posix:setenv "NIRI_SOCKET" (ipc-path ipc) 1)
    (event-loop-post (wm-loop wm) (lambda () (ipc-listen wm ipc)))))

(defun stop-ipc (wm)
  (when (wm-ipc wm)
    (close-ipc (wm-ipc wm))
    (setf (wm-ipc wm) nil)))

(defun changed-events (events last-events)
  "EVENTS from the first one that differs from LAST-EVENTS."
  (loop :for tail :on events
        :for last = last-events :then (rest last)
        :unless (equal (first tail) (first last))
        :return tail))

(defun ipc-update (wm)
  "Send subscribers every event from the first one that changed."
  (let ((ipc (wm-ipc wm)))
    (when ipc
      (setf (ipc-clients ipc) (remove-if-not #'ipc-client-socket (ipc-clients ipc)))
      (loop :for (name . function) :in *ipc-streams*
            :for events = (funcall function wm)
            :for changed = (changed-events events (gethash name (ipc-last-events ipc)))
            :do (setf (gethash name (ipc-last-events ipc)) events)
            (dolist (client (ipc-clients ipc))
              (when (equal name (ipc-client-subscription client))
                (dolist (event changed)
                  (ipc-send client event))))))))
