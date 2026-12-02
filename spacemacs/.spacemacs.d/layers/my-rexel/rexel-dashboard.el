;;; rexel-dashboard.el --- Dashboard of Rex blocks and their program status  -*- lexical-binding: t; -*-

;; Author: Sebastian Hahn
;; Keywords: processes, terminals
;; Package-Requires: ((rexel "0"))

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; A dashboard of every block on the local Rex server, showing the program
;; status that programs report with OSC 7501.  pi reports its state as
;; working (thinking), idle (ready), blocked (waiting for you), done or
;; error; plain shells report nothing and can be hidden.
;;
;; M-x rexel-dashboard, SPC o R, or C-c C-r D where the major mode leaves
;; C-c C-r free, opens the dashboard in a side window on the left.  RET
;; jumps to the block, attaching its session and popping to its ghostel
;; buffer.  The dashboard refreshes every `rexel-dashboard-interval'
;; seconds while it is displayed.

;;; Code:

(require 'json)
(require 'time-date)

(defvar rexel-prefix-map)
(declare-function rexel--hosts "rexel")
(declare-function rexel--connect "rexel")
(declare-function rexel--with-session "rexel")
(declare-function rexel--pop-to-block "rexel")
(declare-function ghostel-ensure-module "ghostel-module-install")

(defgroup rexel-dashboard nil
  "Dashboard of Rex blocks and their program status."
  :group 'rexel)

(defcustom rexel-dashboard-buffer-name "*rexel-dashboard*"
  "Name of the dashboard buffer."
  :type 'string)

(defcustom rexel-dashboard-interval 5
  "Seconds between refreshes of a displayed dashboard."
  :type 'natnum)

(defcustom rexel-dashboard-pi-only t
  "Show only blocks whose program reports a status.
Blocks without a status, such as plain shells, are hidden when set."
  :type 'boolean)

(defcustom rexel-dashboard-display-action
  '(display-buffer-in-side-window
    (side . left) (slot . 0) (window-width . 0.28) (dedicated . t))
  "Display-buffer action used to show the dashboard."
  :type 'sexp)

(defface rexel-dashboard-working
  '((t :inherit font-lock-builtin-face))
  "Face for blocks that are working.")

(defface rexel-dashboard-idle
  '((t :inherit success))
  "Face for blocks that are idle.")

(defface rexel-dashboard-attention
  '((t :inherit error))
  "Face for blocks that are blocked or failed.")

(defface rexel-dashboard-done
  '((t :inherit font-lock-comment-face))
  "Face for blocks that are done.")

(defface rexel-dashboard-none
  '((t :inherit shadow))
  "Face for blocks without status, and secondary text.")

(defvar rexel-dashboard--data nil
  "Blocks to show, as alists parsed from the collector.")

(defvar rexel-dashboard--refresh-time nil
  "Time of the last refresh.")

(defvar rexel-dashboard--process nil
  "The collector process of the last refresh.")

(defvar rexel-dashboard--timer nil
  "Timer of the next `rexel-dashboard--tick', or nil.")

(defvar rexel-dashboard--error nil
  "Why the last refresh failed, or nil.")

(defconst rexel-dashboard--lua "
local function call(method, args)
  local result, err = rex.call(method, args)
  return result or {}, err
end
local list, err = call('session.list')
if err then error(err) end
local out = {}
for _, s in ipairs(list.sessions or {}) do
  local sid = s.session_id
  call('session.attach', { session_id = sid })
  for _, b in ipairs(call('session.list_blocks', { session_id = sid }).blocks or {}) do
    local function get(method)
      return call('block.method', { session_id = sid, block_id = b.block_id, method = method })
    end
    out[#out + 1] = { session = sid, label = s.label, block = b.block_id,
                      title = get('title').title, records = get('program_status').records }
  end
end
return { blocks = out }
"
  "Lua script for `rex do' that returns every block of every session.
Each has its title and program status records.")

(defconst rexel-dashboard--command "
if systemctl --user is-active --quiet rex.socket 2>/dev/null &&
   ! systemctl --user is-active --quiet rex.service 2>/dev/null; then
  echo 'server not running'; exit 1
fi
exec rex do --json --autostart=false -e \"$1\""
  "Shell command that runs the Lua script $1 without starting a Rex server.
Connecting to the systemd socket of a stopped server would start it.")


;;; Data

(defun rexel-dashboard--priority (state)
  "Return the sort priority of STATE; smaller comes first."
  (pcase state
    ("blocked" 0)
    ("error" 1)
    ("working" 2)
    ("idle" 3)
    ("done" 4)
    (_ 5)))

(defun rexel-dashboard--sort-and-filter (records)
  "Order RECORDS by state, session label and title, applying the filter."
  (let ((records (if rexel-dashboard-pi-only
                    (seq-filter (lambda (r) (alist-get 'state r)) records)
                  records)))
    (seq-sort-by
     (lambda (r) (list (rexel-dashboard--priority (alist-get 'state r))
                        (or (alist-get 'label r) "")
                        (or (alist-get 'title r) "")))
     (lambda (a b)
       (cond ((not (= (car a) (car b))) (< (car a) (car b)))
             ((not (string= (cadr a) (cadr b))) (string< (cadr a) (cadr b)))
             (t (string< (caddr a) (caddr b)))))
     records)))

(defun rexel-dashboard--parse (output)
  "Make the parsed collector OUTPUT this dashboard's data, unsorted.
Of a block's status records the most urgent one is shown."
  (let ((json-object-type 'alist)
        (json-array-type 'list)
        (json-false nil)
        (json-null nil))
    (setq rexel-dashboard--data
          (mapcar (lambda (block)
                    (append block
                            (car (seq-sort-by
                                  (lambda (r) (rexel-dashboard--priority
                                               (alist-get 'state r)))
                                  #'< (alist-get 'records block)))))
                  (alist-get 'blocks (json-read-from-string output)))
          rexel-dashboard--refresh-time (current-time))))

(defconst rexel-dashboard--collect-timeout 30
  "Seconds after which a still-running collector is considered stuck.")

(defun rexel-dashboard--collect (callback)
  "Run the collector and call CALLBACK with its output and exit status.
A collector still running, and not stuck past
`rexel-dashboard--collect-timeout', makes the call a no-op: the
refresh in flight reports when it finishes."
  (let ((old rexel-dashboard--process))
    (when (cond
           ((not (process-live-p old)) t)
           ((not (time-less-p
                  (time-since (process-get old 'rexel-dashboard-start))
                  rexel-dashboard--collect-timeout))
            (process-put old 'rexel-dashboard-stale t)
            (kill-process old))
           (t nil))
      (let ((buffer (generate-new-buffer " *rexel-dashboard-collect*"))
            (process-connection-type nil)
            ;; A timer runs in any buffer, whose directory may be gone.
            (default-directory (expand-file-name "~/")))
        (setf rexel-dashboard--process
              (start-process "rexel-dashboard-collect" buffer
                             "sh" "-c" rexel-dashboard--command
                             "sh" rexel-dashboard--lua))
        (set-process-query-on-exit-flag rexel-dashboard--process nil)
        (process-put rexel-dashboard--process 'rexel-dashboard-start (current-time))
        (setf (process-sentinel rexel-dashboard--process)
              (lambda (proc _event)
                (when (memq (process-status proc) '(exit signal))
                  (let ((output (when (buffer-live-p (process-buffer proc))
                                  (with-current-buffer (process-buffer proc)
                                    (buffer-string))))
                        (errorp (not (zerop (process-exit-status proc)))))
                    (when (buffer-live-p (process-buffer proc))
                      (kill-buffer (process-buffer proc)))
                    (unless (process-get proc 'rexel-dashboard-stale)
                      (funcall callback output errorp))))))))))


;;; Display

(defun rexel-dashboard--state-cell (record)
  "Return RECORD's state as a propertized column."
  (let ((state (alist-get 'state record))
        text face)
    (pcase state
      ("blocked" (setq text "blocked" face 'rexel-dashboard-attention))
      ("working" (setq text "working" face 'rexel-dashboard-working))
      ("idle" (setq text "idle" face 'rexel-dashboard-idle))
      ("done" (setq text "done" face 'rexel-dashboard-done))
      ("error" (setq text "error" face 'rexel-dashboard-attention))
      (_ (setq text "-" face 'rexel-dashboard-none)))
    (propertize text 'face face)))

(defun rexel-dashboard--info-cell (record)
  "Return what RECORD is blocked on, and its message or progress, dimmed."
  (let* ((progress (alist-get 'progress record))
         (text (string-join
                (delq nil (list (alist-get 'kind record)
                                (or (alist-get 'msg record)
                                    (and progress (format "%s%%" progress)))))
                ": "))
         (text (if (> (length text) 48)
                   (concat (substring text 0 45) "...")
                 text)))
    (propertize text 'face 'rexel-dashboard-none)))

(defun rexel-dashboard--entries ()
  "Return the blocks of the last refresh as `tabulated-list-entries'."
  (mapcar (lambda (record)
            (list (propertize (alist-get 'block record)
                              'rexel-dashboard-session (alist-get 'session record)
                              'rexel-dashboard-block (alist-get 'block record))
                  (vector (rexel-dashboard--state-cell record)
                          (propertize (or (alist-get 'label record) "")
                                      'face 'rexel-dashboard-none)
                          (or (alist-get 'title record) "")
                          (rexel-dashboard--info-cell record))))
          (rexel-dashboard--sort-and-filter rexel-dashboard--data)))

(defun rexel-dashboard--set-header ()
  "Say in the header line when the dashboard was refreshed."
  (setq header-line-format
        (concat
         "Rex"
         (if rexel-dashboard--refresh-time
             (format-time-string " %H:%M:%S" rexel-dashboard--refresh-time)
           "")
         (if rexel-dashboard--error
             (propertize (concat " " (string-replace "%" "%%" rexel-dashboard--error))
                         'face 'rexel-dashboard-attention)
           "")
         (if rexel-dashboard-pi-only " [status only]" "")
         "  RET open, g, p filter, q")))

(define-derived-mode rexel-dashboard-mode tabulated-list-mode "Rex-Dashboard"
  "Major mode of the Rex block dashboard."
  ;; The last column is never cut.  Its width of 0 keeps long titles from
  ;; spilling into it.
  (setq tabulated-list-format
        [("State" 7 nil) ("Session" 11 nil) ("Title" 12 nil) ("Info" 0 nil)]
        tabulated-list-sort-key nil
        tabulated-list-entries #'rexel-dashboard--entries)
  ;; The header line shows the refresh time and keys, so the column titles
  ;; go in the buffer.
  (setq-local tabulated-list-use-header-line nil)
  (tabulated-list-init-header)
  (rexel-dashboard--set-header))

(defun rexel-dashboard--print ()
  "Redraw the current dashboard buffer, staying on the same block.
Redrawing in an unselected window would lose that window's point."
  (with-selected-window (or (get-buffer-window nil t) (selected-window))
    (with-current-buffer rexel-dashboard-buffer-name
      (tabulated-list-print t)
      ;; Skip the column titles.
      (when (and (bobp) (not (tabulated-list-get-id)))
        (forward-line 1)))))

(defun rexel-dashboard-refresh ()
  "Refresh the dashboard buffer."
  (interactive)
  (let ((buffer (get-buffer rexel-dashboard-buffer-name)))
    (when (buffer-live-p buffer)
      (rexel-dashboard--collect
       (lambda (output errorp)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (setq rexel-dashboard--error
                   (if errorp
                       (car (split-string (or output "") "\n" t))
                     (condition-case err
                         (progn (rexel-dashboard--parse output) nil)
                       (error (error-message-string err)))))
             ;; Old states would mislead.
             (when (or errorp rexel-dashboard--error)
               (setq rexel-dashboard--data nil))
             (rexel-dashboard--set-header)
             (rexel-dashboard--print))))))))

(defun rexel-dashboard--tick ()
  "Refresh the dashboard while its buffer and a window showing it exist."
  ;; A buffer killed and reopened leaves the old timer pending.
  (when rexel-dashboard--timer
    (cancel-timer rexel-dashboard--timer)
    (setq rexel-dashboard--timer nil))
  (let ((buffer (get-buffer rexel-dashboard-buffer-name)))
    (when (buffer-live-p buffer)
      ;; First, so that a failing refresh does not end the chain.
      (setq rexel-dashboard--timer
            (run-at-time rexel-dashboard-interval nil #'rexel-dashboard--tick))
      (when (get-buffer-window buffer 'visible)
        (rexel-dashboard-refresh)))))


;;; Commands

;;;###autoload
(defun rexel-dashboard ()
  "Show the Rex dashboard in a window on the left.
It lists every block of the local Rex server with the program status
its program reported, and refreshes while it is displayed."
  (interactive)
  (let* ((existing (get-buffer rexel-dashboard-buffer-name))
         (buffer (get-buffer-create rexel-dashboard-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'rexel-dashboard-mode)
        (rexel-dashboard-mode)))
    (select-window (display-buffer buffer rexel-dashboard-display-action))
    (rexel-dashboard-refresh)
    ;; One tick chain per buffer; it ends when the buffer is killed.
    (unless existing
      (rexel-dashboard--tick))))

(defun rexel-dashboard-jump ()
  "Open the block at point, attaching its session as needed."
  (interactive)
  (let ((id (tabulated-list-get-id)))
    (when (and id (get-text-property 0 'rexel-dashboard-block id))
      (rexel-dashboard--open-block
       (get-text-property 0 'rexel-dashboard-session id)
       (get-text-property 0 'rexel-dashboard-block id)))))

(defun rexel-dashboard--open-block (session-id block-id)
  "Attach Rexel to SESSION-ID on the local server and pop to BLOCK-ID."
  (require 'rexel)
  (require 'ghostel)
  (ghostel-ensure-module)
  ;; This machine's server has label nil and is listed only when it is up.
  (let ((host (assq nil (rexel--hosts))))
    (if (not host)
        (user-error "The local Rex server is not running")
      (rexel--connect
       host
       (lambda (conn)
         (rexel--with-session
          conn session-id
          (lambda (_view)
            (unless (rexel--pop-to-block conn block-id)
              (message "rexel-dashboard: the Rex block is gone")))))))))

(defun rexel-dashboard-toggle-filter ()
  "Toggle `rexel-dashboard-pi-only' and re-display the list."
  (interactive)
  (setq rexel-dashboard-pi-only (not rexel-dashboard-pi-only))
  (rexel-dashboard--set-header)
  (rexel-dashboard--print))

(define-key rexel-dashboard-mode-map (kbd "RET") #'rexel-dashboard-jump)
(define-key rexel-dashboard-mode-map (kbd "g") #'rexel-dashboard-refresh)
(define-key rexel-dashboard-mode-map (kbd "p") #'rexel-dashboard-toggle-filter)
(define-key rexel-dashboard-mode-map (kbd "q") #'quit-window)

(with-eval-after-load 'rexel
  ;; "C-D" would name C-d, which is `rexel-detach'.
  (define-key rexel-prefix-map (kbd "D") #'rexel-dashboard)
  (define-key rexel-prefix-map (kbd "C-S-d") #'rexel-dashboard))

(provide 'rexel-dashboard)

;;; rexel-dashboard.el ends here
