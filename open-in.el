;;; open-in.el --- Open targets in splits, tabs, frames, or custom placements -*- lexical-binding: t; -*-

;; Author: inrosk <35920940+inrosk@users.noreply.github.com>
;; Maintainer: inrosk <35920940+inrosk@users.noreply.github.com>
;; URL: https://github.com/inrosk/open-in.el
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: convenience, frames, tools
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Create a destination window, split, tab, frame, or custom placement and
;; run a zero-argument VISIT function inside it:
;;
;;   (open-in 'right (lambda () (find-file path)))
;;   (open-in 'below (lambda () (switch-to-buffer buf)) :policy 'ace)
;;   (open-in 'tab #'org-tree-to-indirect-buffer)
;;
;; Key behaviors:
;; - Side windows (such as treemacs or dirvish-side) and atomic windows
;;   are skipped automatically when picking a window to split or target.
;; - Window-selection prompts (such as `ace-window') run before any split
;;   or destination is created, so cancelling leaves the layout untouched.
;; - If VISIT signals an error or quit, the newly created split, tab, or
;;   frame is cleaned up automatically.
;; - Placements (`open-in-placements') and window policies
;;   (`open-in-window-policies') are extensible, making it easy to plug in
;;   workspace managers (tabspaces, persp-mode, perspective, Doom
;;   workspaces, etc.) or alternative window pickers.
;;
;; For Embark integration (binding placement actions across Embark target
;; keymaps), see `open-in-embark.el'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defvar aw-ignore-current)
(defvar aw-dispatch-always)
(declare-function aw-select "ext:ace-window")
(declare-function aw-window-list "ext:ace-window")
(declare-function tab-bar-close-tab "tab-bar")
(declare-function tab-bar-new-tab "tab-bar")
(declare-function tab-bar-tabs "tab-bar")

;;;; Customization

(defgroup open-in nil
  "Open targets in splits, tabs, frames, or custom placements."
  :group 'convenience
  :prefix "open-in-")

(defcustom open-in-default-policy 'selected
  "Default window policy used by `open-in' for placements that need a target.

Built-in policies (see `open-in-window-policies'):
- `selected': use the origin window (if provided and splittable) or the
  selected window.  If that window is not splittable (for example a side
  or atomic window), fall back to the most recently used splittable
  window.
- `ace': prompt with `ace-window' to choose a splittable window.  When
  fewer than two splittable windows exist, use the available window
  without prompting.

May also be any custom policy symbol registered in
`open-in-window-policies', or a function called with
\\=(ORIGIN-WINDOW PROMPT) returning a live window."
  :type '(choice (const :tag "Selected (or MRU splittable) window" selected)
                 (const :tag "Choose window with ace-window" ace)
                 (symbol :tag "Custom policy name")
                 (function :tag "Custom selector function")))

(defcustom open-in-splittable-window-predicate #'open-in-splittable-window-p
  "Predicate called with a window to test whether `open-in' may target it.
Used both to find a fallback window under the `selected' policy and to
filter candidates offered by the `ace' policy."
  :type 'function)

(defcustom open-in-balance-windows t
  "Whether to rebalance windows after split placements succeed.
When t, call `balance-windows'.  When a function, call it with no
arguments (for example `balance-windows-area').  When nil, leave window
sizes unchanged."
  :type '(choice (const :tag "Balance windows" t)
                 (const :tag "Do not balance" nil)
                 (function :tag "Custom balancing function")))

(defcustom open-in-window-policies
  '((selected . open-in-select-current-window)
    (ace      . open-in-select-window-ace))
  "Alist mapping policy names to window-selector functions.
Each function is called as (FN ORIGIN-WINDOW PROMPT) and must return a
live window (or signal an error)."
  :type '(alist :key-type symbol :value-type function))

(defcustom open-in-placements
  `((right  :create ,(lambda (win) (split-window win nil 'right))
            :needs-target t
            :cleanup open-in--cleanup-window
            :balance t
            :prompt "Split right of")
    (below  :create ,(lambda (win) (split-window win nil 'below))
            :needs-target t
            :cleanup open-in--cleanup-window
            :balance t
            :prompt "Split below")
    (left   :create ,(lambda (win) (split-window win nil 'left))
            :needs-target t
            :cleanup open-in--cleanup-window
            :balance t
            :prompt "Split left of")
    (above  :create ,(lambda (win) (split-window win nil 'above))
            :needs-target t
            :cleanup open-in--cleanup-window
            :balance t
            :prompt "Split above")
    (window :create ,#'identity
            :needs-target t
            :prompt "Open in window")
    (tab    :create open-in--create-tab
            :cleanup open-in--cleanup-tab
            :defer-in-embark t)
    (frame  :create open-in--create-frame
            :cleanup open-in--cleanup-frame
            :defer-in-embark t))
  "Alist mapping placement names to specification plists.

Each entry has the form (NAME . PLIST), where PLIST supports:
  :create           (required) Function called with TARGET-WINDOW (or nil
                    when :needs-target is nil) that creates/selects the
                    destination and returns its live window.
  :needs-target     When non-nil, resolve a target window via the active
                    window policy before calling :create.
  :cleanup          Optional function called with the destination window
                    if VISIT signals an error or quit.
  :balance          When non-nil, honor `open-in-balance-windows' after
                    VISIT succeeds.
  :prompt           Prompt string passed to interactive window policies
                    such as `ace'.
  :defer-in-embark  When non-nil, `open-in-embark' defers creation via
                    `run-at-time' so Embark's popup UI is not cloned into
                    the new destination (used by `tab' and `frame')."
  :type '(alist :key-type symbol
                :value-type (plist :options
                                   ((:create function)
                                    (:needs-target boolean)
                                    (:cleanup function)
                                    (:balance boolean)
                                    (:prompt string)
                                    (:defer-in-embark boolean)))))

;;;; Window helpers and policies

(defun open-in-splittable-window-p (window)
  "Return non-nil if WINDOW can be split or targeted by `open-in'.
Excludes minibuffer windows, side windows (such as treemacs or
dirvish-side), and atomic windows."
  (and (window-live-p window)
       (not (window-minibuffer-p window))
       (not (window-parameter window 'window-side))
       (not (window-atom-root window))))

(defun open-in-splittable-windows (&optional frame)
  "Return live windows on FRAME accepted by `open-in-splittable-window-predicate'."
  (seq-filter open-in-splittable-window-predicate
              (window-list frame 'no-minibuf)))

(defun open-in-mru-window (&optional frame)
  "Return the most recently used splittable window on FRAME.
Signals a `user-error' if no splittable window exists."
  (or (car (sort (copy-sequence (open-in-splittable-windows frame))
                 (lambda (a b) (> (window-use-time a) (window-use-time b)))))
      (user-error "No splittable window available")))

(defun open-in-select-current-window (&optional origin-window _prompt)
  "Window policy: pick ORIGIN-WINDOW or the selected window.
If that window does not satisfy `open-in-splittable-window-predicate',
fall back to `open-in-mru-window'."
  (let ((win (or (and (window-live-p origin-window) origin-window)
                 (selected-window))))
    (if (funcall open-in-splittable-window-predicate win)
        win
      (open-in-mru-window))))

;;;###autoload
(defun open-in-select-window-ace (&optional _origin-window prompt)
  "Window policy: pick a splittable window using `ace-window'.
PROMPT is shown by `aw-select'.  When fewer than two eligible windows
exist, return the available window without prompting."
  (if (not (require 'ace-window nil t))
      (let ((wins (open-in-splittable-windows)))
        (cond
         ((null wins)
          (user-error "No splittable window available"))
         ((null (cdr wins))
          (car wins))
         (t
          (user-error "Policy `ace' requires the `ace-window' package"))))
    (let* ((aw-ignore-current nil)
           (aw-dispatch-always t)
           (wins (seq-filter open-in-splittable-window-predicate
                             (aw-window-list))))
      (cond
       ((null wins)
        (open-in-mru-window))
       ((null (cdr wins))
        (car wins))
       (t
        (cl-letf (((symbol-function 'aw-window-list) (lambda () wins)))
          (let ((win (aw-select (or prompt "Select window"))))
            (unless (window-live-p win)
              (user-error "No window selected"))
            win)))))))

(defun open-in--resolve-target (policy origin-window prompt)
  "Resolve the target window for POLICY, ORIGIN-WINDOW, and PROMPT."
  (let ((selector (cond
                   ((functionp policy) policy)
                   ((alist-get policy open-in-window-policies))
                   (t (error "Unknown open-in window policy `%S'" policy)))))
    (funcall selector origin-window prompt)))

;;;; Built-in placement creators and cleanup helpers

(defun open-in--cleanup-window (dest)
  "Delete split window DEST if it is still live and not the sole window."
  (when (and (window-live-p dest)
             (cdr (window-list (window-frame dest) 'no-minibuf)))
    (delete-window dest)))

(defun open-in--create-tab (_target)
  "Create a new `tab-bar' tab and return a usable window in it."
  (require 'tab-bar)
  (tab-bar-new-tab)
  (open-in-select-current-window))

(defun open-in--cleanup-tab (dest)
  "Close the newly created tab containing DEST if other tabs exist."
  (when (and (window-live-p dest)
             (fboundp 'tab-bar-tabs))
    (let ((frame (window-frame dest)))
      (when (frame-live-p frame)
        (with-selected-frame frame
          (when (and (cdr (tab-bar-tabs frame))
                     (memq dest (window-list frame 'no-minibuf)))
            (tab-bar-close-tab)))))))

(defun open-in--create-frame (_target)
  "Create a new frame, focus it, and return its selected window."
  (let ((frame (make-frame)))
    (select-frame frame)
    (when (display-graphic-p frame)
      (select-frame-set-input-focus frame))
    (frame-selected-window frame)))

(defun open-in--cleanup-frame (dest)
  "Delete the frame of DEST if it is still live and not the only frame."
  (when (window-live-p dest)
    (let ((frame (window-frame dest)))
      (when (and (frame-live-p frame) (cdr (frame-list)))
        (delete-frame frame)))))

;;;; Placement registry and return-window tracking

(defun open-in-placement-p (name)
  "Return non-nil if placement NAME is registered in `open-in-placements'."
  (and (assq name open-in-placements) t))

;;;###autoload
(defun open-in-register-placement (name &rest spec)
  "Register or replace placement NAME in `open-in-placements' with SPEC.
SPEC is a plist as documented in `open-in-placements'."
  (declare (indent 1))
  (unless (plist-get spec :create)
    (error "Placement `%S' requires a :create function" name))
  (setq open-in-placements (copy-alist open-in-placements))
  (setf (alist-get name open-in-placements) spec))

(defun open-in-return-window (&optional window)
  "Return the recorded return window parameter for WINDOW.
WINDOW defaults to the selected window.  Returns nil if none was
recorded or if the recorded window is no longer live."
  (let ((win (window-parameter (or window (selected-window))
                               'open-in-return-window)))
    (when (window-live-p win)
      win)))

(defun open-in--maybe-balance ()
  "Rebalance windows according to `open-in-balance-windows'."
  (cond
   ((functionp open-in-balance-windows)
    (funcall open-in-balance-windows))
   (open-in-balance-windows
    (balance-windows))))

(defun open-in--focus-window (window)
  "Select WINDOW and focus its frame when it differs from `selected-frame'."
  (let ((frame (window-frame window)))
    (when (and (frame-live-p frame)
               (not (eq frame (selected-frame))))
      (select-frame frame)
      (when (display-graphic-p frame)
        (select-frame-set-input-focus frame))))
  (select-window window))

;;;; Main entry point

;;;###autoload
(cl-defun open-in (where visit &key policy origin-window return-window defer refocus)
  "Create destination WHERE, select it, and run VISIT there.

WHERE is a placement name registered in `open-in-placements' (by default
`right', `below', `left', `above', `window', `tab', or `frame').

VISIT is a function of no arguments that displays the target in the
selected window.  It runs after the destination exists, so it must
capture any buffer, path, marker, or point context beforehand.

Optional keyword arguments:
- `:policy' (POLICY): window policy symbol or function for placements
  with `:needs-target'; defaults to `open-in-default-policy'.
- `:origin-window' (ORIGIN-WINDOW): window passed to the window policy
  (for example an Embark Collect window to split).
- `:return-window' (RETURN-WINDOW): window recorded in the destination
  window's `open-in-return-window' parameter (readable via
  `open-in-return-window').
- `:defer' (DEFER): when non-nil, schedule destination creation and
  VISIT on a zero-delay timer via `run-at-time' (returning nil
  immediately).  Target window selection still happens synchronously
  before deferring.
- `:refocus' (REFOCUS): when non-nil, re-select the destination window
  on a zero-delay timer (unless a minibuffer is active) so callers such
  as Embark do not restore focus back to the originating window.

When DEFER is nil, returns the destination window."
  (let ((spec (alist-get where open-in-placements)))
    (unless spec
      (error "Unknown open-in placement `%S'" where))
    (let* ((create (plist-get spec :create))
           (needs-target (plist-get spec :needs-target))
           (cleanup (plist-get spec :cleanup))
           (balance (plist-get spec :balance))
           (prompt (or (plist-get spec :prompt) "Select window"))
           ;; Resolve target now so interactive prompts (such as ace-window)
           ;; run before any destination is created or deferred.
           (target (when needs-target
                     (open-in--resolve-target (or policy open-in-default-policy)
                                              origin-window
                                              prompt)))
           (go (lambda ()
                 (let* ((live-target (if (and needs-target
                                              (not (window-live-p target)))
                                         (open-in-mru-window)
                                       target))
                        (dest (funcall create live-target)))
                   (unless (window-live-p dest)
                     (error "Placement `%S' did not return a live window" where))
                   (when (and (window-live-p return-window)
                              (not (eq dest return-window)))
                     (set-window-parameter dest 'open-in-return-window return-window))
                   (open-in--focus-window dest)
                   (condition-case err
                       (funcall visit)
                     ((error quit)
                      (when cleanup
                        (ignore-errors (funcall cleanup dest)))
                      (signal (car err) (cdr err))))
                   (when balance
                     (open-in--maybe-balance))
                   (when refocus
                     (run-at-time
                      0 nil
                      (lambda ()
                        (when (and (window-live-p dest)
                                   (not (active-minibuffer-window)))
                          (open-in--focus-window dest)))))
                   dest))))
      (if defer
          (progn
            (run-at-time 0 nil go)
            nil)
        (funcall go)))))

(provide 'open-in)

;;; open-in.el ends here
