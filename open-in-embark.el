;;; open-in-embark.el --- Embark integration for open-in -*- lexical-binding: t; -*-

;; Author: inrosk <35920940+inrosk@users.noreply.github.com>
;; Maintainer: inrosk <35920940+inrosk@users.noreply.github.com>
;; URL: https://github.com/inrosk/open-in.el
;; Keywords: convenience, frames, tools
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of open-in.el.

;;; Commentary:

;; Bind `open-in' placement actions across Embark target keymaps.
;;
;; No keys are bound by default.  Configure `open-in-embark-keys' with
;; your preferred bindings and enable `open-in-embark-mode':
;;
;;   (setq open-in-embark-keys
;;         '(("C-v"   right)
;;           ("M-v"   below)
;;           ("C-S-v" right ace)
;;           ("M-V"   below ace)
;;           ("C-t"   tab)))
;;   (open-in-embark-mode 1)
;;
;; Built-in target adapters cover files, buffers, bookmarks, libraries,
;; Consult locations and grep results, Org headings and links, and
;; Org-roam nodes (loaded lazily via `with-eval-after-load').  You can
;; override or add targets via `open-in-embark-targets' or
;; `open-in-embark-register-target'.

;;; Code:

(require 'cl-lib)
(require 'open-in)
(require 'subr-x)

(defvar embark-keymap-alist)
(defvar org-link-frame-setup)

(declare-function bookmark-jump "bookmark")
(declare-function embark-consult-goto-grep "ext:embark-consult")
(declare-function embark-consult-goto-location "ext:embark-consult")
(declare-function find-library "find-func")
(declare-function org-back-to-heading "org")
(declare-function org-element-context "org-element")
(declare-function org-element-property "org-element")
(declare-function org-element-type "org-element")
(declare-function org-fold-show-entry "org-fold")
(declare-function org-open-at-point "org")
(declare-function org-open-at-point-global "org")
(declare-function org-roam-node-p "ext:org-roam-node")
(declare-function org-roam-node-read--completions "ext:org-roam-node")
(declare-function org-roam-node-visit "ext:org-roam-node")

;;;; Internal state

(defvar open-in-embark--origin-window nil
  "Live Embark Collect window from which `embark-act' was invoked.")

(defvar open-in-embark--origin-windows nil
  "Window list recorded when `embark-act' was invoked.")

(defvar open-in-embark--saved-bindings nil
  "List of (KEYMAP KEY-VEC PREVIOUS-BINDING) saved before modifying keymaps.")

(defvar open-in-embark--installed-alist-maps nil
  "List of (TYPE MAP-SYMBOL CREATED-ENTRY-P) installed into `embark-keymap-alist'.")

(defvar open-in-embark--after-load-features nil
  "Features for which an `eval-after-load' hook has already been installed.")

(defvar open-in-embark-mode nil)

;;;; Customization

(defgroup open-in-embark nil
  "Embark integration for `open-in'."
  :group 'open-in
  :prefix "open-in-embark-")

(defun open-in-embark--set-and-refresh (symbol value)
  "Set SYMBOL to VALUE and refresh active `open-in-embark-mode' bindings."
  (set-default symbol value)
  (when (and open-in-embark-mode (fboundp 'open-in-embark-refresh))
    (open-in-embark-refresh)))

(defcustom open-in-embark-keys nil
  "Key bindings installed on Embark keymaps by `open-in-embark-mode'.

Each entry has the form (KEY PLACEMENT) or (KEY PLACEMENT POLICY):
- KEY is a key description accepted by `kbd' (for example \"o r\") or a
  raw key vector (for example [tab]).
- PLACEMENT is a placement symbol registered in `open-in-placements'.
- Optional POLICY overrides the target's default window policy for that
  key (for example `ace').

Entries whose PLACEMENT is not registered in `open-in-placements' are
skipped when bindings are installed.

No keys are bound by default so this package does not clash with your
existing Embark bindings.  If you change this variable with `setq' while
`open-in-embark-mode' is already enabled, call `open-in-embark-refresh'."
  :type '(repeat
          (choice
           (list (choice (string :tag "Key (kbd string)")
                         (restricted-sexp
                          :tag "Key vector"
                          :match-alternatives (vectorp)))
                 (symbol :tag "Placement"))
           (list (choice (string :tag "Key (kbd string)")
                         (restricted-sexp
                          :tag "Key vector"
                          :match-alternatives (vectorp)))
                 (symbol :tag "Placement")
                 (choice (const :tag "Use target/default policy" nil)
                         (symbol :tag "Policy name")
                         (function :tag "Policy function")))))
  :set #'open-in-embark--set-and-refresh)

(defcustom open-in-embark-org-internal-link-types
  '("file" "id" "roam" "attachment" "fuzzy" "custom-id" "coderef" "radio"
    "docview" "info" "help")
  "Org link types considered to open inside Emacs.
When acting on an Org link whose type is not in this list (for example
\"https\" or \"mailto\"), `open-in-embark-target-org-link' opens the
link immediately with `org-open-at-point' and returns nil so no empty
split, tab, or frame is created."
  :type '(repeat string))

(defcustom open-in-embark-org-heading-after-open-hook nil
  "Hook run after `open-in-embark-target-org-heading' visits a heading.
Runs in the destination window with point at the Org heading."
  :type 'hook)

(defcustom open-in-embark-org-link-after-open-functions nil
  "Abnormal hook run after `open-in-embark-target-org-link' opens an internal link.
Each function is called with one argument, LINK-TYPE (a string such as
\"id\" or \"file\"), in the destination window after `org-open-at-point'
finishes."
  :type 'hook)

(defcustom open-in-embark-targets
  '((file
     :keymap embark-file-map
     :adapter open-in-embark-target-file)
    (buffer
     :keymap embark-buffer-map
     :adapter open-in-embark-target-buffer)
    (bookmark
     :keymap embark-bookmark-map
     :adapter open-in-embark-target-bookmark)
    (library
     :keymap embark-library-map
     :adapter open-in-embark-target-library)
    (org-heading
     :after embark-org
     :keymap embark-org-heading-map
     :name "heading"
     :adapter open-in-embark-target-org-heading
     :policy selected)
    (org-link
     :after embark-org
     :keymap embark-org-link-map
     :name "link"
     :adapter open-in-embark-target-org-link
     :policy selected)
    (org-roam-node
     :after org-roam
     :name "roam-node"
     :adapter open-in-embark-target-org-roam-node)
    (consult-location
     :after embark-consult
     :name "location"
     :adapter open-in-embark-target-consult-location)
    (consult-grep
     :after embark-consult
     :name "grep"
     :adapter open-in-embark-target-consult-grep))
  "Alist of Embark target specifications managed by `open-in-embark-mode'.

Each entry has the form (TYPE . PLIST), where TYPE is an Embark target
category symbol and PLIST supports:
  :adapter  (required) Function turning an Embark target into a
            zero-argument VISIT closure for `open-in', or returning nil
            if the target was already handled externally.
  :name     Short string used when naming generated action symbols
            (`open-in-embark-NAME-PLACEMENT[-POLICY]').  Defaults to
            TYPE's symbol name.
  :keymap   Symbol of an existing Embark keymap to bind actions into.
            When omitted, `open-in-embark-mode' creates a dedicated
            keymap `open-in-embark-NAME-map' and composes it into
            `embark-keymap-alist' for TYPE without shadowing existing
            maps.
  :after    Optional feature symbol to wait for before installing
            bindings (for example `embark-org', `embark-consult', or
            `org-roam').
  :policy   Optional default window policy for this target type."
  :type '(alist :key-type symbol
                :value-type (plist :options
                                   ((:adapter function)
                                    (:name string)
                                    (:keymap symbol)
                                    (:after symbol)
                                    (:policy (choice (const nil)
                                                     symbol
                                                     function)))))
  :set #'open-in-embark--set-and-refresh)

;;;; Embark origin tracking

(defun open-in-embark--collect-buffer-p ()
  "Return non-nil if the current buffer is a persistent Embark Collect buffer.
Excludes transient `*Embark Live:' buffers."
  (and (derived-mode-p 'embark-collect-mode)
       (not (string-prefix-p "*Embark Live:" (buffer-name)))))

(defun open-in-embark--remember-origin (&rest _)
  "Record where `embark-act' or `embark-act-all' was invoked from."
  (setq open-in-embark--origin-window
        (when (open-in-embark--collect-buffer-p)
          (selected-window))
        open-in-embark--origin-windows (window-list)))

(defun open-in-embark--collect-window ()
  "Return the live Embark Collect window Embark was invoked from, or nil."
  (and (window-live-p open-in-embark--origin-window)
       (with-current-buffer (window-buffer open-in-embark--origin-window)
         (open-in-embark--collect-buffer-p))
       open-in-embark--origin-window))

(defun open-in-embark--cleanup-stray-windows ()
  "Delete extra windows Embark added while acting from an Embark Collect buffer."
  (when-let* ((collect (open-in-embark--collect-window)))
    (dolist (win (window-list (window-frame collect) 'no-minibuf))
      (unless (memq win open-in-embark--origin-windows)
        (ignore-errors (delete-window win))))))

;;;; Target adapters

;;;###autoload
(defun open-in-embark-make-adapter (action)
  "Return an adapter that runs ACTION with the target in the new window.
Suitable for target types whose open function displays the target in
the selected window (such as `switch-to-buffer' or `bookmark-jump')."
  (lambda (target)
    (lambda () (funcall action target))))

(defun open-in-embark-target-file (file)
  "Adapter for file targets: visit FILE."
  ;; Expand now: the destination tab or workspace may have another directory.
  (let ((path (expand-file-name file)))
    (lambda () (find-file path))))

(defun open-in-embark-target-buffer (buffer)
  "Adapter for buffer targets: display BUFFER."
  (lambda () (switch-to-buffer buffer)))

(defun open-in-embark-target-bookmark (bookmark)
  "Adapter for bookmark targets: jump to BOOKMARK."
  (lambda () (bookmark-jump bookmark)))

(defun open-in-embark-target-library (library)
  "Adapter for library targets: open Emacs Lisp LIBRARY."
  (lambda () (find-library library)))

(defun open-in-embark-target-consult-location (cand)
  "Adapter for `consult-location' targets: jump to CAND."
  (lambda () (embark-consult-goto-location cand)))

(defun open-in-embark-target-consult-grep (cand)
  "Adapter for `consult-grep' targets: jump to CAND."
  (lambda () (embark-consult-goto-grep cand)))

(defun open-in-embark-org-heading-marker (cand)
  "Return a marker for Org heading candidate CAND.
Checks the `org-marker' and `consult-location' text properties on CAND,
falling back to the heading at point in an `org-mode' buffer."
  (or (and (stringp cand) (get-text-property 0 'org-marker cand))
      (and (stringp cand)
           (let ((loc (get-text-property 0 'consult-location cand)))
             (and (consp loc) (markerp (car loc)) (car loc))))
      (and (derived-mode-p 'org-mode)
           (save-excursion
             (ignore-errors
               (org-back-to-heading t)
               (point-marker))))
      (user-error "No Org heading marker for %S" cand)))

(defun open-in-embark-target-org-heading (cand)
  "Adapter for Org heading targets: visit the heading for CAND.
Runs `open-in-embark-org-heading-after-open-hook' after jumping to the
heading."
  (let ((marker (open-in-embark-org-heading-marker cand)))
    (lambda ()
      (let ((buf (marker-buffer marker)))
        (unless (buffer-live-p buf)
          (user-error "Org heading buffer is no longer live"))
        (switch-to-buffer buf)
        (goto-char marker)
        (when (fboundp 'org-fold-show-entry)
          (org-fold-show-entry))
        (run-hooks 'open-in-embark-org-heading-after-open-hook)))))

(defun open-in-embark-org-link-internal-p ()
  "Return non-nil if the Org link at point opens inside Emacs."
  (when (derived-mode-p 'org-mode)
    (let ((ctx (org-element-context)))
      (and (eq (org-element-type ctx) 'link)
           (member (org-element-property :type ctx)
                   open-in-embark-org-internal-link-types)))))

(defun open-in-embark-target-org-link (_link)
  "Adapter for Org link targets: open the Org link at point.
Links whose type is not in `open-in-embark-org-internal-link-types' are
opened immediately with `org-open-at-point' (or `org-open-at-point-global'
outside `org-mode') and nil is returned so no new destination is created."
  (if (not (open-in-embark-org-link-internal-p))
      (progn
        (if (derived-mode-p 'org-mode)
            (org-open-at-point)
          (org-open-at-point-global))
        nil)
    (let* ((ctx (org-element-context))
           (link-type (org-element-property :type ctx))
           (buf (current-buffer))
           (pos (point-marker)))
      (lambda ()
        (unless (buffer-live-p buf)
          (user-error "Source Org buffer is no longer live"))
        (switch-to-buffer buf)
        (goto-char pos)
        ;; Ensure file links open in the selected window rather than another.
        (let ((org-link-frame-setup
               (cons '(file . find-file)
                     (bound-and-true-p org-link-frame-setup))))
          (org-open-at-point))
        (run-hook-with-args 'open-in-embark-org-link-after-open-functions
                            link-type)))))

(defun open-in-embark-resolve-org-roam-node (cand)
  "Resolve Embark target CAND to an `org-roam-node' struct, or nil."
  (cond
   ((and (fboundp 'org-roam-node-p) (org-roam-node-p cand)) cand)
   ((stringp cand)
    (or (get-text-property 0 'node cand)
        (and (fboundp 'org-roam-node-read--completions)
             (cdr (assoc cand (org-roam-node-read--completions))))))))

(defun open-in-embark-target-org-roam-node (cand)
  "Adapter for `org-roam-node' targets: visit the node for CAND."
  (let ((node (open-in-embark-resolve-org-roam-node cand)))
    (unless node
      (user-error "No org-roam node for this candidate"))
    (lambda () (org-roam-node-visit node))))

;;;; Action generation and keymap binding

(defun open-in-embark--normalize-key (key)
  "Convert KEY (a `kbd' string or key vector) into a key sequence."
  (if (stringp key) (kbd key) key))

(defun open-in-embark--action-symbol (name where key-policy)
  "Return the generated action symbol for NAME, WHERE, and KEY-POLICY."
  (intern (format "open-in-embark-%s-%s%s"
                  name
                  where
                  (cond
                   ((null key-policy) "")
                   ((symbolp key-policy) (format "-%s" key-policy))
                   (t (format "-custom-%x" (sxhash-equal key-policy)))))))

(defun open-in-embark--make-action (where adapter policy)
  "Return an Embark action opening a target via ADAPTER in WHERE under POLICY.
The returned function is intentionally non-interactive so Embark calls
it directly with the raw target, preserving text properties (such as
`org-marker' or `consult-location') and non-string structs (such as
`org-roam-node')."
  (lambda (target)
    (when-let* ((visit (funcall adapter target)))
      (open-in-embark--cleanup-stray-windows)
      (let* ((collect (open-in-embark--collect-window))
             (spec (alist-get where open-in-placements))
             (defer (plist-get spec :defer-in-embark))
             (needs-target (plist-get spec :needs-target)))
        (open-in where visit
                 :policy policy
                 :origin-window collect
                 :return-window (and needs-target collect)
                 :defer defer
                 :refocus t)))))

(defun open-in-embark--keymap-own-binding (keymap key-vec)
  "Return KEY-VEC's direct binding in KEYMAP, ignoring parent keymaps."
  (let ((parent (keymap-parent keymap)))
    (unwind-protect
        (progn
          (set-keymap-parent keymap nil)
          (let ((val (lookup-key keymap key-vec)))
            (unless (numberp val) val)))
      (set-keymap-parent keymap parent))))

(defun open-in-embark--prepare-prefix (keymap key-vec save-p)
  "Ensure every proper prefix of KEY-VEC in KEYMAP is a prefix keymap.
If a prefix is bound (locally or via a parent keymap) to a non-keymap
command, replace it locally with a fresh sparse keymap, recording its
prior own binding first when SAVE-P is non-nil."
  (dotimes (i (1- (length key-vec)))
    (let* ((prefix (substring key-vec 0 (1+ i)))
           (existing (lookup-key keymap prefix)))
      (when (or (null existing)
                (numberp existing)
                (not (keymapp existing)))
        (when save-p
          (open-in-embark--save-binding keymap prefix))
        (define-key keymap prefix (make-sparse-keymap))))))

(defun open-in-embark--save-binding (keymap key-vec)
  "Save KEY-VEC's current own binding in KEYMAP if not already saved."
  (unless (cl-find-if (lambda (entry)
                        (and (eq (nth 0 entry) keymap)
                             (equal (nth 1 entry) key-vec)))
                      open-in-embark--saved-bindings)
    (push (list keymap
                key-vec
                (open-in-embark--keymap-own-binding keymap key-vec))
          open-in-embark--saved-bindings)))

(defun open-in-embark--bind-into-keymap (keymap name adapter policy save-p)
  "Bind `open-in-embark-keys' actions into KEYMAP for NAME, ADAPTER, and POLICY.
When SAVE-P is non-nil, record prior bindings for restoration on mode
teardown.  Returns an alist of (KEY-VEC . ACTION-SYMBOL) bound."
  (let (bound)
    (dolist (entry open-in-embark-keys)
      (pcase-let ((`(,key ,where ,key-policy) entry))
        (when (open-in-placement-p where)
          (let ((key-vec (open-in-embark--normalize-key key))
                (sym (open-in-embark--action-symbol name where key-policy)))
            (defalias sym
              (open-in-embark--make-action where adapter (or key-policy policy))
              (format "Embark action: open %s target in `%s'%s."
                      name
                      where
                      (if key-policy
                          (format " (window policy `%s')" key-policy)
                        "")))
            (when (> (length key-vec) 1)
              (open-in-embark--prepare-prefix keymap key-vec save-p))
            (when save-p
              (open-in-embark--save-binding keymap key-vec))
            (define-key keymap key-vec sym)
            (push (cons key-vec sym) bound)))))
    (nreverse bound)))

;;;###autoload
(defun open-in-embark-bind-actions (keymap name adapter &optional policy)
  "Bind the actions configured in `open-in-embark-keys' in KEYMAP.

NAME is a short string used to name the generated action symbols
\(`open-in-embark-NAME-PLACEMENT', ...), which Embark's prompter shows.
ADAPTER turns an Embark target into a VISIT function for `open-in'.
Optional POLICY sets the keymap's default window policy.

Returns an alist of (KEY-VEC . ACTION-SYMBOL) installed."
  (open-in-embark--bind-into-keymap keymap name adapter policy nil))

;;;; Target installation and mode lifecycle

(defun open-in-embark--install-target (type spec)
  "Install bindings for target TYPE described by SPEC."
  (let* ((name (or (plist-get spec :name) (symbol-name type)))
         (adapter (plist-get spec :adapter))
         (keymap-sym (plist-get spec :keymap))
         (policy (plist-get spec :policy)))
    (unless adapter
      (error "Target `%S' requires an :adapter" type))
    (if keymap-sym
        (when (and (boundp keymap-sym) (keymapp (symbol-value keymap-sym)))
          (open-in-embark--bind-into-keymap (symbol-value keymap-sym)
                                            name adapter policy t))
      (when (boundp 'embark-keymap-alist)
        (let* ((map-sym (intern (format "open-in-embark-%s-map" name)))
               (map (make-sparse-keymap))
               (bound (open-in-embark--bind-into-keymap
                       map name adapter policy nil)))
          (when bound
            (set map-sym map)
            (setq embark-keymap-alist (copy-alist embark-keymap-alist))
            (if-let* ((cell (assq type embark-keymap-alist)))
                (let ((existing (ensure-list (cdr cell))))
                  (unless (memq map-sym existing)
                    (setcdr cell (cons map-sym existing))
                    (push (list type map-sym nil)
                          open-in-embark--installed-alist-maps)))
              (push (list type map-sym 'embark-general-map) embark-keymap-alist)
              (push (list type map-sym t)
                    open-in-embark--installed-alist-maps))))))))

(defun open-in-embark--ensure-after-load (feature)
  "Ensure an `eval-after-load' hook is registered once for FEATURE."
  (unless (memq feature open-in-embark--after-load-features)
    (push feature open-in-embark--after-load-features)
    (eval-after-load feature
      (lambda ()
        (when (and open-in-embark-mode (featurep 'embark))
          (if (eq feature 'embark)
              (open-in-embark--install-all)
            (dolist (entry open-in-embark-targets)
              (when (eq (plist-get (cdr entry) :after) feature)
                (open-in-embark--install-target (car entry) (cdr entry))))))))))

(defun open-in-embark--install-all ()
  "Install all `open-in-embark-targets' whose features are currently loaded."
  (if (not (featurep 'embark))
      (open-in-embark--ensure-after-load 'embark)
    (dolist (entry open-in-embark-targets)
      (let* ((type (car entry))
             (spec (cdr entry))
             (after (plist-get spec :after)))
        (if (or (null after) (featurep after))
            (open-in-embark--install-target type spec)
          (open-in-embark--ensure-after-load after))))))

(defun open-in-embark--uninstall-all ()
  "Restore all keymaps and `embark-keymap-alist' entries modified by this mode."
  (dolist (entry open-in-embark--saved-bindings)
    (pcase-let ((`(,keymap ,key-vec ,prev) entry))
      (when (keymapp keymap)
        (ignore-errors
          (define-key keymap key-vec prev (null prev))))))
  (setq open-in-embark--saved-bindings nil)
  (when (boundp 'embark-keymap-alist)
    (setq embark-keymap-alist (copy-alist embark-keymap-alist))
    (dolist (entry open-in-embark--installed-alist-maps)
      (pcase-let ((`(,type ,map-sym ,created-p) entry))
        (when-let* ((cell (assq type embark-keymap-alist)))
          (let ((remaining (remq map-sym (ensure-list (cdr cell)))))
            (if (or (null remaining)
                    (and created-p
                         (equal remaining '(embark-general-map))))
                (setq embark-keymap-alist (delq cell embark-keymap-alist))
              (setcdr cell remaining))))
        (when (boundp map-sym)
          (set map-sym (make-sparse-keymap))))))
  (setq open-in-embark--installed-alist-maps nil))

;;;###autoload
(defun open-in-embark-refresh ()
  "Reinstall `open-in-embark-mode' bindings.
Call this after modifying `open-in-embark-keys', `open-in-embark-targets',
or `open-in-placements' via `setq' while `open-in-embark-mode' is active."
  (interactive)
  (open-in-embark--uninstall-all)
  (when open-in-embark-mode
    (open-in-embark--install-all)))

;;;###autoload
(defun open-in-embark-register-target (type &rest spec)
  "Register or replace target TYPE in `open-in-embark-targets' with SPEC.
SPEC is a plist as documented in `open-in-embark-targets'.  If
`open-in-embark-mode' is active, refreshes bindings automatically."
  (declare (indent 1))
  (unless (plist-get spec :adapter)
    (error "Target `%S' requires an :adapter" type))
  (setq open-in-embark-targets (copy-alist open-in-embark-targets))
  (setf (alist-get type open-in-embark-targets) spec)
  (when open-in-embark-mode
    (open-in-embark-refresh)))

;;;###autoload
(define-minor-mode open-in-embark-mode
  "Global minor mode binding `open-in' placement actions in Embark keymaps.
Configure `open-in-embark-keys' before or after enabling this mode.
Disabling the mode removes the Embark advice and restores all modified
keymaps."
  :global t
  :group 'open-in-embark
  (if open-in-embark-mode
      (progn
        (advice-add 'embark-act :before #'open-in-embark--remember-origin)
        (advice-add 'embark-act-all :before #'open-in-embark--remember-origin)
        (open-in-embark--install-all))
    (advice-remove 'embark-act #'open-in-embark--remember-origin)
    (advice-remove 'embark-act-all #'open-in-embark--remember-origin)
    (setq open-in-embark--origin-window nil
          open-in-embark--origin-windows nil)
    (open-in-embark--uninstall-all)))

(provide 'open-in-embark)

;;; open-in-embark.el ends here
