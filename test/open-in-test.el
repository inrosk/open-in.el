;;; open-in-test.el --- Tests for open-in and open-in-embark -*- lexical-binding: t; -*-

;;; Commentary:

;; ERT test suite for `open-in' and `open-in-embark'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'org)
(require 'tab-bar)
(require 'open-in)
(require 'open-in-embark)

(declare-function aw-window-list "ext:ace-window")

;;;; Test helpers

(defmacro open-in-test--with-clean-frame (&rest body)
  "Run BODY starting from a single-window, single-tab state in a temp buffer."
  (declare (indent 0))
  `(let ((open-in-placements (copy-alist open-in-placements))
         (open-in-window-policies (copy-alist open-in-window-policies))
         (open-in-default-policy 'selected)
         (open-in-balance-windows t)
         (open-in-splittable-window-predicate #'open-in-splittable-window-p))
     (delete-other-windows)
     (let ((orig-buf (generate-new-buffer " *open-in-test-origin*")))
       (unwind-protect
           (progn
             (switch-to-buffer orig-buf)
             ,@body)
         (delete-other-windows)
         (when (buffer-live-p orig-buf)
           (kill-buffer orig-buf))))))

(defmacro open-in-test--with-mock-embark (&rest body)
  "Run BODY with isolated mock Embark keymaps and `open-in-embark' state."
  (declare (indent 0))
  `(dlet ((embark-file-map (make-sparse-keymap))
          (embark-buffer-map (make-sparse-keymap))
          (embark-bookmark-map (make-sparse-keymap))
          (embark-library-map (make-sparse-keymap))
          (embark-org-heading-map (make-sparse-keymap))
          (embark-org-link-map (make-sparse-keymap))
          (embark-general-map (make-sparse-keymap))
          (embark-keymap-alist '((file embark-file-map)
                                 (buffer embark-buffer-map)
                                 (t embark-general-map))))
     (let ((open-in-placements (copy-alist open-in-placements))
           (open-in-embark-keys nil)
           (open-in-embark-targets (copy-alist open-in-embark-targets))
           (open-in-embark--origin-window nil)
           (open-in-embark--origin-windows nil)
           (open-in-embark--saved-bindings nil)
           (open-in-embark--installed-alist-maps nil)
           (open-in-embark--after-load-features nil)
           (open-in-embark-mode nil)
           (orig-featurep (symbol-function 'featurep)))
       (cl-letf (((symbol-function 'embark-act) #'ignore)
                 ((symbol-function 'embark-act-all) #'ignore)
                 ((symbol-function 'featurep)
                  (lambda (feat &optional sub)
                    (or (memq feat '(embark embark-org embark-consult org-roam))
                        (funcall orig-featurep feat sub)))))
         (unwind-protect
             (progn ,@body)
           (when open-in-embark-mode
             (open-in-embark-mode -1)))))))

;;;; Core placement tests

(ert-deftest open-in-test-split-directions ()
  "Built-in directional splits create a window, select it, and run VISIT."
  (dolist (dir '(right below left above))
    (open-in-test--with-clean-frame
      (let* ((orig (selected-window))
             (target-buf (generate-new-buffer " *open-in-target*"))
             (ran-in nil))
        (unwind-protect
            (let ((dest (open-in dir (lambda ()
                                       (setq ran-in (selected-window))
                                       (switch-to-buffer target-buf)))))
              (should (window-live-p dest))
              (should-not (eq dest orig))
              (should (eq dest ran-in))
              (should (eq (selected-window) dest))
              (should (eq (window-buffer dest) target-buf))
              (should (= (length (window-list nil 'no-minibuf)) 2)))
          (when (buffer-live-p target-buf)
            (kill-buffer target-buf)))))))

(ert-deftest open-in-test-window-placement-reuses-target ()
  "The `window' placement runs VISIT in the chosen window without splitting."
  (open-in-test--with-clean-frame
    (let* ((orig (selected-window))
           (target-buf (generate-new-buffer " *open-in-reuse*")))
      (unwind-protect
          (let ((dest (open-in 'window (lambda () (switch-to-buffer target-buf)))))
            (should (eq dest orig))
            (should (= (length (window-list nil 'no-minibuf)) 1))
            (should (eq (window-buffer orig) target-buf)))
        (when (buffer-live-p target-buf)
          (kill-buffer target-buf))))))

(ert-deftest open-in-test-skips-side-window ()
  "Under `selected' policy, invoking from a side window splits a non-side window."
  (open-in-test--with-clean-frame
    (let* ((main-win (selected-window))
           (side-buf (generate-new-buffer " *open-in-side*"))
           (target-buf (generate-new-buffer " *open-in-target*"))
           (side-win (display-buffer-in-side-window side-buf '((side . left)))))
      (unwind-protect
          (progn
            (should (window-parameter side-win 'window-side))
            (should-not (open-in-splittable-window-p side-win))
            (should (open-in-splittable-window-p main-win))
            (select-window side-win)
            (let ((dest (open-in 'right (lambda () (switch-to-buffer target-buf)))))
              (should (window-live-p dest))
              (should-not (window-parameter dest 'window-side))
              (should (eq (selected-window) dest))
              (should (eq (window-buffer dest) target-buf))
              (should (= (length (open-in-splittable-windows)) 2))))
        (when (window-live-p side-win)
          (delete-window side-win))
        (dolist (buf (list side-buf target-buf))
          (when (buffer-live-p buf)
            (kill-buffer buf)))))))

(ert-deftest open-in-test-excludes-atomic-windows ()
  "Atomic windows are excluded by `open-in-splittable-window-p'."
  (open-in-test--with-clean-frame
    (let* ((main (selected-window))
           (atom-left (split-window-right))
           (atom-right (split-window atom-left nil 'below))
           (atom-parent (window-parent atom-left)))
      (window-make-atom atom-parent)
      (should (open-in-splittable-window-p main))
      (should-not (open-in-splittable-window-p atom-left))
      (should-not (open-in-splittable-window-p atom-right)))))

(ert-deftest open-in-test-ace-policy-single-window-no-prompt ()
  "With only one splittable window (even plus a side window), `ace' skips prompting."
  (open-in-test--with-clean-frame
    (let* ((main-win (selected-window))
           (side-buf (generate-new-buffer " *open-in-side*"))
           (side-win (display-buffer-in-side-window side-buf '((side . left))))
           (prompted nil))
      (unwind-protect
          (cl-letf (((symbol-function 'aw-select)
                     (lambda (&rest _) (setq prompted t) nil)))
            (select-window side-win)
            (should (eq (open-in-select-window-ace nil "Split") main-win))
            (should-not prompted))
        (when (window-live-p side-win)
          (delete-window side-win))
        (when (buffer-live-p side-buf)
          (kill-buffer side-buf))))))

(ert-deftest open-in-test-ace-policy-filters-side-windows-and-prompts-before-create ()
  "With 2+ splittable windows, `ace' filters side windows and runs before `:create'."
  (open-in-test--with-clean-frame
    (let* ((w1 (selected-window))
           (w2 (split-window-right))
           (side-buf (generate-new-buffer " *open-in-side*"))
           (side-win (display-buffer-in-side-window side-buf '((side . left))))
           (seen-windows nil)
           (seen-prompt nil)
           (events nil))
      (unwind-protect
          (let ((orig-require (symbol-function 'require)))
            (cl-letf (((symbol-function 'require)
                       (lambda (feat &optional file noerror)
                         (if (eq feat 'ace-window)
                             'ace-window
                           (funcall orig-require feat file noerror))))
                      ((symbol-function 'aw-window-list)
                       (lambda () (list w1 w2 side-win)))
                      ((symbol-function 'aw-select)
                       (lambda (prompt)
                         (push 'prompt events)
                         (setq seen-prompt prompt
                               seen-windows (aw-window-list))
                         w2)))
              (open-in-register-placement 'tracked
                :create (lambda (win)
                          (push 'create events)
                          (split-window win nil 'below))
                :needs-target t
                :prompt "Custom prompt")
              (let ((dest (open-in 'tracked #'ignore :policy 'ace)))
                (should (window-live-p dest))
                (should (equal seen-prompt "Custom prompt"))
                (should (equal seen-windows (list w1 w2)))
                (should-not (memq side-win seen-windows))
                (should (equal (nreverse events) '(prompt create))))))
        (when (window-live-p side-win)
          (delete-window side-win))
        (when (buffer-live-p side-buf)
          (kill-buffer side-buf))))))

(ert-deftest open-in-test-error-and-quit-cleanup-split ()
  "When VISIT signals an error or `quit', the newly created split is deleted."
  (open-in-test--with-clean-frame
    (should-error
     (open-in 'right (lambda () (error "Boom"))))
    (should (= (length (window-list nil 'no-minibuf)) 1))
    (should (eq (condition-case nil
                    (progn
                      (open-in 'below (lambda () (signal 'quit nil)))
                      :no-quit)
                  (quit :caught-quit))
                :caught-quit))
    (should (= (length (window-list nil 'no-minibuf)) 1))))

(ert-deftest open-in-test-tab-placement-and-error-cleanup ()
  "Tab placement opens a new tab and closes it if VISIT fails."
  (open-in-test--with-clean-frame
    (let ((initial-tabs (length (tab-bar-tabs)))
          (target-buf (generate-new-buffer " *open-in-tab*")))
      (unwind-protect
          (progn
            ;; Failure cleans up the newly created tab.
            (should-error
             (open-in 'tab (lambda () (error "Tab boom"))))
            (should (= (length (tab-bar-tabs)) initial-tabs))
            ;; Success keeps the tab with target buffer displayed.
            (let ((dest (open-in 'tab (lambda () (switch-to-buffer target-buf)))))
              (should (window-live-p dest))
              (should (= (length (tab-bar-tabs)) (1+ initial-tabs)))
              (should (eq (window-buffer dest) target-buf))
              (tab-bar-close-tab)))
        (while (> (length (tab-bar-tabs)) initial-tabs)
          (tab-bar-close-tab))
        (when (buffer-live-p target-buf)
          (kill-buffer target-buf))))))

(ert-deftest open-in-test-balance-windows-option ()
  "Honor `open-in-balance-windows' as t, nil, or a custom function."
  (open-in-test--with-clean-frame
    (let ((default-calls 0)
          (custom-calls 0))
      (cl-letf (((symbol-function 'balance-windows)
                 (lambda (&rest _) (setq default-calls (1+ default-calls)))))
        (let ((open-in-balance-windows nil))
          (open-in 'right #'ignore)
          (should (= default-calls 0)))
        (delete-other-windows)
        (let ((open-in-balance-windows t))
          (open-in 'right #'ignore)
          (should (= default-calls 1)))
        (delete-other-windows)
        (let ((open-in-balance-windows
               (lambda () (setq custom-calls (1+ custom-calls)))))
          (open-in 'right #'ignore)
          (should (= custom-calls 1))
          (should (= default-calls 1)))))))

(ert-deftest open-in-test-return-window-parameter ()
  "Recording `:return-window' exposes it via `open-in-return-window'."
  (open-in-test--with-clean-frame
    (let* ((origin (selected-window))
           (dest (open-in 'right #'ignore :return-window origin)))
      (should (eq (open-in-return-window dest) origin))
      (should (eq (open-in-return-window) origin))
      (delete-window origin)
      (should-not (open-in-return-window dest)))))

(ert-deftest open-in-test-defer-and-refocus ()
  "`:defer' schedules creation on a timer and `:refocus' skips active minibuffers."
  (open-in-test--with-clean-frame
    (let* ((orig (selected-window))
           (scheduled nil)
           (policy-ran-synchronously nil))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (_time _repeat fn &rest args)
                   (push (cons fn args) scheduled)
                   nil)))
        (should-not
         (open-in 'right #'ignore
                  :policy (lambda (origin _prompt)
                            (setq policy-ran-synchronously t)
                            (or origin (selected-window)))
                  :defer t
                  :refocus t))
        ;; Policy ran synchronously before deferring; split not yet created.
        (should policy-ran-synchronously)
        (should (= (length (window-list nil 'no-minibuf)) 1))
        (should (= (length scheduled) 1))
        ;; Run the deferred creation timer.
        (let* ((create-timer (pop scheduled))
               (dest (apply (car create-timer) (cdr create-timer))))
          (should (window-live-p dest))
          (should (= (length scheduled) 1))
          ;; Simulate Embark returning focus to ORIG.
          (select-window orig)
          (let ((refocus-timer (pop scheduled)))
            ;; While minibuffer is active, refocus must NOT steal focus.
            (cl-letf (((symbol-function 'active-minibuffer-window)
                       (lambda () orig)))
              (apply (car refocus-timer) (cdr refocus-timer))
              (should (eq (selected-window) orig)))
            ;; Once minibuffer is gone, refocus selects DEST.
            (cl-letf (((symbol-function 'active-minibuffer-window)
                       (lambda () nil)))
              (apply (car refocus-timer) (cdr refocus-timer))
              (should (eq (selected-window) dest)))))))))

(ert-deftest open-in-test-custom-placement-and-errors ()
  "Custom placements can be registered and invalid names signal errors."
  (open-in-test--with-clean-frame
    (should-not (open-in-placement-p 'workspace))
    (open-in-register-placement 'workspace
      :create (lambda (_target) (split-window-right)))
    (should (open-in-placement-p 'workspace))
    (should (window-live-p (open-in 'workspace #'ignore)))
    (should-error (open-in 'nonexistent #'ignore))
    (should-error (open-in 'right #'ignore :policy 'nonexistent))
    (should-error (open-in-register-placement 'broken :needs-target t))))

;;;; Embark integration tests

(ert-deftest open-in-embark-test-no-default-keys ()
  "With default nil `open-in-embark-keys', enabling the mode touches no keymaps."
  (open-in-test--with-mock-embark
    (let ((orig-alist (copy-alist embark-keymap-alist)))
      (should-not open-in-embark-keys)
      (open-in-embark-mode 1)
      (should (equal embark-keymap-alist orig-alist))
      (should-not (lookup-key embark-file-map (kbd "C-v")))
      (open-in-embark-mode -1))))

(ert-deftest open-in-embark-test-bind-and-clean-restore ()
  "Enabling and disabling `open-in-embark-mode' cleanly restores keymaps and alists."
  (open-in-test--with-mock-embark
    (set-keymap-parent embark-file-map embark-general-map)
    (define-key embark-general-map (kbd "p") #'ignore)
    (define-key embark-file-map (kbd "o") #'find-file-other-window)
    (define-key embark-file-map (kbd "C-v") #'scroll-up-command)
    (dlet ((user-roam-map (make-sparse-keymap)))
      (define-key user-roam-map (kbd "r") #'ignore)
      (push (list 'org-roam-node 'user-roam-map) embark-keymap-alist)
      (setq open-in-embark-keys
            '(("C-v"   right)
              ("o r"   right ace)
              ("p b"   below)
              ("C-t"   tab)
              ("TAB"   workspace)
              ([tab]   workspace)))
      (open-in-embark-mode 1)
      ;; Known placements are bound; unregistered `workspace' is skipped.
      (let ((fn (lookup-key embark-file-map (kbd "C-v"))))
        (should (eq fn 'open-in-embark-file-right))
        (should (functionp fn))
        ;; Actions stay non-interactive so Embark preserves text properties.
        (should-not (commandp fn)))
      (should (eq (lookup-key embark-file-map (kbd "o r"))
                  'open-in-embark-file-right-ace))
      (should (eq (lookup-key embark-file-map (kbd "C-t"))
                  'open-in-embark-file-tab))
      (should-not (lookup-key embark-file-map (kbd "TAB")))
      (should-not (lookup-key embark-file-map [tab]))
      ;; Created alist entries exist and preserve existing user maps.
      (should (equal (alist-get 'consult-location embark-keymap-alist)
                     '(open-in-embark-location-map embark-general-map)))
      (should (equal (alist-get 'org-roam-node embark-keymap-alist)
                     '(open-in-embark-roam-node-map user-roam-map)))
      ;; Registering `workspace' and refreshing binds TAB and [tab].
      (open-in-register-placement 'workspace
        :create (lambda (_) (selected-window)))
      (open-in-embark-refresh)
      (should (eq (lookup-key embark-file-map (kbd "TAB"))
                  'open-in-embark-file-workspace))
      (should (eq (lookup-key embark-file-map [tab])
                  'open-in-embark-file-workspace))
      ;; Disabling restores all prior bindings and `embark-keymap-alist'.
      (open-in-embark-mode -1)
      (should (eq (lookup-key embark-file-map (kbd "C-v")) #'scroll-up-command))
      (should (eq (lookup-key embark-file-map (kbd "o")) #'find-file-other-window))
      (should (eq (lookup-key embark-file-map (kbd "p")) #'ignore))
      (should-not (lookup-key embark-file-map (kbd "C-t")))
      (should-not (lookup-key embark-file-map (kbd "TAB")))
      (should-not (lookup-key embark-file-map [tab]))
      (should-not (assq 'consult-location embark-keymap-alist))
      (should (equal (alist-get 'org-roam-node embark-keymap-alist)
                     '(user-roam-map))))))

(ert-deftest open-in-embark-test-collect-origin-and-stray-cleanup ()
  "Acting from Embark Collect cleans stray windows and records return window."
  (open-in-test--with-clean-frame
    (open-in-test--with-mock-embark
      (let* ((collect-buf (generate-new-buffer "*Embark Collect: test*"))
             (live-buf (generate-new-buffer "*Embark Live: test*"))
             (stray-buf (generate-new-buffer " *embark-actions*"))
             (target-buf (generate-new-buffer " *target*")))
        (unwind-protect
            (progn
              (with-current-buffer collect-buf
                (setq major-mode 'embark-collect-mode))
              (with-current-buffer live-buf
                (setq major-mode 'embark-collect-mode))
              ;; `*Embark Live:' must not be treated as a persistent Collect window.
              (switch-to-buffer live-buf)
              (open-in-embark--remember-origin)
              (should-not (open-in-embark--collect-window))
              ;; Persistent Collect buffer IS recorded.
              (switch-to-buffer collect-buf)
              (let ((collect-win (selected-window)))
                (open-in-embark--remember-origin)
                (should (eq (open-in-embark--collect-window) collect-win))
                ;; Simulate Embark popping up a stray actions window.
                (let ((stray-win (split-window-below)))
                  (set-window-buffer stray-win stray-buf)
                  (select-window stray-win)
                  (let ((action (open-in-embark--make-action
                                 'right #'open-in-embark-target-buffer nil)))
                    (cl-letf (((symbol-function 'run-at-time) #'ignore))
                      (funcall action target-buf))
                    (should-not (window-live-p stray-win))
                    (should (window-live-p collect-win))
                    (should (eq (window-buffer (selected-window)) target-buf))
                    (should (eq (open-in-return-window) collect-win))))))
          (delete-other-windows)
          (dolist (buf (list collect-buf live-buf stray-buf target-buf))
            (when (buffer-live-p buf)
              (kill-buffer buf))))))))

(ert-deftest open-in-embark-test-file-adapter-captures-directory ()
  "File adapter expands paths before the destination changes `default-directory'."
  (let* ((dir-a (file-name-as-directory (make-temp-file "open-in-a-" t)))
         (dir-b (file-name-as-directory (make-temp-file "open-in-b-" t)))
         (expected (expand-file-name "sample.txt" dir-a))
         (opened nil))
    (unwind-protect
        (let ((visit (let ((default-directory dir-a))
                       (open-in-embark-target-file "sample.txt"))))
          (cl-letf (((symbol-function 'find-file)
                     (lambda (file &rest _) (setq opened file))))
            (let ((default-directory dir-b))
              (funcall visit)))
          (should (equal opened expected)))
      (delete-directory dir-a t)
      (delete-directory dir-b t))))

(ert-deftest open-in-embark-test-org-heading-adapter ()
  "Org heading adapter resolves markers, jumps, and runs its after-open hook."
  (open-in-test--with-clean-frame
    (let ((org-buf (generate-new-buffer " *open-in-org*"))
          (hook-ran nil))
      (unwind-protect
          (progn
            (with-current-buffer org-buf
              (org-mode)
              (insert "* First\nBody\n* Second\nDetails\n")
              (goto-char (point-min))
              (search-forward "* Second")
              (beginning-of-line))
            (let* ((marker (with-current-buffer org-buf (point-marker)))
                   (cand (propertize "Second" 'org-marker marker))
                   (open-in-embark-org-heading-after-open-hook
                    (list (lambda () (setq hook-ran (point)))))
                   (visit (open-in-embark-target-org-heading cand)))
              (open-in 'right visit)
              (should (eq (current-buffer) org-buf))
              (should (= (point) (marker-position marker)))
              (should (= hook-ran (marker-position marker)))))
        (when (buffer-live-p org-buf)
          (kill-buffer org-buf))))))

(ert-deftest open-in-embark-test-org-link-adapter-internal-vs-external ()
  "External Org links return nil immediately; internal links return a visit closure."
  (open-in-test--with-clean-frame
    (let ((org-buf (generate-new-buffer " *open-in-org-link*"))
          (opened-at nil)
          (hook-types nil))
      (unwind-protect
          (with-current-buffer org-buf
            (org-mode)
            (insert "[[https://example.com][Web]] [[id:abc-123][Note]]\n")
            (cl-letf (((symbol-function 'org-open-at-point)
                       (lambda (&rest _) (push (point) opened-at))))
              ;; External link opens immediately and returns nil.
              (goto-char (point-min))
              (should-not (open-in-embark-target-org-link nil))
              (should (= (length opened-at) 1))
              ;; Internal `id:' link returns a closure and invokes after-open hook.
              (search-forward "id:abc-123")
              (let* ((open-in-embark-org-link-after-open-functions
                      (list (lambda (type) (push type hook-types))))
                     (visit (open-in-embark-target-org-link nil)))
                (should (functionp visit))
                (should (= (length opened-at) 1))
                (open-in 'right visit)
                (should (= (length opened-at) 2))
                (should (equal hook-types '("id"))))))
        (when (buffer-live-p org-buf)
          (kill-buffer org-buf))))))

(ert-deftest open-in-embark-test-org-roam-adapter ()
  "Org-roam adapter resolves structs, propertized strings, and completion fallback."
  (let ((visited nil)
        (fake-node '(:fake-roam-node 1)))
    (cl-letf (((symbol-function 'org-roam-node-p)
               (lambda (x) (eq x fake-node)))
              ((symbol-function 'org-roam-node-visit)
               (lambda (n) (push n visited)))
              ((symbol-function 'org-roam-node-read--completions)
               (lambda () (list (cons "By Title" fake-node)))))
      ;; Direct node struct.
      (funcall (open-in-embark-target-org-roam-node fake-node))
      ;; String with `node' text property.
      (funcall (open-in-embark-target-org-roam-node
                (propertize "Propertized" 'node fake-node)))
      ;; Plain string resolved via completions alist.
      (funcall (open-in-embark-target-org-roam-node "By Title"))
      (should (equal visited (list fake-node fake-node fake-node)))
      ;; Unknown candidate signals user-error.
      (should-error (open-in-embark-target-org-roam-node "Missing")
                    :type 'user-error))))

(ert-deftest open-in-embark-test-register-target-refreshes ()
  "Registering a new target refreshes bindings while `open-in-embark-mode' is on."
  (open-in-test--with-mock-embark
    (setq open-in-embark-keys '(("C-v" right)))
    (open-in-embark-mode 1)
    (open-in-embark-register-target 'custom-thing
      :name "thing"
      :adapter (open-in-embark-make-adapter #'ignore))
    (should (equal (alist-get 'custom-thing embark-keymap-alist)
                   '(open-in-embark-thing-map embark-general-map)))
    (should (eq (lookup-key (symbol-value 'open-in-embark-thing-map) (kbd "C-v"))
                'open-in-embark-thing-right))))

(ert-deftest open-in-embark-test-setopt-type-and-auto-refresh ()
  "`setopt' validates 2-element, 3-element, and vector keys and refreshes live."
  (open-in-test--with-mock-embark
    (open-in-embark-mode 1)
    (should-not (lookup-key embark-file-map (kbd "C-v")))
    (let ((warnings nil))
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (&rest args) (push args warnings))))
        (setopt open-in-embark-keys
                '(("C-v" right)
                  ("M-v" below nil)
                  ("C-S-v" right ace)
                  ([tab] tab))))
      (should-not warnings)
      (should (eq (lookup-key embark-file-map (kbd "C-v"))
                  'open-in-embark-file-right))
      (should (eq (lookup-key embark-file-map (kbd "M-v"))
                  'open-in-embark-file-below))
      (should (eq (lookup-key embark-file-map (kbd "C-S-v"))
                  'open-in-embark-file-right-ace))
      (should (eq (lookup-key embark-file-map [tab])
                  'open-in-embark-file-tab)))))

(ert-deftest open-in-embark-test-lazy-after-load ()
  "Targets with `:after' install lazily when their feature loads."
  (open-in-test--with-mock-embark
    (let ((lazy-sym 'open-in-test--lazy-feature)
          (after-load-alist (copy-alist after-load-alist)))
      (dlet ((open-in-test--lazy-map (make-sparse-keymap)))
        (setq open-in-embark-keys '(("C-v" right)))
        (open-in-embark-register-target 'lazy-target
          :after lazy-sym
          :keymap 'open-in-test--lazy-map
          :name "lazy"
          :adapter (open-in-embark-make-adapter #'ignore))
        (open-in-embark-mode 1)
        ;; Feature not loaded yet, so keymap is still empty.
        (should-not (lookup-key open-in-test--lazy-map (kbd "C-v")))
        ;; Simulate the feature loading via `after-load-alist'.
        (let ((orig-fp (symbol-function 'featurep)))
          (cl-letf (((symbol-function 'featurep)
                     (lambda (feat &optional sub)
                       (or (eq feat lazy-sym)
                           (funcall orig-fp feat sub)))))
            (dolist (form (cdr (assoc lazy-sym after-load-alist)))
              (funcall form))))
        (should (eq (lookup-key open-in-test--lazy-map (kbd "C-v"))
                    'open-in-embark-lazy-right))))))

(ert-deftest open-in-test-ace-skips-prompt-when-aw-filters-to-one-window ()
  "When `aw-window-list' filters down to one window, `ace' does not prompt."
  (open-in-test--with-clean-frame
    (let* ((w1 (selected-window))
           (_w2 (split-window-right))
           (prompted nil)
           (orig-require (symbol-function 'require)))
      (cl-letf (((symbol-function 'require)
                 (lambda (feat &optional file noerror)
                   (if (eq feat 'ace-window)
                       'ace-window
                     (funcall orig-require feat file noerror))))
                ((symbol-function 'aw-window-list)
                 (lambda () (list w1)))
                ((symbol-function 'aw-select)
                 (lambda (&rest _) (setq prompted t) nil)))
        (should (eq (open-in-select-window-ace nil "Split") w1))
        (should-not prompted)))))

(ert-deftest open-in-test-ace-non-window-return-errors ()
  "If `aw-select' returns nil or a non-window, `open-in-select-window-ace' errors."
  (open-in-test--with-clean-frame
    (let* ((w1 (selected-window))
           (w2 (split-window-right))
           (orig-require (symbol-function 'require)))
      (cl-letf (((symbol-function 'require)
                 (lambda (feat &optional file noerror)
                   (if (eq feat 'ace-window)
                       'ace-window
                     (funcall orig-require feat file noerror))))
                ((symbol-function 'aw-window-list)
                 (lambda () (list w1 w2)))
                ((symbol-function 'aw-select)
                 (lambda (&rest _) 'not-a-window)))
        (should-error (open-in-select-window-ace nil "Split")
                      :type 'user-error)))))

(ert-deftest open-in-test-tab-from-side-window-skips-sidebar ()
  "Opening in a new tab while a side window is selected targets a non-side window."
  (open-in-test--with-clean-frame
    (let* ((initial-tabs (length (tab-bar-tabs)))
           (side-buf (generate-new-buffer " *open-in-side-tab*"))
           (target-buf (generate-new-buffer " *open-in-target-tab*"))
           (side-win (display-buffer-in-side-window side-buf '((side . left))))
           (tab-bar-new-tab-choice nil))
      (set-window-dedicated-p side-win t)
      (unwind-protect
          (progn
            (select-window side-win)
            (let ((dest (open-in 'tab (lambda () (switch-to-buffer target-buf)))))
              (should (window-live-p dest))
              (should-not (window-parameter dest 'window-side))
              (should (eq (window-buffer dest) target-buf))))
        (while (> (length (tab-bar-tabs)) initial-tabs)
          (tab-bar-close-tab))
        (when (window-live-p side-win)
          (delete-window side-win))
        (dolist (buf (list side-buf target-buf))
          (when (buffer-live-p buf)
            (kill-buffer buf)))))))

(ert-deftest open-in-test-defer-dead-target-fallback ()
  "A deferred split falls back to MRU window if its pre-selected target died."
  (open-in-test--with-clean-frame
    (let* ((_w1 (selected-window))
           (w2 (split-window-right))
           (scheduled nil))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (_time _repeat fn &rest args)
                   (push (cons fn args) scheduled)
                   nil)))
        (open-in 'below #'ignore :policy (lambda (_origin _prompt) w2) :defer t)
        (delete-window w2)
        (let* ((timer (pop scheduled))
               (dest (apply (car timer) (cdr timer))))
          (should (window-live-p dest))
          (should (= (length (window-list nil 'no-minibuf)) 2)))))))

(ert-deftest open-in-embark-test-org-heading-before-first-heading-errors ()
  "Looking up a heading before the first Org headline signals `user-error'."
  (with-temp-buffer
    (org-mode)
    (insert "#+TITLE: Preamble only\n\n* Later heading\n")
    (goto-char (point-min))
    (should-error (open-in-embark-org-heading-marker "Preamble")
                  :type 'user-error)))

(ert-deftest open-in-embark-test-org-link-non-org-and-killed-buffer ()
  "Org link adapter handles non-Org buffers and killed source buffers cleanly."
  (let ((global-called nil))
    (with-temp-buffer
      (cl-letf (((symbol-function 'org-open-at-point-global)
                 (lambda (&rest _) (setq global-called t))))
        (should-not (open-in-embark-target-org-link nil))
        (should global-called))))
  (let ((org-buf (generate-new-buffer " *open-in-dead-org*"))
        visit)
    (with-current-buffer org-buf
      (org-mode)
      (insert "[[id:dead-123][Dead]]\n")
      (goto-char (point-min))
      (setq visit (open-in-embark-target-org-link nil)))
    (kill-buffer org-buf)
    (should-error (funcall visit) :type 'user-error)))

(ert-deftest open-in-embark-test-dotted-alist-entry-preserved ()
  "A dotted-pair entry `(TYPE . MAP)' in `embark-keymap-alist' is preserved."
  (open-in-test--with-mock-embark
    (dlet ((user-dotted-map (make-sparse-keymap)))
      (push '(org-roam-node . user-dotted-map) embark-keymap-alist)
      (setq open-in-embark-keys '(("C-v" right)))
      (open-in-embark-mode 1)
      (should (equal (alist-get 'org-roam-node embark-keymap-alist)
                     '(open-in-embark-roam-node-map user-dotted-map)))
      (open-in-embark-mode -1)
      (should (equal (alist-get 'org-roam-node embark-keymap-alist)
                     '(user-dotted-map))))))

(provide 'open-in-test)

;;; open-in-test.el ends here
