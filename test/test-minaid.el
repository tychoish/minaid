;;; test-minaid.el --- ERT tests for minaid.el -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(let* ((test-file (or load-file-name buffer-file-name))
       (test-dir (file-name-directory test-file))
       (root (file-name-directory (directory-file-name test-dir))))
  (add-to-list 'load-path root))
(require 'cl-lib)
(require 'minaid)
(require 'comint)
(require 'message)
(require 'corfu-quick)

(defvar which-key-mode)
(defvar mu4e-compose-complete-addresses)
(defvar mu4e-compose-mode-hook)
(defvar marginalia-mode-hook nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Alias and Keymap Tests

(ert-deftest minaid-test/minaid-map-alias ()
  "Test that minaid-map aliases minaid-completion-map, and all keymaps are defined."
  (should (boundp 'minaid-completion-map))
  (should (boundp 'minaid-map))
  (should (eq minaid-map minaid-completion-map))
  (should (boundp 'minaid-consult-map))
  (should (boundp 'minaid-consult-search-map))
  (should (boundp 'minaid-global-map)))

(ert-deftest minaid-test/completion-bindings-installed ()
  "Test that completion bindings are registered top-level in minaid keymaps."
  (should (eq (keymap-lookup minaid-completion-map "TAB") #'completion-at-point))
  (should (eq (keymap-lookup minaid-completion-map "/") #'dabbrev-expand))
  (should (eq (keymap-lookup minaid-completion-map "c") #'dabbrev-completion))
  (should (eq (keymap-lookup minaid-completion-map "i") #'tempel-insert))
  (should (eq (keymap-lookup minaid-completion-map "t") #'tempel-insert))
  (should (eq (keymap-lookup minaid-completion-map "]") #'tempel-next))
  (should (eq (keymap-lookup minaid-completion-map "[") #'tempel-previous))
  (should (eq (keymap-lookup minaid-completion-map "RET") #'tempel-done))
  (should (eq (keymap-lookup minaid-completion-map "d") #'cape-dabbrev))
  (should (eq (keymap-lookup minaid-completion-map "h") #'cape-history))
  (should (eq (keymap-lookup minaid-completion-map "f") #'cape-file))
  (should (eq (keymap-lookup minaid-completion-map ";") #'minaid-corfu-at-point))
  ;; Search submap mounted under minaid-consult-map "s"
  (should (eq (keymap-lookup minaid-consult-map "s l") #'consult-line))
  (should (eq (keymap-lookup minaid-consult-map "s m") #'consult-line-multi))
  (should (eq (keymap-lookup minaid-consult-map "s k") #'consult-keep-lines))
  (should (eq (keymap-lookup minaid-consult-map "s f") #'consult-focus-lines))
  (should (eq (keymap-lookup minaid-consult-map "t") #'tempel-insert))
  (should (eq (keymap-lookup minaid-consult-map "h") #'consult-history))
  (should (eq (keymap-lookup minaid-consult-map "d") #'grepx-live-pwd))
  (should (eq (keymap-lookup minaid-consult-map "r") #'grepx-live))
  (should (eq (keymap-lookup minaid-consult-map "g") #'grepx-project))
  (should (eq (keymap-lookup minaid-consult-map "m") #'grepx-menu))
  (should (eq (keymap-lookup minaid-consult-map "f") #'consult-flyspell))
  (should (eq (keymap-lookup minaid-consult-map "c") #'consult-flycheck))
  (should (eq (keymap-lookup minaid-consult-search-map "l") #'consult-line))
  (should (eq (keymap-lookup minaid-consult-search-map "r") #'grepx-live))
  (should (eq (keymap-lookup minaid-consult-search-map "g") #'grepx-project))
  (should (eq (keymap-lookup minaid-consult-search-map "d") #'grepx-directory))
  (should (eq (keymap-lookup minaid-consult-search-map "?") #'grepx-menu))
  (should (eq (keymap-lookup minaid-global-map "C-.") #'embark-act))
  (should (eq (keymap-lookup minaid-global-map "C-x b") #'consult-buffer))
  (should (eq (keymap-lookup minaid-global-map "M-g r") #'grepx-live))
  (should (eq (keymap-lookup minaid-global-map "M-s r") #'grepx-live))
  (should (eq (keymap-lookup minaid-global-map "M-s g") #'grepx-project))
  (should (eq (keymap-lookup minaid-global-map "M-s d") #'grepx-directory))
  (should (eq (keymap-lookup minaid-global-map "M-s f") #'minaid-consult-find-at-point))
  (should (eq (keymap-lookup minaid-global-map "M-s m") #'grepx-menu)))

(ert-deftest minaid-test/corfu-quick-bindings-installed ()
  "Test that corfu-quick functions are bound and defined in corfu-map."
  (should (fboundp 'corfu-quick-jump))
  (should (fboundp 'corfu-quick-complete))
  (should (fboundp 'corfu-quick-insert))
  (let ((marginalia-mode-hook (remq #'nerd-icons-completion-marginalia-setup
                                     (copy-sequence marginalia-mode-hook)))
        (minaid-defer-corfu nil)
        (was-on minaid-mode))
    (unwind-protect
        (progn
          (unless was-on (minaid-mode 1))
          (should (eq (keymap-lookup corfu-map "C-j") #'corfu-quick-jump))
          (should (eq (keymap-lookup corfu-map "C-<tab>") #'corfu-quick-complete))
          (should (eq (keymap-lookup corfu-map "C-<return>") #'corfu-quick-insert)))
      (unless was-on
        (minaid-mode -1)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Mode Lifecycle Tests

(ert-deftest minaid-test/repeated-enable-preserves-original-settings ()
  "Enabling twice must not overwrite the state restored on disable."
  (let ((minaid-mode nil)
        (minaid--active nil)
        (enable-count 0)
        (disable-count 0))
    (cl-letf (((symbol-function 'minaid--enable)
               (lambda () (setq enable-count (1+ enable-count))))
              ((symbol-function 'minaid--disable)
               (lambda () (setq disable-count (1+ disable-count)))))
      (minaid-mode 1)
      (minaid-mode 1)
      (should (= enable-count 1))
      (minaid-mode -1)
      (minaid-mode -1)
      (should (= disable-count 1))
      (minaid-mode 1)
      (should (= enable-count 2)))))

(ert-deftest minaid-test/failed-enable-rolls-back ()
  "A failed activation tears down partial initialization and permits retry."
  (let ((minaid-mode nil)
        (minaid--active nil)
        cleaned)
    (cl-letf (((symbol-function 'minaid--enable)
               (lambda () (error "Activation failed")))
              ((symbol-function 'minaid--disable)
               (lambda () (setq cleaned t))))
      (should-error (minaid-mode 1))
      (should cleaned)
      (should-not minaid-mode)
      (should-not minaid--active))))

(ert-deftest minaid-test/early-enable-failure-preserves-xref ()
  "Actual teardown must preserve callbacks when setup fails before Consult."
  (require 'xref)
  (let ((minaid-mode nil)
        (minaid--active nil)
        (minaid--saved-xref-show-xrefs-function nil)
        (minaid--saved-xref-show-definitions-function nil)
        (xref-show-xrefs-function #'ignore)
        (xref-show-definitions-function #'ignore))
    (cl-letf (((symbol-function 'minaid--install-minibuffer-bindings)
               (lambda () (error "Invalid binding"))))
      (should-error (minaid-mode 1))
      (should-not minaid--active)
      (should (eq xref-show-xrefs-function #'ignore))
      (should (eq xref-show-definitions-function #'ignore)))))

(ert-deftest minaid-test/marginalia-does-not-control-completion-icons ()
  "Enabling minaid must not install a hook that toggles completion icons."
  (let ((marginalia-mode-hook nil)
        (was-on minaid-mode))
    (unwind-protect
        (progn
          (when was-on (minaid-mode -1))
          (minaid-mode 1)
          (should-not (memq #'nerd-icons-completion-marginalia-setup
                            marginalia-mode-hook)))
      (if was-on
          (progn (minaid-mode -1) (minaid-mode 1))
        (minaid-mode -1)))))

(ert-deftest minaid-test/completion-icons-handle-buffer-lifetime ()
  "Buffer icon lookup handles both live and killed candidates."
  (skip-unless (locate-library "nerd-icons-completion"))
  (require 'nerd-icons-completion)
  (let ((buffer (generate-new-buffer " *minaid-icon-test*")))
    (unwind-protect
        (let ((name (buffer-name buffer)))
          (cl-letf (((symbol-function 'nerd-icons-icon-for-buffer)
                     (lambda (&rest _) "live-icon")))
            (should (string-match-p "live-icon"
                                    (nerd-icons-completion-get-icon name 'buffer)))
            (kill-buffer buffer)
            (should (equal "" (nerd-icons-completion-get-icon name 'buffer)))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(defvar nerd-icons-completion-mode)
(defvar nerd-icons-xref-mode)

(ert-deftest minaid-test/anzu-search-state-is-buffer-local ()
  "Minaid isolates Anzu's cached search state between buffers."
  (let (localized)
    (cl-letf (((symbol-function 'make-variable-buffer-local)
               (lambda (symbol) (push symbol localized))))
      (minaid--configure-anzu-state))
    (should (memq 'anzu--cached-positions localized))
    (should (memq 'anzu--total-matched localized))
    (should (memq 'anzu--last-isearch-string localized))))

(ert-deftest minaid-test/isearch-enables-anzu ()
  "Repeated searches explicitly enable Anzu instead of toggling it."
  (let (calls)
    (cl-letf (((symbol-function 'anzu-mode)
               (lambda (arg) (push arg calls))))
      (minaid--isearch-enable-anzu)
      (minaid--isearch-enable-anzu)
      (should (equal calls '(1 1))))))

(ert-deftest minaid-test/xref-icons-follow-completion-mode ()
  "Synchronize xref icons to completion icons in both directions."
  (let ((nerd-icons-completion-mode t)
        (nerd-icons-xref-mode nil)
        (minaid--xref-icons-prior nil)
        (minaid--xref-icons-last nil)
        calls)
    (cl-letf (((symbol-function 'nerd-icons-xref-mode)
               (lambda (arg) (push arg calls) (setq nerd-icons-xref-mode (> arg 0)))))
      (minaid--sync-nerd-icons-xref)
      (setq nerd-icons-completion-mode nil)
      (minaid--sync-nerd-icons-xref)
      (should (equal calls '(-1 1))))))

(ert-deftest minaid-test/xref-icons-inactive-does-not-call-mode ()
  "Avoid loading an already inactive xref icon mode."
  (let ((nerd-icons-completion-mode nil)
        (nerd-icons-xref-mode nil)
        (minaid--xref-icons-prior nil)
        (minaid--xref-icons-last nil)
        calls)
    (cl-letf (((symbol-function 'nerd-icons-xref-mode)
               (lambda (arg) (push arg calls))))
      (minaid--sync-nerd-icons-xref)
      (minaid--restore-nerd-icons-xref)
      (should-not calls))))

(ert-deftest minaid-test/xref-icons-restore-prior-state ()
  "Restore the initial xref icon state after synchronization."
  (let ((nerd-icons-completion-mode t)
        (nerd-icons-xref-mode nil)
        (minaid--xref-icons-prior nil)
        (minaid--xref-icons-last nil))
    (cl-letf (((symbol-function 'nerd-icons-xref-mode)
               (lambda (arg) (setq nerd-icons-xref-mode (> arg 0)))))
      (minaid--sync-nerd-icons-xref)
      (should nerd-icons-xref-mode)
      (minaid--restore-nerd-icons-xref)
      (should-not nerd-icons-xref-mode)
      (setq nerd-icons-xref-mode t)
      (setq nerd-icons-completion-mode nil)
      (minaid--sync-nerd-icons-xref)
      (should-not nerd-icons-xref-mode)
      (minaid--restore-nerd-icons-xref)
      (should nerd-icons-xref-mode))))

(ert-deftest minaid-test/xref-icons-keep-independent-change ()
  "Do not overwrite an independently changed xref icon mode."
  (let ((nerd-icons-completion-mode t)
        (nerd-icons-xref-mode nil)
        (minaid--xref-icons-prior nil)
        (minaid--xref-icons-last nil))
    (cl-letf (((symbol-function 'nerd-icons-xref-mode)
               (lambda (arg) (setq nerd-icons-xref-mode (> arg 0)))))
      (minaid--sync-nerd-icons-xref)
      (setq nerd-icons-xref-mode nil)
      (minaid--restore-nerd-icons-xref)
      (should-not nerd-icons-xref-mode))))

(ert-deftest minaid-test/lifecycle-toggle ()
  "Test that enabling and disabling minaid-mode toggles settings symmetrically."
  (let ((marginalia-mode-hook (remq #'nerd-icons-completion-marginalia-setup
                                     (copy-sequence marginalia-mode-hook)))
        (minaid-defer-corfu nil)
        (was-on minaid-mode))
    (unwind-protect
        (progn
          (when was-on
            (minaid-mode -1))
          (let ((orig-styles completion-styles)
                (orig-overrides completion-category-overrides)
                (orig-xref-xrefs (and (boundp 'xref-show-xrefs-function) xref-show-xrefs-function))
                (orig-xref-defs (and (boundp 'xref-show-definitions-function) xref-show-definitions-function))
                (orig-marginalia-hooks (copy-sequence marginalia-mode-hook))
                (orig-corfu-hooks (copy-sequence corfu-mode-hook)))
            ;; Enable mode
            (minaid-mode 1)
            (should minaid-mode)
            (should global-corfu-mode)
            (should (equal completion-styles '(orderless basic)))
            (should (assq 'file completion-category-overrides))
            (should (eq xref-show-xrefs-function 'consult-xref))
            (should (eq xref-show-definitions-function 'consult-xref))
            (should (memq #'minaid-elisp-capf-setup emacs-lisp-mode-hook))
            (should (memq #'minaid-corfu-prog-mode-setup prog-mode-hook))
            (should (memq #'minaid-corfu-prog-mode-setup comint-mode-hook))
            (should (memq #'minaid-corfu-agent-shell-setup agent-shell-mode-hook))
            (should (memq #'minaid-load-abbrev-files abbrev-mode-hook))
            (should (memq #'minaid--isearch-enable-anzu (default-value 'isearch-mode-hook)))
            (should (memq #'minaid--sync-nerd-icons-xref nerd-icons-completion-mode-hook))
            (should (eq (lookup-key minaid-mode-map (kbd "C-.")) #'embark-act))

            ;; Disable mode
            (minaid-mode -1)
            (should-not minaid-mode)
            (should-not global-corfu-mode)
            (should (equal completion-styles orig-styles))
            (should (equal completion-category-overrides orig-overrides))
            (should (eq xref-show-xrefs-function orig-xref-xrefs))
            (should (eq xref-show-definitions-function orig-xref-defs))
            (should-not (memq #'minaid-elisp-capf-setup emacs-lisp-mode-hook))
            (should-not (memq #'minaid-corfu-prog-mode-setup prog-mode-hook))
            (should-not (memq #'minaid-corfu-prog-mode-setup comint-mode-hook))
            (should-not (memq #'minaid-corfu-agent-shell-setup agent-shell-mode-hook))
            (should-not (memq #'minaid-load-abbrev-files abbrev-mode-hook))
            (should-not (memq #'minaid--isearch-enable-anzu (default-value 'isearch-mode-hook)))
            (should-not (memq #'minaid--sync-nerd-icons-xref nerd-icons-completion-mode-hook))
            (should-not (memq #'corfu-history-mode corfu-mode-hook))
            (should-not (memq #'corfu-indexed-mode corfu-mode-hook))
            (should-not (memq #'corfu-popupinfo-mode corfu-mode-hook))))
      (if was-on
          (minaid-mode 1)
        (when minaid-mode
          (minaid-mode -1))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Capf Configuration & Dispatch Tests

(defun test--dummy-wrapper (inner)
  (lambda () (cons 'wrapped (funcall inner))))

(defun test--dummy-inner ()
  'test-result)

(ert-deftest minaid-test/enable-sets-tempel-path ()
  "Enabling `minaid-mode' points `tempel-path' at `minaid-tempel-directory'."
  (let ((marginalia-mode-hook (remq #'nerd-icons-completion-marginalia-setup
                                     (copy-sequence marginalia-mode-hook)))
        (was-on minaid-mode))
    (unwind-protect
        (let ((minaid-tempel-directory "/tmp/minaid-templates"))
          (minaid-mode -1)
          (minaid-mode 1)
          (should (equal tempel-path "/tmp/minaid-templates")))
      (if was-on
          (progn
            (minaid-mode -1)
            (minaid-mode 1))
        (minaid-mode -1)))))

(ert-deftest minaid-test/open-custom-template-file-uses-directory ()
  "The template opener visits `minaid-tempel-directory'."
  (let ((minaid-tempel-directory "/tmp/minaid-templates")
        (opened nil))
    (cl-letf (((symbol-function 'find-file) (lambda (f) (setq opened f))))
      (minaid-open-custom-template-file))
    (should (equal opened "/tmp/minaid-templates"))))

(ert-deftest minaid-test/dabbrev-settings-lifecycle ()
  "Test that minaid configures dabbrev ignore filters symmetrically."
  (require 'dabbrev)
  (let ((orig-regexps (copy-sequence dabbrev-ignored-buffer-regexps))
        (orig-modes (copy-sequence dabbrev-ignored-buffer-modes))
        (minaid--saved-dabbrev-settings nil))
    (minaid--configure-dabbrev)
    (should (member "\\` " dabbrev-ignored-buffer-regexps))
    (should (memq 'authinfo-mode dabbrev-ignored-buffer-modes))
    (should (memq 'doc-view-mode dabbrev-ignored-buffer-modes))
    (should (memq 'pdf-view-mode dabbrev-ignored-buffer-modes))
    (should (memq 'tags-table-mode dabbrev-ignored-buffer-modes))
    (minaid--restore-dabbrev)
    (should (equal dabbrev-ignored-buffer-regexps orig-regexps))
    (should (equal dabbrev-ignored-buffer-modes orig-modes))))

(ert-deftest minaid-test/abbrev-files-cache-and-load ()
  "Test that `minaid-load-abbrev-files' caches and reads definitions."
  (let* ((tmp-dir (make-temp-file "minaid-abbrev-" t))
         (abbrev-file (file-name-concat tmp-dir "test-abbrev.el"))
         (minaid-abbrev-files-cache (make-hash-table :test #'equal))
         (minaid--abbrev-dir-mtime-cache (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (with-temp-file abbrev-file
            (insert ";; test abbrev\n"))
          (should (minaid-should-read-abbrev-file-p abbrev-file))
          (minaid-load-abbrev-files tmp-dir)
          (should (map-contains-key minaid-abbrev-files-cache abbrev-file))
          (should-not (minaid-should-read-abbrev-file-p abbrev-file)))
      (delete-directory tmp-dir t))))

(ert-deftest minaid-test/enable-defers-abbrev-files ()
  "Enabling `minaid-mode' defers abbrev directory reads until `abbrev-mode'."
  (let* ((tmp-dir (make-temp-file "minaid-abbrev-defer-" t))
         (abbrev-file (file-name-concat tmp-dir "test-abbrev.el"))
         (minaid-abbrev-directory tmp-dir)
         (minaid-abbrev-files-cache (make-hash-table :test #'equal))
         (minaid--abbrev-dir-mtime-cache (make-hash-table :test #'equal))
         (read-count 0)
         (was-enabled (bound-and-true-p minaid-mode)))
    (unwind-protect
        (progn
          (with-temp-file abbrev-file
            (insert ";; test abbrev\n"))
          (when was-enabled (minaid-mode -1))
          (cl-letf (((symbol-function 'read-abbrev-file)
                     (lambda (&rest _) (cl-incf read-count))))
            (minaid-mode 1)
            (should (= read-count 0))
            (should (advice-member-p #'minaid--before-cape-abbrev 'cape-abbrev))
            (with-temp-buffer
              (abbrev-mode 1)
              (should (= read-count 1)))
            (with-temp-buffer
              (abbrev-mode 1)
              (should (= read-count 1)))))
      (minaid-mode -1)
      (when was-enabled (minaid-mode 1))
      (delete-directory tmp-dir t))))

(ert-deftest minaid-test/dabbrev-deferred-until-use ()
  "When `dabbrev' is unloaded, `minaid--configure-dabbrev' installs advice."
  (let ((minaid--saved-dabbrev-settings nil))
    (cl-letf (((symbol-function 'featurep)
               (lambda (feat &optional _sub)
                 (not (eq feat 'dabbrev)))))
      (unwind-protect
          (progn
            (minaid--configure-dabbrev)
            (should (advice-member-p #'minaid--before-dabbrev 'dabbrev-expand))
            (should (advice-member-p #'minaid--before-dabbrev 'dabbrev-completion))
            (should (advice-member-p #'minaid--before-dabbrev 'cape-dabbrev)))
        (minaid--restore-dabbrev)
        (should-not (advice-member-p #'minaid--before-dabbrev 'dabbrev-expand))))))

(ert-deftest minaid-test/minaid-cape-capf-wrapper ()
  "Test that minaid-cape-capf-wrapper wraps the inner function cleanly without macro expansion."
  (let ((wrapped (minaid-cape-capf-wrapper #'test--dummy-wrapper #'test--dummy-inner)))
    (should (functionp wrapped))
    (should (equal (funcall wrapped) '(wrapped . test-result)))))

(ert-deftest minaid-test/setup-capfs-elisp ()
  "Test setup-capfs in an emacs-lisp-mode buffer."
  (with-temp-buffer
    (emacs-lisp-mode)
    (minaid-elisp-capf-setup)
    (should (memq #'cape-elisp-symbol completion-at-point-functions))
    (should (memq #'tempel-complete completion-at-point-functions))
    (should (memq #'cape-dabbrev completion-at-point-functions))))

(ert-deftest minaid-test/setup-capfs-prog ()
  "Test setup-capfs in a prog-mode buffer."
  (with-temp-buffer
    (prog-mode)
    (minaid-prog-mode-capf-setup)
    (should (memq #'tempel-complete completion-at-point-functions))
    (should (memq #'cape-file completion-at-point-functions))
    (should (memq #'cape-dabbrev completion-at-point-functions))))

(ert-deftest minaid-test/setup-capfs-text ()
  "Test setup-capfs in a text-mode buffer."
  (with-temp-buffer
    (text-mode)
    (minaid-text-mode-capf-setup)
    (should (memq #'tempel-complete completion-at-point-functions))
    (should (memq #'cape-file completion-at-point-functions))
    (should (memq #'cape-dabbrev completion-at-point-functions))))

(ert-deftest minaid-test/mail-capfs-use-text-setup ()
  "Ordinary message buffers receive Minaid's text completion providers."
  (let ((message-mode-hook '(minaid-text-mode-capf-setup)))
    (with-temp-buffer
      (message-mode)
      (should (memq #'tempel-complete completion-at-point-functions))
      (should (memq #'cape-emoji completion-at-point-functions))
      (should (memq #'cape-file completion-at-point-functions)))))

(ert-deftest minaid-test/text-capfs-accept-dictionary-lists-and-functions ()
  "Text mode accepts dictionary sources used by derived mail modes."
  (seq-do
   (lambda (value)
     (let ((cape-dict-file value))
       (with-temp-buffer
         (minaid-text-mode-capf-setup)
         (should (memq #'cape-dict completion-at-point-functions)))))
   (list (list (symbol-file 'minaid-mode))
         (lambda () (error "Must not resolve eagerly")))))

(ert-deftest minaid-test/mu4e-capfs-follow-address-completion-setting ()
  "Mu4e contacts are present only when its completion option is enabled."
  (skip-unless (locate-library "mu4e-compose"))
  (require 'mu4e-compose)
  (seq-do
   (lambda (enabled)
     (let ((text-mode-hook '(minaid-text-mode-capf-setup))
           (message-mode-hook '(minaid-text-mode-capf-setup))
           (mu4e-compose-mode-hook '(minaid-mu4e-capf-setup))
           (mu4e-compose-complete-addresses enabled))
       (with-temp-buffer
         (mu4e-compose-mode)
         (minaid-setup-capfs)
         (should (memq #'cape-emoji completion-at-point-functions))
         (should (memq #'tempel-complete completion-at-point-functions))
         (should-not (memq #'mu4e--compose-complete-contact-field
                           completion-at-point-functions))
         (should (eq enabled (not (symbolp (car completion-at-point-functions))))))))
   '(t nil)))

(ert-deftest minaid-test/mu4e-capfs-enforce-contact-prefix-length ()
  "The mu4e contact provider starts completing at four characters."
  (let ((mu4e-compose-complete-addresses t))
    (with-temp-buffer
      (insert "abc")
      (cl-letf (((symbol-function 'mu4e--compose-complete-contact-field)
                 (lambda () (list (point-min) (point) '("abcd")))))
        (minaid-mu4e-capf-setup)
        (should-not (funcall (car completion-at-point-functions)))
        (insert "d")
        (should (funcall (car completion-at-point-functions)))))))

(ert-deftest minaid-test/mail-capfs-lifecycle-and-manual-setup ()
  "Minaid registers and removes mail hooks and dispatches mu4e buffers."
  (let ((message-mode-hook nil)
        (mu4e-compose-mode-hook nil)
        (was-on minaid-mode))
    (when was-on (minaid-mode -1))
    (minaid-mode 1)
    (unwind-protect
        (progn
          (should (memq #'minaid-text-mode-capf-setup message-mode-hook))
          (should (memq #'minaid-mu4e-capf-setup mu4e-compose-mode-hook))
          (with-temp-buffer
            (message-mode)
            (minaid-setup-capfs)
            (should (memq #'cape-emoji completion-at-point-functions))))
      (minaid-mode -1)
      (unless was-on
        (should-not (memq #'minaid-text-mode-capf-setup message-mode-hook))
        (should-not (memq #'minaid-mu4e-capf-setup mu4e-compose-mode-hook)))
      (when was-on (minaid-mode 1)))))

(ert-deftest minaid-test/setup-capfs-eglot-minor-mode-detection ()
  "Test that setup-capfs detects bound-and-true-p eglot--managed-mode."
  (with-temp-buffer
    (prog-mode)
    (setq-local eglot--managed-mode t)
    (minaid-setup-capfs)
    ;; Should have configured eglot capf, not plain prog-mode capf
    (should (assq 'completion-category-defaults (buffer-local-variables)))
    (should (functionp (car completion-at-point-functions)))
    (should (memq #'cape-dabbrev completion-at-point-functions))))

(ert-deftest minaid-test/eglot-capf-setup-cape-wrap-buster ()
  "Test that minaid-eglot-capf-setup wraps eglot-completion-at-point directly."
  (with-temp-buffer
    (minaid-eglot-capf-setup)
    (should completion-at-point-functions)
    ;; The first function is either eglot-completion-at-point or a cape-wrap-buster closure
    (let ((first-capf (car completion-at-point-functions)))
      (should (functionp first-capf)))))

(ert-deftest minaid-test/tempel-key-legend-lifecycle ()
  "Show the field map while a template is active and stop after it ends."
  (require 'tempel)
  (with-temp-buffer
    (let ((minaid-mode t)
          (which-key-mode t)
          (shown 0)
          (had-advice (advice-member-p #'minaid--tempel-legend-start 'tempel--insert)))
      (unwind-protect
          (progn
            (advice-add 'tempel--insert :after #'minaid--tempel-legend-start)
      (cl-letf (((symbol-function 'which-key--popup-showing-p) (lambda () nil))
                ((symbol-function 'which-key-show-keymap)
                 (lambda (map no-paging)
                   (should (eq map 'tempel-map))
                   (should no-paging)
                   (setq shown (1+ shown)))))
        (minaid--tempel-legend-start '(p "first" n (p "second")) nil)
        (should (= shown 0))
        (tempel--insert '((p "first") " " (p "second")) nil)
        (should (= shown 1))
        (should (memq #'minaid--tempel-legend-update post-command-hook))
        (minaid--tempel-legend-update)
        (should (= shown 2))
        (tempel-done)
        (minaid--tempel-legend-update)
        (should-not (memq #'minaid--tempel-legend-update post-command-hook))))
        (unless had-advice
          (advice-remove 'tempel--insert #'minaid--tempel-legend-start))))))

(ert-deftest minaid-test/eglot-prefers-eglot-bounds ()
  "Preserve Eglot's start and candidates when Tempel's start differs."
  (require 'tempel)
  (with-temp-buffer
    (insert "x.fo")
    (cl-letf (((symbol-function 'eglot-completion-at-point)
               (lambda () (list 3 (point) '("fooLsp"))))
              ((symbol-function 'tempel--templates)
               (lambda () '((x.fooTemplate "expanded")))))
      (minaid-eglot-capf-setup)
      (let ((capf (funcall (car completion-at-point-functions))))
        (should (= (car capf) 3))
        (should (member "fooLsp" (all-completions "fo" (nth 2 capf))))))))

(ert-deftest minaid-test/eglot-falls-through-when-eglot-nil ()
  "Return nil from the Eglot super Capf when Eglot returns nil."
  (require 'tempel)
  (with-temp-buffer
    (insert "fo")
    (cl-letf (((symbol-function 'eglot-completion-at-point)
               (lambda () nil))
              ((symbol-function 'tempel--templates)
               (lambda () '((fooTemplate "expanded")))))
      (minaid-eglot-capf-setup)
      (should-not (funcall (car completion-at-point-functions)))
      (should (memq #'tempel-complete completion-at-point-functions)))))

(ert-deftest minaid-test/eglot-offers-and-expands-tempel-candidates ()
  "Combine Eglot candidates before expandable Tempel templates."
  (require 'tempel)
  (with-temp-buffer
    (insert "fo")
    (cl-letf (((symbol-function 'eglot-completion-at-point)
               (lambda () (list 1 (point) '("fooLsp"))))
              ((symbol-function 'tempel--templates)
               (lambda () '((fooTemplate "expanded")))))
      (minaid-eglot-capf-setup)
      (let* ((capf (funcall (car completion-at-point-functions)))
             (candidates (all-completions "fo" (nth 2 capf))))
        (should (equal candidates '("fooLsp" "fooTemplate")))
        (should (eq (plist-get (nthcdr 3 capf) :display-sort-function) #'identity))
        (delete-region 1 (point))
        (insert "fooTemplate")
        (funcall (plist-get (nthcdr 3 capf) :exit-function) "fooTemplate" 'finished)
        (should (equal (buffer-string) "expanded"))))))

(ert-deftest minaid-test/setup-capfs-non-file-buffer-error ()
  "Test that setup-capfs signals user-error when buffer is not visiting a file."
  (with-temp-buffer
    ;; Fundamental-mode buffer without a file
    (setq-local buffer-file-name nil)
    (should-error (minaid-setup-capfs) :type 'user-error)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Corfu Hook Tests

(ert-deftest minaid-test/corfu-mode-prefixes ()
  "Test corfu auto prefixes in text vs prog modes."
  (with-temp-buffer
    (minaid-corfu-text-mode-setup)
    (should (= corfu-auto-prefix 2)))
  (with-temp-buffer
    (minaid-corfu-prog-mode-setup)
    (should (= corfu-auto-prefix 3))))

(ert-deftest minaid-test/corfu-agent-shell-setup ()
  "Test that agent-shell corfu setup configures corfu, capfs, abbrev, and flyspell."
  (with-temp-buffer
    (let (flyspell-argument)
      (cl-letf (((symbol-function 'flyspell-mode)
                 (lambda (arg) (setq flyspell-argument arg))))
        (minaid-corfu-agent-shell-setup))
      (should corfu-mode)
      (should-not corfu-auto)
      (should corfu-quit-no-match)
      (should corfu-quit-at-boundary)
      (should abbrev-mode)
      (should visual-line-mode)
      (should (memq #'cape-dabbrev completion-at-point-functions))
      (should (memq #'tempel-complete completion-at-point-functions))
      (should (memq #'cape-file completion-at-point-functions))
      (should (equal flyspell-argument 1))
      (should (local-variable-p 'flyspell-generic-check-word-predicate))
      (should (eq flyspell-generic-check-word-predicate #'minaid--agent-shell-flyspell-verify)))))

(ert-deftest minaid-test/agent-shell-flyspell-verify ()
  "Test that agent-shell flyspell verification predicate ignores commands and mentions."
  (with-temp-buffer
    (insert "hello /commit @path/to/file normal")
    (goto-char (point-min))
    (search-forward "hello")
    (should (minaid--agent-shell-flyspell-verify))
    (search-forward "commit")
    (should-not (minaid--agent-shell-flyspell-verify))
    (search-forward "to")
    (should-not (minaid--agent-shell-flyspell-verify))
    (search-forward "file")
    (should-not (minaid--agent-shell-flyspell-verify))
    (search-forward "normal")
    (should (minaid--agent-shell-flyspell-verify))))

(ert-deftest minaid-test/corfu-orgx-capture-shell-setup ()
  "Test that orgx-capture-shell corfu setup configures corfu, capfs, abbrev, and visual line."
  (with-temp-buffer
    (minaid-corfu-orgx-capture-shell-setup)
    (should corfu-mode)
    (should corfu-auto)
    (should (= corfu-auto-prefix 1))
    (should abbrev-mode)
    (should visual-line-mode)
    (should (memq #'cape-dabbrev completion-at-point-functions))
    (should (memq #'tempel-complete completion-at-point-functions))
    (should (memq #'cape-file completion-at-point-functions))))

(ert-deftest minaid-test/corfu-enabled-in-all-buffers ()
  "Test that minaid-mode enables corfu in text, prog, fundamental, comint buffers."
  (let ((noninteractive nil)
        (marginalia-mode-hook (remq #'nerd-icons-completion-marginalia-setup
                                     (copy-sequence marginalia-mode-hook)))
        (was-on minaid-mode))
    (unwind-protect
        (progn
          (unless was-on (minaid-mode 1))
          (dolist (mode '(fundamental-mode text-mode prog-mode comint-mode))
            (let ((buf (generate-new-buffer (format "test-corfu-%s" mode))))
              (unwind-protect
                  (with-current-buffer buf
                    (funcall mode)
                    (should corfu-mode))
                (kill-buffer buf)))))
      (unless was-on
        (minaid-mode -1)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Completion In-Region Wrapper Tests

(ert-deftest minaid-test/minaid-corfu-at-point-handler ()
  "Test that corfu-at-point binds completion-in-region-function."
  (let ((invoked nil))
    (cl-letf (((symbol-function 'completion-at-point)
               (lambda ()
                 (setq invoked completion-in-region-function))))
      (minaid-corfu-at-point)
      (should (eq invoked #'corfu--in-region)))))

(ert-deftest minaid-test/minaid-consult-at-point-handler ()
  "Test that consult-at-point binds completion-in-region-function."
  (let ((invoked nil))
    (cl-letf (((symbol-function 'completion-at-point)
               (lambda ()
                 (setq invoked completion-in-region-function))))
      (minaid-consult-at-point)
      (should (eq invoked #'consult-completion-in-region)))))


(ert-deftest minaid-test/minibuffer-and-isearch-bindings ()
  "Test that minaid binds built-in isearch-mode-map at top level."
  (should (eq (lookup-key isearch-mode-map (kbd "M-e")) #'consult-isearch-history))
  (should (eq (lookup-key isearch-mode-map (kbd "M-s e")) #'consult-isearch-history))
  (should (eq (lookup-key isearch-mode-map (kbd "M-s l")) #'consult-line))
  (should (eq (lookup-key isearch-mode-map (kbd "M-s L")) #'consult-line-multi)))

(ert-deftest minaid-test/hud-docs-map-bindings-in-hud-mode ()
  "Test that hud-docs-map in hud-mode binds documentation commands when hud-mode is present."
  (if (require 'hud-mode nil t)
      (progn
        (should (eq (lookup-key hud-docs-map "i") #'consult-info))
        (should (eq (lookup-key hud-docs-map "m") #'consult-man))
        (should (eq (lookup-key hud-docs-map "a") #'consult-eglot-symbols)))
    (ert-skip "hud-mode not available in load-path")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Minibuffer binding ownership

(defmacro minaid-test--with-clean-minibuffer-map (&rest body)
  "Run BODY with a scratch `minibuffer-local-map' and fresh saved state."
  (declare (indent 0))
  `(let ((minibuffer-local-map (make-sparse-keymap))
         (minaid--saved-minibuffer-bindings nil))
     ,@body))

(ert-deftest minaid-test/minibuffer-bindings-not-set-by-load ()
  "Loading minaid alone leaves minibuffer-local-map bindings unchanged."
  (let* ((emacs (expand-file-name invocation-name invocation-directory))
         (root (file-name-directory (locate-library "minaid")))
         (form "(princ (mapcar (lambda (k) (keymap-lookup minibuffer-local-map k)) '(\"C-g\" \"C-l\" \"C-c a\" \"M-s\" \"M-r\")))")
         (run (lambda (&rest args)
                (with-output-to-string
                  (with-current-buffer standard-output
                    (apply #'call-process emacs nil t nil "--batch" "-Q"
                           (append (list "-L" root)
                                   (seq-mapcat (lambda (dir) (list "-L" dir))
                                               (seq-filter #'stringp load-path))
                                   args (list "--eval" form))))))))
    (should (equal (funcall run)
                   (funcall run "--eval" "(require 'minaid)")))))

(ert-deftest minaid-test/minibuffer-bindings-round-trip ()
  "Install sets the contract; restore brings back prior definitions."
  (minaid-test--with-clean-minibuffer-map
    (keymap-set minibuffer-local-map "C-g" #'ignore)
    (keymap-set minibuffer-local-map "C-c a" #'ignore)
    (minaid--install-minibuffer-bindings)
    (should (eq (keymap-lookup minibuffer-local-map "C-g") #'minibuffer-keyboard-quit))
    (should (eq (keymap-lookup minibuffer-local-map "C-l") #'backward-kill-word))
    (should (eq (keymap-lookup minibuffer-local-map "C-c a") #'marginalia-cycle))
    (minaid--restore-minibuffer-bindings)
    (should (eq (keymap-lookup minibuffer-local-map "C-g") #'ignore))
    (should (eq (keymap-lookup minibuffer-local-map "C-c a") #'ignore))
    (should-not (keymap-lookup minibuffer-local-map "C-l"))
    (should-not (keymap-lookup minibuffer-local-map "M-s"))
    (should-not minaid--saved-minibuffer-bindings)))

(ert-deftest minaid-test/minibuffer-bindings-no-double-ownership ()
  "A second install must not overwrite the saved prior definitions."
  (minaid-test--with-clean-minibuffer-map
    (keymap-set minibuffer-local-map "C-l" #'ignore)
    (minaid--install-minibuffer-bindings)
    (minaid--install-minibuffer-bindings)
    (minaid--restore-minibuffer-bindings)
    (should (eq (keymap-lookup minibuffer-local-map "C-l") #'ignore))
    (should (= 1 (length (seq-filter (lambda (b) (equal (car b) "C-c a"))
                                     minaid-minibuffer-bindings))))))

(ert-deftest minaid-test/minibuffer-quit-once ()
  "C-g is the standard quit command, invoked exactly once (matches hud wrapper)."
  (minaid-test--with-clean-minibuffer-map
    (minaid--install-minibuffer-bindings)
    (let ((calls nil)
          (command (keymap-lookup minibuffer-local-map "C-g")))
      (should (eq command #'minibuffer-keyboard-quit))
      (cl-letf (((symbol-function 'minibuffer-keyboard-quit)
                 (lambda () (push 'quit calls))))
        (funcall command))
      (should (equal calls '(quit))))))

(ert-deftest minaid-test/kill-transform-rejects-empty ()
  "Empty strings should be rejected by `minaid--kill-transform-reject-empty'."
  (should-not (minaid--kill-transform-reject-empty ""))
  (should (equal (minaid--kill-transform-reject-empty "hello") "hello")))

(ert-deftest minaid-test/minibuffer-and-completion-settings-lifecycle ()
  "Settings managed by `minaid-mode' are applied on enable and restored on teardown."
  (let ((marginalia-mode-hook (remq #'nerd-icons-completion-marginalia-setup
                                     (copy-sequence marginalia-mode-hook)))
        (was-on minaid-mode))
    (unwind-protect
        (progn
          (when was-on
            (minaid-mode -1))
          (let ((saved-recursive enable-recursive-minibuffers)
                (saved-cycle completion-cycle-threshold)
                (saved-ignore completion-ignore-case)
                (saved-buf-ignore read-buffer-completion-ignore-case)
                (saved-file-ignore read-file-name-completion-ignore-case)
                (saved-pred read-extended-command-predicate)
                (saved-ispell-bound (boundp 'text-mode-ispell-word-completion))
                (saved-ispell (and (boundp 'text-mode-ispell-word-completion)
                                   (symbol-value 'text-mode-ispell-word-completion)))
                (saved-props minibuffer-prompt-properties)
                (saved-kill-transform (and (boundp 'kill-transform-function) kill-transform-function)))
            (minaid--configure-minibuffer)
            (should (eq enable-recursive-minibuffers t))
            (should (equal minibuffer-prompt-properties '(read-only t cursor-intangible t face minibuffer-prompt)))
            (should (eq text-mode-ispell-word-completion nil))
            (should (= completion-cycle-threshold 2))
            (should (eq completion-ignore-case t))
            (should (eq read-buffer-completion-ignore-case t))
            (should (eq read-file-name-completion-ignore-case t))
            (should (eq read-extended-command-predicate #'command-completion-default-include-p))
            (should (functionp kill-transform-function))
            (should-not (funcall kill-transform-function ""))
            (should (equal (funcall kill-transform-function "valid") "valid"))
            (minaid--restore-minibuffer)
            (should (eq enable-recursive-minibuffers saved-recursive))
            (should (eq completion-cycle-threshold saved-cycle))
            (should (eq completion-ignore-case saved-ignore))
            (should (eq read-buffer-completion-ignore-case saved-buf-ignore))
            (should (eq read-file-name-completion-ignore-case saved-file-ignore))
            (should (eq read-extended-command-predicate saved-pred))
            (should (eq (boundp 'text-mode-ispell-word-completion) saved-ispell-bound))
            (when saved-ispell-bound
              (should (eq (symbol-value 'text-mode-ispell-word-completion) saved-ispell)))
            (should (equal minibuffer-prompt-properties saved-props))
            (should (eq (and (boundp 'kill-transform-function) kill-transform-function)
                        saved-kill-transform))))
      (if was-on
          (minaid-mode 1)
        (when minaid-mode
          (minaid-mode -1))))))

(ert-deftest minaid-test/ispell-setting-boundness-lifecycle ()
  "Restore the Ispell setting whether it was initially bound or unbound."
  (let* ((symbol 'text-mode-ispell-word-completion)
         (originally-bound (boundp symbol))
         (original-value (and originally-bound (symbol-value symbol)))
         (minaid-text-mode-ispell-word-completion nil)
         (minaid--saved-minibuffer-settings nil))
    (unwind-protect
        (dolist (initially-bound '(nil t))
          (if initially-bound
              (set symbol 'original-value)
            (makunbound symbol))
          (minaid--configure-minibuffer)
          (should (boundp symbol))
          (should-not (symbol-value symbol))
          (minaid--restore-minibuffer)
          (should (eq (boundp symbol) initially-bound))
          (when initially-bound
            (should (eq (symbol-value symbol) 'original-value))))
      (minaid--restore-minibuffer)
      (if originally-bound
          (set symbol original-value)
        (makunbound symbol)))))

(ert-deftest minaid-test/lazy-ui-one-shot-activation ()
  "Defer Corfu, Vertico, Multiform, and Marginalia via one-shot triggers."
  (let ((was-on (bound-and-true-p minaid-mode))
        (minaid-defer-corfu t)
        (global-corfu-mode nil)
        (vertico-mode nil)
        (vertico-multiform-mode nil)
        (marginalia-mode nil)
        (minaid--saved-completing-read-function nil))
    (unwind-protect
        (progn
          (when was-on
            (minaid-mode -1))
          (minaid-mode 1)
          (should-not (bound-and-true-p global-corfu-mode))
          (should (memq #'minaid--activate-corfu after-change-major-mode-hook))
          (should (memq #'minaid--activate-corfu pre-command-hook))
          (should-not vertico-mode)
          (should-not vertico-multiform-mode)
          (should-not marginalia-mode)
          (should (eq completing-read-function #'minaid--completing-read-init))
          (should (advice-member-p #'minaid--activate-marginalia 'corfu--in-region))
          (should (memq #'minaid--activate-vertico minibuffer-setup-hook))

          ;; First major-mode change activates Corfu once
          (run-hooks 'after-change-major-mode-hook)
          (should global-corfu-mode)
          (should-not (memq #'minaid--activate-corfu after-change-major-mode-hook))
          (should-not (memq #'minaid--activate-corfu pre-command-hook))

          ;; Corfu activation enables Marginalia once without enabling Vertico
          (cl-letf (((symbol-function 'marginalia-mode)
                     (lambda (arg) (setq marginalia-mode (> arg 0)))))
            (minaid--activate-marginalia))
          (should marginalia-mode)
          (should-not vertico-mode)
          (should-not (advice-member-p #'minaid--activate-marginalia 'corfu--in-region))

          ;; First minibuffer access restores completing-read-function and arms Vertico
          (let ((orig-reader (lambda (&rest _) "chosen")))
            (setq minaid--saved-completing-read-function (cons t orig-reader))
            (should (equal (completing-read "Pick: " '("chosen")) "chosen"))
            (should (eq completing-read-function orig-reader)))
          (should vertico-mode)
          (should-not (memq #'minaid--activate-vertico minibuffer-setup-hook))

          ;; First Vertico use activates vertico-multiform once
          (should (advice-member-p #'minaid--activate-vertico-multiform 'vertico--advice))
          (minaid--activate-vertico-multiform)
          (should vertico-multiform-mode)
          (should-not (advice-member-p #'minaid--activate-vertico-multiform 'vertico--advice)))
      (minaid-mode -1)
      (should-not (memq #'minaid--activate-corfu after-change-major-mode-hook))
      (should-not (advice-member-p #'minaid--activate-marginalia 'corfu--in-region))
      (should-not (memq #'minaid--activate-vertico minibuffer-setup-hook))
      (when was-on
        (minaid-mode 1)))))

(ert-deftest minaid-test/disable-before-lazy-activation-restores-reader ()
  "Disabling `minaid-mode' before minibuffer use restores `completing-read-function'."
  (let ((was-on (bound-and-true-p minaid-mode))
        (completing-read-function #'completing-read-default)
        (minaid--saved-completing-read-function nil))
    (unwind-protect
        (progn
          (when was-on
            (minaid-mode -1))
          (let ((minaid-defer-corfu t)
                (global-corfu-mode nil)
                (vertico-mode nil)
                (vertico-multiform-mode nil)
                (marginalia-mode nil))
            (minaid-mode 1)
            (should (eq completing-read-function #'minaid--completing-read-init))
            (should (memq #'minaid--activate-corfu after-change-major-mode-hook))
            (minaid-mode -1)
            (should (eq completing-read-function #'completing-read-default))
            (should-not minaid--saved-completing-read-function)
            (should-not (memq #'minaid--activate-corfu after-change-major-mode-hook))
            (should-not (memq #'minaid--activate-corfu pre-command-hook))
            (should-not (advice-member-p #'minaid--activate-marginalia 'corfu--in-region))
            (should-not (memq #'minaid--activate-vertico minibuffer-setup-hook))))
      (when was-on
        (minaid-mode 1)))))

(provide 'test-minaid)
;;; test-minaid.el ends here
