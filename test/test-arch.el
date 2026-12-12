;;; arch-test.el --- Tests for arch.el -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; ERT tests for the arch package management module.

;;; Code:

(require 'ert)
(load (expand-file-name "test-helper"
                        (file-name-directory (or load-file-name buffer-file-name))))
(require 'arch)

(ert-deftest arch-test-list-mode-setup-options ()
  "List setup applies its options and refreshes a warm cache immediately."
  (let ((arch-after-install-hook nil)
        (arch-after-upgrade-hook nil)
        (arch-after-remove-hook nil)
        (arch-after-upgrade-all-hook nil)
        (arch--cache-populated-p nil)
        (arch--info-cache (make-hash-table :test #'equal))
        (arch--list-cache-timer nil)
        (arch-list-populate-cache t)
        (arch-list-enable-notifications t)
        (arch--list-notification-buffers nil)
        (arch--list-notification-hooks-added nil)
        (calls 0)
        (original (symbol-function 'arch--populate-cache)))
    (unwind-protect
        (progn
          (setf (map-elt arch--info-cache "cached") '(name "cached"))
          (fset 'arch--populate-cache
                (lambda () (setq calls (1+ calls) arch--cache-populated-p t)))
          (with-temp-buffer
            (arch-list-mode)
            (should (memq #'arch-alert-after-install arch-after-install-hook))
            (fundamental-mode))
          (with-temp-buffer (arch-list-mode) (fundamental-mode))
          (should (= calls 2))
          (should-not (memq #'arch-alert-after-install arch-after-install-hook))
          (setq arch-list-enable-notifications nil
                arch-list-populate-cache nil
                arch--cache-populated-p nil)
          (setq arch-after-install-hook nil)
          (with-temp-buffer (arch-list-mode))
          (should (= calls 2))
          (should-not (memq #'arch-alert-after-install arch-after-install-hook)))
      (fset 'arch--populate-cache original))))

(ert-deftest arch-test-cold-list-cache-populates-once-on-timer ()
  "Cold list refreshes defer cache population and redraw after the timer."
  (let ((arch--info-cache (make-hash-table :test #'equal))
        (arch--cache-populated-p nil)
        (arch--list-cache-timer nil)
        (arch-list-populate-cache t)
        (arch-list-enable-notifications nil)
        (arch--list-notification-buffers nil)
        (arch--list-notification-hooks-added nil)
        (scheduled 0)
        (populated 0)
        (listed 0)
        (original-timer (symbol-function 'run-with-idle-timer))
        (original-populate (symbol-function 'arch--populate-cache)))
    (unwind-protect
        (progn
          (fset 'run-with-idle-timer
                (lambda (&rest _) (setq scheduled (1+ scheduled)) 'scheduled))
          (fset 'arch--populate-cache
                (lambda () (setq populated (1+ populated) arch--cache-populated-p t)))
          (with-temp-buffer
            (arch-list-mode)
            (setq arch--list-backend
                  (arch-backend--make
                   :foreign-fn (lambda () (make-hash-table :test #'equal))
                   :upgradeable-fn (lambda () (make-hash-table :test #'equal))
                   :list-fn (lambda () (setq listed (1+ listed)) nil)))
            (arch--list-setup)
            (arch-list-refresh)
            (should (= scheduled 1))
            (should (= populated 0))
            (arch--list-populate-cache)
            (should (= populated 1))
            (should (= listed 2))
            (should-not arch--list-cache-timer)))
      (fset 'run-with-idle-timer original-timer)
      (fset 'arch--populate-cache original-populate))))

(ert-deftest arch-test-cache-drop-cancels-pending-population ()
  "Dropping the cache cancels the pending automatic population."
  (let ((arch--info-cache (make-hash-table :test #'equal))
        (arch--list-cache-timer 'scheduled)
        (arch-depgraph--cache (make-hash-table :test #'equal))
        (original (symbol-function 'cancel-timer))
        cancelled)
    (unwind-protect
        (progn
          (fset 'cancel-timer (lambda (timer) (setq cancelled timer)))
          (arch-cache-drop)
          (should (eq cancelled 'scheduled))
          (should-not arch--list-cache-timer))
      (fset 'cancel-timer original))))

(ert-deftest arch-test-cache-population-cancels-pending-timer ()
  "An explicit cache population prevents a redundant timer run."
  (let ((arch--backends (make-hash-table :test #'equal))
        (arch-default-backend "test")
        (arch--cache-populated-p nil)
        (arch--list-cache-timer 'scheduled)
        (original (symbol-function 'cancel-timer))
        cancelled populated)
    (arch-register-backend
     (arch-backend--make :name "test" :populate-cache-fn (lambda () (setq populated t))))
    (unwind-protect
        (progn
          (fset 'cancel-timer (lambda (timer) (setq cancelled timer)))
          (arch--populate-cache)
          (should (eq cancelled 'scheduled))
          (should populated)
          (should arch--cache-populated-p)
          (should-not arch--list-cache-timer))
      (fset 'cancel-timer original))))

(ert-deftest arch-test-list-notifications-follow-buffer-lifecycle ()
  "Keep automatic hooks until the last list buffer leaves or is killed."
  (let ((arch-after-install-hook '(arch-alert-after-install))
        (arch-after-upgrade-hook nil)
        (arch-after-remove-hook nil)
        (arch-after-upgrade-all-hook nil)
        (arch-list-populate-cache nil)
        (arch-list-enable-notifications t)
        (arch--list-notification-buffers nil)
        (arch--list-notification-hooks-added nil)
        (first (generate-new-buffer " *arch-test-list-1*"))
        (second (generate-new-buffer " *arch-test-list-2*")))
    (unwind-protect
        (progn
          (with-current-buffer first (arch-list-mode))
          (with-current-buffer second (arch-list-mode))
          (should (memq #'arch-alert-after-upgrade arch-after-upgrade-hook))
          (with-current-buffer first (fundamental-mode))
          (should (memq #'arch-alert-after-upgrade arch-after-upgrade-hook))
          (kill-buffer second)
          (should-not (memq #'arch-alert-after-upgrade arch-after-upgrade-hook))
          (should (memq #'arch-alert-after-install arch-after-install-hook))
          (should-not arch--list-notification-buffers))
      (when (buffer-live-p first) (kill-buffer first))
      (when (buffer-live-p second) (kill-buffer second)))))

(ert-deftest arch-test-list-setup-disables-current-buffer-notifications ()
  "Reapplying list setup with notifications disabled releases its hooks."
  (let ((arch-after-install-hook nil)
        (arch-after-upgrade-hook nil)
        (arch-after-remove-hook nil)
        (arch-after-upgrade-all-hook nil)
        (arch-list-populate-cache nil)
        (arch-list-enable-notifications t)
        (arch--list-notification-buffers nil)
        (arch--list-notification-hooks-added nil))
    (with-temp-buffer
      (arch-list-mode)
      (should (memq #'arch-alert-after-install arch-after-install-hook))
      (setq arch-list-enable-notifications nil)
      (arch--list-setup)
      (should-not (memq #'arch-alert-after-install arch-after-install-hook))
      (should-not arch--list-notification-buffers))))

(ert-deftest arch-test-manual-notifications-survive-list-mode ()
  "Explicitly enabled notifications remain after the list buffer exits."
  (let ((arch-after-install-hook nil)
        (arch-after-upgrade-hook nil)
        (arch-after-remove-hook nil)
        (arch-after-upgrade-all-hook nil)
        (arch-list-populate-cache nil)
        (arch-list-enable-notifications t)
        (arch--list-notification-buffers nil)
        (arch--list-notification-hooks-added nil))
    (with-temp-buffer
      (arch-list-mode)
      (arch-enable-desktop-notifications)
      (fundamental-mode))
    (should (memq #'arch-alert-after-install arch-after-install-hook))
    (should (memq #'arch-alert-after-upgrade-all arch-after-upgrade-all-hook))))

(ert-deftest arch-test-notify-alert-and-fallback ()
  "Notifications use alert when possible and fall back when it fails."
  (let ((original-alert (and (fboundp 'alert) (symbol-function 'alert)))
        (original-message (symbol-function 'message))
        seen)
    (unwind-protect
        (progn
          (fset 'alert (lambda (text &rest _) (setq seen (list 'alert text))))
          (fset 'message (lambda (_format &rest args) (setq seen (cons 'message args))))
          (arch-alert-after-install (arch-pkg--make :name "example"))
          (should (equal seen '(alert "Installed package example")))
          (fset 'alert (lambda (&rest _) (error "unavailable")))
          (arch-alert-after-upgrade-all)
          (should (equal seen '(message "System upgrade completed"))))
      (if original-alert
          (fset 'alert original-alert)
        (fmakunbound 'alert))
      (fset 'message original-message))))

(ert-deftest arch-test-notify-loads-alert-lazily ()
  "Load alert on demand and fall back if it cannot be loaded."
  (let ((original-alert (and (fboundp 'alert) (symbol-function 'alert)))
        (original-require (symbol-function 'require))
        (original-message (symbol-function 'message))
        seen)
    (unwind-protect
        (progn
          (fmakunbound 'alert)
          (fset 'message (lambda (_format &rest args) (setq seen (cons 'message args))))
          (fset 'require (lambda (&rest _) (error "missing alert")))
          (arch--notify "missing")
          (should (equal seen '(message "missing")))
          (fset 'require
                (lambda (&rest _)
                  (fset 'alert (lambda (text &rest _) (setq seen (list 'alert text))))))
          (arch--notify "loaded")
          (should (equal seen '(alert "loaded"))))
      (if original-alert
          (fset 'alert original-alert)
        (fmakunbound 'alert))
      (fset 'require original-require)
      (fset 'message original-message))))

;;; Backend registry

(ert-deftest arch-test-register-and-lookup-backend ()
  "Registering a backend makes it retrievable by name."
  (let ((arch--backends (make-hash-table :test #'equal))
        (b (arch-backend--make :name "test" :label "Test")))
    (arch-register-backend b)
    (should (eq (map-elt arch--backends "test") b))))

(ert-deftest arch-test-default-backend-error-when-missing ()
  "Requesting default backend when none registered signals a user-error."
  (let ((arch--backends (make-hash-table :test #'equal))
        (arch-default-backend "none"))
    (should-error (arch--default-backend) :type 'user-error)))

;;; Search output parser

(ert-deftest arch-test-parse-search-output-basic ()
  "Parse a minimal pacman -Ss output into arch-pkg structs."
  (let* ((output "extra/ripgrep 14.1.0-1\n    Recursively search directories for regex\ncore/bash 5.2.021-2\n    The GNU Bourne Again shell\n")
         (pkgs (arch--parse-search-output output)))
    (should (= (length pkgs) 2))
    (let ((rg (car pkgs)))
      (should (equal (arch-pkg-name rg) "ripgrep"))
      (should (equal (arch-pkg-version rg) "14.1.0-1"))
      (should (equal (arch-pkg-repo rg) "extra"))
      (should (equal (arch-pkg-description rg) "Recursively search directories for regex"))
      (should (null (arch-pkg-installed-p rg))))))

(ert-deftest arch-test-parse-search-output-installed-flag ()
  "Parse installed flag from pacman -Ss output."
  (let* ((output "extra/ripgrep 14.1.0-1 [installed]\n    Recursively search directories for regex\n")
         (pkgs (arch--parse-search-output output)))
    (should (= (length pkgs) 1))
    (should (arch-pkg-installed-p (car pkgs)))))

(ert-deftest arch-test-parse-search-output-empty ()
  "Empty output produces an empty list."
  (should (null (arch--parse-search-output ""))))

;;; Info output parser

(ert-deftest arch-test-parse-info-output-basic ()
  "Parse key-value pairs from pacman -Qi output into a plist."
  (let* ((output "Name            : ripgrep\nVersion         : 14.1.0-1\nDescription     : Recursively search directories for regex\nURL             : https://github.com/BurntSushi/ripgrep\n")
         (plist (arch--parse-info-output output)))
    (should (equal (plist-get plist 'name) "ripgrep"))
    (should (equal (plist-get plist 'version) "14.1.0-1"))
    (should (equal (plist-get plist 'description) "Recursively search directories for regex"))
    (should (equal (plist-get plist 'url) "https://github.com/BurntSushi/ripgrep"))))

(ert-deftest arch-test-parse-info-output-hyphenated-keys ()
  "Multi-word keys are normalized to hyphenated lowercase symbols."
  (let* ((output "Install Date    : Mon 01 Jan 2024 12:00:00\nDepends On      : gcc-libs\n")
         (plist (arch--parse-info-output output)))
    (should (equal (plist-get plist 'install-date) "Mon 01 Jan 2024 12:00:00"))
    (should (equal (plist-get plist 'depends-on) "gcc-libs"))))

(ert-deftest arch-test-parse-info-output-continuation-lines ()
  "Continuation lines (leading whitespace) are appended to the previous key."
  (let* ((output "Optional Deps   : perl: for scripts\n                  python: for analysis\n")
         (plist (arch--parse-info-output output)))
    (should (string-match-p "perl" (plist-get plist 'optional-deps)))
    (should (string-match-p "python" (plist-get plist 'optional-deps)))))

;;; Multi-info parser

(ert-deftest arch-test-parse-multi-info ()
  "Parse pacman -Qi output for multiple packages."
  (let* ((output "Name            : bash\nVersion         : 5.2.021-2\n\nName            : ripgrep\nVersion         : 14.1.0-1\n\n")
         (plists (arch--parse-multi-info output)))
    (should (= (length plists) 2))
    (should (equal (plist-get (car plists) 'name) "bash"))
    (should (equal (plist-get (cadr plists) 'name) "ripgrep"))))

;;; Installed package list parser

(ert-deftest arch-test-parse-installed-output ()
  "Parse pacman -Q output into arch-pkg structs."
  (let* ((output "bash 5.2.021-2\nripgrep 14.1.0-1\n")
         (pkgs (arch--parse-installed-output output)))
    (should (= (length pkgs) 2))
    (should (equal (arch-pkg-name (car pkgs)) "bash"))
    (should (equal (arch-pkg-version (car pkgs)) "5.2.021-2"))
    (should (arch-pkg-installed-p (car pkgs)))
    (should (equal (arch-pkg-repo (car pkgs)) "local"))))

;;; Info cache

(ert-deftest arch-test-cache-put-and-get ()
  "Cache stores and retrieves plists by package name."
  (let ((arch--info-cache (make-hash-table :test #'equal)))
    (arch--cache-put "bash" '(version "5.2"))
    (should (equal (arch--cache-get "bash") '(version "5.2")))
    (should (null (arch--cache-get "missing")))))

(ert-deftest arch-test-cache-drop ()
  "arch-cache-drop clears the cache."
  (let ((arch--info-cache (make-hash-table :test #'equal)))
    (arch--cache-put "bash" '(version "5.2"))
    (arch-cache-drop)
    (should (zerop (hash-table-count arch--info-cache)))))

;;; arch--cached-info

(ert-deftest arch-test-cached-info-cache-hit ()
  "Cache hit returns stored plist without calling backend."
  (let ((arch--info-cache (make-hash-table :test #'equal))
        (called nil))
    (arch--cache-put "bash" '(name "bash"))
    (cl-letf (((symbol-function 'arch--default-backend)
               (lambda () (setq called t) nil)))
      (should (equal (arch--cached-info "bash") '(name "bash")))
      (should-not called))))

(ert-deftest arch-test-cached-info-cache-miss-fetches-and-stores ()
  "Cache miss calls backend info-fn, stores result, and returns it."
  (let* ((arch--info-cache (make-hash-table :test #'equal))
         (plist '(name "ripgrep"))
         (backend (arch-backend--make :name "test" :info-fn (lambda (_) plist))))
    (cl-letf (((symbol-function 'arch--default-backend) (lambda () backend)))
      (should (equal (arch--cached-info "ripgrep") plist))
      (should (equal (arch--cache-get "ripgrep") plist)))))

(ert-deftest arch-test-cached-info-cache-miss-backend-nil ()
  "Cache miss with backend returning nil yields nil and stores nothing."
  (let* ((arch--info-cache (make-hash-table :test #'equal))
         (backend (arch-backend--make :name "test" :info-fn (lambda (_) nil))))
    (cl-letf (((symbol-function 'arch--default-backend) (lambda () backend)))
      (should (null (arch--cached-info "missing")))
      (should (null (arch--cache-get "missing"))))))

;;; Status column — 5-char label: avail / expl / E+req / D+req / orphn

(ert-deftest arch-test-pkg-status-available ()
  "Not-installed package returns \"avail\"."
  (let ((pkg (arch-pkg--make :name "foo" :installed-p nil)))
    (should (equal (substring-no-properties (arch--pkg-status pkg)) "avail"))))

(ert-deftest arch-test-pkg-status-explicit ()
  "Explicit package, not required by others: \"expl\"."
  (let ((pkg (arch-pkg--make :name "bash" :installed-p t :explicit-p t)))
    (should (equal (substring-no-properties (arch--pkg-status pkg)) "expl"))))

(ert-deftest arch-test-pkg-status-explicit-upgradeable ()
  "Upgradeable flag does not change status label: still \"expl\"."
  (let ((pkg (arch-pkg--make :name "bash" :installed-p t :explicit-p t :upgradeable-p t)))
    (should (equal (substring-no-properties (arch--pkg-status pkg)) "expl"))))

(ert-deftest arch-test-pkg-status-explicit-required ()
  "Explicit package also required by others: \"E+req\"."
  (let ((pkg (arch-pkg--make :name "gcc" :installed-p t
                              :explicit-p t :required-by-p t)))
    (should (equal (substring-no-properties (arch--pkg-status pkg)) "E+req"))))

(ert-deftest arch-test-pkg-status-dep-required ()
  "Dependency required by others: \"D+req\"."
  (let ((pkg (arch-pkg--make :name "glibc" :installed-p t
                              :explicit-p nil :required-by-p t)))
    (should (equal (substring-no-properties (arch--pkg-status pkg)) "D+req"))))

(ert-deftest arch-test-pkg-status-orphan ()
  "Orphan (dep, not required): \"orphn\" with arch-face-orphan."
  (let ((pkg (arch-pkg--make :name "foo" :installed-p t
                              :explicit-p nil :required-by-p nil)))
    (should (equal (substring-no-properties (arch--pkg-status pkg)) "orphn"))
    (should (eq (get-text-property 0 'face (arch--pkg-status pkg)) 'arch-face-orphan))))

(ert-deftest arch-test-pkg-status-aur-explicit ()
  "AUR explicit package: \"expl\" (repo shown elsewhere, not in status)."
  (let ((pkg (arch-pkg--make :name "myaur" :installed-p t :aur-p t :explicit-p t)))
    (should (equal (substring-no-properties (arch--pkg-status pkg)) "expl"))))

;;; Sync-list parser

(ert-deftest arch-test-parse-sync-list-basic ()
  "Parse pacman -Sl output into arch-pkg structs."
  (let* ((output "core bash 5.2.021-2\nextra ripgrep 14.1.0-1 [installed]\n")
         (pkgs (arch--parse-sync-list output)))
    (should (= (length pkgs) 2))
    (let ((bash (car pkgs)))
      (should (equal (arch-pkg-name bash) "bash"))
      (should (equal (arch-pkg-repo bash) "core"))
      (should (equal (arch-pkg-version bash) "5.2.021-2"))
      (should (null (arch-pkg-installed-p bash))))
    (let ((rg (cadr pkgs)))
      (should (equal (arch-pkg-name rg) "ripgrep"))
      (should (arch-pkg-installed-p rg)))))

(ert-deftest arch-test-parse-sync-list-empty ()
  "Empty output produces empty list."
  (should (null (arch--parse-sync-list ""))))

;;; Kill info buffers

(ert-deftest arch-test-kill-info-buffers ()
  "arch-kill-info-buffers kills only *arch-info<...>* buffers."
  (let* ((info-buf (get-buffer-create "*arch-info<testpkg>*"))
         (other-buf (get-buffer-create "*arch-other*")))
    (unwind-protect
        (progn
          (arch-kill-info-buffers)
          (should (null (get-buffer "*arch-info<testpkg>*")))
          (should (buffer-live-p other-buf)))
      (when (buffer-live-p other-buf)
        (kill-buffer other-buf)))))

;;; Candidate building

(ert-deftest arch-test-select-from-pkgs-candidates-format ()
  "arch--select-from-pkgs builds an alist with name and annotation."
  (let* ((pkgs (list (arch-pkg--make :name "foo" :version "1.0"
                                     :repo "extra" :description "A foo package"
                                     :installed-p nil)
                     (arch-pkg--make :name "bar" :version "2.0"
                                     :repo "aur" :description "A bar package"
                                     :installed-p t)))
         (captured nil))
    (cl-letf (((symbol-function 'annotated-completing-read)
               (lambda (table &rest _) (setq captured table) "foo")))
      (arch--select-from-pkgs pkgs "test: "))
    (should (= (length captured) 2))
    (let ((foo-entry (assoc "foo" captured)))
      (should foo-entry)
      (should (string-match-p "extra" (cdr foo-entry)))
      (should (string-match-p "A foo package" (cdr foo-entry)))
      (should-not (string-match-p "installed" (cdr foo-entry))))
    (let ((bar-entry (assoc "bar" captured)))
      (should bar-entry)
      (should (string-match-p "\\[installed\\]" (cdr bar-entry))))))

;;; Filter predicates

(ert-deftest arch-test-filter-opens-independent-view ()
  "Filtering creates a separate view with independent marks."
  (let ((arch-list-populate-cache nil)
        (arch-list-enable-notifications nil)
        (source (generate-new-buffer " *arch-source*"))
        view)
    (unwind-protect
        (progn
          (with-current-buffer source
            (arch-list-mode)
            (setq arch--marked (make-hash-table :test #'equal))
            (setq arch--all-entries
                  (list (arch--build-list-entry (arch-pkg--make :name "one" :repo "core" :version "1" :description "" :installed-p t)
                                                arch--marked)
                        (arch--build-list-entry (arch-pkg--make :name "two" :repo "core" :version "1" :description "") arch--marked)))
            (setf (map-elt arch--marked "one") t)
            (save-window-excursion
              (dashux-clone)
              (arch-list-view-installed)
              (setq view (current-buffer))))
          (with-current-buffer view
            (should (= 1 (length tabulated-list-entries)))
            (should (eq (get-text-property 0 'face (aref (cadar tabulated-list-entries) 0))
                        'arch-face-pkg-link-marked))
            (goto-char (point-min))
            (arch-list-toggle-mark)
            (tabulated-list-print t)
            (should (eq (get-text-property 0 'face (aref (cadar tabulated-list-entries) 0))
                        'arch-face-pkg-link)))
          (should (map-elt (buffer-local-value 'arch--marked source) "one"))
          (should-not (buffer-local-value 'arch--filter source)))
      (when (buffer-live-p view) (kill-buffer view))
      (kill-buffer source))))

(ert-deftest arch-test-filter-marked ()
  "The marked filter uses the current list's marked names."
  (with-temp-buffer
    (setq-local arch--marked (make-hash-table :test #'equal))
    (setf (map-elt arch--marked "one") t)
    (should (arch--filter-marked-p (arch-pkg--make :name "one")))
    (should-not (arch--filter-marked-p (arch-pkg--make :name "two")))))

(ert-deftest arch-test-filter-orphan ()
  "Orphan filter matches dep packages not required by others."
  (let ((orphan (arch-pkg--make :name "o" :installed-p t :explicit-p nil :required-by-p nil))
        (dep-req (arch-pkg--make :name "d" :installed-p t :explicit-p nil :required-by-p t))
        (explicit (arch-pkg--make :name "e" :installed-p t :explicit-p t)))
    (should (arch--filter-orphan-p orphan))
    (should-not (arch--filter-orphan-p dep-req))
    (should-not (arch--filter-orphan-p explicit))))

(ert-deftest arch-test-filter-upgradeable ()
  "Upgradeable filter matches packages with upgradeable-p set."
  (let ((up (arch-pkg--make :name "u" :installed-p t :upgradeable-p t))
        (ok (arch-pkg--make :name "o" :installed-p t :upgradeable-p nil)))
    (should (arch--filter-upgradeable-p up))
    (should-not (arch--filter-upgradeable-p ok))))

(ert-deftest arch-test-filter-not-installed ()
  "Not-installed filter matches packages with installed-p nil."
  (let ((inst (arch-pkg--make :name "i" :installed-p t))
        (avail (arch-pkg--make :name "a" :installed-p nil)))
    (should (arch--filter-not-installed-p avail))
    (should-not (arch--filter-not-installed-p inst))))

;;; AUR abs helpers

(ert-deftest arch-test-abs-clone-url ()
  "abs clone URL follows the AUR git pattern."
  (should (equal (arch--abs-clone-url "mypackage")
                 "https://aur.archlinux.org/mypackage.git")))

(ert-deftest arch-test-abs-pkg-dir ()
  "abs package directory is under arch-abs-directory."
  (let ((arch-abs-directory "/tmp/abs/"))
    (should (equal (arch--abs-pkg-dir "mypkg") "/tmp/abs/mypkg"))))

;;; Info buffer (with-help-window migration)

(defmacro arch-test--with-info-buf (pkg plist &rest body)
  "Run BODY with PKG mocked to return PLIST, cleaning up the info buffer after."
  (declare (indent 2))
  `(let ((backend (arch-backend--make :name "test" :files-fn (lambda (_) nil))))
     (cl-letf (((symbol-function 'arch--default-backend) (lambda () backend))
               ((symbol-function 'arch--cached-info) (lambda (_) ,plist)))
       (unwind-protect
           (progn (arch-show-info ,pkg) ,@body)
         (when-let* ((buf (get-buffer (arch--info-buffer-name ,pkg))))
           (kill-buffer buf))))))

(defmacro arch-test--with-no-foreign-packages (&rest body)
  "Run BODY with `arch--foreign-packages' mocked to report no foreign packages."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'arch--foreign-packages) (lambda () (make-hash-table :test #'equal))))
     ,@body))

(ert-deftest arch-test-show-info-buffer-name ()
  "arch-show-info creates a buffer with the canonical *arch-info<PKG>* name."
  (arch-test--with-no-foreign-packages
    (arch-test--with-info-buf "testpkg" '(name "testpkg" version "1.0")
      (should (get-buffer (arch--info-buffer-name "testpkg"))))))

(ert-deftest arch-test-show-info-uses-help-mode ()
  "arch-show-info buffer is in help-mode."
  (arch-test--with-no-foreign-packages
    (arch-test--with-info-buf "testpkg" '(name "testpkg" version "1.0")
      (when-let* ((buf (get-buffer (arch--info-buffer-name "testpkg"))))
        (with-current-buffer buf
          (should (derived-mode-p 'help-mode)))))))

(ert-deftest arch-test-show-info-local-map-is-arch-info-map ()
  "arch-show-info sets the local keymap to arch-info-map."
  (arch-test--with-no-foreign-packages
    (arch-test--with-info-buf "testpkg" '(name "testpkg" version "1.0")
      (when-let* ((buf (get-buffer (arch--info-buffer-name "testpkg"))))
        (with-current-buffer buf
          (should (eq (current-local-map) arch-info-map)))))))

(ert-deftest arch-test-info-map-inherits-help-mode-map ()
  "arch-info-map has help-mode-map as an ancestor."
  (require 'help-mode)
  (let ((map arch-info-map))
    (while (and map (not (eq map help-mode-map)))
      (setq map (keymap-parent map)))
    (should (eq map help-mode-map))))

;;; AUR detection and abs actions in the info buffer

(ert-deftest arch-test-pkg-aur-source-p-true-for-foreign-package ()
  "arch--pkg-aur-source-p is non-nil for a package in the foreign set."
  (cl-letf (((symbol-function 'arch--foreign-packages)
             (lambda () (map-into '(("aurpkg" . t)) '(hash-table :test equal)))))
    (should (arch--pkg-aur-source-p "aurpkg"))))

(ert-deftest arch-test-pkg-aur-source-p-false-for-repo-package ()
  "arch--pkg-aur-source-p is nil for a package not in the foreign set.
Regression test: the prior check relied on the sync-db `repository' field
being absent, but `pacman -Qi' never includes that field, so it was always
nil and every installed package was misreported as AUR."
  (cl-letf (((symbol-function 'arch--foreign-packages)
             (lambda () (map-into '(("aurpkg" . t)) '(hash-table :test equal)))))
    (should (null (arch--pkg-aur-source-p "bash")))))

(ert-deftest arch-test-show-info-sets-aur-p-for-foreign-package ()
  "arch-show-info marks the info buffer as AUR when the package is foreign."
  (cl-letf (((symbol-function 'arch--foreign-packages)
             (lambda () (map-into '(("aurpkg" . t)) '(hash-table :test equal)))))
    (arch-test--with-info-buf "aurpkg" '(name "aurpkg" version "1.0")
      (with-current-buffer (arch--info-buffer-name "aurpkg")
        (should arch--info-aur-p)))))

(ert-deftest arch-test-show-info-clears-aur-p-for-repo-package ()
  "arch-show-info does not mark the info buffer as AUR for a repo package."
  (cl-letf (((symbol-function 'arch--foreign-packages)
             (lambda () (map-into '(("aurpkg" . t)) '(hash-table :test equal)))))
    (arch-test--with-info-buf "bash" '(name "bash" version "1.0")
      (with-current-buffer (arch--info-buffer-name "bash")
        (should (null arch--info-aur-p))))))

(ert-deftest arch-test-info-abs-install-dispatches-to-abs-install ()
  "arch-info-abs-install calls arch-abs-install with the buffer's package."
  (let (called-with)
    (cl-letf (((symbol-function 'arch--foreign-packages)
               (lambda () (map-into '(("aurpkg" . t)) '(hash-table :test equal))))
              ((symbol-function 'arch-abs-install)
               (lambda (name) (setq called-with name))))
      (arch-test--with-info-buf "aurpkg" '(name "aurpkg" version "1.0")
        (with-current-buffer (arch--info-buffer-name "aurpkg")
          (arch-info-abs-install))))
    (should (equal called-with "aurpkg"))))

(ert-deftest arch-test-info-abs-rebuild-dispatches-to-abs-rebuild ()
  "arch-info-abs-rebuild calls arch-abs-rebuild with the buffer's package."
  (let (called-with)
    (cl-letf (((symbol-function 'arch--foreign-packages)
               (lambda () (map-into '(("aurpkg" . t)) '(hash-table :test equal))))
              ((symbol-function 'arch-abs-rebuild)
               (lambda (name) (setq called-with name))))
      (arch-test--with-info-buf "aurpkg" '(name "aurpkg" version "1.0")
        (with-current-buffer (arch--info-buffer-name "aurpkg")
          (arch-info-abs-rebuild))))
    (should (equal called-with "aurpkg"))))

;;; Progress buffer window placement

(defmacro arch-test--with-buffers (names &rest body)
  "Create a buffer for each name expression in NAMES, run BODY, then kill them."
  (declare (indent 1))
  `(progn
     ,@(seq-map (lambda (n) `(get-buffer-create ,n)) names)
     (unwind-protect
         (progn ,@body)
       ,@(seq-map (lambda (n) `(when (get-buffer ,n) (kill-buffer ,n))) names))))

(ert-deftest arch-test-progress-buffer-p-matches-progress-buffer ()
  "arch--progress-buffer-p recognizes *arch:<pkg>* buffers."
  (arch-test--with-buffers ("*arch:foopkg*")
    (should (arch--progress-buffer-p (get-buffer "*arch:foopkg*") nil))))

(ert-deftest arch-test-progress-buffer-p-excludes-package-list ()
  "arch--progress-buffer-p does not match the *arch-packages* list buffer."
  (arch-test--with-buffers (arch--list-buffer-name)
    (should (null (arch--progress-buffer-p (get-buffer arch--list-buffer-name) nil)))))

(defmacro arch-test--with-frame (frame-var &rest body)
  "Bind FRAME-VAR to the current frame, run BODY, then restore its window layout.
Batch and daemon Emacs (no controlling terminal) can't `make-frame' a new one, so
reuse the frame Emacs already created and restore its window configuration instead
of creating and deleting a fresh frame."
  (declare (indent 1))
  (let ((config (make-symbol "window-config")))
    `(let ((,frame-var (selected-frame))
           (,config (current-window-configuration)))
       (unwind-protect
          (with-selected-frame ,frame-var
            (select-window (frame-first-window ,frame-var))
            (delete-other-windows)
            ,@body)
         (set-window-configuration ,config)))))

(ert-deftest arch-test-takeover-window-never-uses-package-list-window ()
  "arch--takeover-window never displaces the *arch-packages* window."
  (arch-test--with-buffers (arch--list-buffer-name "*arch-test-other*" "*arch:takeover-test*")
    (arch-test--with-frame frame
      (let* ((list-buf (get-buffer arch--list-buffer-name))
             (other-buf (get-buffer "*arch-test-other*"))
             (win1 (selected-window))
             (win2 (split-window win1)))
        (set-window-buffer win1 list-buf)
        (set-window-buffer win2 other-buf)
        (select-window win2)
        (let* ((new-buf (get-buffer "*arch:takeover-test*"))
               (chosen (arch--takeover-window new-buf nil)))
          (should (eq chosen win2))
          (should (equal (buffer-name (window-buffer win1)) arch--list-buffer-name))
          (should (eq (window-buffer win2) new-buf)))))))

(ert-deftest arch-test-takeover-window-prefers-existing-progress-window ()
  "arch--takeover-window reuses a window already showing another progress buffer."
  (arch-test--with-buffers (arch--list-buffer-name "*arch-test-other2*" "*arch:existing*" "*arch:new*")
    (arch-test--with-frame frame
      (let* ((list-buf (get-buffer arch--list-buffer-name))
             (progress-buf (get-buffer "*arch:existing*"))
             (other-buf (get-buffer "*arch-test-other2*"))
             (win1 (selected-window))
             (win2 (split-window win1))
             (win3 (split-window win2)))
        (set-window-buffer win1 list-buf)
        (set-window-buffer win2 other-buf)
        (set-window-buffer win3 progress-buf)
        (select-window win2)
        (let* ((new-buf (get-buffer "*arch:new*"))
               (chosen (arch--takeover-window new-buf nil)))
          (should (eq chosen win3))
          (should (eq (window-buffer win3) new-buf)))))))

(ert-deftest arch-test-takeover-window-prefers-same-kind-info-window ()
  "arch--takeover-window prefers an existing info window for a new info buffer
over a window showing a progress buffer, even though both are eligible."
  (arch-test--with-buffers
      (arch--list-buffer-name "*arch-info<existing>*" "*arch:progress*" "*arch-info<new>*")
    (arch-test--with-frame frame
      (let* ((list-buf (get-buffer arch--list-buffer-name))
             (info-buf (get-buffer "*arch-info<existing>*"))
             (progress-buf (get-buffer "*arch:progress*"))
             (win1 (selected-window))
             (win2 (split-window win1))
             (win3 (split-window win2)))
        (set-window-buffer win1 list-buf)
        (set-window-buffer win2 progress-buf)
        (set-window-buffer win3 info-buf)
        (select-window win2)
        (let* ((new-buf (get-buffer "*arch-info<new>*"))
               (chosen (arch--takeover-window new-buf nil)))
          (should (eq chosen win3))
          (should (eq (window-buffer win3) new-buf)))))))

(ert-deftest arch-test-transient-buffer-p-matches-info-and-progress ()
  "arch--transient-buffer-p matches both info and progress buffers, but not the list."
  (arch-test--with-buffers (arch--list-buffer-name "*arch-info<x>*" "*arch:x*")
    (should (arch--transient-buffer-p (get-buffer "*arch-info<x>*") nil))
    (should (arch--transient-buffer-p (get-buffer "*arch:x*") nil))
    (should-not (arch--transient-buffer-p (get-buffer arch--list-buffer-name) nil))))

(ert-deftest arch-test-buffer-kind-groups-arch-buffers ()
  "arch--buffer-kind labels list/info/compile buffers and ignores unrelated ones."
  (arch-test--with-buffers
      (arch--list-buffer-name "*arch-info<x>*" "*arch:x*" "*scratch*")
    (should (equal (arch--buffer-kind (get-buffer arch--list-buffer-name)) "list"))
    (should (equal (arch--buffer-kind (get-buffer "*arch-info<x>*")) "info"))
    (should (equal (arch--buffer-kind (get-buffer "*arch:x*")) "compile"))
    (should (null (arch--buffer-kind (get-buffer "*scratch*"))))))

(ert-deftest arch-test-switch-to-buffer-errors-when-no-arch-buffers ()
  "arch-switch-to-buffer signals a user-error when no arch buffers are open."
  (should-error (arch-switch-to-buffer) :type 'user-error))

;;; Post-operation hooks & bury flag

(ert-deftest arch-test-ensure-pkg-with-struct ()
  "arch--ensure-pkg returns an existing arch-pkg struct unchanged."
  (let ((pkg (arch-pkg--make :name "testpkg" :version "1.0")))
    (should (eq (arch--ensure-pkg pkg) pkg))))

(ert-deftest arch-test-ensure-pkg-with-string ()
  "arch--ensure-pkg converts a string package name into an arch-pkg struct."
  (cl-letf (((symbol-function 'arch--cached-info) (lambda (_) nil)))
    (let ((pkg (arch--ensure-pkg "testpkg")))
      (should (arch-pkg-p pkg))
      (should (equal (arch-pkg-name pkg) "testpkg")))))

(ert-deftest arch-test-sentinel-runs-after-install-hook ()
  "arch--pkg-sentinel triggers arch-after-install-hook with an arch-pkg struct."
  (cl-letf (((symbol-function 'arch--cached-info) (lambda (_) nil)))
    (let* ((called-pkg nil)
           (arch-after-install-hook (list (lambda (pkg) (setq called-pkg pkg))))
           (buf (get-buffer-create "*arch-test-sentinel*"))
           (proc (start-process "arch-test-proc" buf "true")))
      (unwind-protect
          (progn
            (process-put proc 'arch-op 'install)
            (process-put proc 'arch-pkgs "foopkg")
            (accept-process-output proc 1)
            (arch--pkg-sentinel proc "finished\n")
            (should (arch-pkg-p called-pkg))
            (should (equal (arch-pkg-name called-pkg) "foopkg")))
        (kill-buffer buf)))))

(ert-deftest arch-test-sentinel-runs-after-upgrade-hook ()
  "arch--pkg-sentinel triggers arch-after-upgrade-hook with an arch-pkg struct."
  (let* ((called-pkg nil)
         (arch-after-upgrade-hook (list (lambda (pkg) (setq called-pkg pkg))))
         (buf (get-buffer-create "*arch-test-sentinel-up*"))
         (proc (start-process "arch-test-proc-up" buf "true")))
    (unwind-protect
        (progn
          (process-put proc 'arch-op 'upgrade)
          (process-put proc 'arch-pkgs (arch-pkg--make :name "up-pkg" :version "2.0"))
          (accept-process-output proc 1)
          (arch--pkg-sentinel proc "finished\n")
          (should (arch-pkg-p called-pkg))
          (should (equal (arch-pkg-name called-pkg) "up-pkg")))
      (kill-buffer buf))))

(ert-deftest arch-test-sentinel-runs-after-remove-hook ()
  "arch--pkg-sentinel triggers arch-after-remove-hook with an arch-pkg struct."
  (cl-letf (((symbol-function 'arch--cached-info) (lambda (_) nil)))
    (let* ((called-pkg nil)
           (arch-after-remove-hook (list (lambda (pkg) (setq called-pkg pkg))))
           (buf (get-buffer-create "*arch-test-sentinel-rm*"))
           (proc (start-process "arch-test-proc-rm" buf "true")))
      (unwind-protect
          (progn
            (process-put proc 'arch-op 'remove)
            (process-put proc 'arch-pkgs "rm-pkg")
            (accept-process-output proc 1)
            (arch--pkg-sentinel proc "finished\n")
            (should (arch-pkg-p called-pkg))
            (should (equal (arch-pkg-name called-pkg) "rm-pkg")))
        (kill-buffer buf)))))

(ert-deftest arch-test-sentinel-runs-after-upgrade-all-hook ()
  "arch--pkg-sentinel triggers arch-after-upgrade-all-hook with no arguments."
  (let* ((called nil)
         (arch-after-upgrade-all-hook (list (lambda () (setq called t))))
         (buf (get-buffer-create "*arch-test-sentinel-all*"))
         (proc (start-process "arch-test-proc-all" buf "true")))
    (unwind-protect
        (progn
          (process-put proc 'arch-op 'upgrade-all)
          (accept-process-output proc 1)
          (arch--pkg-sentinel proc "finished\n")
          (should called))
      (kill-buffer buf))))

(ert-deftest arch-test-upgrade-all-runs-full-pacman-upgrade ()
  "The on-demand full upgrade refreshes databases and upgrades the system."
  (let ((arch-default-backend "pacman") call)
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
              ((symbol-function 'arch--pkg-run)
               (lambda (&rest args) (setq call args))))
      (arch-upgrade-all)
      (should (equal call
                     '("pacman" ("sudo" "pacman" "--noconfirm" "--noprogressbar"
                                  "--sync" "--refresh" "--sysupgrade")
                                upgrade-all)))
      (setq call nil)
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
        (arch-upgrade-all)
        (should-not call)))))

(ert-deftest arch-test-bury-progress-buffers ()
  "When arch-bury-progress-buffers is t, progress buffer is buried rather than displayed."
  (let ((arch-bury-progress-buffers t)
        (buf (get-buffer-create arch--worker-buffer-name)))
    (unwind-protect
        (let ((proc (arch--pkg-run "test-bury" '("true"))))
          (accept-process-output proc 1)
          (should-not (get-buffer-window buf)))
      (kill-buffer buf))))

;;; arch-install-mode & compilation buffer integration

(ert-deftest arch-test-install-mode-derived-from-compilation-mode ()
  "arch-install-mode derives from compilation-mode and sets scroll output."
  (let ((buf (get-buffer-create "*arch:test-mode*")))
    (unwind-protect
        (with-current-buffer buf
          (arch-install-mode)
          (should (derived-mode-p 'compilation-mode))
          (should (derived-mode-p 'arch-install-mode))
          (should-not compilation-scroll-output)
          (should buffer-read-only))
      (kill-buffer buf))))

(ert-deftest arch-test-install-mode-recompile-disabled ()
  "Key `g' in arch-install-mode invokes arch-install-recompile-disabled."
  (let ((buf (get-buffer-create "*arch:test-recompile*")))
    (unwind-protect
        (with-current-buffer buf
          (arch-install-mode)
          (should (eq (lookup-key (current-local-map) (kbd "g"))
                      #'arch-install-recompile-disabled)))
      (kill-buffer buf))))

(ert-deftest arch-test-abs-install-buffer-directory ()
  "ABS output points at the clone, even when it does not exist yet."
  (let* ((arch-abs-directory (make-temp-file "arch-abs-test" t))
         (pkg-dir (expand-file-name "test-pkg" arch-abs-directory))
         (arch-bury-progress-buffers t)
         (buf (get-buffer-create arch--worker-buffer-name)))
    (unwind-protect
        (let ((proc (arch--pkg-run "test-abs-directory" '("true") nil nil pkg-dir)))
          (while (process-live-p proc) (accept-process-output proc 0.1))
          (should (equal (buffer-local-value 'default-directory buf)
                         (file-name-as-directory pkg-dir))))
      (kill-buffer buf)
      (delete-directory arch-abs-directory t))))

(ert-deftest arch-test-abs-install-passes-build-directory ()
  "ABS install and rebuild pass the package directory to the runner."
  (let* ((arch-abs-directory (make-temp-file "arch-abs-test" t))
         (pkg-dir (expand-file-name "test-pkg" arch-abs-directory))
         captured)
    (unwind-protect
        (cl-letf (((symbol-function 'arch--pkg-run)
                   (lambda (_name _args &optional _op _pkg directory)
                     (setq captured directory))))
          (arch--aur-abs-install "test-pkg")
          (should (equal captured pkg-dir))
          (make-directory pkg-dir)
          (arch--aur-abs-rebuild "test-pkg")
          (should (equal captured pkg-dir)))
      (delete-directory arch-abs-directory t))))

(ert-deftest arch-test-pkg-run-initializes-arch-install-mode ()
  "arch--pkg-run initializes buffer in arch-install-mode and appends command banner."
  (let ((buf (get-buffer-create arch--worker-buffer-name)))
    (unwind-protect
        (let ((proc (arch--pkg-run "test-init" '("echo" "hello"))))
          (while (process-live-p proc)
            (accept-process-output proc 0.1))
          (with-current-buffer buf
            (should (derived-mode-p 'arch-install-mode))
            (should (string-match-p "\\$ echo hello" (buffer-string)))))
      (when (get-buffer-process buf)
        (delete-process (get-buffer-process buf)))
      (kill-buffer buf))))

(ert-deftest arch-test-worker-run-initializes-arch-install-mode ()
  "arch--worker-run initializes worker buffer in arch-install-mode."
  (let ((buf (get-buffer-create arch--worker-buffer-name)))
    (unwind-protect
        (let ((proc (arch--worker-run '("echo" "worker-test"))))
          (while (process-live-p proc)
            (accept-process-output proc 0.1))
          (with-current-buffer buf
            (should (derived-mode-p 'arch-install-mode))
            (should (string-match-p "\\$ echo worker-test" (buffer-string)))))
      (when (get-buffer-process buf)
        (delete-process (get-buffer-process buf)))
      (kill-buffer buf))))

(ert-deftest arch-test-pkg-run-appends-multiple-commands ()
  "Successive arch--pkg-run calls accumulate output without clearing."
  (let ((buf (get-buffer-create arch--worker-buffer-name)))
    (unwind-protect
        (progn
          (let ((proc1 (arch--pkg-run "test-append" '("echo" "first"))))
            (while (process-live-p proc1)
              (accept-process-output proc1 0.1)))
          (let ((proc2 (arch--pkg-run "test-append" '("echo" "second"))))
            (while (process-live-p proc2)
              (accept-process-output proc2 0.1)))
          (with-current-buffer buf
            (let ((content (buffer-string)))
              (should (string-match-p "first" content))
              (should (string-match-p "second" content)))))
      (when (get-buffer-process buf)
        (delete-process (get-buffer-process buf)))
      (kill-buffer buf))))

(ert-deftest arch-test-signal-name-mapping ()
  "arch--signal-name returns standard signal names for common POSIX signals."
  (should (equal (arch--signal-name 1) "SIGHUP"))
  (should (equal (arch--signal-name 2) "SIGINT"))
  (should (equal (arch--signal-name 3) "SIGQUIT"))
  (should (equal (arch--signal-name 6) "SIGABRT"))
  (should (equal (arch--signal-name 9) "SIGKILL"))
  (should (equal (arch--signal-name 11) "SIGSEGV"))
  (should (equal (arch--signal-name 15) "SIGTERM"))
  (should (equal (arch--signal-name 99) "SIG#99")))

(ert-deftest arch-test-sentinel-formats-exit-and-signals ()
  "arch--pkg-sentinel formats successful exits, abnormal exits, and signals."
  (let ((buf (get-buffer-create "*arch:test-sentinel-faces*")))
    (unwind-protect
        (let ((proc (start-process "test-proc" buf "true")))
          (accept-process-output proc 1)
          ;; 1. Clean exit
          (arch--pkg-sentinel proc "finished\n")
          (with-current-buffer buf
            (should (string-match-p "finished successfully" (buffer-string))))
          ;; 2. Abnormal exit
          (cl-letf (((symbol-function 'process-status) (lambda (_) 'exit))
                    ((symbol-function 'process-exit-status) (lambda (_) 1)))
            (arch--pkg-sentinel proc "exited abnormally with code 1\n")
            (with-current-buffer buf
              (should (string-match-p "exited abnormally with code 1" (buffer-string)))))
          ;; 3. Killed by signal
          (cl-letf (((symbol-function 'process-status) (lambda (_) 'signal))
                    ((symbol-function 'process-exit-status) (lambda (_) 2)))
            (arch--pkg-sentinel proc "interrupt\n")
            (with-current-buffer buf
              (should (string-match-p "terminated by signal SIGINT" (buffer-string))))))
      (kill-buffer buf))))

(ert-deftest arch-test-interactive-signal-handlers ()
  "Interactive signal handlers send signals to the running process in buffer."
  (let* ((buf (get-buffer-create "*arch:test-sig-handlers*"))
         (proc (start-process "test-sleep" buf "sleep" "10")))
    (unwind-protect
        (with-current-buffer buf
          (arch-install-mode)
          ;; Interrupt process
          (arch-install-interrupt-process)
          (accept-process-output proc 1)
          (should (memq (process-status proc) '(signal exit))))
      (when (process-live-p proc)
        (kill-process proc))
      (kill-buffer buf))))

(ert-deftest arch-test-auto-scroll-in-filter-and-sentinel ()
  "arch--pkg-filter and sentinel auto-scroll windows to point-max."
  (arch-test--with-frame frame
    (let ((buf (get-buffer-create "*arch:test-scroll*")))
      (unwind-protect
          (progn
            (with-current-buffer buf
              (arch-install-mode))
            (let* ((win (selected-window))
                   (proc (make-process :name "test-scroll-proc"
                                       :buffer buf
                                       :command '("sh" "-c" "echo line1; sleep 0.1; echo line2")
                                       :filter #'arch--pkg-filter
                                       :sentinel #'arch--pkg-sentinel)))
              (set-window-buffer win buf)
              (while (process-live-p proc)
                (accept-process-output proc 0.2))
              (should (= (window-point win) (with-current-buffer buf (point-max))))))
        (kill-buffer buf)))))
(ert-deftest arch-test-pkg-filter-collapses-carriage-returns ()
  "arch--pkg-filter collapses \\r-overwritten progress lines instead of
concatenating them onto one giant line, as `git clone'/`makepkg' progress
output does."
  (let ((buf (get-buffer-create "*arch:test-cr*")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (arch-install-mode))
          (let ((proc (make-process :name "test-cr-proc"
                                    :buffer buf
                                    :command '("printf" "a: 1%%\ra: 50%%\ra: 100%%\ndone\n")
                                    :filter #'arch--pkg-filter
                                    :sentinel #'arch--pkg-sentinel)))
            (while (process-live-p proc)
              (accept-process-output proc 0.2))
            (with-current-buffer buf
              (should (string-match-p "a: 100%" (buffer-string)))
              (should-not (string-match-p "a: 1%a: 50%" (buffer-string))))))
      (kill-buffer buf))))

;;; Dependency graph tests

(ert-deftest arch-test-depgraph-build-and-queries ()
  "arch-depgraph-build creates forward and reverse dependency maps."
  (let* ((pkgs '(alpha beta gamma delta))
         (deps-table #s(hash-table size 4 test equal data (alpha (beta gamma) beta (gamma) gamma nil delta nil)))
         (graph (arch-depgraph-build 'test pkgs (lambda (p) (gethash p deps-table)))))
    (should (equal (arch-depgraph-dependencies graph 'alpha) '(beta gamma)))
    (should (equal (arch-depgraph-dependents graph 'gamma) '(alpha beta)))
    (should (equal (arch-depgraph-zero-dependencies graph) '(delta gamma)))
    (should (equal (arch-depgraph-zero-dependents graph) '(alpha delta)))))

(ert-deftest arch-test-depgraph-transitive-and-cycle-safe ()
  "Transitive queries traverse reachable nodes and terminate on cycles."
  (let* ((pkgs '(a b c))
         (deps-table #s(hash-table size 3 test equal data (a (b) b (c) c (a))))
         (graph (arch-depgraph-build 'cycle pkgs (lambda (p) (gethash p deps-table)))))
    (should (equal (arch-depgraph-dependencies graph 'a t) '(a b c)))
    (should (equal (arch-depgraph-dependents graph 'a t) '(a b c)))))

(ert-deftest arch-test-depgraph-deps-of-dependents ()
  "arch-depgraph-deps-of-dependents gathers dependencies of all dependents."
  (let* ((pkgs '(root app1 app2 helper1 helper2))
         (deps-table #s(hash-table size 5 test equal
                                   data (app1 (root helper1)
                                         app2 (root helper2)
                                         root nil
                                         helper1 nil
                                         helper2 nil)))
         (graph (arch-depgraph-build 'tree pkgs (lambda (p) (gethash p deps-table)))))
    ;; app1 and app2 depend on root.
    ;; The dependencies of app1 and app2 are: (root helper1) and (root helper2).
    ;; Excluding root itself, deps-of-dependents for root is (helper1 helper2).
    (should (equal (arch-depgraph-deps-of-dependents graph 'root) '(helper1 helper2)))))

(ert-deftest arch-test-depgraph-cache-and-clear ()
  "arch-depgraph-get caches graphs and arch-depgraph-clear evicts them."
  (let ((arch-depgraph--cache (make-hash-table :test #'equal))
        (calls 0))
    (let ((b-fn (lambda () (cl-incf calls) (arch-depgraph-build 'd1 '(x) (lambda (_) nil)))))
      (should (arch-depgraph-get 'd1 b-fn))
      (should (= calls 1))
      (should (arch-depgraph-get 'd1 b-fn))
      (should (= calls 1))
      (arch-depgraph-clear 'd1)
      (should (arch-depgraph-get 'd1 b-fn))
      (should (= calls 2)))))

(provide 'arch-test)
;;; arch-test.el ends here

(ert-deftest arch-test-aur-search-list-install-and-refresh ()
  "AUR search results remain in a refreshable list and install through ABS."
  (let* ((pkg (arch-pkg--make :name "sample-aur" :repo "aur" :version "1" :description "Sample"))
         (arch--cache-populated-p t)
         (calls 0) installed view)
    (cl-letf (((symbol-function 'arch--search-packages)
               (lambda (query aur) (should (equal query "sample")) (should aur)
                 (cl-incf calls) (list pkg)))
              ((symbol-function 'arch--foreign-packages) (lambda () (make-hash-table :test #'equal)))
              ((symbol-function 'arch--upgradeable-packages) (lambda () (make-hash-table :test #'equal)))
              ((symbol-function 'arch-abs-install) (lambda (name) (setq installed name)))
              ((symbol-function 'pop-to-buffer) #'identity))
      (unwind-protect
          (progn
            (setq view (arch-search-aur "sample"))
            (with-current-buffer view
              (should (string-match-p "sample" (buffer-name)))
              (should (derived-mode-p 'arch-list-mode))
              (should (arch-pkg-aur-p (caar tabulated-list-entries)))
              (goto-char (point-min))
              (arch-list-install)
              (should (equal installed "sample-aur"))
              (arch-list-refresh)
              (should (= calls 2))))
        (when (buffer-live-p view) (kill-buffer view))))))

(ert-deftest arch-test-aur-search-info-fallback ()
  "AUR search metadata provides details and links when pacman has no info."
  (cl-letf (((symbol-function 'arch--cached-info) #'ignore)
            ((symbol-function 'arch--pkg-aur-source-p) #'ignore)
            ((symbol-function 'arch--pacman-files) #'ignore))
    (unwind-protect
        (progn
          (arch-show-info "sample-aur" '(name "sample-aur" repository "aur" version "1" description "Sample"))
          (with-current-buffer "*arch-info<sample-aur>*"
            (should arch--info-aur-p)
            (should (string-match-p "aur.archlinux.org/packages/sample-aur" (buffer-string)))))
      (when-let* ((buf (get-buffer "*arch-info<sample-aur>*"))) (kill-buffer buf)))))

(ert-deftest arch-test-upgradeable-includes-aur ()
  "The upgradeable set combines pacman and yay AUR updates."
  (cl-letf (((symbol-function 'executable-find) (lambda (_) "/usr/bin/yay"))
            ((symbol-function 'arch--run-sync)
             (lambda (args &optional _success)
               (if (equal (car args) "yay") "aur-pkg 1 -> 2\n" "repo-pkg 1 -> 2\n"))))
    (let ((upgrades (arch--upgradeable-packages)))
      (should (gethash "aur-pkg" upgrades))
      (should (gethash "repo-pkg" upgrades)))))

(ert-deftest arch-test-worker-serializes-operations ()
  "Queued operations run in order in the same worker buffer."
  (let ((arch--worker-queue nil) (arch-bury-progress-buffers t)
        (buf (arch--worker-buffer)))
    (unwind-protect
        (progn
          (arch--pkg-run "first" '("sh" "-c" "sleep 0.1; echo first"))
          (arch--pkg-run "second" '("echo" "second"))
          (arch--pkg-run "third" '("echo" "third"))
          (while (or arch--worker-queue (get-buffer-process buf))
            (accept-process-output nil 0.1))
          (with-current-buffer buf
            (should (string-match-p "first.*second.*third" (replace-regexp-in-string "\n" " " (buffer-string))))
            (should (equal default-directory (expand-file-name "~/")))))
      (when-let* ((proc (get-buffer-process buf))) (delete-process proc))
      (kill-buffer buf))))

(ert-deftest arch-test-worker-shows-command-and-preserves-point ()
  "The worker identifies its command and preserves a reader's position."
  (let ((arch--worker-queue nil) (arch-bury-progress-buffers t)
        (buf (arch--worker-buffer)))
    (unwind-protect
        (let ((proc (arch--worker-run '("sh" "-c" "sleep 0.2; echo done"))))
          (with-current-buffer buf
            (should (string-match-p "sleep" arch--worker-status))
            (goto-char (point-min)))
          (while (process-live-p proc) (accept-process-output proc 0.1))
          (with-current-buffer buf
            (should (= (point) (point-min)))
            (should-not arch--worker-status)))
      (when-let* ((proc (get-buffer-process buf))) (delete-process proc))
      (kill-buffer buf))))

(ert-deftest arch-test-worker-continues-after-hook-error ()
  "A failed completion hook does not block queued operations."
  (let ((arch--worker-queue nil) (arch-bury-progress-buffers t)
        (arch-after-install-hook (list (lambda (_) (error "hook failure"))))
        (buf (arch--worker-buffer)))
    (unwind-protect
        (progn
          (arch--pkg-run "first" '("sh" "-c" "sleep 0.1") 'install "first")
          (arch--pkg-run "second" '("echo" "after-error"))
          (while (or arch--worker-queue (get-buffer-process buf))
            (accept-process-output nil 0.1))
          (with-current-buffer buf (should (string-match-p "after-error" (buffer-string)))))
      (when-let* ((proc (get-buffer-process buf))) (delete-process proc))
      (kill-buffer buf))))

(ert-deftest arch-test-aur-run-backend-protocol ()
  "AUR dispatch uses registered ABS or helper functions."
  (let* (calls
        (backend (arch-backend--make
                  :name "custom"
                  :abs-install-fn (lambda (name) (push (list 'abs name) calls))
                  :aur-batch-fn (lambda (names op) (push (list 'helper names op) calls)))))
    (cl-letf (((symbol-function 'arch--aur-backend) (lambda () backend)))
      (let ((arch-aur-install-method 'abs))
        (arch--aur-run '("a" "b") 'upgrade)
        (should (equal calls '((abs "b") (abs "a")))))
      (let ((arch-aur-install-method 'helper))
        (arch--aur-run '("a" "b") 'upgrade)
        (should (equal (car calls) '(helper ("a" "b") upgrade)))))))

(ert-deftest arch-test-aur-entry-points-dispatch ()
  "AUR install and upgrade entry points honor the configured method."
  (let ((pkg (arch-pkg--make :name "aur-pkg" :aur-p t)) calls)
    (cl-letf (((symbol-function 'arch--package-aur-p) (lambda (_) t))
              ((symbol-function 'arch-list--pkg-at-point) (lambda () pkg))
              ((symbol-function 'arch--aur-run) (lambda (names op) (push (list names op) calls))))
      (arch-install "aur-pkg")
      (arch-list-upgrade)
      (should (equal calls '((("aur-pkg") upgrade) (("aur-pkg") install)))))))

(ert-deftest arch-test-aur-marked-dispatch ()
  "Marked AUR installs and upgrades pass through the configured dispatcher."
  (let ((arch--marked (make-hash-table :test #'equal))
        (arch--all-entries (list (list (arch-pkg--make :name "foreign" :aur-p t))))
        calls)
    (setf (map-elt arch--marked "foreign") t)
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
              ((symbol-function 'arch--aur-run) (lambda (names op) (push (list names op) calls))))
      (arch-list-install-marked)
      (arch-list-upgrade-marked)
      (should (equal calls '((("foreign") upgrade) (("foreign") install)))))))
