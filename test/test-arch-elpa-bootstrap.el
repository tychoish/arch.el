;;; test-arch-elpa-bootstrap.el --- Tests for arch-elpa-bootstrap -*- lexical-binding: t; -*-

;;; Commentary:
;; ERT unit tests for catalog registration, .elpaish-commit marker tracking,
;; load-path synchronization, quickstart optimization advice deduplication,
;; and stale package cleanup.

;;; Code:

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'arch-elpa-bootstrap)

(declare-function elpaish-install--package-quickstart-refresh-optimize "elpaish-install" (orig-fn &rest args))

(ert-deftest arch-elpa-bootstrap-test-register-packages-and-groups ()
  "Package and group registration respects install vs upgrade policies."
  (let ((arch-elpa-packages-list nil)
        (arch-elpa-upgrade-packages-list nil)
        (arch-elpa-package-groups nil))
    (arch-elpa-register-packages 'alpha '(beta alpha))
    (should (equal arch-elpa-packages-list '(alpha beta)))
    (should-not arch-elpa-upgrade-packages-list)

    (arch-elpa-register-upgrade-packages 'gamma '(alpha gamma))
    (should (equal arch-elpa-packages-list '(alpha beta gamma)))
    (should (equal arch-elpa-upgrade-packages-list '(gamma alpha)))

    (arch-elpa-register-groups
     '((core . (delta alpha))
       (install-extras . (epsilon))
       (pinned :policy install :packages (zeta))))
    (should (equal (arch-elpa-get-group-packages 'core) '(delta alpha)))
    (should (equal (arch-elpa-get-group-packages 'install-extras) '(epsilon)))
    (should (equal (arch-elpa-get-group-packages 'pinned) '(zeta)))
    (should (memq 'delta arch-elpa-upgrade-packages-list))
    (should-not (memq 'epsilon arch-elpa-upgrade-packages-list))
    (should-not (memq 'zeta arch-elpa-upgrade-packages-list))
    (should (memq 'epsilon arch-elpa-packages-list))
    (should (memq 'zeta arch-elpa-packages-list)))
  (let ((arch-elpa-packages-list nil)
        (arch-elpa-upgrade-packages-list nil)
        (arch-elpa-package-groups '((core . (delta alpha))
                                    (install-extras . (epsilon)))))
    (arch-elpa-register-groups)
    (should (equal (arch-elpa-get-group-packages 'core) '(delta alpha)))
    (should (equal (arch-elpa-get-group-packages 'install-extras) '(epsilon)))
    (should (equal arch-elpa-upgrade-packages-list '(delta alpha)))
    (should (equal arch-elpa-packages-list '(delta alpha epsilon)))))

(ert-deftest arch-elpa-bootstrap-test-commit-marker-persistence ()
  "Write, read, match, and clear .elpaish-commit markers cleanly."
  (let* ((tmp (make-temp-file "arch-elpa-commit-" t))
         (pkg-dir (expand-file-name "demo-1.0" tmp))
         (desc (package-desc-create :name 'demo :version '(1 0) :dir pkg-dir))
         (package-alist `((demo ,desc)))
         (arch-desc (package-desc-create
                     :name 'demo :version '(1 0)
                     :extras '((:commit . "abc123def456")))))
    (unwind-protect
        (progn
          (make-directory pkg-dir t)
          (should-not (arch-elpa--read-installed-commit 'demo))
          (should (equal (arch-elpa--archive-commit arch-desc) "abc123def456"))

          (arch-elpa--write-installed-commit desc "abc123def456" 'snapshot)
          (let ((read-back (arch-elpa--read-installed-commit 'demo)))
            (should (equal (plist-get read-back :commit) "abc123def456"))
            (should (eq (plist-get read-back :stream) 'snapshot)))
          (should (arch-elpa--commit-matches-p 'demo "abc123def456" 'snapshot))
          (should-not (arch-elpa--commit-matches-p 'demo "abc123def456" 'stable))
          (should-not (arch-elpa--commit-matches-p 'demo "deadbeef" 'snapshot))

          ;; Legacy plain string marker format remains readable.
          (with-temp-file (expand-file-name arch-elpa--commit-marker-file pkg-dir)
            (insert (prin1-to-string "legacyhash123") "\n"))
          (should (equal (plist-get (arch-elpa--read-installed-commit 'demo) :commit)
                         "legacyhash123"))

          ;; Writing nil or "uncommitted" removes the marker file.
          (arch-elpa--write-installed-commit desc "uncommitted" 'snapshot)
          (should-not (file-exists-p
                       (expand-file-name arch-elpa--commit-marker-file pkg-dir))))
      (delete-directory tmp t))))

(ert-deftest arch-elpa-bootstrap-test-quickstart-advice-deduplication ()
  "Ensuring quickstart advice removes legacy elpaish advice and does not duplicate."
  (unwind-protect
      (cl-letf (((symbol-function 'elpaish-install--package-quickstart-refresh-optimize)
                 (lambda (orig &rest args) (apply orig args))))
        (advice-add 'package-quickstart-refresh :around
                    #'elpaish-install--package-quickstart-refresh-optimize)
        (should (advice-member-p #'elpaish-install--package-quickstart-refresh-optimize
                                 'package-quickstart-refresh))
        (arch-elpa--ensure-quickstart-advice)
        (arch-elpa--ensure-quickstart-advice)
        (should-not (advice-member-p #'elpaish-install--package-quickstart-refresh-optimize
                                     'package-quickstart-refresh))
        (should (advice-member-p #'arch-elpa--package-quickstart-refresh-optimize
                                 'package-quickstart-refresh))
        (let ((matches 0))
          (advice-mapc (lambda (sym _props)
                         (when (eq sym #'arch-elpa--package-quickstart-refresh-optimize)
                           (cl-incf matches)))
                       'package-quickstart-refresh)
          (should (= matches 1))))
    (advice-remove 'package-quickstart-refresh
                   #'elpaish-install--package-quickstart-refresh-optimize)
    (advice-remove 'package-quickstart-refresh
                   #'arch-elpa--package-quickstart-refresh-optimize)))

(ert-deftest arch-elpa-bootstrap-test-optimize-and-flush-quickstart ()
  "Quickstart optimizer strips boilerplate and flush respects pending state."
  (let ((tmp (make-temp-file "arch-elpa-qs-" t)))
    (unwind-protect
        (let ((qs-file (expand-file-name "package-quickstart.el" tmp)))
          (with-temp-file qs-file
            (insert ";;; package-quickstart.el --- quickstart\n"
                    ";; header\n"
                    ";;; Code:\n\n"
                    "(let* ((load-file-name \"/tmp/elpa/foo-1.0/foo-autoloads.el\")(load-true-file-name load-file-name))\n"
                    "(add-to-list 'load-path (or (and load-file-name (directory-file-name (file-name-directory load-file-name))) (car load-path)))\n"
                    "(autoload 'foo \"foo\" \"Docstring\" t)\n"
                    "(register-definition-prefixes \"foo\" '(\"foo-\"))\n"
                    "(provide 'foo-autoloads))\n"))
          (arch-elpa-optimize-quickstart-file qs-file)
          (with-temp-buffer
            (insert-file-contents qs-file)
            (let ((text (buffer-string)))
              (should (string-match-p "(setq load-path" text))
              (should (string-match-p "/tmp/elpa/foo-1.0" text))
              (should-not (string-match-p "register-definition-prefixes" text))
              (should-not (string-match-p "provide 'foo-autoloads" text))
              (should (string-match-p "(autoload 'foo \"foo\" nil t)" text))))

          (let ((refreshes 0)
                (arch-elpa--quickstart-refresh-timer nil))
            (cl-letf (((symbol-function 'arch-elpa-refresh-package-quickstart)
                       (lambda (&rest _) (cl-incf refreshes) t)))
              (arch-elpa-flush-package-quickstart)
              (should (= refreshes 0))
              (arch-elpa-flush-package-quickstart t)
              (should (= refreshes 1)))))
      (delete-directory tmp t))))

(defmacro arch-elpa-bootstrap-test--with-fresh-quickstart (&rest body)
  "Run BODY with a fresh quickstart .el/.elc pair and an older package dir."
  (declare (indent 0))
  `(let* ((tmp (make-temp-file "arch-elpa-qs-fresh-" t))
          (package-user-dir (expand-file-name "elpa" tmp))
          (package-quickstart-file (expand-file-name "package-quickstart.el" tmp))
          (elc (concat (file-name-sans-extension package-quickstart-file) ".elc"))
          (arch-elpa-quickstart-rebuild-needed nil))
     (unwind-protect
         (progn
           (make-directory package-user-dir t)
           (set-file-times package-user-dir (seconds-to-time 100))
           (with-temp-file package-quickstart-file (insert ";; qs\n"))
           (set-file-times package-quickstart-file (seconds-to-time 200))
           (with-temp-file elc (insert ";; elc\n"))
           (set-file-times elc (seconds-to-time 300))
           ,@body)
       (delete-directory tmp t))))

(ert-deftest arch-elpa-bootstrap-test-quickstart-fresh-baseline ()
  "A quickstart newer than the package directory is not stale."
  (arch-elpa-bootstrap-test--with-fresh-quickstart
    (should-not (arch-elpa-package-quickstart-stale-p))))

(ert-deftest arch-elpa-bootstrap-test-quickstart-stale-after-package-removal ()
  "A package directory newer than the quickstart (e.g. a removal) is stale."
  (arch-elpa-bootstrap-test--with-fresh-quickstart
    (set-file-times package-user-dir (seconds-to-time 400))
    (should (arch-elpa-package-quickstart-stale-p))))

(ert-deftest arch-elpa-bootstrap-test-quickstart-rebuild-flag-forces-refresh ()
  "The rebuild flag makes quickstart stale and a successful refresh clears it."
  (arch-elpa-bootstrap-test--with-fresh-quickstart
    (setq arch-elpa-quickstart-rebuild-needed t)
    (should (arch-elpa-package-quickstart-stale-p))
    (let ((refreshed 0))
      (cl-letf (((symbol-function 'arch-elpa--ensure-quickstart-advice) #'ignore)
                ((symbol-function 'arch-elpa-sync-package-load-paths) #'ignore)
                ((symbol-function 'native-comp-available-p) #'ignore)
                ((symbol-function 'package-quickstart-refresh)
                 (lambda () (cl-incf refreshed))))
        (should (arch-elpa-refresh-package-quickstart))
        (should (= refreshed 1))
        (should-not arch-elpa-quickstart-rebuild-needed)
        (should-not (arch-elpa-refresh-package-quickstart))
        (should (= refreshed 1))))))

(ert-deftest arch-elpa-bootstrap-test-quickstart-failed-refresh-keeps-flag ()
  "A refresh that signals an error leaves the rebuild request in place."
  (arch-elpa-bootstrap-test--with-fresh-quickstart
    (setq arch-elpa-quickstart-rebuild-needed t)
    (cl-letf (((symbol-function 'arch-elpa--ensure-quickstart-advice) #'ignore)
              ((symbol-function 'arch-elpa-sync-package-load-paths) #'ignore)
              ((symbol-function 'package-quickstart-refresh)
               (lambda () (error "Refresh failed"))))
      (should-error (arch-elpa-refresh-package-quickstart))
      (should arch-elpa-quickstart-rebuild-needed))))

(ert-deftest arch-elpa-bootstrap-test-clean-stale-packages-and-load-path ()
  "Clean stale versions and prune older package directories from `load-path'."
  (let* ((tmp (make-temp-file "arch-elpa-stale-" t))
         (package-user-dir tmp)
         (old-dir (expand-file-name "multipkg-1.0.0" tmp))
         (new-dir (expand-file-name "multipkg-2.0.0" tmp))
         (single-dir (expand-file-name "singlepkg-1.2" tmp))
         (old-tar (expand-file-name "multipkg-1.0.0.tar" tmp))
         (load-path (cons old-dir (copy-sequence load-path))))
    (unwind-protect
        (progn
          (make-directory old-dir t)
          (make-directory new-dir t)
          (make-directory single-dir t)
          (with-temp-file old-tar (insert "tar"))
          (arch-elpa-sync-package-load-paths)
          (should (member new-dir load-path))
          (should-not (member old-dir load-path))
          (let ((scheduled 0))
            (cl-letf (((symbol-function 'arch-elpa-schedule-quickstart-refresh)
                       (lambda (&rest _) (cl-incf scheduled))))
              (should (= (arch-elpa-clean-stale-packages t) 1))
              (should (= scheduled 1))
              (should-not (file-directory-p old-dir))
              (should-not (file-exists-p old-tar))
              (should (file-directory-p new-dir))
              (should (file-directory-p single-dir)))))
      (delete-directory tmp t))))

(ert-deftest arch-elpa-bootstrap-test-install-sync-async-and-fallback ()
  "Sync and background async install honor `elpaish-bootstrap-packages' fallback."
  (dlet ((arch-elpa-packages-list nil)
         (elpaish-bootstrap-packages '(boot-a boot-b))
         (arch-elpa-bootstrap-finished-functions nil)
         (arch-elpa--active-cancel-handle nil))
    (let ((installed nil)
          (queue nil)
          (displayed nil))
    (cl-letf (((symbol-function 'package-initialize) #'ignore)
              ((symbol-function 'package-refresh-contents) #'ignore)
              ((symbol-function 'arch-elpa-refresh-archives-async)
               (lambda (cb) (funcall cb nil) nil))
              ((symbol-function 'package-installed-p)
               (lambda (pkg) (memq pkg installed)))
              ((symbol-function 'package-install)
               (lambda (pkg &rest _) (push pkg installed)))
              ((symbol-function 'display-buffer)
               (lambda (buf &rest _) (push (buffer-name buf) displayed)))
              ((symbol-function 'run-at-time)
               (lambda (_delay repeat fn &rest _)
                 (unless repeat (setq queue (append queue (list fn))))
                 'fake-timer))
              ((symbol-function 'cancel-timer) #'ignore))
      ;; Background :async t runs quietly without popping progress UI.
      (let ((cb-res nil))
        (arch-elpa-install-packages :async t
                                    :callback (lambda (res) (setq cb-res res)))
        (while queue (funcall (pop queue)))
        (should (equal (sort (copy-sequence installed) #'string-lessp)
                       '(boot-a boot-b)))
        (should-not displayed)
        (should-not arch-elpa--active-plan)
        (should (= (length cb-res) 2)))
      ;; Sync install when already installed does not fail and skips reinstall.
      (setq installed '(boot-a))
      (let ((res (arch-elpa-install-packages :sync t)))
        (should (= (length res) 1))
        (should (eq (plist-get (car res) :pkg) 'boot-b))
        (should (eq (plist-get (car res) :status) :installed)))))))

(ert-deftest arch-elpa-bootstrap-test-commit-skip-and-ops-upgrade ()
  "`arch-elpa--process-package' and `arch-elpa-ops-upgrade' honor commit markers."
  (let* ((tmp (make-temp-file "arch-elpa-ops-" t))
         (pkg-dir (expand-file-name "pkg-c-1.0" tmp))
         (inst-desc (package-desc-create :name 'pkg-c :version '(1 0) :dir pkg-dir))
         (arch-desc (package-desc-create :name 'pkg-c :version '(2 0)
                                         :extras '((:commit . "samehash123"))))
         (package-alist `((pkg-c ,inst-desc)))
         (package-archive-contents `((pkg-c ,arch-desc)))
         (package-archives '(("elpaish" . "https://example.invalid/")))
         (package-quickstart-file (expand-file-name "package-quickstart.el" tmp))
         (arch-elpa-bootstrap-finished-functions nil)
         (qs-refreshes 0)
         (upgraded-calls 0))
    (unwind-protect
        (progn
          (make-directory pkg-dir t)
          (arch-elpa--write-installed-commit inst-desc "samehash123" nil)
          (cl-letf (((symbol-function 'package-initialize) #'ignore)
                    ((symbol-function 'package-refresh-contents) #'ignore)
                    ((symbol-function 'arch-elpa-schedule-quickstart-refresh)
                     (lambda (&rest _) (cl-incf qs-refreshes)))
                    ((symbol-function 'package-installed-p) (lambda (p) (eq p 'pkg-c)))
                    ((symbol-function 'package-upgrade)
                     (lambda (_p) (cl-incf upgraded-calls))))
            (should (arch-elpa--package-up-to-date-p 'pkg-c 'upgrade))
            (let ((res (arch-elpa--process-package 'pkg-c 'upgrade nil)))
              (should (eq (plist-get res :status) :up-to-date))
              (should (= upgraded-calls 0)))
            (let ((ops-res (arch-elpa-ops-upgrade :all t)))
              (should (equal (plist-get ops-res :status) "ok"))
              (should (= (length (plist-get ops-res :upgraded)) 0))
              (should (= qs-refreshes 0)))
            ;; Different archive commit triggers upgrade.
            (setf (package-desc-extras arch-desc) '((:commit . "newhash456")))
            (should-not (arch-elpa--package-up-to-date-p 'pkg-c 'upgrade))
            (let ((ops-res (arch-elpa-ops-upgrade :packages '("pkg-c"))))
              (should (equal (plist-get ops-res :status) "ok"))
              (should (= upgraded-calls 1))
              (should (= qs-refreshes 1))
              (should (= (length (plist-get ops-res :upgraded)) 1)))))
      (delete-directory tmp t))))

(ert-deftest arch-elpa-bootstrap-test-upgrade-group-and-progress-mode ()
  "Interactive group upgrade renders a `hitl-plan-mode' buffer and honors bury setting."
  (dlet ((arch-elpa-packages-list '(pkg-u1 pkg-u2))
         (arch-elpa-upgrade-packages-list '(pkg-u1 pkg-u2))
         (arch-elpa-package-groups '((core . (pkg-u1 pkg-u2))))
         (arch-elpa-bootstrap-finished-functions nil)
         (arch-elpa--active-cancel-handle nil)
         (arch-elpa--active-plan nil)
         (arch-bury-progress-buffers t)
         (hitl-plan-directory (make-temp-file "arch-elpa-plan-" t))
         (hitl-plan--store (make-hash-table :test #'equal))
         (package-archives '(("gnu" . "https://elpa.gnu.org/packages/")))
         (package-archive-contents '((dummy))))
    (let ((displayed nil)
          (buried nil)
          (queue nil)
          (finished nil)
          plan-buf)
    (unwind-protect
        (cl-letf (((symbol-function 'package-initialize) #'ignore)
                  ((symbol-function 'package-refresh-contents) #'ignore)
                  ((symbol-function 'package--download-one-archive) #'ignore)
                  ((symbol-function 'package-read-all-archive-contents) #'ignore)
                  ((symbol-function 'package--build-compatibility-table) #'ignore)
                  ((symbol-function 'arch-elpa-clean-stale-packages) (lambda (&rest _) 0))
                  ((symbol-function 'display-buffer)
                   (lambda (buf &rest _) (push (buffer-name buf) displayed)))
                  ((symbol-function 'bury-buffer)
                   (lambda (buf &rest _) (push (buffer-name buf) buried)))
                  ((symbol-function 'run-at-time)
                   (lambda (_delay repeat fn &rest args)
                     (when (and (not repeat) (not (eq fn #'undo-auto--boundary-timer)))
                       (setq queue (append queue (list (lambda () (apply fn args))))))
                     'fake-timer))
                  ((symbol-function 'cancel-timer) #'ignore)
                  ((symbol-function 'arch-elpa--package-up-to-date-p)
                   (lambda (&rest _) nil))
                  ((symbol-function 'arch-elpa--process-package)
                   (lambda (pkg &rest _)
                     (list :pkg pkg :status :upgraded :from "1.0" :to "2.0"))))
          (arch-elpa-upgrade-group 'core)
          (should arch-elpa--active-plan)
          (setq plan-buf (hitl-plan-ui-buffer-name arch-elpa--active-plan))
          (should-not displayed)
          (should (member plan-buf buried))
          (with-current-buffer plan-buf
            (should (derived-mode-p 'hitl-plan-mode))
            (should-not (string-match-p "^Archive:" (buffer-string)))
            (should (string-match-p "refresh-archives +archive +gnu" (buffer-string)))
            (should (string-match-p "pkg-u1" (buffer-string))))
          ;; Refresh + package steps + quickstart run cooperatively one per tick.
          (while queue (funcall (pop queue)))
          (with-current-buffer plan-buf
            (should (string-match-p "HITL plan .*\\[complete\\]" (buffer-string)))
            (should (string-match-p "\\[✓\\].*pkg-u1 (.*2\\.0)" (buffer-string)))
            (should (string-match-p "\\[✓\\].*pkg-u2 (.*2\\.0)" (buffer-string))))
          ;; Also verify non-buried display when arch-bury-progress-buffers is nil.
          (setq arch-bury-progress-buffers nil
                displayed nil
                buried nil)
          (arch-elpa-upgrade-packages '(pkg-u1) :sync t
                                      :callback (lambda (res) (setq finished res)))
          (should (seq-some (lambda (b) (string-prefix-p "*hitl-plan: " b)) displayed))
          (should (= (length finished) 1)))
      (dolist (b (buffer-list))
        (when (string-prefix-p "*hitl-plan: " (buffer-name b))
          (with-current-buffer b
            (setq-local kill-buffer-query-functions nil))
          (kill-buffer b)))
      (delete-directory hitl-plan-directory t)))))

(ert-deftest arch-elpa-bootstrap-test-local-install-guards ()
  "Local source builds signal clear `user-error' without elpaish, and succeed when loaded."
  (cl-letf (((symbol-function 'elpaish-build-source-artifact) nil)
            ((symbol-function 'elpaish-resolve-recipe) nil)
            ((symbol-function 'elpaish-build-package) nil))
    (fmakunbound 'elpaish-build-source-artifact)
    (fmakunbound 'elpaish-resolve-recipe)
    (fmakunbound 'elpaish-build-package)
    (should-error (arch-elpa-install-local "/tmp/some-repo") :type 'user-error)
    (should-error (arch-elpa-install-local-packages 'all :sync t) :type 'user-error))
  (let* ((installed-artifact nil)
         (desc (package-desc-create :name 'localpkg :version '(1 0) :dir "/tmp/localpkg-1.0")))
    (cl-letf (((symbol-function 'elpaish-build-source-artifact)
               (lambda (repo &rest _args)
                 (list :artifact (expand-file-name "localpkg-1.0.el" repo)
                       :recipe 'mock-recipe
                       :clean-hash "hash123"
                       :name "localpkg")))
              ((symbol-function 'arch-elpa--install-built-artifact)
               (lambda (pkg artifact &rest _)
                 (setq installed-artifact (list pkg artifact))
                 (list :status :installed :pkg pkg :desc desc))))
      (let ((res (arch-elpa-install-local "/tmp/mock-repo")))
        (should (eq res desc))
        (should (equal installed-artifact
                       '(localpkg "/tmp/mock-repo/localpkg-1.0.el")))))))

(ert-deftest arch-elpa-bootstrap-test-replacement-commands-autoloaded-and-interactive ()
  "All `arch-elpa-*' replacement commands have autoload cookies and are interactive."
  (let* ((src-dir (file-name-directory (or (locate-library "arch-elpa-bootstrap")
                                           "/home/tychoish/src/arch.el/arch-elpa-bootstrap.el")))
         (boot-file (expand-file-name "arch-elpa-bootstrap.el" src-dir))
         (temp-ld (make-temp-file "arch-autoloads-" nil ".el"))
         (cmds '(arch-elpa-install-packages
                 arch-elpa-upgrade-packages
                 arch-elpa-reinstall-packages
                 arch-elpa-upgrade-group
                 arch-elpa-install-local
                 arch-elpa-install-local-package
                 arch-elpa-install-local-packages
                 arch-elpa-upgrade-local
                 arch-elpa-rebuild-local-package
                 arch-elpa-toggle-reinstall-mode
                 arch-elpa-cancel
                 arch-elpa-reactivate-packages
                 arch-elpa-refresh-package-quickstart
                 arch-elpa-clean-stale-packages)))
    (unwind-protect
        (progn
          (when (fboundp 'loaddefs-generate)
            (loaddefs-generate (list src-dir) temp-ld nil nil nil t)
            (let ((contents (with-temp-buffer
                              (insert-file-contents temp-ld)
                              (buffer-string))))
              (dolist (cmd cmds)
                (should (string-match-p
                         (format "(autoload '%s " (regexp-quote (symbol-name cmd)))
                         contents)))))
          (should (file-exists-p boot-file))
          (dolist (cmd cmds)
            (should (fboundp cmd))
            (should (commandp cmd))
            (should (interactive-form cmd)))
          (let (captured)
            (cl-letf (((symbol-function 'arch-elpa--ensure-recipes-loaded) #'ignore)
                      ((symbol-function 'annotated-completing-read)
                       (lambda (&rest _) "reinstall"))
                      ((symbol-function 'arch-elpa-install-local-packages)
                       (lambda (&rest args) (setq captured args))))
              (call-interactively #'arch-elpa-upgrade-local)
              (should (equal captured '(upgrade :async t :force t))))))
      (when (file-exists-p temp-ld)
        (delete-file temp-ld)))))

(ert-deftest arch-elpa-bootstrap-test-async-archive-refresh-in-table ()
  "Archive refresh runs non-blockingly per archive after plan creation, with 0.1s default delay."
  (should (= (default-value 'arch-elpa-yield-delay) 0.1))
  (dlet ((arch-elpa-packages-list '(pkg-a))
         (arch-elpa-upgrade-packages-list '(pkg-a))
         (arch-elpa-bootstrap-finished-functions nil)
         (arch-elpa--active-cancel-handle nil)
         (arch-elpa--active-plan nil)
         (arch-bury-progress-buffers t)
         (hitl-plan-directory (make-temp-file "arch-elpa-async-arch-" t))
         (hitl-plan--store (make-hash-table :test #'equal))
         (package-archives '(("elpaish" . "https://example.invalid/elpaish/")
                             ("melpa" . "https://example.invalid/melpa/")))
         (package-archive-contents '((dummy)))
         (package--downloads-in-progress nil))
    (let ((downloaded nil)
          (queue nil)
          (captured-delays nil))
      (unwind-protect
          (cl-letf (((symbol-function 'package-initialize) #'ignore)
                    ((symbol-function 'package-read-all-archive-contents) #'ignore)
                    ((symbol-function 'package--build-compatibility-table) #'ignore)
                    ((symbol-function 'arch-elpa-clean-stale-packages) (lambda (&rest _) 0))
                    ((symbol-function 'bury-buffer) #'ignore)
                    ((symbol-function 'run-at-time)
                     (lambda (delay repeat fn &rest args)
                       (when (and (not repeat) (not (eq fn #'undo-auto--boundary-timer)))
                         (push delay captured-delays)
                         (setq queue (append queue (list (lambda () (apply fn args))))))
                       'fake-timer))
                    ((symbol-function 'cancel-timer) #'ignore)
                    ((symbol-function 'package--download-one-archive)
                     (lambda (archive file &optional async)
                       (push (list (car archive) file async) downloaded)
                       (when async
                         (push (cons archive file) package--downloads-in-progress))))
                    ((symbol-function 'arch-elpa--process-package)
                     (lambda (pkg &rest _)
                       (list :pkg pkg :status :upgraded :from "1.0" :to "2.0"))))
            (arch-elpa-upgrade-packages '(pkg-a) :paused t)
            ;; Plan is created before any archive download starts.
            (should-not downloaded)
            (should arch-elpa--active-plan)
            (let* ((plan arch-elpa--active-plan)
                   (steps (hitl-plan-steps plan)))
              (should (= (length steps) 4))
              (should (equal (plist-get (hitl-plan-step-target (nth 0 steps)) :archive) "elpaish"))
              (should (equal (plist-get (hitl-plan-step-target (nth 1 steps)) :archive) "melpa"))
              (with-current-buffer (hitl-plan-ui-buffer-name plan)
                (let ((s (buffer-string)))
                  (should-not (string-match-p "^Archive:" s))
                  (should (string-match-p "refresh-archives +archive +elpaish" s))
                  (should (string-match-p "refresh-archives +archive +melpa" s))))
              ;; Start async execution; first archive enters active without blocking.
              (hitl-plan-execute-async plan :yield-delay arch-elpa-yield-delay)
              (should (= (plist-get (hitl-plan-async-stats plan) :delay) 0.1))
              (with-current-buffer (hitl-plan-ui-buffer-name plan)
                (should (string-match-p "delay: 0\\.1s" (buffer-string))))
              (funcall (pop queue))
              (should (equal (car downloaded) '("elpaish" "archive-contents" t)))
              (should (eq (hitl-plan-step-status (nth 0 steps)) 'active))
              ;; Complete the async archive download via package.el callback.
              (package--update-downloads-in-progress
               (cons (assoc "elpaish" package-archives) "archive-contents"))
              (should (eq (hitl-plan-step-status (nth 0 steps)) 'done))
              ;; Next scheduled tick runs the second archive non-blockingly.
              (funcall (pop queue))
              (should (equal (car downloaded) '("melpa" "archive-contents" t)))
              (should (eq (hitl-plan-step-status (nth 1 steps)) 'active))
              (package--update-downloads-in-progress
               (cons (assoc "melpa" package-archives) "archive-contents"))
              (should (eq (hitl-plan-step-status (nth 1 steps)) 'done))
              ;; Remaining package + quickstart steps finish cleanly.
              (while queue (funcall (pop queue)))
              (should (eq (hitl-plan-status plan) 'complete))))
        (clrhash arch-elpa--download-callbacks)
        (advice-remove 'package--update-downloads-in-progress
                       #'arch-elpa--on-download-progress)
        (dolist (b (buffer-list))
          (when (string-prefix-p "*hitl-plan: " (buffer-name b))
            (with-current-buffer b
              (setq-local kill-buffer-query-functions nil))
            (kill-buffer b)))
        (delete-directory hitl-plan-directory t)))))

(provide 'test-arch-elpa-bootstrap)
(ert-deftest arch-elpa-bootstrap-test-quickstart-command-is-isolated-batch ()
  "The refresh subprocess is a batch Emacs configured for this quickstart file."
  (let* ((package-quickstart-file "/tmp/arch-qs/package-quickstart.el")
         (command (arch-elpa--quickstart-command)))
    (should (member "--batch" command))
    (should (member "-Q" command))
    (should (string-match-p (regexp-quote package-quickstart-file) (car (last command))))
    (should (string-match-p "package-quickstart-refresh" (car (last command))))))

(ert-deftest arch-elpa-bootstrap-test-ops-upgrade-async-no-sync-refresh ()
  "`arch-elpa-ops-upgrade' uses async refresh when `:async t'."
  (let ((package--initialized t)
        (package-archive-contents nil)
        (package-alist '((pkg-a nil)))
        (refresh-cb nil)
        (dispatched nil))
    (cl-letf (((symbol-function 'package-initialize) #'ignore)
              ((symbol-function 'package-refresh-contents)
               (lambda (&rest _) (error "sync package-refresh-contents called")))
              ((symbol-function 'arch-elpa-refresh-archives-async)
               (lambda (cb) (setq refresh-cb cb) nil))
              ((symbol-function 'arch-elpa--package-up-to-date-p) (lambda (&rest _) nil))
              ((symbol-function 'arch-elpa--do-packages-async)
               (lambda (targets &rest args) (setq dispatched (cons targets args)) nil)))
      (let ((res (arch-elpa-ops-upgrade :all t :refresh t :async t)))
        (should (equal (plist-get res :status) "started"))
        (should (eq (plist-get res :refreshing) t))
        (should refresh-cb)
        (should-not dispatched))
      (setq package-archive-contents '((pkg-a)))
      (funcall refresh-cb nil)
      (should (equal (car dispatched) '(pkg-a)))
      (should-not (plist-get (cdr dispatched) :refresh)))))

(ert-deftest arch-elpa-bootstrap-test-do-packages-async-no-sync-refresh ()
  "`arch-elpa--do-packages-async' refreshes archives asynchronously."
  (let ((package-archive-contents nil)
        (refresh-cb nil)
        (processed nil)
        (done nil))
    (cl-letf (((symbol-function 'package-initialize) #'ignore)
              ((symbol-function 'package-refresh-contents)
               (lambda (&rest _) (error "sync package-refresh-contents called")))
              ((symbol-function 'arch-elpa-refresh-archives-async)
               (lambda (cb) (setq refresh-cb cb) nil))
              ((symbol-function 'arch-elpa--process-package)
               (lambda (pkg _act _ref)
                 (push pkg processed)
                 (list :status :upgraded :pkg pkg)))
              ((symbol-function 'arch-elpa--report-summary) #'ignore))
      (let ((arch-elpa-bootstrap-finished-functions nil))
        (arch-elpa--do-packages-async
         '(pkg-a) :action 'upgrade :refresh t :delay 0
         :callback (lambda (res) (setq done res)))
        (should refresh-cb)
        (should-not processed)
        (setq package-archive-contents '((pkg-a)))
        (funcall refresh-cb nil)
        (let ((deadline (+ (float-time) 5)))
          (while (and (not done) (< (float-time) deadline))
            (sleep-for 0.01)))
        (should (equal processed '(pkg-a)))
        (should (= (length done) 1))))))

(ert-deftest arch-elpa-bootstrap-test-quickstart-async-skips-fresh-and-running ()
  "Async refresh starts nothing when fresh, and reuses a running process."
  (cl-letf (((symbol-function 'arch-elpa-package-quickstart-stale-p) (lambda () nil)))
    (let ((noninteractive nil)
          (arch-elpa--quickstart-process nil)
          (arch-elpa--quickstart-callbacks nil)
          (fresh-res :unset))
      (should-not (arch-elpa-refresh-package-quickstart-async
                   nil (lambda (err ref) (setq fresh-res (list err ref)))))
      (should (equal fresh-res '(nil nil)))
      (let ((proc (start-process "arch-test-sleep" nil "sleep" "5")))
        (unwind-protect
            (let ((arch-elpa--quickstart-process proc))
              (should (eq proc (arch-elpa-refresh-package-quickstart-async
                                t (lambda (&rest _) nil))))
              (should (= (length arch-elpa--quickstart-callbacks) 1)))
          (delete-process proc))))))

(ert-deftest arch-elpa-bootstrap-test-quickstart-async-regenerates-in-subprocess ()
  "A forced async refresh writes the quickstart file from a batch child."
  (let* ((dir (make-temp-file "arch-qs-" t))
         (package-user-dir (expand-file-name "elpa" dir))
         (package-quickstart-file (expand-file-name "package-quickstart.el" dir))
         (noninteractive nil)
         (arch-elpa--quickstart-process nil)
         (arch-elpa-quickstart-rebuild-needed t))
    (make-directory package-user-dir t)
    (unwind-protect
        (cl-letf (((symbol-function 'arch-elpa--native-compile-quickstart) #'ignore))
          (let ((proc (arch-elpa-refresh-package-quickstart-async t)))
            (should (processp proc))
            (let ((deadline (+ (float-time) 60)))
              (while (and (process-live-p proc) (< (float-time) deadline))
                (accept-process-output proc 0.2)))
            (should (file-exists-p package-quickstart-file))
            (should-not arch-elpa-quickstart-rebuild-needed)))
      (delete-directory dir t))))

(ert-deftest arch-elpa-bootstrap-test-upgrade-user-error-distinguishes-missing ()
  "`arch-elpa--process-package' fails when archive entry is absent, skips when current."
  (let* ((inst-desc (package-desc-create :name 'pkg-m :version '(1 0)))
         (arch-desc (package-desc-create :name 'pkg-m :version '(1 0)))
         (package-alist `((pkg-m ,inst-desc))))
    (cl-letf (((symbol-function 'package-initialize) #'ignore)
              ((symbol-function 'package-installed-p) (lambda (p) (eq p 'pkg-m)))
              ((symbol-function 'package-upgrade)
               (lambda (p) (user-error "Cannot upgrade `%s'" p))))
      (let ((package-archive-contents nil))
        (let ((res (arch-elpa--process-package 'pkg-m 'upgrade nil)))
          (should (eq (plist-get res :status) :failed))
          (should (string-match-p "Cannot upgrade" (plist-get res :error)))))
      (let ((package-archive-contents `((pkg-m ,arch-desc))))
        (let ((res (arch-elpa--process-package 'pkg-m 'upgrade nil)))
          (should (eq (plist-get res :status) :up-to-date)))))))

(ert-deftest arch-elpa-bootstrap-test-plan-format-summary-sprites-list ()
  "`arch-elpa--plan-format-summary' returns list of sprite duration strings."
  (let* ((hitl-plan-directory (make-temp-file "arch-sum-" t))
         (plan (hitl-plan-create :domain 'arch-elpa :targets '((:pkg a)) :ops '(upgrade)))
         (tbl (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (setf (map-elt tbl "w0") 1.5
                (map-elt tbl "w1") 2.5)
          (let ((arch-elpa--plan-sessions (make-hash-table :test #'equal)))
            (setf (map-elt arch-elpa--plan-sessions (hitl-plan-id plan))
                  (list :sprite-times tbl))
            (let ((sum (arch-elpa--plan-format-summary plan)))
              (should (equal (caar sum) "Sprites"))
              (should (listp (cdar sum)))
              (should (= 2 (length (cdar sum))))
              (should (string-match-p "^w0:" (car (cdar sum))))
              (should (string-match-p "^w1:" (cadr (cdar sum)))))))
      (delete-directory hitl-plan-directory t))))

(ert-deftest arch-elpa-bootstrap-test-repo-install-cleans-staging-on-failure ()
  "`arch-elpa--plan-op-repo-install' deletes staging dir and prefixes stage on failure."
  (let* ((hitl-plan-directory (make-temp-file "arch-repo-err-" t))
         (arch-elpa--plan-sessions (make-hash-table :test #'equal))
         (seen-staging nil)
         (completed-msg nil)
         (completed-status nil)
         (plan (hitl-plan-create :domain 'arch-elpa
                                 :targets '((:pkg broken-pkg))
                                 :ops '(repo-install)))
         (step (car (hitl-plan-steps plan))))
    (unwind-protect
        (cl-letf (((symbol-function 'arch-elpa--package-up-to-date-p) (lambda (&rest _) nil))
                  ((symbol-function 'arch-elpa--ensure-recipes-loaded) #'ignore)
                  ((symbol-function 'arch-elpa--resolve-recipe) (lambda (_) 'fake-recipe))
                  ((symbol-function 'arch-elpa--repo-clean-hash) (lambda (_) "abc"))
                  ((symbol-function 'sprite-future-p) (lambda (x) (eq (car-safe x) :fake-fut)))
                  ((symbol-function 'sprite-future-then)
                   (lambda (fut on-resolve &optional _on-reject)
                     (funcall on-resolve '(:status :failed :stage :preflight :error "lint error"))
                     fut))
                  ((symbol-function 'elpaish-async-build-package-in-sprite)
                   (lambda (_rec &rest args)
                     (setq seen-staging (plist-get args :staging-dir))
                     '(:fake-fut t)))
                  ((symbol-function 'hitl-plan-complete-step)
                   (lambda (_p _id st msg &rest _)
                     (setq completed-status st
                           completed-msg msg))))
          (let ((hitl-plan-current-plan plan)
                (hitl-plan-current-step step)
                (hitl-plan-current-target (hitl-plan-step-target step)))
            (arch-elpa--plan-op-repo-install)
            (should seen-staging)
            (should-not (file-exists-p seen-staging))
            (should (eq completed-status 'failed))
            (should (equal completed-msg "[preflight] lint error"))))
      (when (and seen-staging (file-directory-p seen-staging))
        (delete-directory seen-staging t))
      (delete-directory hitl-plan-directory t))))

(provide 'test-arch-elpa-bootstrap)
;;; test-arch-elpa-bootstrap.el ends here
