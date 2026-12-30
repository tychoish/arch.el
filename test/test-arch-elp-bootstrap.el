;;; test-arch-elp-bootstrap.el --- Tests for arch-elp-bootstrap -*- lexical-binding: t; -*-

;;; Commentary:
;; ERT unit tests for catalog registration, .elpaish-commit marker tracking,
;; load-path synchronization, quickstart optimization advice deduplication,
;; and stale package cleanup.

;;; Code:

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'arch-elp-bootstrap)

(declare-function sprite-future--make "sprite-future" (&rest args))
(declare-function elpaish-install--package-quickstart-refresh-optimize "elpaish-install" (orig-fn &rest args))

(ert-deftest arch-elp-bootstrap-test-register-packages-and-groups ()
  "Package and group registration respects install vs upgrade policies."
  (let ((arch-elp-packages-list nil)
        (arch-elp-upgrade-packages-list nil)
        (arch-elp-package-groups nil))
    (arch-elp-register-packages 'alpha '(beta alpha))
    (should (equal arch-elp-packages-list '(alpha beta)))
    (should-not arch-elp-upgrade-packages-list)

    (arch-elp-register-upgrade-packages 'gamma '(alpha gamma))
    (should (equal arch-elp-packages-list '(alpha beta gamma)))
    (should (equal arch-elp-upgrade-packages-list '(gamma alpha)))

    (arch-elp-register-groups
     '((core . (delta alpha))
       (install-extras . (epsilon))
       (pinned :policy install :packages (zeta))))
    (should (equal (arch-elp-get-group-packages 'core) '(delta alpha)))
    (should (equal (arch-elp-get-group-packages 'install-extras) '(epsilon)))
    (should (equal (arch-elp-get-group-packages 'pinned) '(zeta)))
    (should (memq 'delta arch-elp-upgrade-packages-list))
    (should-not (memq 'epsilon arch-elp-upgrade-packages-list))
    (should-not (memq 'zeta arch-elp-upgrade-packages-list))
    (should (memq 'epsilon arch-elp-packages-list))
    (should (memq 'zeta arch-elp-packages-list)))
  (let ((arch-elp-packages-list nil)
        (arch-elp-upgrade-packages-list nil)
        (arch-elp-package-groups '((core . (delta alpha))
                                    (install-extras . (epsilon)))))
    (arch-elp-register-groups)
    (should (equal (arch-elp-get-group-packages 'core) '(delta alpha)))
    (should (equal (arch-elp-get-group-packages 'install-extras) '(epsilon)))
    (should (equal arch-elp-upgrade-packages-list '(delta alpha)))
    (should (equal arch-elp-packages-list '(delta alpha epsilon)))))

(ert-deftest arch-elp-bootstrap-test-commit-marker-persistence ()
  "Write, read, match, and clear .elpaish-commit markers cleanly."
  (let* ((tmp (make-temp-file "arch-elp-commit-" t))
         (pkg-dir (expand-file-name "demo-1.0" tmp))
         (desc (package-desc-create :name 'demo :version '(1 0) :dir pkg-dir))
         (package-alist `((demo ,desc)))
         (arch-desc (package-desc-create
                     :name 'demo :version '(1 0)
                     :extras '((:commit . "abc123def456")))))
    (unwind-protect
        (progn
          (make-directory pkg-dir t)
          (should-not (arch-elp--read-installed-commit 'demo))
          (should (equal (arch-elp--archive-commit arch-desc) "abc123def456"))

          (arch-elp--write-installed-commit desc "abc123def456" 'snapshot)
          (let ((read-back (arch-elp--read-installed-commit 'demo)))
            (should (equal (plist-get read-back :commit) "abc123def456"))
            (should (eq (plist-get read-back :stream) 'snapshot)))
          (should (arch-elp--commit-matches-p 'demo "abc123def456" 'snapshot))
          (should-not (arch-elp--commit-matches-p 'demo "abc123def456" 'stable))
          (should-not (arch-elp--commit-matches-p 'demo "deadbeef" 'snapshot))

          ;; Legacy plain string marker format remains readable.
          (with-temp-file (expand-file-name arch-elp--commit-marker-file pkg-dir)
            (insert (prin1-to-string "legacyhash123") "\n"))
          (should (equal (plist-get (arch-elp--read-installed-commit 'demo) :commit)
                         "legacyhash123"))

          ;; Writing nil or "uncommitted" removes the marker file.
          (arch-elp--write-installed-commit desc "uncommitted" 'snapshot)
          (should-not (file-exists-p
                       (expand-file-name arch-elp--commit-marker-file pkg-dir))))
      (delete-directory tmp t))))

(ert-deftest arch-elp-bootstrap-test-quickstart-advice-deduplication ()
  "Ensuring quickstart advice removes legacy elpaish advice and does not duplicate."
  (unwind-protect
      (cl-letf (((symbol-function 'elpaish-install--package-quickstart-refresh-optimize)
                 (lambda (orig &rest args) (apply orig args))))
        (advice-add 'package-quickstart-refresh :around
                    #'elpaish-install--package-quickstart-refresh-optimize)
        (should (advice-member-p #'elpaish-install--package-quickstart-refresh-optimize
                                 'package-quickstart-refresh))
        (arch-elp--ensure-quickstart-advice)
        (arch-elp--ensure-quickstart-advice)
        (should-not (advice-member-p #'elpaish-install--package-quickstart-refresh-optimize
                                     'package-quickstart-refresh))
        (should (advice-member-p #'arch-elp--package-quickstart-refresh-optimize
                                 'package-quickstart-refresh))
        (let ((matches 0))
          (advice-mapc (lambda (sym _props)
                         (when (eq sym #'arch-elp--package-quickstart-refresh-optimize)
                           (cl-incf matches)))
                       'package-quickstart-refresh)
          (should (= matches 1))))
    (advice-remove 'package-quickstart-refresh
                   #'elpaish-install--package-quickstart-refresh-optimize)
    (advice-remove 'package-quickstart-refresh
                   #'arch-elp--package-quickstart-refresh-optimize)))

(ert-deftest arch-elp-bootstrap-test-optimize-and-flush-quickstart ()
  "Quickstart optimizer strips boilerplate and flush respects pending state."
  (let ((tmp (make-temp-file "arch-elp-qs-" t)))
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
          (arch-elp-optimize-quickstart-file qs-file)
          (with-temp-buffer
            (insert-file-contents qs-file)
            (let ((text (buffer-string)))
              (should (string-match-p "(setq load-path" text))
              (should (string-match-p "/tmp/elpa/foo-1.0" text))
              (should-not (string-match-p "register-definition-prefixes" text))
              (should-not (string-match-p "provide 'foo-autoloads" text))
              (should (string-match-p "(autoload 'foo \"foo\" nil t)" text))))

          (let ((refreshes 0)
                (arch-elp--quickstart-refresh-timer nil))
            (cl-letf (((symbol-function 'arch-elp-refresh-package-quickstart)
                       (lambda (&rest _) (cl-incf refreshes) t)))
              (arch-elp-flush-package-quickstart)
              (should (= refreshes 0))
              (arch-elp-flush-package-quickstart t)
              (should (= refreshes 1)))))
      (delete-directory tmp t))))

(defmacro arch-elp-bootstrap-test--with-fresh-quickstart (&rest body)
  "Run BODY with a fresh quickstart .el/.elc pair and an older package dir."
  (declare (indent 0))
  `(let* ((tmp (make-temp-file "arch-elp-qs-fresh-" t))
          (package-user-dir (expand-file-name "elpa" tmp))
          (package-quickstart-file (expand-file-name "package-quickstart.el" tmp))
          (elc (concat (file-name-sans-extension package-quickstart-file) ".elc"))
          (arch-elp-quickstart-rebuild-needed nil))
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

(ert-deftest arch-elp-bootstrap-test-quickstart-fresh-baseline ()
  "A quickstart newer than the package directory is not stale."
  (arch-elp-bootstrap-test--with-fresh-quickstart
    (should-not (arch-elp-package-quickstart-stale-p))))

(ert-deftest arch-elp-bootstrap-test-quickstart-stale-after-package-removal ()
  "A package directory newer than the quickstart (e.g. a removal) is stale."
  (arch-elp-bootstrap-test--with-fresh-quickstart
    (set-file-times package-user-dir (seconds-to-time 400))
    (should (arch-elp-package-quickstart-stale-p))))

(ert-deftest arch-elp-bootstrap-test-quickstart-rebuild-flag-forces-refresh ()
  "The rebuild flag makes quickstart stale and a successful refresh clears it."
  (arch-elp-bootstrap-test--with-fresh-quickstart
    (setq arch-elp-quickstart-rebuild-needed t)
    (should (arch-elp-package-quickstart-stale-p))
    (let ((refreshed 0))
      (cl-letf (((symbol-function 'arch-elp--ensure-quickstart-advice) #'ignore)
                ((symbol-function 'arch-elp-sync-package-load-paths) #'ignore)
                ((symbol-function 'native-comp-available-p) #'ignore)
                ((symbol-function 'package-quickstart-refresh)
                 (lambda () (cl-incf refreshed))))
        (should (arch-elp-refresh-package-quickstart))
        (should (= refreshed 1))
        (should-not arch-elp-quickstart-rebuild-needed)
        (should-not (arch-elp-refresh-package-quickstart))
        (should (= refreshed 1))))))

(ert-deftest arch-elp-bootstrap-test-quickstart-failed-refresh-keeps-flag ()
  "A refresh that signals an error leaves the rebuild request in place."
  (arch-elp-bootstrap-test--with-fresh-quickstart
    (setq arch-elp-quickstart-rebuild-needed t)
    (cl-letf (((symbol-function 'arch-elp--ensure-quickstart-advice) #'ignore)
              ((symbol-function 'arch-elp-sync-package-load-paths) #'ignore)
              ((symbol-function 'package-quickstart-refresh)
               (lambda () (error "Refresh failed"))))
      (should-error (arch-elp-refresh-package-quickstart))
      (should arch-elp-quickstart-rebuild-needed))))

(ert-deftest arch-elp-bootstrap-test-clean-stale-packages-and-load-path ()
  "Clean stale versions and prune older package directories from `load-path'."
  (let* ((tmp (make-temp-file "arch-elp-stale-" t))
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
          (arch-elp-sync-package-load-paths)
          (should (member new-dir load-path))
          (should-not (member old-dir load-path))
          (let ((scheduled 0))
            (cl-letf (((symbol-function 'arch-elp-schedule-quickstart-refresh)
                       (lambda (&rest _) (cl-incf scheduled))))
              (should (= (arch-elp-clean-stale-packages t) 1))
              (should (= scheduled 1))
              (should-not (file-directory-p old-dir))
              (should-not (file-exists-p old-tar))
              (should (file-directory-p new-dir))
              (should (file-directory-p single-dir)))))
      (delete-directory tmp t))))

(ert-deftest arch-elp-bootstrap-test-install-sync-async-and-fallback ()
  "Sync and background async install honor `elpaish-bootstrap-packages' fallback."
  (dlet ((arch-elp-packages-list nil)
         (elpaish-bootstrap-packages '(boot-a boot-b))
         (arch-elp-bootstrap-finished-functions nil)
         (arch-elp--active-cancel-handle nil))
    (let ((installed nil)
          (queue nil)
          (displayed nil))
    (cl-letf (((symbol-function 'package-initialize) #'ignore)
              ((symbol-function 'package-refresh-contents) #'ignore)
              ((symbol-function 'arch-elp-refresh-archives-async)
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
        (arch-elp-install-packages :async t
                                    :callback (lambda (res) (setq cb-res res)))
        (while queue (funcall (pop queue)))
        (should (equal (sort (copy-sequence installed) #'string-lessp)
                       '(boot-a boot-b)))
        (should-not displayed)
        (should-not arch-elp--active-plan)
        (should (= (length cb-res) 2)))
      ;; Sync install when already installed does not fail and skips reinstall.
      (setq installed '(boot-a))
      (let ((res (arch-elp-install-packages :sync t)))
        (should (= (length res) 1))
        (should (eq (plist-get (car res) :pkg) 'boot-b))
        (should (eq (plist-get (car res) :status) :installed)))))))

(ert-deftest arch-elp-bootstrap-test-commit-skip-and-ops-upgrade ()
  "`arch-elp--process-package' and `arch-elp-ops-upgrade' honor commit markers."
  (let* ((tmp (make-temp-file "arch-elp-ops-" t))
         (pkg-dir (expand-file-name "pkg-c-1.0" tmp))
         (inst-desc (package-desc-create :name 'pkg-c :version '(1 0) :dir pkg-dir))
         (arch-desc (package-desc-create :name 'pkg-c :version '(2 0)
                                         :extras '((:commit . "samehash123"))))
         (package-alist `((pkg-c ,inst-desc)))
         (package-archive-contents `((pkg-c ,arch-desc)))
         (package-archives '(("elpaish" . "https://example.invalid/")))
         (package-quickstart-file (expand-file-name "package-quickstart.el" tmp))
         (arch-elp-bootstrap-finished-functions nil)
         (qs-refreshes 0)
         (upgraded-calls 0))
    (unwind-protect
        (progn
          (make-directory pkg-dir t)
          (arch-elp--write-installed-commit inst-desc "samehash123" nil)
          (cl-letf (((symbol-function 'package-initialize) #'ignore)
                    ((symbol-function 'package-refresh-contents) #'ignore)
                    ((symbol-function 'arch-elp-schedule-quickstart-refresh)
                     (lambda (&rest _) (cl-incf qs-refreshes)))
                    ((symbol-function 'package-installed-p) (lambda (p) (eq p 'pkg-c)))
                    ((symbol-function 'package-upgrade)
                     (lambda (_p) (cl-incf upgraded-calls))))
            (should (arch-elp--package-up-to-date-p 'pkg-c 'upgrade))
            (let ((res (arch-elp--process-package 'pkg-c 'upgrade nil)))
              (should (eq (plist-get res :status) :up-to-date))
              (should (= upgraded-calls 0)))
            (let ((ops-res (arch-elp-ops-upgrade :all t)))
              (should (equal (plist-get ops-res :status) "ok"))
              (should (= (length (plist-get ops-res :upgraded)) 0))
              (should (= qs-refreshes 0)))
            ;; Different archive commit triggers upgrade.
            (setf (package-desc-extras arch-desc) '((:commit . "newhash456")))
            (should-not (arch-elp--package-up-to-date-p 'pkg-c 'upgrade))
            (let ((ops-res (arch-elp-ops-upgrade :packages '("pkg-c"))))
              (should (equal (plist-get ops-res :status) "ok"))
              (should (= upgraded-calls 1))
              (should (= qs-refreshes 1))
              (should (= (length (plist-get ops-res :upgraded)) 1)))))
      (delete-directory tmp t))))

(ert-deftest arch-elp-bootstrap-test-upgrade-group-and-progress-mode ()
  "Interactive group upgrade renders a `hitl-plan-mode' buffer and honors bury setting."
  (dlet ((arch-elp-packages-list '(pkg-u1 pkg-u2))
         (arch-elp-upgrade-packages-list '(pkg-u1 pkg-u2))
         (arch-elp-package-groups '((core . (pkg-u1 pkg-u2))))
         (arch-elp-bootstrap-finished-functions nil)
         (arch-elp--active-cancel-handle nil)
         (arch-elp--active-plan nil)
         (arch-bury-progress-buffers t)
         (hitl-plan-directory (make-temp-file "arch-elp-plan-" t))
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
                  ((symbol-function 'arch-elp-clean-stale-packages) (lambda (&rest _) 0))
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
                  ((symbol-function 'arch-elp--package-up-to-date-p)
                   (lambda (&rest _) nil))
                  ((symbol-function 'arch-elp--process-package)
                   (lambda (pkg &rest _)
                     (list :pkg pkg :status :upgraded :from "1.0" :to "2.0"))))
          (arch-elp-upgrade-group 'core)
          (should arch-elp--active-plan)
          (setq plan-buf (hitl-plan-ui-buffer-name arch-elp--active-plan))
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
          (arch-elp-upgrade-packages '(pkg-u1) :sync t
                                      :callback (lambda (res) (setq finished res)))
          (should (seq-some (lambda (b) (string-prefix-p "*hitl-plan: " b)) displayed))
          (should (= (length finished) 1)))
      (dolist (b (buffer-list))
        (when (string-prefix-p "*hitl-plan: " (buffer-name b))
          (with-current-buffer b
            (setq-local kill-buffer-query-functions nil))
          (kill-buffer b)))
      (delete-directory hitl-plan-directory t)))))

(ert-deftest arch-elp-bootstrap-test-local-install-guards ()
  "Local source builds signal clear `user-error' without elpaish, and succeed when loaded."
  (cl-letf (((symbol-function 'elpaish-build-source-artifact) nil)
            ((symbol-function 'elpaish-resolve-recipe) nil)
            ((symbol-function 'elpaish-build-package) nil))
    (fmakunbound 'elpaish-build-source-artifact)
    (fmakunbound 'elpaish-resolve-recipe)
    (fmakunbound 'elpaish-build-package)
    (should-error (arch-elp-install-local "/tmp/some-repo") :type 'user-error)
    (should-error (arch-elp-install-local-packages 'all :sync t) :type 'user-error))
  (let* ((installed-artifact nil)
         (desc (package-desc-create :name 'localpkg :version '(1 0) :dir "/tmp/localpkg-1.0")))
    (cl-letf (((symbol-function 'elpaish-build-source-artifact)
               (lambda (repo &rest _args)
                 (list :artifact (expand-file-name "localpkg-1.0.el" repo)
                       :recipe 'mock-recipe
                       :clean-hash "hash123"
                       :name "localpkg")))
              ((symbol-function 'arch-elp--install-built-artifact)
               (lambda (pkg artifact &rest _)
                 (setq installed-artifact (list pkg artifact))
                 (list :status :installed :pkg pkg :desc desc))))
      (let ((res (arch-elp-install-local "/tmp/mock-repo")))
        (should (eq res desc))
        (should (equal installed-artifact
                       '(localpkg "/tmp/mock-repo/localpkg-1.0.el")))))))

(ert-deftest arch-elp-bootstrap-test-install-local-reuses-existing-checkout ()
  "Remote URL passed to `arch-elp-install-local' reuses matching local checkout."
  (let* ((root (make-temp-file "arch-elp-src-" t))
         (wrong-dir (expand-file-name "demo" root))
         (match-dir (expand-file-name "demo.el" root))
         (seen-repo nil)
         (desc (package-desc-create :name 'demo :version '(1 0) :dir "/tmp/demo-1.0")))
    (dlet ((elpaish-recipe-local-search-dirs (list root))
           (elpaish-registry (make-hash-table :test #'equal))
           (elpaish-work-dir (expand-file-name "work" root)))
      (unwind-protect
          (progn
            (make-directory (expand-file-name ".git" wrong-dir) t)
            (make-directory (expand-file-name ".git" match-dir) t)
            (cl-letf (((symbol-function 'elpaish-recipe-name-from-url)
                       (lambda (_url) "demo"))
                      ((symbol-function 'arch-elp--git-origin-url)
                       (lambda (dir)
                         (cond
                          ((equal (file-truename dir) (file-truename wrong-dir))
                           "https://github.com/other/demo.git")
                          ((equal (file-truename dir) (file-truename match-dir))
                           "git@github.com:tychoish/demo.el.git"))))
                      ((symbol-function 'elpaish-build-source-artifact)
                       (lambda (repo &rest _args)
                         (setq seen-repo repo)
                         (list :artifact (expand-file-name "demo-1.0.el" repo)
                               :recipe 'mock-recipe
                               :clean-hash "hash123"
                               :name "demo")))
                      ((symbol-function 'arch-elp--install-built-artifact)
                       (lambda (pkg _artifact &rest _)
                         (list :status :installed :pkg pkg :desc desc))))
              (let ((res (arch-elp-install-local "https://github.com/tychoish/demo.el")))
                (should (eq res desc))
                (should (equal (file-truename seen-repo) (file-truename match-dir))))))
        (delete-directory root t)))))

(ert-deftest arch-elp-bootstrap-test-replacement-commands-autoloaded-and-interactive ()
  "All `arch-elp-*' replacement commands have autoload cookies and are interactive."
  (let* ((src-dir (file-name-directory (or (locate-library "arch-elp-bootstrap")
                                           "/home/tychoish/src/arch.el/arch-elp-bootstrap.el")))
         (boot-file (expand-file-name "arch-elp-bootstrap.el" src-dir))
         (temp-ld (make-temp-file "arch-autoloads-" nil ".el"))
         (cmds '(arch-elp-install-packages
                 arch-elp-upgrade-packages
                 arch-elp-reinstall-packages
                 arch-elp-upgrade-group
                 arch-elp-install-local
                 arch-elp-install-local-package
                 arch-elp-install-local-packages
                 arch-elp-upgrade-local
                 arch-elp-rebuild-local-package
                 arch-elp-toggle-reinstall-mode
                 arch-elp-cancel
                 arch-elp-reactivate-packages
                 arch-elp-refresh-package-quickstart
                 arch-elp-clean-stale-packages)))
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
            (cl-letf (((symbol-function 'arch-elp--ensure-recipes-loaded) #'ignore)
                      ((symbol-function 'annotated-completing-read)
                       (lambda (&rest _) "reinstall"))
                      ((symbol-function 'arch-elp-install-local-packages)
                       (lambda (&rest args) (setq captured args))))
              (call-interactively #'arch-elp-upgrade-local)
              (should (equal captured '(upgrade :async t :force t))))))
      (when (file-exists-p temp-ld)
        (delete-file temp-ld)))))

(ert-deftest arch-elp-bootstrap-test-async-archive-refresh-in-table ()
  "Archive refresh runs non-blockingly per archive after plan creation, with 0.1s default delay."
  (should (= (default-value 'arch-elp-yield-delay) 0.1))
  (dlet ((arch-elp-packages-list '(pkg-a))
         (arch-elp-upgrade-packages-list '(pkg-a))
         (arch-elp-bootstrap-finished-functions nil)
         (arch-elp--active-cancel-handle nil)
         (arch-elp--active-plan nil)
         (arch-bury-progress-buffers t)
         (hitl-plan-directory (make-temp-file "arch-elp-async-arch-" t))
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
                    ((symbol-function 'arch-elp-clean-stale-packages) (lambda (&rest _) 0))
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
                    ((symbol-function 'arch-elp--process-package)
                     (lambda (pkg &rest _)
                       (list :pkg pkg :status :upgraded :from "1.0" :to "2.0"))))
            (arch-elp-upgrade-packages '(pkg-a) :paused t)
            ;; Plan is created before any archive download starts.
            (should-not downloaded)
            (should arch-elp--active-plan)
            (let* ((plan arch-elp--active-plan)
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
              (hitl-plan-execute-async plan :yield-delay arch-elp-yield-delay)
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
        (clrhash arch-elp--download-callbacks)
        (advice-remove 'package--update-downloads-in-progress
                       #'arch-elp--on-download-progress)
        (dolist (b (buffer-list))
          (when (string-prefix-p "*hitl-plan: " (buffer-name b))
            (with-current-buffer b
              (setq-local kill-buffer-query-functions nil))
            (kill-buffer b)))
        (delete-directory hitl-plan-directory t)))))

(provide 'test-arch-elp-bootstrap)
(ert-deftest arch-elp-bootstrap-test-quickstart-command-is-isolated-batch ()
  "The refresh subprocess is a batch Emacs configured for this quickstart file."
  (let* ((package-quickstart-file "/tmp/arch-qs/package-quickstart.el")
         (command (arch-elp--quickstart-command)))
    (should (member "--batch" command))
    (should (member "-Q" command))
    (should (string-match-p (regexp-quote package-quickstart-file) (car (last command))))
    (should (string-match-p "package-quickstart-refresh" (car (last command))))))

(ert-deftest arch-elp-bootstrap-test-ops-upgrade-async-no-sync-refresh ()
  "`arch-elp-ops-upgrade' uses async refresh when `:async t'."
  (let ((package--initialized t)
        (package-archive-contents nil)
        (package-alist '((pkg-a nil)))
        (refresh-cb nil)
        (dispatched nil))
    (cl-letf (((symbol-function 'package-initialize) #'ignore)
              ((symbol-function 'package-refresh-contents)
               (lambda (&rest _) (error "sync package-refresh-contents called")))
              ((symbol-function 'arch-elp-refresh-archives-async)
               (lambda (cb) (setq refresh-cb cb) nil))
              ((symbol-function 'arch-elp--package-up-to-date-p) (lambda (&rest _) nil))
              ((symbol-function 'arch-elp--do-packages-async)
               (lambda (targets &rest args) (setq dispatched (cons targets args)) nil)))
      (let ((res (arch-elp-ops-upgrade :all t :refresh t :async t)))
        (should (equal (plist-get res :status) "started"))
        (should (eq (plist-get res :refreshing) t))
        (should refresh-cb)
        (should-not dispatched))
      (setq package-archive-contents '((pkg-a)))
      (funcall refresh-cb nil)
      (should (equal (car dispatched) '(pkg-a)))
      (should-not (plist-get (cdr dispatched) :refresh)))))

(ert-deftest arch-elp-bootstrap-test-do-packages-async-no-sync-refresh ()
  "`arch-elp--do-packages-async' refreshes archives asynchronously."
  (let ((package-archive-contents nil)
        (refresh-cb nil)
        (processed nil)
        (done nil))
    (cl-letf (((symbol-function 'package-initialize) #'ignore)
              ((symbol-function 'package-refresh-contents)
               (lambda (&rest _) (error "sync package-refresh-contents called")))
              ((symbol-function 'arch-elp-refresh-archives-async)
               (lambda (cb) (setq refresh-cb cb) nil))
              ((symbol-function 'arch-elp--process-package)
               (lambda (pkg _act _ref)
                 (push pkg processed)
                 (list :status :upgraded :pkg pkg)))
              ((symbol-function 'arch-elp--report-summary) #'ignore))
      (let ((arch-elp-bootstrap-finished-functions nil))
        (arch-elp--do-packages-async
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

(ert-deftest arch-elp-bootstrap-test-quickstart-async-skips-fresh-and-running ()
  "Async refresh starts nothing when fresh, and reuses a running process."
  (cl-letf (((symbol-function 'arch-elp-package-quickstart-stale-p) (lambda () nil)))
    (let ((noninteractive nil)
          (arch-elp--quickstart-process nil)
          (arch-elp--quickstart-callbacks nil)
          (fresh-res :unset))
      (should-not (arch-elp-refresh-package-quickstart-async
                   nil (lambda (err ref) (setq fresh-res (list err ref)))))
      (should (equal fresh-res '(nil nil)))
      (let ((proc (start-process "arch-test-sleep" nil "sleep" "5")))
        (unwind-protect
            (let ((arch-elp--quickstart-process proc))
              (should (eq proc (arch-elp-refresh-package-quickstart-async
                                t (lambda (&rest _) nil))))
              (should (= (length arch-elp--quickstart-callbacks) 1)))
          (delete-process proc))))))

(ert-deftest arch-elp-bootstrap-test-quickstart-async-regenerates-in-subprocess ()
  "A forced async refresh writes the quickstart file from a batch child."
  (let* ((dir (make-temp-file "arch-qs-" t))
         (package-user-dir (expand-file-name "elpa" dir))
         (package-quickstart-file (expand-file-name "package-quickstart.el" dir))
         (noninteractive nil)
         (arch-elp--quickstart-process nil)
         (arch-elp-quickstart-rebuild-needed t))
    (make-directory package-user-dir t)
    (unwind-protect
        (cl-letf (((symbol-function 'arch-elp--native-compile-quickstart) #'ignore))
          (let ((proc (arch-elp-refresh-package-quickstart-async t)))
            (should (processp proc))
            (let ((deadline (+ (float-time) 60)))
              (while (and (process-live-p proc) (< (float-time) deadline))
                (accept-process-output proc 0.2)))
            (should (file-exists-p package-quickstart-file))
            (should-not arch-elp-quickstart-rebuild-needed)))
      (delete-directory dir t))))

(ert-deftest arch-elp-bootstrap-test-upgrade-user-error-distinguishes-missing ()
  "`arch-elp--process-package' fails when archive entry is absent, skips when current."
  (let* ((inst-desc (package-desc-create :name 'pkg-m :version '(1 0)))
         (arch-desc (package-desc-create :name 'pkg-m :version '(1 0)))
         (package-alist `((pkg-m ,inst-desc))))
    (cl-letf (((symbol-function 'package-initialize) #'ignore)
              ((symbol-function 'package-installed-p) (lambda (p) (eq p 'pkg-m)))
              ((symbol-function 'package-upgrade)
               (lambda (p) (user-error "Cannot upgrade `%s'" p))))
      (let ((package-archive-contents nil))
        (let ((res (arch-elp--process-package 'pkg-m 'upgrade nil)))
          (should (eq (plist-get res :status) :failed))
          (should (string-match-p "Cannot upgrade" (plist-get res :error)))))
      (let ((package-archive-contents `((pkg-m ,arch-desc))))
        (let ((res (arch-elp--process-package 'pkg-m 'upgrade nil)))
          (should (eq (plist-get res :status) :up-to-date)))))))

(ert-deftest arch-elp-bootstrap-test-plan-format-summary-sprites-list ()
  "`arch-elp--plan-format-summary' returns list of sprite duration strings."
  (let* ((hitl-plan-directory (make-temp-file "arch-sum-" t))
         (plan (hitl-plan-create :domain 'arch-elp :targets '((:pkg a)) :ops '(upgrade)))
         (tbl (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (setf (map-elt tbl "w0") 1.5
                (map-elt tbl "w1") 2.5)
          (let ((arch-elp--plan-sessions (make-hash-table :test #'equal)))
            (setf (map-elt arch-elp--plan-sessions (hitl-plan-id plan))
                  (list :sprite-times tbl))
            (let ((sum (arch-elp--plan-format-summary plan)))
              (should (equal (caar sum) "Sprites"))
              (should (listp (cdar sum)))
              (should (= 2 (length (cdar sum))))
              (should (string-match-p "^w0:" (car (cdar sum))))
              (should (string-match-p "^w1:" (cadr (cdar sum)))))))
      (delete-directory hitl-plan-directory t))))

(ert-deftest arch-elp-bootstrap-test-repo-install-cleans-staging-on-failure ()
  "`arch-elp--plan-op-repo-install' deletes staging dir and prefixes stage on failure."
  (let* ((hitl-plan-directory (make-temp-file "arch-repo-err-" t))
         (arch-elp--plan-sessions (make-hash-table :test #'equal))
         (seen-staging nil)
         (completed-msg nil)
         (completed-status nil)
         (plan (hitl-plan-create :domain 'arch-elp
                                 :targets '((:pkg broken-pkg))
                                 :ops '(repo-install)))
         (step (car (hitl-plan-steps plan))))
    (unwind-protect
        (cl-letf (((symbol-function 'arch-elp--package-up-to-date-p) (lambda (&rest _) nil))
                  ((symbol-function 'arch-elp--ensure-recipes-loaded) #'ignore)
                  ((symbol-function 'arch-elp--resolve-recipe) (lambda (_) 'fake-recipe))
                  ((symbol-function 'arch-elp--repo-clean-hash) (lambda (_) "abc"))
                  ((symbol-function 'elpaish-async-build-package-in-sprite)
                   (lambda (_rec &rest args)
                     (setq seen-staging (plist-get args :staging-dir))
                     (sprite-future--make
                      :state :resolved
                      :value '(:status :failed :stage :preflight :error "lint error"))))
                  ((symbol-function 'hitl-plan-complete-step)
                   (lambda (_p _id st msg &rest _)
                     (setq completed-status st
                           completed-msg msg))))
          (let ((hitl-plan-current-plan plan)
                (hitl-plan-current-step step)
                (hitl-plan-current-target (hitl-plan-step-target step)))
            (arch-elp--plan-op-repo-install)
            (should seen-staging)
            (should-not (file-exists-p seen-staging))
            (should (eq completed-status 'failed))
            (should (equal completed-msg "[preflight] lint error"))))
      (when (and seen-staging (file-directory-p seen-staging))
        (delete-directory seen-staging t))
      (delete-directory hitl-plan-directory t))))

(ert-deftest arch-elp-bootstrap-test-refresh-callback-fanout ()
  (dolist (quickstart '(nil t))
    (let* ((process-var (if quickstart 'arch-elp--quickstart-process
                          'arch-elp--refresh-archives-process))
           (callbacks-var (if quickstart 'arch-elp--quickstart-callbacks
                            'arch-elp--refresh-archives-callbacks))
           (sentinel (if quickstart #'arch-elp--quickstart-sentinel
                       #'arch-elp--refresh-archives-sentinel))
           (buffer (generate-new-buffer " *arch-refresh-test*"))
           (calls nil))
      (unwind-protect
          (cl-letf (((symbol-value process-var) 'refresh)
                    ((symbol-value callbacks-var)
                     (list (lambda (&rest args) (push args calls))
                           (lambda (&rest _) (error "broken callback"))))
                    ((symbol-function 'process-live-p) (lambda (_) nil))
                    ((symbol-function 'process-exit-status) (lambda (_) 1))
                    ((symbol-function 'process-buffer) (lambda (_) buffer)))
            (funcall sentinel 'refresh "failed")
            (funcall sentinel 'refresh "failed again")
            (should (= 1 (length calls)))
            (should (stringp (caar calls)))
            (should-not (symbol-value callbacks-var)))
        (kill-buffer buffer)))))

(ert-deftest arch-elp-bootstrap-test-refresh-launch-failure-clears-waiters ()
  (let ((noninteractive nil)
        (arch-elp--quickstart-process nil)
        (arch-elp--quickstart-callbacks nil)
        (arch-elp--refresh-archives-process nil)
        (arch-elp--refresh-archives-callbacks nil)
        (calls nil))
    (cl-letf (((symbol-function 'arch-elp-sync-package-load-paths) #'ignore)
              ((symbol-function 'make-process)
               (lambda (&rest _) (error "launch failed"))))
      (should-not (arch-elp-refresh-package-quickstart-async
                   t (lambda (&rest args) (push args calls))))
      (should-not (arch-elp-refresh-archives-async
                   (lambda (&rest args) (push args calls))))
      (should-not arch-elp--quickstart-callbacks)
      (should-not arch-elp--refresh-archives-callbacks)
      (should (equal calls '(("launch failed") ("launch failed" nil)))))))

(ert-deftest arch-elp-bootstrap-test-upgrade-defers-quickstart-refresh ()
  "Package operations defer `package--quickstart-maybe-refresh' until the end."
  (let* ((tmp (make-temp-file "arch-elp-defer-qs-" t))
         (qs-file (expand-file-name "package-quickstart.el" tmp))
         (package-quickstart t)
         (package-quickstart-file qs-file)
         (package-archive-contents '((pkg-a) (pkg-b)))
         (package-alist `((pkg-a ,(package-desc-create :name 'pkg-a :version '(1 0) :dir tmp))
                          (pkg-b ,(package-desc-create :name 'pkg-b :version '(1 0) :dir tmp))))
         (arch-elp-quickstart-rebuild-needed nil)
         (arch-elp--defer-quickstart-refresh nil)
         (arch-elp-bootstrap-finished-functions (list #'arch-elp--on-bootstrap-finished))
         (maybe-calls 0)
         (scheduled 0))
    (unwind-protect
        (progn
          (with-temp-file qs-file (insert ";; keep\n"))
          (cl-letf (((symbol-function 'package-initialize) #'ignore)
                    ((symbol-function 'package-refresh-contents) #'ignore)
                    ((symbol-function 'package-installed-p) (lambda (_) t))
                    ((symbol-function 'package--quickstart-maybe-refresh)
                     (lambda () (cl-incf maybe-calls)))
                    ((symbol-function 'package-upgrade)
                     (lambda (_pkg)
                       (package--quickstart-maybe-refresh)
                       (package--quickstart-maybe-refresh)))
                    ((symbol-function 'arch-elp-schedule-quickstart-refresh)
                     (lambda (&rest _) (cl-incf scheduled))))
            ;; Standalone single-package call suppresses both internal calls and schedules once.
            (let ((res (arch-elp--process-package 'pkg-a 'upgrade nil)))
              (should (eq (plist-get res :status) :upgraded))
              (should (= maybe-calls 0))
              (should (= scheduled 1))
              (should arch-elp-quickstart-rebuild-needed)
              (should (file-exists-p qs-file)))
            ;; Batch sync run suppresses per-package calls and schedules once at the end.
            (setq maybe-calls 0
                  scheduled 0
                  arch-elp-quickstart-rebuild-needed nil)
            (arch-elp--do-packages '(pkg-a pkg-b) :action 'upgrade :refresh nil)
            (should (= maybe-calls 0))
            (should (= scheduled 1))
            (should arch-elp-quickstart-rebuild-needed)
            (should (file-exists-p qs-file))))
      (delete-directory tmp t))))

(ert-deftest arch-elp-bootstrap-test-plan-op-quickstart-cleans-before-flush ()
  "Final quickstart plan op removes stale packages before flushing once."
  (let* ((events nil)
         (hitl-plan-directory (make-temp-file "arch-elp-qs-order-" t))
         (hitl-plan--store (make-hash-table :test #'equal))
         (arch-elp--plan-sessions (make-hash-table :test #'equal))
         (arch-elp-bootstrap-finished-functions (list #'arch-elp--on-bootstrap-finished))
         (arch-elp-quickstart-rebuild-needed t)
         (plan (hitl-plan-create
                :domain 'arch-elp
                :description "order test"
                :targets '((:kind quickstart))
                :ops '(quickstart-refresh))))
    (unwind-protect
        (let ((session (arch-elp--plan-session plan)))
          (arch-elp--plan-record-result session '(:status :upgraded :pkg pkg-a))
          (cl-letf (((symbol-function 'arch-elp-clean-stale-packages)
                     (lambda (&rest _)
                       (push (list 'clean arch-elp--defer-quickstart-refresh) events)
                       1))
                    ((symbol-function 'arch-elp-flush-package-quickstart)
                     (lambda (&rest _)
                       (push (list 'flush arch-elp--defer-quickstart-refresh) events)
                       t))
                    ((symbol-function 'arch-elp-schedule-quickstart-refresh)
                     (lambda (&rest _) (push 'schedule events))))
            (let ((hitl-plan-current-plan plan))
              (should (arch-elp--plan-op-quickstart))))
          (should (equal (nreverse events) '((clean t) (flush nil)))))
      (delete-directory hitl-plan-directory t))))

(provide 'test-arch-elp-bootstrap)
;;; test-arch-elp-bootstrap.el ends here
