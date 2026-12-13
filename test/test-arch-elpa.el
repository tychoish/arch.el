;;; arch-elpa-test.el --- Tests for arch-elpa -*- lexical-binding: t; -*-

;;; Commentary:
;; ERT unit tests for arch-elpa's package.el-backed data model: struct
;; construction, upgradeability detection, filters, and mark bookkeeping.
;; Installs/removals are not exercised here since they mutate the real
;; package.el state of the running Emacs.

;;; Code:

(require 'ert)
(require 'cl-lib)
(eval-and-compile
  (add-to-list 'load-path
               (file-name-directory
                (or load-file-name
                    (bound-and-true-p byte-compile-current-file)
                    buffer-file-name))))
(require 'test-helper)
(require 'arch-elpa)

(defmacro arch-elpa-test--with-package-state (installed available &rest body)
  "Run BODY with `package-alist' bound to INSTALLED and
`package-archive-contents' bound to AVAILABLE, both alists of
\(name . (package-desc)) shaped like the real package.el tables."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'arch-elpa--ensure-initialized) #'ignore)
             (package-alist ,installed)
             (package-archive-contents ,available))
     ,@body))

(defun arch-elpa-test--desc (version &optional archive summary reqs dir)
  "Build a `package-desc' with VERSION (a string), ARCHIVE, SUMMARY, REQS, and DIR."
  (package-desc-create :version (version-to-list version)
                       :archive archive
                       :summary summary
                       :reqs reqs
                       :dir dir))

(ert-deftest arch-elpa-test-pkg-for-name-installed-up-to-date ()
  "arch-elpa--pkg-for-name reports an installed, non-upgradeable package."
  (arch-elpa-test--with-package-state
      `((foo . (,(arch-elpa-test--desc "1.0" "melpa" "a foo package"))))
      `((foo . (,(arch-elpa-test--desc "1.0" "melpa" "a foo package"))))
    (let ((pkg (arch-elpa--pkg-for-name 'foo)))
      (should (arch-elpa-pkg-installed-p pkg))
      (should-not (arch-elpa-pkg-upgradeable-p pkg))
      (should (equal (arch-elpa-pkg-archive pkg) "melpa"))
      (should (equal (arch-elpa-pkg-version pkg) "1.0")))))

(ert-deftest arch-elpa-test-pkg-for-name-upgradeable ()
  "arch-elpa--pkg-for-name detects an available version newer than installed."
  (arch-elpa-test--with-package-state
      `((foo . (,(arch-elpa-test--desc "1.0" "melpa"))))
      `((foo . (,(arch-elpa-test--desc "2.0" "melpa"))))
    (let ((pkg (arch-elpa--pkg-for-name 'foo)))
      (should (arch-elpa-pkg-installed-p pkg))
      (should (arch-elpa-pkg-upgradeable-p pkg)))))

(ert-deftest arch-elpa-test-pkg-for-name-available-not-installed ()
  "arch-elpa--pkg-for-name reports an available, uninstalled package."
  (arch-elpa-test--with-package-state
      nil
      `((bar . (,(arch-elpa-test--desc "3.1" "gnu" "a bar package"))))
    (let ((pkg (arch-elpa--pkg-for-name 'bar)))
      (should-not (arch-elpa-pkg-installed-p pkg))
      (should-not (arch-elpa-pkg-upgradeable-p pkg))
      (should (equal (arch-elpa-pkg-archive pkg) "gnu")))))

(ert-deftest arch-elpa-test-pkg-for-name-built-in ()
  "arch-elpa--pkg-for-name reports a built-in package with no desc as built-in."
  (arch-elpa-test--with-package-state nil nil
    (cl-letf (((symbol-function 'package-built-in-p) (lambda (_name) t)))
      (let ((pkg (arch-elpa--pkg-for-name 'seq)))
        (should (arch-elpa-pkg-built-in-p pkg))
        (should (equal (arch-elpa-pkg-archive pkg) "builtin"))
        (should (equal (arch-elpa-pkg-version pkg) "-"))))))

(ert-deftest arch-elpa-test-all-names-unions-installed-and-available ()
  "arch-elpa--all-names is the sorted union of installed and available names."
  (arch-elpa-test--with-package-state
      `((zeta . (,(arch-elpa-test--desc "1.0"))))
      `((zeta . (,(arch-elpa-test--desc "1.0"))) (alpha . (,(arch-elpa-test--desc "1.0"))))
    (should (equal (arch-elpa--all-names) '(alpha zeta)))))

(ert-deftest arch-elpa-test-filter-predicates ()
  "The upgradeable/installed/available/built-in filter predicates classify a pkg correctly."
  (let ((upgradeable (arch-elpa-pkg--make :installed-p t :upgradeable-p t :built-in-p nil))
        (installed   (arch-elpa-pkg--make :installed-p t :upgradeable-p nil :built-in-p nil))
        (available   (arch-elpa-pkg--make :installed-p nil :upgradeable-p nil :built-in-p nil))
        (built-in    (arch-elpa-pkg--make :installed-p nil :upgradeable-p nil :built-in-p t)))
    (should (arch-elpa--filter-upgradeable-p upgradeable))
    (should-not (arch-elpa--filter-upgradeable-p installed))
    (should (arch-elpa--filter-installed-p installed))
    (should-not (arch-elpa--filter-installed-p available))
    (should (arch-elpa--filter-available-p available))
    (should-not (arch-elpa--filter-available-p installed))
    (should (arch-elpa--filter-built-in-p built-in))
    (should-not (arch-elpa--filter-built-in-p installed))))

(ert-deftest arch-elpa-test-build-entry-marks-bold-face ()
  "arch-elpa--build-entry uses the marked-link face when the package is marked."
  (let* ((pkg (arch-elpa-pkg--make :name 'foo :version "1.0" :archive "melpa"
                                   :summary "" :installed-p t :upgradeable-p nil))
         (arch-elpa--marked (make-hash-table :test #'equal)))
    (setf (map-elt arch-elpa--marked 'foo) t)
    (let* ((entry (arch-elpa--build-entry pkg))
           (name-cell (aref (cadr entry) 0)))
      (should (eq (get-text-property 0 'face name-cell) 'arch-face-pkg-link-marked)))))

(ert-deftest arch-elpa-test-build-entry-version-old-face-when-upgradeable ()
  "arch-elpa--build-entry highlights the version column when upgradeable."
  (let* ((pkg (arch-elpa-pkg--make :name 'foo :version "1.0" :archive "melpa"
                                   :summary "" :installed-p t :upgradeable-p t))
         (arch-elpa--marked (make-hash-table :test #'equal))
         (entry (arch-elpa--build-entry pkg))
         (version-cell (aref (cadr entry) 3)))
    (should (eq (get-text-property 0 'face version-cell) 'arch-face-version-old))))

(ert-deftest arch-elpa-test-list-mode-derived-from-tabulated-list-mode ()
  "arch-elpa-list-mode is derived from tabulated-list-mode."
  (with-temp-buffer
    (arch-elpa-list-mode)
    (should (derived-mode-p 'tabulated-list-mode))))

(ert-deftest arch-elpa-test-pkg-at-point-signals-when-empty ()
  "arch-elpa--pkg-at-point signals a user-error with no package at point."
  (with-temp-buffer
    (arch-elpa-list-mode)
    (should-error (arch-elpa--pkg-at-point) :type 'user-error)))

;;; Dependency graph and view tests

(ert-deftest arch-elpa-test-package-dependencies-analysis ()
  "arch-elpa-package-dependencies computes dependencies and reverse dependents."
  (let* ((user-dir "/test/elpa/")
         (bar-desc (arch-elpa-test--desc "1.0" "melpa" "bar pkg" nil "/test/elpa/bar-1.0"))
         (foo-desc (arch-elpa-test--desc "2.0" "melpa" "foo pkg" '((bar (1 0)) (emacs (29 1))) "/test/elpa/foo-2.0"))
         (baz-desc (arch-elpa-test--desc "1.5" "gnu" "baz pkg" '((bar (1 0))) "/test/elpa/baz-1.5"))
         (installed `((bar . (,bar-desc))
                      (foo . (,foo-desc))
                      (baz . (,baz-desc)))))
    (let ((package-user-dir user-dir))
      (arch-elpa-test--with-package-state installed nil
        (arch-depgraph-clear 'elpa)
        (let ((bar-info (arch-elpa-package-dependencies 'bar))
              (foo-info (arch-elpa-package-dependencies 'foo))
              (all-info (arch-elpa-package-dependencies)))
          ;; bar has no dependencies, but is required by baz and foo
          (should (null (plist-get bar-info :dependencies)))
          (should (equal (plist-get bar-info :dependents) '(baz foo)))
          (should (plist-get bar-info :zero-dependencies-p))
          (should-not (plist-get bar-info :zero-dependents-p))

          ;; foo depends on bar, but nothing depends on foo
          (should (equal (plist-get foo-info :dependencies) '(bar)))
          (should (null (plist-get foo-info :dependents)))
          (should-not (plist-get foo-info :zero-dependencies-p))
          (should (plist-get foo-info :zero-dependents-p))

          ;; all-info contains analysis for all installed packages
          (should (= (length all-info) 3))
          (should (assq 'bar all-info))
          (should (assq 'foo all-info))
          (should (assq 'baz all-info)))))))

(ert-deftest arch-elpa-test-filter-zero-dependencies-and-dependents ()
  "Filter predicates correctly classify zero-dependencies and zero-dependents packages."
  (let* ((user-dir "/test/elpa/")
         (bar-desc (arch-elpa-test--desc "1.0" "melpa" "bar pkg" nil "/test/elpa/bar-1.0"))
         (foo-desc (arch-elpa-test--desc "2.0" "melpa" "foo pkg" '((bar (1 0))) "/test/elpa/foo-2.0"))
         (installed `((bar . (,bar-desc))
                      (foo . (,foo-desc)))))
    (let ((package-user-dir user-dir))
      (arch-elpa-test--with-package-state installed nil
        (arch-depgraph-clear 'elpa)
        (let ((bar-pkg (arch-elpa--pkg-for-name 'bar))
              (foo-pkg (arch-elpa--pkg-for-name 'foo)))
          (should (arch-elpa--filter-zero-dependencies-p bar-pkg))
          (should-not (arch-elpa--filter-zero-dependencies-p foo-pkg))
          (should-not (arch-elpa--filter-zero-dependents-p bar-pkg))
          (should (arch-elpa--filter-zero-dependents-p foo-pkg)))))))

(ert-deftest arch-elpa-test-deps-of-dependents-computation ()
  "Dependencies of dependents correctly computed for elpa packages."
  (let* ((user-dir "/test/elpa/")
         (core-desc (arch-elpa-test--desc "1.0" "melpa" "core" nil "/test/elpa/core-1.0"))
         (extra-desc (arch-elpa-test--desc "1.0" "melpa" "extra" nil "/test/elpa/extra-1.0"))
         (app-desc (arch-elpa-test--desc "1.0" "melpa" "app" '((core (1 0)) (extra (1 0))) "/test/elpa/app-1.0"))
         (installed `((core . (,core-desc))
                      (extra . (,extra-desc))
                      (app . (,app-desc)))))
    (let ((package-user-dir user-dir))
      (arch-elpa-test--with-package-state installed nil
        (arch-depgraph-clear 'elpa)
        (let ((core-info (arch-elpa-package-dependencies 'core)))
          ;; app depends on core and extra. Thus extra is in deps-of-dependents of core.
          (should (equal (plist-get core-info :deps-of-dependents) '(extra))))))))

(ert-deftest arch-elpa-test-show-info-buffer-rendering ()
  "arch-elpa-show-info creates and renders package details buffer."
  (let* ((user-dir "/test/elpa/")
         (pkg-desc (arch-elpa-test--desc "1.2.3" "melpa" "Sample pkg" nil "/test/elpa/sample-1.2.3"))
         (installed `((sample . (,pkg-desc)))))
    (let ((package-user-dir user-dir))
      (arch-elpa-test--with-package-state installed nil
        (arch-depgraph-clear 'elpa)
        (arch-elpa-show-info 'sample)
        (let ((buf (get-buffer "*arch-elpa-info<sample>*")))
          (should (buffer-live-p buf))
          (with-current-buffer buf
            (should (eq major-mode 'arch-elpa-info-mode))
            (let ((str (buffer-string)))
              (should (string-match-p "name: sample" str))
              (should (string-match-p "version: 1.2.3" str))
              (should (string-match-p "status: installed" str))
              (should (string-match-p "zero-dependencies: true" str))
              (should (string-match-p "zero-dependents: true" str))))
          (kill-buffer buf))))))

(ert-deftest arch-elpa-test-show-info-displays-commit-and-catalog-metadata ()
  "arch-elpa-show-info displays .elpaish-commit and catalog registration info."
  (let* ((tmp (make-temp-file "arch-elpa-info-" t))
         (pkg-dir (expand-file-name "sample-1.2.3" tmp))
         (pkg-desc (arch-elpa-test--desc "1.2.3" "elpaish" "Sample pkg" nil pkg-dir))
         (installed `((sample . (,pkg-desc))))
         (arch-elpa-packages-list '(sample))
         (arch-elpa-upgrade-packages-list '(sample))
         (arch-elpa-package-groups '((core . (sample)))))
    (unwind-protect
        (progn
          (make-directory pkg-dir t)
          (arch-elpa--write-installed-commit pkg-desc "deadbeef999" 'snapshot)
          (let ((package-user-dir tmp))
            (arch-elpa-test--with-package-state installed nil
              (arch-depgraph-clear 'elpa)
              (let ((pkg (arch-elpa--pkg-for-name 'sample)))
                (should (arch-elpa--filter-tracked-p pkg))
                (should (arch-elpa--filter-commit-tracked-p pkg)))
              (arch-elpa-show-info 'sample)
              (let ((buf (get-buffer "*arch-elpa-info<sample>*")))
                (unwind-protect
                    (with-current-buffer buf
                      (let ((str (buffer-string)))
                        (should (string-match-p "commit: deadbeef999" str))
                        (should (string-match-p "commit-stream: snapshot" str))
                        (should (string-match-p "catalog: upgrade" str))
                        (should (string-match-p "groups: core" str))))
                  (when (buffer-live-p buf) (kill-buffer buf)))))))
      (delete-directory tmp t))))

(ert-deftest arch-elpa-test-elpaish-registry-provenance-and-filters ()
  "arch-elpa surfaces elpaish-registry provenance when loaded and stays safe when unbound."
  (let ((arch-elpa-packages-list nil)
        (arch-elpa-upgrade-packages-list nil))
    ;; Unbound elpaish-registry works cleanly
    (arch-elpa-test--with-package-state
        `((alpha . (,(arch-elpa-test--desc "1.0" "melpa" "alpha pkg"))))
        nil
      (let ((pkg (arch-elpa--pkg-for-name 'alpha)))
        (should-not (arch-elpa-pkg-elpaish-recipe-p pkg))
        (should-not (arch-elpa--filter-elpaish-recipe-p pkg))
        (should (equal (arch-elpa--format-archive pkg) "melpa"))))
    ;; Bound elpaish-registry populates provenance, archive tag, filter, and info
    (let ((orig-bound (boundp 'elpaish-registry))
          (orig-val (and (boundp 'elpaish-registry) (symbol-value 'elpaish-registry)))
          (tbl (make-hash-table :test #'equal))
          (arch-elpa-packages-list '(alpha))
          (arch-elpa-upgrade-packages-list '(alpha)))
      (setf (map-elt tbl "alpha") '(:mock-recipe alpha))
      (setf (map-elt tbl "uninstalled-local") '(:mock-recipe local))
      (unwind-protect
          (progn
            (set 'elpaish-registry tbl)
            (cl-letf (((symbol-function 'elpaish-recipe-summary)
                       (lambda (r) (format "Summary for %s" (cadr r))))
                      ((symbol-function 'elpaish-recipe-repository-path)
                       (lambda (r) (format "/src/%s" (cadr r))))
                      ((symbol-function 'elpaish-recipe-origin)
                       (lambda (_r) 'tychoish))
                      ((symbol-function 'elpaish--local-repo-path)
                       (lambda (r) (format "/local/%s" (cadr r)))))
              (arch-elpa-test--with-package-state
                  `((alpha . (,(arch-elpa-test--desc "1.0" "melpa" "alpha pkg"))))
                  nil
                (should (equal (arch-elpa--all-names) '(alpha uninstalled-local)))
                (let ((alpha-pkg (arch-elpa--pkg-for-name 'alpha))
                      (local-pkg (arch-elpa--pkg-for-name 'uninstalled-local)))
                  (should (arch-elpa-pkg-elpaish-recipe-p alpha-pkg))
                  (should (arch-elpa-pkg-elpaish-configured-p alpha-pkg))
                  (should (arch-elpa-pkg-elpaish-upgrade-p alpha-pkg))
                  (should (equal (arch-elpa--format-archive alpha-pkg) "melpa [elpaish]"))
                  (should (arch-elpa--filter-elpaish-recipe-p alpha-pkg))
                  (should (arch-elpa-pkg-elpaish-recipe-p local-pkg))
                  (should (equal (arch-elpa-pkg-archive local-pkg) "elpaish"))
                  (should (equal (arch-elpa--format-archive local-pkg) "elpaish"))
                  (should (equal (arch-elpa-pkg-summary local-pkg) "Summary for local")))
                (arch-depgraph-clear 'elpa)
                (arch-elpa-show-info 'alpha)
                (let ((buf (get-buffer "*arch-elpa-info<alpha>*")))
                  (unwind-protect
                      (with-current-buffer buf
                        (let ((str (buffer-string)))
                          (should (string-match-p "elpaish-recipe: true" str))
                          (should (string-match-p "elpaish-source: /local/alpha" str))
                          (should (string-match-p "elpaish-origin: tychoish" str))))
                    (when (buffer-live-p buf) (kill-buffer buf)))))))
        (if orig-bound
            (set 'elpaish-registry orig-val)
          (makunbound 'elpaish-registry))))))

(ert-deftest arch-elpa-test-list-marked-batch-uses-hitl-plan ()
  "Marked install/remove/upgrade execute through `arch-elpa' `hitl-plan'."
  (let* ((tmp-plan-dir (make-temp-file "arch-elpa-marked-plan-" t))
         (hitl-plan-directory tmp-plan-dir)
         (hitl-plan--store (make-hash-table :test #'equal))
         (arch-elpa--active-plan nil)
         (arch-elpa--active-cancel-handle nil)
         (arch-elpa-bootstrap-finished-functions nil)
         (arch-bury-progress-buffers t)
         (pkg-desc (arch-elpa-test--desc "1.0" "melpa" "foo" nil "/tmp/foo-1.0"))
         (ops-log nil))
    (unwind-protect
        (arch-elpa-test--with-package-state
            `((foo . (,pkg-desc)))
            `((bar . (,(arch-elpa-test--desc "1.0" "melpa" "bar"))))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                    ((symbol-function 'package-initialize) #'ignore)
                    ((symbol-function 'arch-elpa--process-package)
                     (lambda (pkg action &rest _)
                       (push (list pkg action) ops-log)
                       (list :pkg pkg :status :installed :to "1.0")))
                    ((symbol-function 'package-delete)
                     (lambda (desc &rest _)
                       (push (list (or (package-desc-name desc)
                                       (when (eq desc pkg-desc) 'foo))
                                   'deleted)
                             ops-log)))
                    ((symbol-function 'arch-elpa-flush-package-quickstart) #'ignore)
                    ((symbol-function 'arch-elpa-clean-stale-packages) (lambda (&rest _) 0)))
            (with-temp-buffer
              (arch-elpa-list-mode)
              (setf (map-elt arch-elpa--marked 'bar) t)
              (arch-elpa-list-install-marked)
              (should (member '(bar install) ops-log))
              (should-not (map-keys arch-elpa--marked))
              (setf (map-elt arch-elpa--marked 'foo) t)
              (arch-elpa-list-remove-marked)
              (should (member '(foo deleted) ops-log)))))
      (dolist (b (buffer-list))
        (when (string-prefix-p "*hitl-plan: " (buffer-name b))
          (with-current-buffer b
            (setq-local kill-buffer-query-functions nil))
          (kill-buffer b)))
      (delete-directory tmp-plan-dir t))))

(ert-deftest arch-elpa-test-list-menu-keys-unique ()
  "arch-elpa-list-menu has no duplicate or prefix-conflicting keys."
  (let ((keys (transient-test/collect-keys 'arch-elpa-list-menu)))
    (should keys)
    (should-not (transient-test/duplicate-keys keys))
    (should-not (transient-test/key-prefix-conflicts keys))))

(ert-deftest arch-elpa-test-setup-lifecycle-notifications ()
  "Verify `arch-elpa' install/upgrade/remove notify `arch-elpa-setup' and sync."
  (let ((events nil)
        (sync-args nil)
        (fake-pkg (arch-elpa-pkg--make :name 'eaf :version "1.0"
                                       :upgradeable-p t))
        (fake-desc (arch-elpa-test--desc "1.0" "eaf")))
    (cl-letf (((symbol-function 'arch-elpa--pkg-at-point) (lambda () fake-pkg))
              ((symbol-function 'arch-elpa--installed-desc) (lambda (_) fake-desc))
              ((symbol-function 'arch-elpa-list-refresh) #'ignore)
              ((symbol-function 'package-install) #'ignore)
              ((symbol-function 'package-upgrade) #'ignore)
              ((symbol-function 'package-delete) #'ignore)
              ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
              ((symbol-function 'arch-elpa-setup-handle-package-event)
               (lambda (pkg status &optional _res)
                 (push (list pkg status) events)))
              ((symbol-function 'arch-elpa-setup-sync)
               (lambda (&optional pkg execute)
                 (setq sync-args (list pkg execute)))))
      (arch-elpa-list-install)
      (arch-elpa-list-upgrade)
      (arch-elpa-list-remove)
      (should (equal (nreverse events)
                     '((eaf installed) (eaf upgraded) (eaf removed))))
      (arch-elpa-sync-setup 'eaf t)
      (should (equal sync-args '(eaf t))))))

(provide 'arch-elpa-test)
;;; arch-elpa-test.el ends here
