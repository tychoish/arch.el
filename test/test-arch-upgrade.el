;;; test-arch-upgrade.el --- Upgrade driver tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Deterministic upgrade groups and real harmless worker subprocesses.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'arch-upgrade)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)

(ert-deftest arch-upgrade-register-packages-deduplicates ()
  (let ((arch-upgrade-packages-list '("one")))
    (arch-register-upgrade-package 'one '(two "three"))
    (should (equal arch-upgrade-packages-list '("one" "two" "three")))))

(ert-deftest arch-upgrade-register-rejects-invalid-package ()
  (let ((arch-upgrade-packages-list nil))
    (should-error (arch-register-upgrade-package "--option") :type 'user-error)
    (should-not arch-upgrade-packages-list)))

(ert-deftest arch-upgrade-host-selection ()
  (let ((arch-upgrade-host-packages
         '((everywhere one two) (alpha two three) (beta four))))
    (should (equal (arch-upgrade-host-packages "alpha")
                   '("one" "two" "three")))
    (should (equal (arch-upgrade-host-packages "unknown") '("one" "two")))))

(ert-deftest arch-upgrade-host-selection-remote ()
  (let ((arch-host "/ssh:alpha:/")
        (arch-upgrade-host-packages '((everywhere one) (alpha two))))
    (should (equal (arch-upgrade-host-packages) '("one" "two")))))

(ert-deftest arch-upgrade-copy-foreign-package-list ()
  (let* ((foreign (make-hash-table :test #'equal))
         (backend (arch-backend--make :foreign-fn (lambda () foreign)))
         (kill-ring nil))
    (setf (map-elt foreign "zeta") t (map-elt foreign "alpha") t)
    (cl-letf (((symbol-function 'arch--default-backend) (lambda () backend)))
      (arch-upgrade-copy-foreign-packages)
      (should (equal (current-kill 0) "(alpha zeta)")))))

(defmacro arch-upgrade-test--with-runner (&rest body)
  "Run BODY with a harmless backend and an isolated `hitl-plan' store."
  (declare (indent 0))
  `(let* ((tmp-plan-dir (make-temp-file "arch-upgrade-plan-" t))
          (hitl-plan-directory tmp-plan-dir)
          (hitl-plan--store (make-hash-table :test #'equal))
          (arch-upgrade--sessions (make-hash-table :test #'equal))
          (arch-host nil)
          (arch-default-backend "test-upgrade")
          (arch-aur-backend "test-aur")
          (arch--backends (copy-hash-table arch--backends))
          (arch--worker-queue nil)
          (arch-bury-progress-buffers t)
          (arch-upgrade-packages-list '("one" "two"))
          (arch-list-enable-notifications nil)
          (arch-list-populate-cache nil)
          (worker (generate-new-buffer " *arch-test-worker*"))
          progress)
     (arch-register-backend
      (arch-backend--make :name "test-aur"))
     (arch-register-backend
      (arch-backend--make
       :name "test-upgrade"
       :info-fn (lambda (name) (list 'name name))
       :list-fn (lambda () (list (arch-pkg--make :name "one" :installed-p t)
                                 (arch-pkg--make :name "two" :installed-p t)))
       :foreign-fn (lambda () (make-hash-table :test #'equal))
       :upgrade-fn (lambda (name)
                     (arch--worker-run (list "sh" "-c" (concat "sleep 0.05; echo " name))
                                       'upgrade name))))
     (unwind-protect
         (cl-letf (((symbol-function 'arch--worker-buffer) (lambda () worker))
                   ((symbol-function 'pop-to-buffer) #'identity)
                   ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
           (with-timeout (10 (ert-fail "Upgrade driver timed out"))
             ,@body))
       (when (buffer-live-p progress)
         (with-current-buffer progress
           (when-let* ((plan (and (boundp 'hitl-plan-ui--plan) hitl-plan-ui--plan))
                       ((hitl-plan-async-running-p plan)))
             (hitl-plan-async-cancel plan "test cleanup"))
           (setq-local kill-buffer-query-functions nil)
           (set-buffer-modified-p nil))
         (kill-buffer progress))
       (when-let* ((process (get-buffer-process worker))) (delete-process process))
       (kill-buffer worker)
       (delete-directory tmp-plan-dir t))))

(defun arch-upgrade-test--plan (buffer)
  "Return the `hitl-plan' displayed in BUFFER."
  (buffer-local-value 'hitl-plan-ui--plan buffer))

(defun arch-upgrade-test--wait (buffer)
  "Pump event loop while BUFFER's `hitl-plan' is actively running."
  (while (hitl-plan-async-running-p (arch-upgrade-test--plan buffer))
    (accept-process-output nil 0.05)))

(ert-deftest arch-upgrade-group-runs-serially ()
  (arch-upgrade-test--with-runner
    (let ((arch-upgrade-package-groups '((daily . ("two" "one")))))
      (setq progress (arch-upgrade-group 'daily))
      (let ((plan (arch-upgrade-test--plan progress)))
        (with-current-buffer progress
          (should (derived-mode-p 'hitl-plan-mode)))
        (should (equal (seq-map (lambda (s) (plist-get (hitl-plan-step-target s) :name))
                                (hitl-plan-steps plan))
                       '("two" "one")))
        (arch-upgrade-test--wait progress)
        (should (eq 'complete (hitl-plan-status plan)))
        (should (seq-every-p (lambda (s) (eq (hitl-plan-step-status s) 'done))
                             (hitl-plan-steps plan)))))))

(ert-deftest arch-upgrade-pause-resume-and-cancel ()
  (arch-upgrade-test--with-runner
    (setq progress (arch-upgrade-packages))
    (let ((plan (arch-upgrade-test--plan progress)))
      (let ((deadline (+ (float-time) 2)))
        (while (and (not (eq 'active (hitl-plan-step-status (car (hitl-plan-steps plan)))))
                    (< (float-time) deadline))
          (accept-process-output nil 0.01)))
      (with-current-buffer progress (hitl-plan-ui-toggle-pause))
      (arch-upgrade-test--wait progress)
      (should (equal (seq-map #'hitl-plan-step-status (hitl-plan-steps plan))
                     '(done pending)))
      (with-current-buffer progress (hitl-plan-ui-execute))
      (let ((deadline (+ (float-time) 2)))
        (while (and (not (eq 'active (hitl-plan-step-status (cadr (hitl-plan-steps plan)))))
                    (< (float-time) deadline))
          (accept-process-output nil 0.01)))
      (hitl-plan-async-cancel plan "cancelled")
      (should (eq 'paused (hitl-plan-status plan)))
      (should-not (seq-some (lambda (s) (eq (hitl-plan-step-status s) 'pending))
                            (hitl-plan-steps plan))))))

(ert-deftest arch-upgrade-failure-pauses-before-next-package ()
  (arch-upgrade-test--with-runner
    (setf (arch-backend-upgrade-fn (arch--default-backend))
          (lambda (name) (arch--worker-run '("false") 'upgrade name)))
    (setq progress (arch-upgrade-packages))
    (arch-upgrade-test--wait progress)
    (let ((plan (arch-upgrade-test--plan progress)))
      (should (eq 'paused (hitl-plan-status plan)))
      (should (equal (seq-map #'hitl-plan-step-status (hitl-plan-steps plan))
                     '(failed pending))))))

(ert-deftest arch-upgrade-rejects-missing-packages-before-start ()
  (arch-upgrade-test--with-runner
    (should-error (arch-upgrade-packages '("missing")) :type 'user-error)
    (should-not (get-buffer-process worker))))

(ert-deftest arch-upgrade-retry-resumes-after-failure ()
  (arch-upgrade-test--with-runner
    (setf (arch-backend-upgrade-fn (arch--default-backend))
          (lambda (name) (arch--worker-run '("false") 'upgrade name)))
    (setq progress (arch-upgrade-packages))
    (arch-upgrade-test--wait progress)
    (setf (arch-backend-upgrade-fn (arch--default-backend))
          (lambda (name) (arch--worker-run '("true") 'upgrade name)))
    (with-current-buffer progress
      (hitl-plan-ui-retry)
      (hitl-plan-ui-execute))
    (arch-upgrade-test--wait progress)
    (let ((plan (arch-upgrade-test--plan progress)))
      (should (eq 'complete (hitl-plan-status plan)))
      (should (equal (seq-map #'hitl-plan-step-status (hitl-plan-steps plan))
                     '(done done))))))

(ert-deftest arch-upgrade-cancel-removes-queued-session-only ()
  (arch-upgrade-test--with-runner
    (let ((unrelated (arch--worker-run '("sleep" "0.3"))))
      (setq progress (arch-upgrade-packages))
      (let ((plan (arch-upgrade-test--plan progress)))
        (let ((deadline (+ (float-time) 2)))
          (while (and (null arch--worker-queue) (< (float-time) deadline))
            (accept-process-output nil 0.01)))
        (should (= (length arch--worker-queue) 1))
        (hitl-plan-async-cancel plan)
        (should-not arch--worker-queue)
        (should (process-live-p unrelated))))))

(ert-deftest arch-upgrade-startup-error-is-visible ()
  (arch-upgrade-test--with-runner
    (setf (arch-backend-upgrade-fn (arch--default-backend))
          (lambda (_name) (error "Cannot launch")))
    (setq progress (arch-upgrade-packages))
    (arch-upgrade-test--wait progress)
    (let* ((plan (arch-upgrade-test--plan progress))
           (first (car (hitl-plan-steps plan))))
      (should (eq 'paused (hitl-plan-status plan)))
      (should (eq 'failed (hitl-plan-step-status first)))
      (should (equal (hitl-plan-step-message first) "Cannot launch")))))

(ert-deftest arch-upgrade-paused-session-cannot-be-replaced ()
  (arch-upgrade-test--with-runner
    (setq progress (arch-upgrade-packages))
    (let ((plan (arch-upgrade-test--plan progress)))
      (let ((deadline (+ (float-time) 2)))
        (while (and (not (eq 'active (hitl-plan-step-status (car (hitl-plan-steps plan)))))
                    (< (float-time) deadline))
          (accept-process-output nil 0.01)))
      (with-current-buffer progress (hitl-plan-ui-toggle-pause))
      (should-error (arch-upgrade-packages) :type 'user-error)
      (arch-upgrade-test--wait progress))))

(ert-deftest arch-upgrade-aur-group-uses-abs ()
  (arch-upgrade-test--with-runner
    (let ((arch-aur-install-method 'abs) called)
      (setf (arch-backend-foreign-fn (arch--default-backend))
            (lambda () (map-into '(("one" . t)) '(hash-table :test equal))))
      (setf (arch-backend-abs-install-fn (arch--aur-backend))
            (lambda (name)
              (setq called name)
              (arch--worker-run '("true") arch--aur-operation name)))
      (setq progress (arch-upgrade-packages '("one")))
      (arch-upgrade-test--wait progress)
      (should (equal called "one")))))

(ert-deftest arch-upgrade-retains-context-after-selection-changes ()
  (arch-upgrade-test--with-runner
    (let ((saved-host (default-value 'arch-host))
          (saved-backend (default-value 'arch-default-backend))
          contexts)
      (unwind-protect
          (progn
            (setf (arch-backend-upgrade-fn (arch--default-backend))
                  (lambda (name)
                    (push (list arch-host arch-default-backend) contexts)
                    (arch--worker-run '("sleep" "0.05") 'upgrade name)))
            (setq progress (arch-upgrade-packages))
            (set-default 'arch-host "/ssh:other:/")
            (set-default 'arch-default-backend "apt")
            (arch-upgrade-test--wait progress)
            (should (equal contexts '((nil "test-upgrade") (nil "test-upgrade")))))
        (set-default 'arch-host saved-host)
        (set-default 'arch-default-backend saved-backend)))))

(ert-deftest arch-upgrade-cancel-waits-for-exit-before-retry ()
  (arch-upgrade-test--with-runner
    (setf (arch-backend-upgrade-fn (arch--default-backend))
          (lambda (name) (arch--worker-run '("cat") 'upgrade name)))
    (setq progress (arch-upgrade-packages))
    (let ((plan (arch-upgrade-test--plan progress)))
      (let ((deadline (+ (float-time) 2)))
        (while (and (not (eq 'active (hitl-plan-step-status (car (hitl-plan-steps plan)))))
                    (< (float-time) deadline))
          (accept-process-output nil 0.01)))
      (cl-letf (((symbol-function 'interrupt-process) #'ignore))
        (hitl-plan-async-cancel plan "cancelled"))
      (when-let* ((proc (get-buffer-process worker)))
        (delete-process proc))
      (setf (arch-backend-upgrade-fn (arch--default-backend))
            (lambda (name) (arch--worker-run '("true") 'upgrade name)))
      (with-current-buffer progress
        (hitl-plan-ui-retry)
        (hitl-plan-ui-execute))
      (arch-upgrade-test--wait progress)
      (should (equal (seq-map #'hitl-plan-step-status (hitl-plan-steps plan))
                     '(done done))))))

(ert-deftest arch-upgrade-aur-group-uses-helper ()
  (arch-upgrade-test--with-runner
    (let ((arch-aur-install-method 'helper) captured)
      (setf (arch-backend-foreign-fn (arch--default-backend))
            (lambda () (map-into '(("one" . t)) '(hash-table :test equal))))
      (setf (arch-backend-aur-batch-fn (arch--aur-backend))
            (lambda (names operation)
              (setq captured (list names operation))
              (arch--worker-run '("true") operation names)))
      (setq progress (arch-upgrade-packages '("one")))
      (arch-upgrade-test--wait progress)
      (should (equal captured '(("one") upgrade))))))

(ert-deftest arch-upgrade-menu-keys-are-distinct ()
  (require 'arch-elp)
  (seq-do (lambda (prefix)
            (let ((keys (transient-test/collect-keys prefix)))
              (should-not (transient-test/duplicate-keys keys))
              (should-not (transient-test/key-prefix-conflicts keys))))
          '(arch-dispatch arch-list-menu arch-info-menu
            arch-elp-list-menu arch-elp-info-menu)))

(ert-deftest arch-upgrade-register-group-install-and-batch ()
  "Test named group registration, bootstrap install of missing pkgs, and batch upgrade."
  (let ((arch-upgrade-package-groups nil)
        (arch-default-backend "mock-batch")
        (arch-aur-backend "mock-aur")
        (installed-batch nil)
        (upgraded-aur nil)
        (inventory-reads 0)
        (arch--backends (make-hash-table :test #'equal)))
    (setf (map-elt arch--backends "mock-batch")
          (arch-backend--make
           :name "mock-batch"
           :list-fn (lambda () (list (arch-pkg--make :name "pkg-a" :installed-p t)))
           :install-batch-fn (lambda (names) (setq installed-batch names))
           :foreign-fn (lambda () (let ((ht (make-hash-table :test #'equal)))
                                    (setf (map-elt ht "aur-x") t)
                                    ht))))
    (setf (map-elt arch--backends "mock-aur")
          (arch-backend--make
           :name "mock-aur"
           :aur-batch-fn (lambda (names op) (setq upgraded-aur (cons op names)))))
    (should (equal '("pkg-a" "pkg-b")
                   (arch-register-package-group 'daily "pkg-a" 'pkg-b "pkg-a")))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
      (arch-install-group 'daily)
      (should (equal installed-batch '("pkg-b")))
      (setq installed-batch nil)
      (arch-register-package-group 'aur-list "pkg-a" "aur-x")
      (setf (map-elt arch--backends "mock-batch")
            (arch-backend--make
             :name "mock-batch"
             :list-fn (lambda ()
                        (setq inventory-reads (1+ inventory-reads))
                        (list (arch-pkg--make :name "pkg-a" :installed-p t)
                                       (arch-pkg--make :name "aur-x" :installed-p t :aur-p t)))
             :install-batch-fn (lambda (names) (setq installed-batch names))
             :foreign-fn (lambda () (let ((ht (make-hash-table :test #'equal)))
                                      (setf (map-elt ht "aur-x") t)
                                      ht))))
      (arch-upgrade-group 'aur-list t)
      (should (= 1 inventory-reads))
      (should (equal installed-batch '("pkg-a")))
      (should (equal upgraded-aur '(upgrade "aur-x"))))))

(provide 'test-arch-upgrade)
;;; test-arch-upgrade.el ends here
