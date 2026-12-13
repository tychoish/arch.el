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

(defmacro arch-upgrade-test--with-runner (&rest body)
  "Run BODY with a harmless backend and an isolated progress buffer."
  (declare (indent 0))
  `(let* ((arch-host nil)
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
           (arch-upgrade-cancel)
           (setq-local kill-buffer-query-functions nil)
           (set-buffer-modified-p nil))
         (kill-buffer progress))
       (when-let* ((process (get-buffer-process worker))) (delete-process process))
       (kill-buffer worker))))

(ert-deftest arch-upgrade-group-runs-serially ()
  (arch-upgrade-test--with-runner
    (let ((arch-upgrade-package-groups '((daily . ("two" "one")))))
      (setq progress (arch-upgrade-group 'daily))
      (with-current-buffer progress
        (should (equal (seq-map #'arch-upgrade--item-name arch-upgrade--entries) '("two" "one"))))
      (while (with-current-buffer progress arch-upgrade--active)
        (accept-process-output nil 0.1))
      (with-current-buffer progress
        (should (seq-every-p (lambda (item) (eq (arch-upgrade--item-state item) 'done))
                             arch-upgrade--entries))))))

(ert-deftest arch-upgrade-pause-resume-and-cancel ()
  (arch-upgrade-test--with-runner
    (setq progress (arch-upgrade-packages))
    (with-current-buffer progress (arch-upgrade-toggle-pause))
    (while (with-current-buffer progress arch-upgrade--active)
      (accept-process-output nil 0.1))
    (with-current-buffer progress
      (should (equal (seq-map #'arch-upgrade--item-state arch-upgrade--entries) '(done pending)))
      (arch-upgrade-continue)
      (arch-upgrade-cancel)
      (should arch-upgrade--cancelled)
      (should-not (seq-some (lambda (item) (eq (arch-upgrade--item-state item) 'pending))
                            arch-upgrade--entries)))))

(ert-deftest arch-upgrade-failure-pauses-before-next-package ()
  (arch-upgrade-test--with-runner
    (setf (arch-backend-upgrade-fn (arch--default-backend))
          (lambda (name) (arch--worker-run '("false") 'upgrade name)))
    (setq progress (arch-upgrade-packages))
    (while (with-current-buffer progress arch-upgrade--active)
      (accept-process-output nil 0.1))
    (with-current-buffer progress
      (should arch-upgrade--paused)
      (should (equal (seq-map #'arch-upgrade--item-state arch-upgrade--entries) '(failed pending))))))

(ert-deftest arch-upgrade-rejects-missing-packages-before-start ()
  (arch-upgrade-test--with-runner
    (should-error (arch-upgrade-packages '("missing")) :type 'user-error)
    (should-not (get-buffer-process worker))))

(ert-deftest arch-upgrade-retry-resumes-after-failure ()
  (arch-upgrade-test--with-runner
    (setf (arch-backend-upgrade-fn (arch--default-backend))
          (lambda (name) (arch--worker-run '("false") 'upgrade name)))
    (setq progress (arch-upgrade-packages))
    (while (with-current-buffer progress arch-upgrade--active)
      (accept-process-output nil 0.1))
    (setf (arch-backend-upgrade-fn (arch--default-backend))
          (lambda (name) (arch--worker-run '("true") 'upgrade name)))
    (with-current-buffer progress
      (goto-char (point-min))
      (arch-upgrade-retry))
    (while (with-current-buffer progress arch-upgrade--active)
      (accept-process-output nil 0.1))
    (with-current-buffer progress
      (should (equal (seq-map #'arch-upgrade--item-state arch-upgrade--entries) '(done done))))))

(ert-deftest arch-upgrade-cancel-removes-queued-session-only ()
  (arch-upgrade-test--with-runner
    (let ((unrelated (arch--worker-run '("sleep" "0.3"))))
      (setq progress (arch-upgrade-packages))
      (should (= (length arch--worker-queue) 1))
      (with-current-buffer progress (arch-upgrade-cancel))
      (should-not arch--worker-queue)
      (should (process-live-p unrelated)))))

(ert-deftest arch-upgrade-startup-error-is-visible ()
  (arch-upgrade-test--with-runner
    (setf (arch-backend-upgrade-fn (arch--default-backend))
          (lambda (_name) (error "Cannot launch")))
    (setq progress (arch-upgrade-packages))
    (with-current-buffer progress
      (should arch-upgrade--paused)
      (should (equal (arch-upgrade--item-message (car arch-upgrade--entries)) "Cannot launch")))))

(ert-deftest arch-upgrade-paused-session-cannot-be-replaced ()
  (arch-upgrade-test--with-runner
    (setq progress (arch-upgrade-packages))
    (with-current-buffer progress (arch-upgrade-toggle-pause))
    (while (with-current-buffer progress arch-upgrade--active)
      (accept-process-output nil 0.1))
    (should-error (arch-upgrade-packages) :type 'user-error)))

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
      (while (with-current-buffer progress arch-upgrade--active)
        (accept-process-output nil 0.1))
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
            (while (with-current-buffer progress arch-upgrade--active)
              (accept-process-output nil 0.1))
            (should (equal contexts '((nil "test-upgrade") (nil "test-upgrade")))))
        (set-default 'arch-host saved-host)
        (set-default 'arch-default-backend saved-backend)))))

(ert-deftest arch-upgrade-cancel-waits-for-exit-before-retry ()
  (arch-upgrade-test--with-runner
    (setf (arch-backend-upgrade-fn (arch--default-backend))
          (lambda (name) (arch--worker-run '("cat") 'upgrade name)))
    (setq progress (arch-upgrade-packages))
    (with-current-buffer progress
      (cl-letf (((symbol-function 'interrupt-process) #'ignore))
        (arch-upgrade-cancel))
      (should arch-upgrade--active)
      (should-error (arch-upgrade-retry) :type 'user-error))
    (should-error (arch-upgrade-packages) :type 'user-error)
    (delete-process (get-buffer-process worker))
    (while (with-current-buffer progress arch-upgrade--active)
      (accept-process-output nil 0.1))
    (setf (arch-backend-upgrade-fn (arch--default-backend))
          (lambda (name) (arch--worker-run '("true") 'upgrade name)))
    (with-current-buffer progress
      (goto-char (point-min))
      (arch-upgrade-retry))
    (while (with-current-buffer progress arch-upgrade--active)
      (accept-process-output nil 0.1))
    (with-current-buffer progress
      (should (equal (seq-map #'arch-upgrade--item-state arch-upgrade--entries)
                     '(done cancelled))))))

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
      (while (with-current-buffer progress arch-upgrade--active)
        (accept-process-output nil 0.1))
      (should (equal captured '(("one") upgrade))))))

(ert-deftest arch-upgrade-menu-keys-are-distinct ()
  (require 'arch-elpa)
  (seq-do (lambda (prefix)
            (let ((keys (transient-test/collect-keys prefix)))
              (should-not (transient-test/duplicate-keys keys))
              (should-not (transient-test/key-prefix-conflicts keys))))
          '(arch-dispatch arch-list-menu arch-info-menu
            arch-elpa-list-menu arch-elpa-info-menu)))

(provide 'test-arch-upgrade)
;;; test-arch-upgrade.el ends here
