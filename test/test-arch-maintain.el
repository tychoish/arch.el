;;; test-arch-maintain.el --- Tests for arch-maintain-system -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; ERT tests for ordered `arch-maintain-system' execution via `hitl-plan',
;; daemon restart suspension/resumption, phase hooks, and failure gating.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'map)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'arch-updates)

(defun test-arch-maintain--wait-until (pred &optional timeout)
  "Pump event loop until PRED returns non-nil or TIMEOUT seconds elapse."
  (let ((deadline (+ (float-time) (or timeout 2.0))))
    (while (and (not (funcall pred))
                (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall pred)))

(ert-deftest arch-maintain-test-ordered-execution-with-restart-gate ()
  "Verify ordered phase progression with daemon restart confirmation."
  (let* ((events nil)
         (restarted nil)
         (upgraded-sys nil)
         (upgraded-elpa nil)
         (arch-updates--cache (make-hash-table :test #'equal))
         (arch-daemons-providers (make-hash-table :test #'equal))
         (arch-maintain-before-phase-functions
          (list (lambda (phase _plan _step)
                  (push (list :before phase) events))))
         (arch-maintain-after-phase-functions
          (list (lambda (phase _plan _step status)
                  (push (list :after phase status) events))))
         (mock-proc (progn
                      (define-symbol-prop 'test-ok-proc 'mock t)
                      nil)))
    (ignore mock-proc)
    (arch-daemons-register-provider
     (arch-daemons-provider--make
      :name 'systemd-system
      :label "systemd-system"
      :restart-fn (lambda (id)
                    (push id restarted)
                    (push (list :restarted id) events))))
    ;; Seed updates cache with one staged and one held package.
    (setf (map-elt arch-updates--cache 'local)
          (list :items (list (arch-update-item--make
                              :name "openssl" :state 'staged)
                             (arch-update-item--make
                              :name "linux" :state 'held))
                :updated-at 100.0
                :backend "pacman"
                :error nil))
    (cl-letf (((symbol-function 'hitl-plan--save) #'ignore)
              ((symbol-function 'arch--default-backend)
               (lambda ()
                 (arch-backend--make
                  :name "pacman"
                  :upgrade-fn (lambda (pkg)
                                (push pkg upgraded-sys)
                                (push (list :sys pkg) events)
                                (let ((cb arch--operation-callback))
                                  (cl-letf (((symbol-function 'process-status) (lambda (_) 'exit))
                                            ((symbol-function 'process-exit-status) (lambda (_) 0)))
                                    (funcall cb 'mock-proc)))))))
              ((symbol-function 'arch-daemons-detect-restarts)
               (lambda (pkgs)
                 (push (list :detect pkgs) events)
                 (list (list :id "systemd-system:nginx.service"
                             :unit "nginx.service"
                             :name "nginx.service"
                             :provider 'systemd-system
                             :package "openssl"
                             :reason "updated openssl"))))
              ((symbol-function 'arch-elpa-upgrade-packages)
               (lambda (&rest args)
                 (let ((cb (plist-get args :callback)))
                   (push :elpa upgraded-elpa)
                   (push '(:elpa-run) events)
                   (when cb (funcall cb "1 ELPA upgraded")))
                 nil)))
      (let ((plan (arch-maintain-system :host nil :backend "pacman" :execute t)))
        ;; Wait for system-upgrade async step to finish and daemon-restart-check to suspend.
        (should (test-arch-maintain--wait-until
                 (lambda ()
                   (eq (hitl-plan-status plan) 'paused))))
        (should (equal upgraded-sys '("openssl")))
        (should-not upgraded-elpa)
        (let ((check-step (nth 1 (hitl-plan-steps plan))))
          (should (eq (hitl-plan-step-status check-step) 'waiting))
          (should (equal (plist-get (hitl-plan-step-request check-step) :kind) 'confirm))
          ;; Confirm daemon restart and resume execution.
          (hitl-plan-resolve-step plan (hitl-plan-step-id check-step) t)
          (hitl-plan-execute-async plan :pause-on-error t)
          (should (test-arch-maintain--wait-until
                   (lambda ()
                     (eq (hitl-plan-status plan) 'complete))))
          (should (equal restarted '("systemd-system:nginx.service")))
          (should upgraded-elpa)
          ;; Restart must happen AFTER system upgrade and BEFORE ELPA upgrade.
          (let* ((ord (nreverse events))
                 (idx-sys (cl-position '(:sys "openssl") ord :test #'equal))
                 (idx-rst (cl-position '(:restarted "systemd-system:nginx.service") ord :test #'equal))
                 (idx-elpa (cl-position '(:elpa-run) ord :test #'equal)))
            (should (< idx-sys idx-rst))
            (should (< idx-rst idx-elpa))))))))

(ert-deftest arch-maintain-test-decline-restarts-and-skip ()
  "Declining daemon restart skips restart steps and still runs ELPA upgrade."
  (let* ((restarted nil)
         (elpa-ran nil)
         (arch-updates--cache (make-hash-table :test #'equal)))
    (setf (map-elt arch-updates--cache 'local)
          (list :items nil :updated-at 100.0 :backend "pacman" :error nil))
    (cl-letf (((symbol-function 'hitl-plan--save) #'ignore)
              ((symbol-function 'arch-daemons-detect-restarts)
               (lambda (_pkgs)
                 (list (list :id "systemd-system:sshd.service"
                             :unit "sshd.service"
                             :name "sshd.service"
                             :provider 'systemd-system))))
              ((symbol-function 'arch-elpa-upgrade-packages)
               (lambda (&rest args)
                 (setq elpa-ran t)
                 (when-let* ((cb (plist-get args :callback)))
                   (funcall cb "ok"))
                 nil)))
      (let ((plan (arch-maintain-system :host nil :backend "pacman" :execute t)))
        (should (test-arch-maintain--wait-until
                 (lambda () (eq (hitl-plan-status plan) 'paused))))
        (let ((check-step (nth 1 (hitl-plan-steps plan))))
          (should (eq (hitl-plan-step-status check-step) 'waiting))
          (hitl-plan-resolve-step plan (hitl-plan-step-id check-step) nil)
          (hitl-plan-execute-async plan :pause-on-error t)
          (should (test-arch-maintain--wait-until
                   (lambda () (eq (hitl-plan-status plan) 'complete))))
          (should-not restarted)
          (should elpa-ran)
          (should (eq (hitl-plan-step-status (nth 1 (hitl-plan-steps plan))) 'skipped)))))))

(ert-deftest arch-maintain-test-failure-short-circuits ()
  "Failure in system-upgrade pauses plan and does not execute later phases."
  (let ((daemon-checked nil)
        (elpa-ran nil)
        (arch-updates--cache (make-hash-table :test #'equal)))
    (setf (map-elt arch-updates--cache 'local)
          (list :items (list (arch-update-item--make :name "broken-pkg" :state 'staged))
                :updated-at 100.0 :backend "pacman" :error nil))
    (cl-letf (((symbol-function 'hitl-plan--save) #'ignore)
              ((symbol-function 'arch--default-backend)
               (lambda ()
                 (arch-backend--make
                  :name "pacman"
                  :upgrade-fn (lambda (_pkg)
                                (let ((cb arch--operation-callback))
                                  (funcall cb nil))))))
              ((symbol-function 'arch-daemons-detect-restarts)
               (lambda (_) (setq daemon-checked t) nil))
              ((symbol-function 'arch-elpa-upgrade-packages)
               (lambda (&rest _) (setq elpa-ran t) nil)))
      (let ((plan (arch-maintain-system :host nil :backend "pacman" :execute t)))
        (should (test-arch-maintain--wait-until
                 (lambda () (eq (hitl-plan-status plan) 'paused))))
        (should (eq (hitl-plan-step-status (nth 0 (hitl-plan-steps plan))) 'failed))
        (should (eq (hitl-plan-step-status (nth 1 (hitl-plan-steps plan))) 'pending))
        (should (eq (hitl-plan-step-status (nth 2 (hitl-plan-steps plan))) 'pending))
        (should-not daemon-checked)
        (should-not elpa-ran)))))

(provide 'test-arch-maintain)
;;; test-arch-maintain.el ends here
