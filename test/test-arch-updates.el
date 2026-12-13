;;; test-arch-updates.el --- Tests for arch-updates -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; ERT tests for pending system updates parsing, async cache refresh,
;; host isolation, staging/holding, and hitl-plan dispatch.

;;; Code:

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'arch-updates)
(require 'arch-debian)

(ert-deftest arch-updates-test-parse-pacman-and-apt ()
  "Parse checkupdates/pacman/yay and apt simulate outputs cleanly."
  (let ((pacman-out "linux 6.11.1-1 -> 6.12.0-1\nmesa 24.2-1 -> 24.3-1 [ignored]\n")
        (aur-out "yay-bin 12.3.5-1 -> 12.4.0-1\n")
        (apt-out "Inst libc6 [2.36-9] (2.38-1 Debian:testing [amd64])\nInst vim [9.0] (9.1 Debian:testing [amd64])\n"))
    (let ((items (arch-updates--build-pacman-items pacman-out aur-out '("linux"))))
      (should (= (length items) 3))
      (should (equal (arch-update-item-name (nth 0 items)) "linux"))
      (should (arch-update-item-held-p (nth 0 items)))
      (should (eq (arch-update-item-state (nth 0 items)) 'held))
      (should (arch-update-item-held-p (nth 1 items)))
      (should (equal (arch-update-item-name (nth 2 items)) "yay-bin"))
      (should (arch-update-item-aur-p (nth 2 items)))
      (should (eq (arch-update-item-state (nth 2 items)) 'staged)))
    (cl-letf (((symbol-function 'arch-debian--list) (lambda () nil)))
      (let ((apt-items (arch-updates--build-apt-items apt-out '("vim"))))
        (should (= (length apt-items) 2))
        (should (equal (arch-update-item-current (nth 0 apt-items)) "2.36-9"))
        (should (equal (arch-update-item-available (nth 0 apt-items)) "2.38-1"))
        (should (eq (arch-update-item-state (nth 0 apt-items)) 'staged))
        (should (arch-update-item-held-p (nth 1 apt-items)))
        (should (eq (arch-update-item-state (nth 1 apt-items)) 'held))))))

(ert-deftest arch-updates-test-async-refresh-fallback-and-host-isolation ()
  "Async refresh uses checkupdates when present, falls back to pacman -Qu, and isolates hosts."
  (let ((arch-updates--cache (make-hash-table :test #'equal))
        (commands-run nil))
    (cl-letf (((symbol-function 'arch--run-async)
               (lambda (args callback &optional _dir)
                 (push (list arch-host args) commands-run)
                 (pcase (car args)
                   ("checkupdates" (funcall callback 0 "bash 5.2.26-1 -> 5.2.32-1\n"))
                   ("pacman" (funcall callback 0 "zsh 5.9-1 -> 5.9-2\n"))
                   ("pacman-conf" (funcall callback 0 ""))
                   ("yay" (funcall callback 0 ""))))))
      ;; Host 1: checkupdates available
      (let ((arch-host nil)
            (arch-default-backend "pacman"))
        (cl-letf (((symbol-function 'arch-updates--target-executable-p)
                   (lambda (prog) (member prog '("checkupdates" "pacman-conf")))))
          (arch-updates-refresh-async))
        (should (equal (arch-update-item-name
                        (car (plist-get (arch-updates-cached nil) :items)))
                       "bash")))
      ;; Host 2: checkupdates absent -> falls back to pacman -Qu
      (let ((arch-host "/ssh:box2:/")
            (arch-default-backend "pacman"))
        (cl-letf (((symbol-function 'arch-updates--target-executable-p)
                   (lambda (prog) (equal prog "pacman-conf"))))
          (arch-updates-refresh-async))
        (should (equal (arch-update-item-name
                        (car (plist-get (arch-updates-cached "/ssh:box2:/") :items)))
                       "zsh"))
        (should (member '("/ssh:box2:/" ("pacman" "--query" "--upgrades")) commands-run)))
      ;; Host 1 cache untouched
      (should (equal (arch-update-item-name
                      (car (plist-get (arch-updates-cached nil) :items)))
                     "bash")))))

(ert-deftest arch-updates-test-staging-holding-and-hitl-plan ()
  "Staging, holding, and plan creation only include staged items."
  (let* ((tmp-dir (make-temp-file "arch-updates-plan-" t))
         (hitl-plan-directory tmp-dir)
         (hitl-plan--store (make-hash-table :test #'equal))
         (arch-updates--cache (make-hash-table :test #'equal))
         (arch-host nil)
         (arch-default-backend "pacman"))
    (unwind-protect
        (progn
          (arch-updates--store-and-refresh
           nil "pacman"
           (list (arch-update-item--make :name "pkg-a" :current "1" :available "2" :state 'staged)
                 (arch-update-item--make :name "pkg-b" :current "1" :available "2" :state 'staged)
                 (arch-update-item--make :name "pkg-held" :current "1" :available "2" :held-p t :state 'held))
           nil)
          (with-temp-buffer
            (arch-updates-mode)
            (arch-updates--render)
            (goto-char (point-min))
            ;; First item (pkg-a): unstage it
            (arch-updates-unstage)
            ;; Now at pkg-b: verify held item cannot be staged without unholding
            (forward-line 1)
            (should-error (arch-updates-stage) :type 'user-error)
            (let ((plan (arch-updates-create-plan)))
              (should (eq (hitl-plan-domain plan) 'arch))
              (should (equal (seq-map (lambda (s) (plist-get (hitl-plan-step-target s) :name))
                                      (hitl-plan-steps plan))
                             '("pkg-b"))))))
      (delete-directory tmp-dir t))))

(ert-deftest arch-updates-test-menu-keys-unique ()
  "arch-updates-menu and arch-dispatch have no duplicate or prefix-conflicting keys."
  (dolist (prefix '(arch-updates-menu arch-dispatch))
    (let ((keys (transient-test/collect-keys prefix)))
      (should keys)
      (should-not (transient-test/duplicate-keys keys))
      (should-not (transient-test/key-prefix-conflicts keys)))))

(provide 'test-arch-updates)
;;; test-arch-updates.el ends here
