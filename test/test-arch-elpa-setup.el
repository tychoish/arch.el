;;; test-arch-elpa-setup.el --- Tests for arch-elpa-setup -*- lexical-binding: t; -*-

;;; Commentary:
;; Unit tests for declarative `:elpaish-setup' inspection, `dependencies.json'
;; parsing, fingerprint idempotency across upgrades, `uv' / `python3' venv
;; selection, `arch' OS dependency resolution, and `hitl-plan' execution.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'map)
(require 'arch)
(require 'arch-elpa-setup)

(defmacro arch-elpa-setup-test--with-env (&rest body)
  "Execute BODY with isolated setup state, venv root, and `hitl-plan' store."
  (declare (indent 0))
  `(let* ((tmp (make-temp-file "arch-elpa-setup-test-" t))
          (arch-elpa-setup-state-directory (expand-file-name "state/" tmp))
          (arch-elpa-setup-venv-root (expand-file-name "venvs/" tmp))
          (arch-elpa-setup-trigger-policy 'review)
          (hitl-plan-directory (expand-file-name "plans/" tmp))
          (hitl-plan--store (make-hash-table :test #'equal))
          (package-alist nil))
     (unwind-protect
         (progn ,@body)
       (delete-directory tmp t))))

(defun arch-elpa-setup-test--make-pkg (tmp name version setup manifest-json)
  "Create an installed package directory and `package-desc' under TMP."
  (let ((dir (expand-file-name (format "%s-%s" name version) tmp)))
    (make-directory dir t)
    (when manifest-json
      (with-temp-file (expand-file-name "dependencies.json" dir)
        (insert manifest-json)))
    (package-desc-create
     :name name
     :version (version-to-list version)
     :dir dir
     :extras (list (cons :elpaish-setup setup)))))

(ert-deftest arch-elpa-setup-test-parse-manifest-pacman-vs-apt ()
  "Verify `dependencies.json' distro mapping and PyQt6 pip filtering."
  (arch-elpa-setup-test--with-env
    (let ((core-json "{\"pacman\": [\"wmctrl\", \"python-pyqt6\"],
                       \"apt\": [\"wmctrl\"],
                       \"pip\": {\"pacman\": [\"epc\"],
                                 \"linux\": [\"epc\", \"PyQt6==6.5.0\", \"lxml\"]}}")
          (app-json "{\"pacman\": [\"aria2\"],
                      \"pip\": {\"linux\": [\"pysocks\", \"PyQt6==6.5.0\"]},
                      \"npm_install\": true,
                      \"vue_install\": true}"))
      (let ((core-file (expand-file-name "core-deps.json" tmp))
            (app-file (expand-file-name "app-deps.json" tmp)))
        (with-temp-file core-file (insert core-json))
        (with-temp-file app-file (insert app-json))
        (let ((pac-core (arch-elpa-setup-parse-manifest core-file "pacman"))
              (apt-core (arch-elpa-setup-parse-manifest core-file "apt"))
              (pac-app (arch-elpa-setup-parse-manifest app-file "pacman")))
          (should (equal (plist-get pac-core :os-deps) '("wmctrl" "python-pyqt6")))
          (should (equal (plist-get pac-core :pip-deps) '("epc")))
          (should (equal (plist-get apt-core :os-deps) '("wmctrl")))
          (should (equal (plist-get apt-core :pip-deps) '("epc" "PyQt6==6.5.0" "lxml")))
          (should (equal (plist-get pac-app :pip-deps) '("pysocks")))
          (should (plist-get pac-app :npm-install))
          (should (plist-get pac-app :vue-install)))))))

(ert-deftest arch-elpa-setup-test-inspect-and-upgrade-idempotency ()
  "Verify unchanged `dependencies.json' skips OS/venv steps across upgrades."
  (arch-elpa-setup-test--with-env
    (let* ((manifest "{\"pacman\": [\"wmctrl\"], \"pip\": {\"pacman\": [\"epc\"]}}")
           (desc-v1 (arch-elpa-setup-test--make-pkg
                     tmp 'eaf "1.0"
                     '(:manifest "dependencies.json" :venv-group "eaf" :python-entry "eaf.py")
                     manifest))
           (venv-py (arch-elpa-setup-venv-python "eaf"))
           (backend (arch-backend--make
                     :name "pacman"
                     :list-fn (lambda () (list (arch-pkg--make :name "glibc"))))))
      (with-temp-file (expand-file-name "eaf.py" (package-desc-dir desc-v1))
        (insert "print('ok')\n"))
      (setq package-alist `((eaf ,desc-v1)))
      (cl-letf (((symbol-function 'arch--default-backend) (lambda () backend)))
        (let ((info (arch-elpa-setup-inspect 'eaf 'installed)))
          (should (equal (plist-get info :missing-os) '("wmctrl")))
          (should (equal (plist-get info :ops)
                         '(arch-install-deps venv-sync verify-runtime))))
        ;; Simulate OS package installed + venv synced + stamp recorded
        (make-directory (file-name-directory venv-py) t)
        (with-temp-file venv-py (insert "#!/bin/sh\n"))
        (set-file-modes venv-py #o755)
        (let ((installed-backend
               (arch-backend--make
                :name "pacman"
                :list-fn (lambda () (list (arch-pkg--make :name "wmctrl"))))))
          (cl-letf (((symbol-function 'arch--default-backend) (lambda () installed-backend)))
            (let ((info1 (arch-elpa-setup-inspect 'eaf 'installed)))
              (arch-elpa-setup--record-package-stamp
               'eaf "eaf" (plist-get info1 :global-fp) (plist-get info1 :dir-fp)
               (package-desc-dir desc-v1)))
            ;; Upgrade to v2 with identical dependencies.json: no ops needed!
            (let ((desc-v2 (arch-elpa-setup-test--make-pkg
                            tmp 'eaf "2.0"
                            '(:manifest "dependencies.json" :venv-group "eaf" :python-entry "eaf.py")
                            manifest)))
              (setq package-alist `((eaf ,desc-v2)))
              (let ((info2 (arch-elpa-setup-inspect 'eaf 'upgraded)))
                (should-not (plist-get info2 :ops))
                (should (plist-get info2 :global-current))))))))))

(ert-deftest arch-elpa-setup-test-plan-execution-uv-and-cleanup ()
  "Verify `hitl-plan' stages and executes uv/npm/arch steps and cleans up."
  (arch-elpa-setup-test--with-env
    (let* ((manifest "{\"pacman\": [\"aria2\"],
                       \"pip\": {\"pacman\": [\"pysocks\"]},
                       \"npm_install\": true,
                       \"vue_install\": true}")
           (desc (arch-elpa-setup-test--make-pkg
                  tmp 'eaf-camera "1.0"
                  '(:manifest "dependencies.json" :venv-group "eaf")
                  manifest))
           (calls nil)
           (os-installed nil)
           (backend (arch-backend--make
                     :name "pacman"
                     :list-fn (lambda () nil)
                     :install-batch-fn (lambda (pkgs) (setq os-installed pkgs)))))
      (setq package-alist `((eaf-camera ,desc)))
      (cl-letf (((symbol-function 'arch--default-backend) (lambda () backend))
                ((symbol-function 'executable-find)
                 (lambda (cmd) (when (equal cmd "uv") "/usr/bin/uv")))
                ((symbol-function 'arch-elpa-setup--run-process)
                 (lambda (prog dir &rest args)
                   (push (cons prog args) calls)
                   (when (equal (car args) "venv")
                     (let ((py (arch-elpa-setup-venv-python "eaf")))
                       (make-directory (file-name-directory py) t)
                       (with-temp-file py (insert "#!/bin/sh\n"))
                       (set-file-modes py #o755)))
                   (when (equal prog "npm")
                     (make-directory (expand-file-name "node_modules" dir) t))
                   "ok")))
        (let ((plan (arch-elpa-setup-handle-package-event 'eaf-camera 'installed)))
          (should (hitl-plan-p plan))
          (should (eq (hitl-plan-domain plan) 'arch-elpa-setup))
          (should (eq (hitl-plan-execution plan) 'steps))
          (hitl-plan-execute plan)
          (should (equal os-installed '("aria2")))
          (let ((rev (nreverse calls)))
            (should (equal (nth 0 rev)
                           (list "uv" "venv" "--system-site-packages"
                                 (arch-elpa-setup-venv-dir "eaf"))))
            (should (equal (nth 1 rev)
                           (list "uv" "pip" "install" "--python"
                                 (arch-elpa-setup-venv-python "eaf") "pysocks")))
            (should (equal (nth 2 rev) '("npm" "install" "--force")))
            (should (equal (nth 3 rev) '("npm" "run" "build")))
            (should (equal (nth 4 rev)
                           (list (arch-elpa-setup-venv-python "eaf")
                                 "-c" "import epc, sexpdata"))))))
      ;; Removing last package in venv-group deletes the shared venv
      (setq package-alist nil)
      (should (file-directory-p (arch-elpa-setup-venv-dir "eaf")))
      (arch-elpa-setup-handle-package-event 'eaf-camera 'removed)
      (should-not (file-directory-p (arch-elpa-setup-venv-dir "eaf"))))))

(ert-deftest arch-elpa-setup-test-upgrade-restart-process-step ()
  "Verify upgrading while `eaf-epc-process' is live adds `restart-process'."
  (arch-elpa-setup-test--with-env
    (let* ((desc (arch-elpa-setup-test--make-pkg
                  tmp 'eaf "2.0" '(:venv-group "eaf") nil))
           (killed nil))
      (setq package-alist `((eaf ,desc)))
      (dlet ((eaf-epc-process 'fake-epc))
        (cl-letf (((symbol-function 'eaf-epc-live-p) (lambda (_) t))
                  ((symbol-function 'eaf--kill-python-process)
                   (lambda () (setq killed t))))
          (let ((info (arch-elpa-setup-inspect 'eaf 'upgraded)))
            (should (memq 'restart-process (plist-get info :ops)))
            (let ((plan (arch-elpa-setup-stage-plan info)))
              (hitl-plan-execute plan)
              (should killed))))))))

(provide 'test-arch-elpa-setup)
;;; test-arch-elpa-setup.el ends here
