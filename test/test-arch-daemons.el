;;; test-arch-daemons.el --- Tests for arch-daemons -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Comprehensive ERT unit tests for `arch-daemons' and `arch-daemons-config',
;; covering provider abstractions, TRAMP host routing, daemon restart
;; detection, declarative config verification, YAML sync, and hitl-plan restarts.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'map)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'arch-daemons)
(require 'arch-daemons-config)
(require 'arch-debian)

;;; 1. Provider Registry & Core Data Structures

(ert-deftest arch-daemons-test-provider-registry ()
  "Registering and retrieving a provider works via `arch-daemons-providers'."
  (let ((arch-daemons-providers (make-hash-table :test #'equal))
        (p (arch-daemons-provider--make :name 'test-provider :label "Test")))
    (arch-daemons-register-provider p)
    (should (eq (arch-daemons-get-provider 'test-provider) p))
    (should-error (arch-daemons-register-provider 'not-a-struct))))

(ert-deftest arch-daemons-test-item-struct ()
  "Constructing `arch-daemons-item' yields correct default and assigned fields."
  (let ((item (arch-daemons-item--make
               :id "systemd-user:odem.service"
               :name "odem.service"
               :provider 'systemd-user
               :status 'active
               :details "PID 123"
               :config-status 'untracked)))
    (should (equal (arch-daemons-item-id item) "systemd-user:odem.service"))
    (should (equal (arch-daemons-item-name item) "odem.service"))
    (should (eq (arch-daemons-item-provider item) 'systemd-user))
    (should (eq (arch-daemons-item-status item) 'active))
    (should (equal (arch-daemons-item-details item) "PID 123"))
    (should (eq (arch-daemons-item-config-status item) 'untracked))
    (should-not (arch-daemons-item-needs-restart-p item))))

;;; 2. Helper Utilities & Parsing

(ert-deftest arch-daemons-test-id-target ()
  "ID target extraction handles colon-prefixed names cleanly."
  (should (equal (arch-daemons--id-target "systemd-user:odem.service") "odem.service"))
  (should (equal (arch-daemons--id-target "docker:my-container") "my-container"))
  (should (equal (arch-daemons--id-target "ollama:llama3:latest") "llama3:latest"))
  (should (equal (arch-daemons--id-target "no-colon-identifier") "no-colon-identifier")))

(ert-deftest arch-daemons-test-run-command ()
  "Running a local command captures stdout output."
  (let ((arch-host nil))
    (let ((output (arch-daemons--run-command '("sh" "-c" "echo arch-daemons-test"))))
      (should (string-match-p "arch-daemons-test" output)))))

(ert-deftest arch-daemons-test-run-command-tramp-context ()
  "Command execution sets `default-directory' from `arch-host'."
  (let ((arch-host "/ssh:remote.example.com:/")
        (seen-dir nil))
    (cl-letf (((symbol-function 'process-file)
               (lambda (&rest _args)
                 (setq seen-dir default-directory)
                 (insert "ok\n")
                 0)))
      (should (equal (arch-daemons--run-command '("echo" "ok")) "ok\n"))
      (should (string-prefix-p "/ssh:remote.example.com:" seen-dir)))))

(ert-deftest arch-daemons-test-systemd-parse-lines ()
  "Systemd unit lines parse active, failed, and inactive units properly."
  (let* ((line-bullet "● failed.service    loaded failed failed Some failed service")
         (line-active "  active.service    loaded active running Some active service")
         (line-dead   "  inactive.service  loaded inactive dead  Some stopped service")
         (line-short  "invalid line")
         (item-bullet (arch-daemons--parse-systemd-line line-bullet 'systemd-user))
         (item-active (arch-daemons--parse-systemd-line line-active 'systemd-system))
         (item-dead   (arch-daemons--parse-systemd-line line-dead 'systemd-user))
         (item-short  (arch-daemons--parse-systemd-line line-short 'systemd-user)))
    (should (equal (arch-daemons-item-name item-bullet) "failed.service"))
    (should (eq (arch-daemons-item-status item-bullet) 'failed))
    (should (eq (arch-daemons-item-provider item-bullet) 'systemd-user))

    (should (equal (arch-daemons-item-name item-active) "active.service"))
    (should (eq (arch-daemons-item-status item-active) 'active))
    (should (eq (arch-daemons-item-provider item-active) 'systemd-system))

    (should (equal (arch-daemons-item-name item-dead) "inactive.service"))
    (should (eq (arch-daemons-item-status item-dead) 'inactive))

    (should (null item-short))

    (let ((items (arch-daemons--parse-systemd-units
                  (format "%s\n%s\n%s\n" line-bullet line-active line-dead)
                  'systemd-user)))
      (should (= (length items) 3)))))

;;; 3. Systemd Filtering Predicates

(ert-deftest arch-daemons-test-systemd-show-matching ()
  "User-enabled predicate respects exclusions and skips system device mounts."
  (let ((arch-daemons-systemd-show-all-excluding '("bad.service"))
        (arch-daemons-systemd-show-only nil))
    (should (arch-daemons-user-enabled-service-p "odem.service"))
    (should-not (arch-daemons-user-enabled-service-p "bad.service"))
    (should-not (arch-daemons-user-enabled-service-p "sys-devices-foo.device"))
    (should (arch-daemons-user-enabled-service-p
             '(:name "custom.service" :unit-file-state "enabled")))
    (should-not (arch-daemons-user-enabled-service-p
                 '(:name "bad.service" :unit-file-state "enabled")))))

(ert-deftest arch-daemons-test-systemd-show-only-override ()
  "When `arch-daemons-systemd-show-only' is non-nil, only listed units match."
  (let ((arch-daemons-systemd-show-only '("specific.service"))
        (arch-daemons-systemd-show-all-excluding nil))
    (should (arch-daemons-user-enabled-service-p "specific.service"))
    (should-not (arch-daemons-user-enabled-service-p "other.service"))))

;;; 4. Formatting Helpers

(ert-deftest arch-daemons-test-format-status ()
  "Status formatters assign expected faces."
  (let ((active-res (arch-daemons--format-status 'active))
        (running-res (arch-daemons--format-status 'running))
        (failed-res (arch-daemons--format-status 'failed))
        (inactive-res (arch-daemons--format-status 'inactive))
        (other-res (arch-daemons--format-status 'unknown)))
    (should (equal (get-text-property 0 'face active-res) 'arch-daemons-face-active))
    (should (equal (get-text-property 0 'face running-res) 'arch-daemons-face-active))
    (should (equal (get-text-property 0 'face failed-res) 'arch-daemons-face-failed))
    (should (equal (get-text-property 0 'face inactive-res) 'arch-daemons-face-inactive))
    (should (equal (get-text-property 0 'face other-res) 'arch-daemons-face-inactive))))

(ert-deftest arch-daemons-test-format-config-status ()
  "Config status formatter renders MATCH, DESYNC, UNTRACKED, and [RESTART]."
  (let ((match-item (arch-daemons-item--make :config-status 'match))
        (desync-item (arch-daemons-item--make
                      :config-status 'desync :expected-status 'active))
        (untracked-item (arch-daemons-item--make :config-status 'untracked))
        (restart-item (arch-daemons-item--make
                       :config-status 'match
                       :needs-restart-p t
                       :restart-reason "updated libssl")))
    (should (string-match-p "MATCH" (arch-daemons--format-config-status match-item)))
    (should (string-match-p "DESYNC" (arch-daemons--format-config-status desync-item)))
    (should (string-match-p "exp active" (arch-daemons--format-config-status desync-item)))
    (should (string-match-p "UNTRACKED" (arch-daemons--format-config-status untracked-item)))
    (should (string-match-p "\\[RESTART\\]" (arch-daemons--format-config-status restart-item)))
    (should (string-match-p "updated libssl" (arch-daemons--format-details restart-item)))))

(ert-deftest arch-daemons-test-build-entry ()
  "Test converting `arch-daemons-item' into tabulated-list row vector."
  (let* ((item (arch-daemons-item--make
                :id "systemd-user:test.service"
                :name "test.service"
                :provider 'systemd-user
                :status 'active
                :details "running ok"
                :config-status 'match))
         (entry (arch-daemons--build-entry item)))
    (should (eq (car entry) item))
    (let ((vec (cadr entry)))
      (should (vectorp vec))
      (should (= (length vec) 5))
      (should (string-match-p "test.service" (aref vec 0)))
      (should (string-match-p "systemd-user" (aref vec 1)))
      (should (string-match-p "active" (aref vec 2)))
      (should (equal (aref vec 3) "running ok"))
      (should (string-match-p "MATCH" (aref vec 4))))))

;;; 5. Filtering & Narrowing Tests

(ert-deftest arch-daemons-test-filtering-providers ()
  "Disabling/hiding a provider filters its items out of the visible list."
  (let ((item-user (arch-daemons-item--make :id "systemd-user:a" :name "a" :provider 'systemd-user :status 'active))
        (item-sys (arch-daemons-item--make :id "systemd-system:b" :name "b" :provider 'systemd-system :status 'active))
        (item-docker (arch-daemons-item--make :id "docker:c" :name "c" :provider 'docker :status 'active))
        (arch-daemons-hidden-providers nil)
        (arch-daemons-hidden-states nil))
    (should (arch-daemons--item-visible-p item-user))
    (should (arch-daemons--item-visible-p item-sys))
    (should (arch-daemons--item-visible-p item-docker))

    (setq arch-daemons-hidden-providers '(systemd-user docker))
    (should-not (arch-daemons--item-visible-p item-user))
    (should (arch-daemons--item-visible-p item-sys))
    (should-not (arch-daemons--item-visible-p item-docker))))

(ert-deftest arch-daemons-test-filtering-states-and-restarts ()
  "Hiding states and toggling needs-restart filter work properly."
  (let ((item-active (arch-daemons-item--make :id "systemd-user:a" :name "a" :provider 'systemd-user :status 'active))
        (item-running (arch-daemons-item--make :id "docker:b" :name "b" :provider 'docker :status 'running))
        (item-inactive (arch-daemons-item--make :id "systemd-user:c" :name "c" :provider 'systemd-user :status 'inactive :needs-restart-p t))
        (item-failed (arch-daemons-item--make :id "systemd-user:d" :name "d" :provider 'systemd-user :status 'failed))
        (arch-daemons-hidden-providers nil)
        (arch-daemons-hidden-states nil))
    (setq arch-daemons-hidden-states '(inactive))
    (should (arch-daemons--item-visible-p item-active))
    (should (arch-daemons--item-visible-p item-running))
    (should-not (arch-daemons--item-visible-p item-inactive))
    (should (arch-daemons--item-visible-p item-failed))

    (setq arch-daemons-hidden-states '(active))
    (should-not (arch-daemons--item-visible-p item-active))
    (should-not (arch-daemons--item-visible-p item-running))
    (should (arch-daemons--item-visible-p item-inactive))

    (setq arch-daemons-hidden-states nil)
    (with-temp-buffer
      (arch-daemons-mode)
      (setq-local arch-daemons--only-needs-restart t)
      (should-not (arch-daemons--item-visible-p item-active))
      (should (arch-daemons--item-visible-p item-inactive)))))

(ert-deftest arch-daemons-test-filter-toggles-and-reset ()
  "Test filter toggle functions and filter reset."
  (cl-letf (((symbol-function 'arch-daemons-refresh) #'ignore))
    (with-temp-buffer
      (arch-daemons-mode)
      (setq-local arch-daemons-hidden-providers nil)
      (setq-local arch-daemons-hidden-states nil)
      (arch-daemons-filter-toggle-systemd-user)
      (should (memq 'systemd-user arch-daemons-hidden-providers))
      (arch-daemons-filter-toggle-systemd-user)
      (should-not (memq 'systemd-user arch-daemons-hidden-providers))

      (arch-daemons-filter-toggle-systemd-system)
      (should (memq 'systemd-system arch-daemons-hidden-providers))
      (arch-daemons-filter-toggle-docker)
      (should (memq 'docker arch-daemons-hidden-providers))
      (arch-daemons-filter-toggle-sprite)
      (should (memq 'sprite arch-daemons-hidden-providers))
      (arch-daemons-filter-toggle-ollama)
      (should (memq 'ollama arch-daemons-hidden-providers))

      (arch-daemons-filter-toggle-active)
      (should (memq 'active arch-daemons-hidden-states))
      (arch-daemons-filter-toggle-inactive)
      (should (memq 'inactive arch-daemons-hidden-states))
      (arch-daemons-filter-toggle-failed)
      (should (memq 'failed arch-daemons-hidden-states))
      (arch-daemons-filter-toggle-needs-restart)
      (should arch-daemons--only-needs-restart)

      (arch-daemons-filter-reset)
      (should (null arch-daemons-hidden-providers))
      (should (null arch-daemons-hidden-states))
      (should-not arch-daemons--only-needs-restart))))

;;; 6. Interactive Actions & Dispatching

(ert-deftest arch-daemons-test-item-at-point-error-when-empty ()
  "When point is not on a daemon entry, `arch-daemons--item-at-point' signals user-error."
  (with-temp-buffer
    (arch-daemons-mode)
    (should-error (arch-daemons--item-at-point) :type 'user-error)))

(ert-deftest arch-daemons-test-action-dispatchers ()
  "Test start, stop, restart, enable, disable action dispatching on item at point."
  (let* ((started-id nil)
         (stopped-id nil)
         (restarted-id nil)
         (enabled-id nil)
         (disabled-id nil)
         (item (arch-daemons-item--make
                :id "mock-p:my-daemon"
                :name "my-daemon"
                :provider 'mock-p
                :status 'active))
         (mock-provider
          (arch-daemons-provider--make
           :name 'mock-p
           :label "mock"
           :list-fn (lambda () (list item))
           :start-fn (lambda (id) (setq started-id id))
           :stop-fn (lambda (id) (setq stopped-id id))
           :restart-fn (lambda (id) (setq restarted-id id))
           :enable-fn (lambda (id) (setq enabled-id id))
           :disable-fn (lambda (id) (setq disabled-id id)))))
    (let ((arch-daemons-providers (make-hash-table :test #'equal))
          (arch-daemons-enabled-providers '(mock-p)))
      (arch-daemons-register-provider mock-provider)
      (with-temp-buffer
        (arch-daemons-mode)
        (arch-daemons-refresh)
        (goto-char (point-min))

        (arch-daemons-start)
        (should (equal started-id "mock-p:my-daemon"))
        (arch-daemons-stop)
        (should (equal stopped-id "mock-p:my-daemon"))
        (arch-daemons-restart)
        (should (equal restarted-id "mock-p:my-daemon"))
        (arch-daemons-enable)
        (should (equal enabled-id "mock-p:my-daemon"))
        (arch-daemons-disable)
        (should (equal disabled-id "mock-p:my-daemon"))))))

(ert-deftest arch-daemons-test-action-unsupported ()
  "Executing an unsupported action messages without raising error."
  (let* ((mock-provider
          (arch-daemons-provider--make
           :name 'mock-noaction
           :label "mock"
           :list-fn #'ignore
           :start-fn nil))
         (item (arch-daemons-item--make
                :id "mock-noaction:test"
                :name "test"
                :provider 'mock-noaction
                :status 'active)))
    (let ((arch-daemons-providers (make-hash-table :test #'equal)))
      (arch-daemons-register-provider mock-provider)
      (with-temp-buffer
        (arch-daemons-mode)
        (setq tabulated-list-entries (list (arch-daemons--build-entry item)))
        (tabulated-list-print t)
        (goto-char (point-min))
        (arch-daemons-start)))))

(ert-deftest arch-daemons-test-inspect-safe-invocation ()
  "Selecting an item to inspect falls back to `journalctl--run' without `systemctl-status'."
  (let ((arch-host nil)
        (arch-daemons-systemd-backend 'cli)
        (item (arch-daemons-item--make
               :id "systemd-user:odem.service"
               :name "odem.service"
               :provider 'systemd-user
               :status 'active))
        (journalctl-called nil))
    (cl-letf (((symbol-function 'journalctl--run)
               (lambda (opts &optional _chunk)
                 (setq journalctl-called opts))))
      (with-temp-buffer
        (arch-daemons-mode)
        (setq tabulated-list-entries (list (arch-daemons--build-entry item)))
        (tabulated-list-print t)
        (goto-char (point-min))
        (arch-daemons-inspect)
        (should (equal journalctl-called '("--user-unit=odem.service")))))))

(ert-deftest arch-daemons-test-view-logs-fallback ()
  "Viewing logs when `inspect-fn' is nil calls `logs-fn'."
  (let* ((logs-called nil)
         (mock-provider
          (arch-daemons-provider--make
           :name 'mock-logs
           :label "mock"
           :list-fn #'ignore
           :logs-fn (lambda (id) (setq logs-called id))
           :inspect-fn nil))
         (item (arch-daemons-item--make
                :id "mock-logs:daemon"
                :name "daemon"
                :provider 'mock-logs
                :status 'active)))
    (let ((arch-daemons-providers (make-hash-table :test #'equal)))
      (arch-daemons-register-provider mock-provider)
      (with-temp-buffer
        (arch-daemons-mode)
        (setq tabulated-list-entries (list (arch-daemons--build-entry item)))
        (tabulated-list-print t)
        (goto-char (point-min))
        (arch-daemons-inspect)
        (should (equal logs-called "mock-logs:daemon"))))))

;;; 7. Data Aggregation & Error Resilience

(ert-deftest arch-daemons-test-fetch-all-aggregation ()
  "Aggregation combines items across enabled providers."
  (let* ((p1 (arch-daemons-provider--make
              :name 'mock1
              :list-fn (lambda () (list (arch-daemons-item--make :id "mock1:1" :name "1" :provider 'mock1 :status 'active)))))
         (p2 (arch-daemons-provider--make
              :name 'mock2
              :list-fn (lambda () (list (arch-daemons-item--make :id "mock2:2" :name "2" :provider 'mock2 :status 'active)))))
         (arch-daemons-providers (make-hash-table :test #'equal))
         (arch-daemons-enabled-providers '(mock1 mock2)))
    (arch-daemons-register-provider p1)
    (arch-daemons-register-provider p2)
    (should (= (length (arch-daemons-fetch-all)) 2))))

(ert-deftest arch-daemons-test-fetch-all-error-resilience ()
  "Aggregation catches failing providers without failing completely."
  (let* ((p-fail (arch-daemons-provider--make
                  :name 'mock-fail
                  :list-fn (lambda () (error "backend failure"))))
         (p-ok (arch-daemons-provider--make
                :name 'mock-ok
                :list-fn (lambda () (list (arch-daemons-item--make :id "mock-ok:1" :name "1" :provider 'mock-ok :status 'active)))))
         (arch-daemons-providers (make-hash-table :test #'equal))
         (arch-daemons-enabled-providers '(mock-fail mock-ok)))
    (arch-daemons-register-provider p-fail)
    (arch-daemons-register-provider p-ok)
    (let ((items (arch-daemons-fetch-all)))
      (should (= (length items) 1))
      (should (equal (arch-daemons-item-name (car items)) "1")))))

;;; 8. Provider Specific Tests

(ert-deftest arch-daemons-test-systemd-unavailable ()
  "When systemctl executable is missing in CLI mode, providers return unavailable fallback."
  (let ((arch-daemons-systemd-backend 'cli))
    (cl-letf (((symbol-function 'arch-daemons--executable-find)
               (lambda (cmd) (unless (equal cmd "systemctl") "/bin/true"))))
      (let ((user-items (arch-daemons-systemd-user-list))
            (sys-items (arch-daemons-systemd-system-list)))
        (should (= (length user-items) 1))
        (should (string-match-p "unavailable" (arch-daemons-item-id (car user-items))))
        (should (= (length sys-items) 1))
        (should (string-match-p "unavailable" (arch-daemons-item-id (car sys-items))))))))

(ert-deftest arch-daemons-test-systemd-actions-exec ()
  "Systemd action functions invoke systemctl CLI in CLI fallback mode."
  (let ((arch-daemons-systemd-backend 'cli)
        (commands nil))
    (cl-letf (((symbol-function 'arch-daemons--run-command)
               (lambda (cmd) (push cmd commands) "")))
      (arch-daemons-systemd-user-start "systemd-user:odem.service")
      (should (equal (car commands) '("systemctl" "--user" "start" "odem.service")))
      (arch-daemons-systemd-user-stop "systemd-user:odem.service")
      (should (equal (car commands) '("systemctl" "--user" "stop" "odem.service")))
      (arch-daemons-systemd-user-restart "systemd-user:odem.service")
      (should (equal (car commands) '("systemctl" "--user" "restart" "odem.service")))
      (arch-daemons-systemd-user-reload "systemd-user:odem.service")
      (should (equal (car commands) '("systemctl" "--user" "reload" "odem.service")))
      (arch-daemons-systemd-user-reload-or-restart "systemd-user:odem.service")
      (should (equal (car commands) '("systemctl" "--user" "reload-or-restart" "odem.service")))
      (arch-daemons-systemd-user-enable "systemd-user:odem.service")
      (should (equal (car commands) '("systemctl" "--user" "enable" "odem.service")))
      (arch-daemons-systemd-user-disable "systemd-user:odem.service")
      (should (equal (car commands) '("systemctl" "--user" "disable" "odem.service")))
      (arch-daemons-systemd-user-mask "systemd-user:odem.service")
      (should (equal (car commands) '("systemctl" "--user" "mask" "odem.service")))
      (arch-daemons-systemd-user-unmask "systemd-user:odem.service")
      (should (equal (car commands) '("systemctl" "--user" "unmask" "odem.service")))
      (arch-daemons-systemd-system-start "systemd-system:nginx.service")
      (should (equal (car commands) '("sudo" "systemctl" "start" "nginx.service")))
      (arch-daemons-systemd-system-stop "systemd-system:nginx.service")
      (should (equal (car commands) '("sudo" "systemctl" "stop" "nginx.service"))))))

(ert-deftest arch-daemons-test-docker-parse-and-list ()
  "Docker line parser extracts container name, status, and ports."
  (let* ((line-up "abc1234\tmy-app\tUp 3 hours\t0.0.0.0:8080->80/tcp")
         (line-down "def5678\tdb\tExited (0) 2 hours ago\t")
         (item-up (arch-daemons-docker--parse-line line-up))
         (item-down (arch-daemons-docker--parse-line line-down)))
    (should (equal (arch-daemons-item-name item-up) "my-app"))
    (should (eq (arch-daemons-item-status item-up) 'active))
    (should (string-match-p "8080" (arch-daemons-item-details item-up)))
    (should (equal (arch-daemons-item-name item-down) "db"))
    (should (eq (arch-daemons-item-status item-down) 'inactive))

    (cl-letf (((symbol-function 'arch-daemons--executable-find)
               (lambda (_) "/usr/bin/docker"))
              ((symbol-function 'arch-daemons--run-command)
               (lambda (_) (format "%s\n%s\n" line-up line-down))))
      (should (= (length (arch-daemons-docker-list)) 2)))))

(ert-deftest arch-daemons-test-docker-error-and-missing ()
  "Docker list handles missing executable and daemon errors gracefully."
  (cl-letf (((symbol-function 'arch-daemons--executable-find) (lambda (_) nil)))
    (let ((items (arch-daemons-docker-list)))
      (should (= (length items) 1))
      (should (string-match-p "unavailable" (arch-daemons-item-id (car items))))))
  (cl-letf (((symbol-function 'arch-daemons--executable-find)
             (lambda (_) "/usr/bin/docker"))
            ((symbol-function 'arch-daemons--run-command)
             (lambda (_) (error "Docker daemon socket not found"))))
    (let ((items (arch-daemons-docker-list)))
      (should (= (length items) 1))
      (should (string-match-p "inactive" (arch-daemons-item-id (car items))))
      (should (string-match-p "inactive" (arch-daemons-item-details (car items)))))))

(ert-deftest arch-daemons-test-docker-actions ()
  "Docker action commands invoke docker start, stop, restart."
  (let ((commands nil))
    (cl-letf (((symbol-function 'arch-daemons--run-command)
               (lambda (cmd) (push cmd commands) "")))
      (arch-daemons-docker-start "docker:my-container")
      (should (equal (car commands) '("docker" "start" "my-container")))
      (arch-daemons-docker-stop "docker:my-container")
      (should (equal (car commands) '("docker" "stop" "my-container")))
      (arch-daemons-docker-restart "docker:my-container")
      (should (equal (car commands) '("docker" "restart" "my-container"))))))

(ert-deftest arch-daemons-test-sprite-provider ()
  "Sprite provider lists local sprites and skips remote TRAMP hosts."
  (let ((mock-sprite (if (fboundp 'sprite--make)
                         (sprite--make :name "test-sprite")
                       (record 'sprite "test-sprite"))))
    (cl-letf (((symbol-function 'sprite-resolve-list)
               (lambda () (list mock-sprite)))
              ((symbol-function 'sprite--running-p)
               (lambda (_) t))
              ((symbol-function 'sprite-start-time)
               (lambda (_) nil)))
      (let ((arch-host nil))
        (let ((items (arch-daemons-sprite-list)))
          (should (= (length items) 1))
          (should (equal (arch-daemons-item-name (car items)) "test-sprite"))
          (should (eq (arch-daemons-item-status (car items)) 'active))))
      (let ((arch-host "/ssh:remote.example.com:/"))
        (should (null (arch-daemons-sprite-list)))))))

(ert-deftest arch-daemons-test-ollama-inactive-fallback ()
  "Ollama provider handles connection error gracefully."
  (let ((arch-daemons-ollama-host "http://127.0.0.1:59999")
        (arch-daemons-ollama-timeout 1))
    (let ((items (arch-daemons-ollama-list)))
      (should (= (length items) 1))
      (let ((item (car items)))
        (should (eq (arch-daemons-item-provider item) 'ollama))
        (should (eq (arch-daemons-item-status item) 'inactive))
        (should (string-match-p "inactive" (arch-daemons-item-details item)))))))

(ert-deftest arch-daemons-test-ollama-model-parsing ()
  "Ollama model plist converts to `arch-daemons-item'."
  (let* ((model-plist '(:name "llama3:8b" :size 4661224676 :size_vram 4661224676))
         (item (arch-daemons-ollama--model-to-item model-plist)))
    (should (equal (arch-daemons-item-id item) "ollama:llama3:8b"))
    (should (equal (arch-daemons-item-name item) "llama3:8b"))
    (should (eq (arch-daemons-item-provider item) 'ollama))
    (should (eq (arch-daemons-item-status item) 'active))
    (should (string-match-p "VRAM" (arch-daemons-item-details item)))))

;;; 9. Daemon Restart Detection & hitl-plan Execution

(ert-deftest arch-daemons-test-parse-checkservices-and-needrestart ()
  "Restart output parsers handle checkservices and needrestart batch output."
  (let ((cs-items (arch-daemons--parse-checkservices
                   "nginx.service\n  postgresql.service\n  --user pipewire.service\n")))
    (should (= (length cs-items) 3))
    (should (equal (plist-get (nth 0 cs-items) :id) "systemd-system:nginx.service"))
    (should (equal (plist-get (nth 2 cs-items) :id) "systemd-user:pipewire.service")))
  (let ((nr-items (arch-daemons--parse-needrestart
                   "NEEDRESTART-KSTA: 1\nNEEDRESTART-SVC: postgresql.service\nNEEDRESTART-USVC: dbus.service\n")))
    (should (= (length nr-items) 2))
    (should (equal (plist-get (nth 0 nr-items) :id) "systemd-system:postgresql.service"))
    (should (eq (plist-get (nth 0 nr-items) :provider) 'systemd-system))
    (should (equal (plist-get (nth 1 nr-items) :id) "systemd-user:dbus.service"))
    (should (eq (plist-get (nth 1 nr-items) :provider) 'systemd-user))))

(ert-deftest arch-daemons-test-pacman-ql-restart-matching ()
  "Pacman fallback cross-references upgraded package files with active units."
  (let ((arch-default-backend "pacman")
        (arch-daemons-systemd-backend 'cli))
    (cl-letf (((symbol-function 'arch-daemons--executable-find)
               (lambda (cmd) (when (equal cmd "systemctl") "/usr/bin/systemctl")))
              ((symbol-function 'arch-daemons--run-command)
               (lambda (args)
                 (cond
                  ((equal (car args) "pacman")
                   "nginx /usr/bin/nginx\nnginx /usr/lib/systemd/system/nginx.service\n")
                  ((equal args '("systemctl" "list-units" "--type=service" "--state=active" "--no-legend" "--no-pager"))
                   "nginx.service loaded active running A high performance web server\n")
                  ((and (equal (car args) "systemctl") (member "show" args))
                   "Id=nginx.service\nFragmentPath=/usr/lib/systemd/system/nginx.service\nExecStart={ path=/usr/bin/nginx ; argv[]=/usr/bin/nginx }\n")
                  (t "")))))
      (let ((restarts (arch-daemons-detect-restarts '("nginx"))))
        (should (= (length restarts) 1))
        (should (equal (plist-get (car restarts) :id) "systemd-system:nginx.service"))
        (should (equal (plist-get (car restarts) :package) "nginx"))
        (should (string-match-p "nginx" (plist-get (car restarts) :reason)))))))

(ert-deftest arch-daemons-test-debian-restart-dispatch ()
  "Debian apt backend uses `arch-daemons-debian-restarts' via `daemon-restarts-fn'."
  (let ((arch-default-backend "apt"))
    (cl-letf (((symbol-function 'arch-daemons--executable-find)
               (lambda (cmd) (when (equal cmd "needrestart") "/usr/sbin/needrestart")))
              ((symbol-function 'arch-daemons--run-command)
               (lambda (args)
                 (if (equal args '("needrestart" "-b"))
                     "NEEDRESTART-SVC: ssh.service\n"
                   ""))))
      (let ((restarts (arch-daemons-detect-restarts '("openssh-server"))))
        (should (= (length restarts) 1))
        (should (equal (plist-get (car restarts) :id) "systemd-system:ssh.service"))))))

(ert-deftest arch-daemons-test-restart-affected-hitl-plan ()
  "Dispatching affected restarts runs through `hitl-plan' async domain."
  (let ((restarted nil)
        (arch-daemons-providers (make-hash-table :test #'equal)))
    (arch-daemons-register-provider
     (arch-daemons-provider--make
      :name 'systemd-system
      :label "systemd-system"
      :restart-fn (lambda (id) (push id restarted))))
    (cl-letf (((symbol-function 'hitl-plan--save) #'ignore))
      (let ((plan (arch-daemons-restart-affected
                   (list (list :id "systemd-system:nginx.service"
                               :unit "nginx.service"
                               :provider 'systemd-system
                               :reason "updated libssl"))
                   t)))
        (let ((deadline (+ (float-time) 2.0)))
          (while (and (eq (hitl-plan-status plan) 'running)
                      (< (float-time) deadline))
            (accept-process-output nil 0.05)))
        (should (eq (hitl-plan-status plan) 'complete))
        (should (equal restarted '("systemd-system:nginx.service")))))))

;;; 10. Declarative Configuration & YAML Sync

(ert-deftest arch-daemons-test-config-verify-and-yaml ()
  "Declarative config verifies items and round-trips through YAML."
  (let ((arch-daemons-config-registry (make-hash-table :test #'equal))
        (item-match (arch-daemons-item--make :name "odem.service" :provider 'systemd-user :status 'running))
        (item-desync (arch-daemons-item--make :name "dunst.service" :provider 'systemd-user :status 'failed))
        (item-untracked (arch-daemons-item--make :name "other.service" :provider 'systemd-user :status 'active)))
    (arch-daemons-define-daemon "odem.service"
      :provider systemd-user :expected-status active :doc "odem")
    (arch-daemons-register-service "dunst.service"
      :provider 'systemd-user :expected-status 'active)
    (arch-daemons-config-annotate-entries (list item-match item-desync item-untracked))
    (should (eq (arch-daemons-item-config-status item-match) 'match))
    (should (eq (arch-daemons-item-config-status item-desync) 'desync))
    (should (eq (arch-daemons-item-config-status item-untracked) 'untracked))

    (let ((yaml-text (arch-daemons-config-export-yaml)))
      (should (string-match-p "odem.service" yaml-text))
      (setq arch-daemons-config-registry (make-hash-table :test #'equal))
      (arch-daemons-config-import-yaml yaml-text)
      (should (map-elt arch-daemons-config-registry "odem.service"))
      (should (map-elt arch-daemons-config-registry "dunst.service")))))

(ert-deftest arch-daemons-test-yaml-fallback ()
  "Fallback YAML parser and exporter handle all spec fields."
  (let ((arch-daemons-config-registry (make-hash-table :test #'equal))
        (yaml-str (concat
                   "daemons:\n"
                   "  services:\n"
                   "    - name: \"custom-daemon\"\n"
                   "      provider: docker\n"
                   "      expected_status: running\n"
                   "      doc: \"A custom daemon test\"\n"
                   "      auto_restart: true\n"
                   "      command: \"./start.sh\"\n"
                   "      ports:\n"
                   "        - 8080\n"
                   "        - 8443\n")))
    (arch-daemons-config--import-yaml-fallback yaml-str)
    (let ((spec (map-elt arch-daemons-config-registry "custom-daemon")))
      (should spec)
      (should (eq (plist-get spec :provider) 'docker))
      (should (eq (plist-get spec :expected-status) 'running))
      (should (plist-get spec :auto-restart))
      (should (equal (plist-get spec :ports) '("8080" "8443")))
      (let ((exported (arch-daemons-config--export-yaml-fallback (list spec))))
        (should (string-match-p "auto_restart: true" exported))))))

;;; 11. Mode & Transient Menus

(ert-deftest arch-daemons-test-transient-menus-no-conflicts ()
  "Verify transient prefix menus have no duplicate keys or prefix conflicts."
  (when (fboundp 'transient-test/collect-keys)
    (dolist (menu '(arch-daemons-filter-menu arch-daemons-dispatch arch-dispatch))
      (let* ((keys (transient-test/collect-keys menu))
             (dups (transient-test/duplicate-keys keys))
             (conflicts (transient-test/key-prefix-conflicts keys)))
        (should (null dups))
        (should (null conflicts))))))

(ert-deftest arch-daemons-test-entrypoint ()
  "Main interactive entrypoint opens buffer in `arch-daemons-mode'."
  (cl-letf (((symbol-function 'arch-daemons-refresh) #'ignore)
            ((symbol-function 'pop-to-buffer) #'ignore))
    (let ((arch-host nil)
          (buf (arch-daemons)))
      (should (bufferp buf))
      (with-current-buffer buf
        (should (eq major-mode 'arch-daemons-mode)))
      (kill-buffer buf))))

;;; 12. systemctl.el Integration Tests

(ert-deftest arch-daemons-test-systemctl-el-list ()
  "When `systemctl.el' is active, unit listing uses `systemctl--list-units'."
  (let ((queried nil)
        (arch-daemons-systemd-show-matching-fn #'arch-daemons-user-enabled-service-p))
    (cl-letf (((symbol-function 'arch-daemons--use-systemctl-el-p) (lambda () t))
              ((symbol-function 'arch-daemons--run-command)
               (lambda (&rest _) (error "Should not run shell command")))
              ((symbol-function 'systemctl--list-units)
               (lambda (manager patterns)
                 (push (list manager patterns) queried)
                 (pcase manager
                   ('user
                    '(((unit . "odem.service")
                       (manager . user)
                       (active-state . "active")
                       (active-substate . "running")
                       (description . "Odem daemon")
                       (dbus-path . "/org/freedesktop/systemd1/unit/odem"))
                      ((unit . "backup.timer")
                       (manager . user)
                       (active-state . "failed")
                       (active-substate . "failed")
                       (description . "Backup timer")
                       (dbus-path . "/org/freedesktop/systemd1/unit/backup"))))
                   ('system
                    '(((unit . "nginx.service")
                       (manager . system)
                       (active-state . "active")
                       (active-substate . "running")
                       (description . "Nginx")
                       (dbus-path . "/org/freedesktop/systemd1/unit/nginx"))
                      ((unit . "sys-devices-foo.device")
                       (manager . system)
                       (active-state . "active")
                       (active-substate . "plugged")
                       (description . "Device")
                       (dbus-path . "/org/freedesktop/systemd1/unit/dev"))))))))
      (let ((user-items (arch-daemons-systemd-user-list))
            (sys-items (arch-daemons-systemd-system-list)))
        (should (= (length user-items) 2))
        (should (equal (arch-daemons-item-id (nth 0 user-items))
                       "systemd-user:odem.service"))
        (should (eq (arch-daemons-item-status (nth 0 user-items)) 'active))
        (should (equal (plist-get (arch-daemons-item-raw-data (nth 0 user-items)) :dbus-path)
                       "/org/freedesktop/systemd1/unit/odem"))
        (should (eq (arch-daemons-item-status (nth 1 user-items)) 'failed))
        (should (= (length sys-items) 1))
        (should (equal (arch-daemons-item-name (car sys-items)) "nginx.service"))
        (should (equal queried
                       '((system ("*.service" "*.timer" "*.socket"))
                         (user ("*.service" "*.timer" "*.socket")))))))))

(ert-deftest arch-daemons-test-systemctl-el-dbus-error-fallback ()
  "Auto mode falls back to CLI on `dbus-error', while `systemctl-el' reports error."
  (cl-letf (((symbol-function 'arch-daemons--use-systemctl-el-p) (lambda () t))
            ((symbol-function 'systemctl--list-units)
             (lambda (_manager _patterns)
               (signal 'dbus-error '("No D-Bus session"))))
            ((symbol-function 'arch-daemons--executable-find)
             (lambda (cmd) (when (equal cmd "systemctl") "/usr/bin/systemctl")))
            ((symbol-function 'arch-daemons--run-command)
             (lambda (_args)
               "fallback.service loaded active running Fallback service\n")))
    (let ((arch-daemons-systemd-backend 'auto))
      (let ((items (arch-daemons-systemd-user-list)))
        (should (= (length items) 1))
        (should (equal (arch-daemons-item-name (car items)) "fallback.service"))))
    (let ((arch-daemons-systemd-backend 'systemctl-el))
      (let ((items (arch-daemons-systemd-user-list)))
        (should (= (length items) 1))
        (should (equal (arch-daemons-item-id (car items)) "systemd-user:unavailable"))
        (should (string-match-p "No D-Bus session"
                                (arch-daemons-item-details (car items))))))))

(ert-deftest arch-daemons-test-systemctl-el-actions ()
  "Systemd lifecycle actions delegate to `systemctl.el' without shell commands."
  (let ((calls nil))
    (cl-letf (((symbol-function 'arch-daemons--use-systemctl-el-p) (lambda () t))
              ((symbol-function 'arch-daemons--run-command)
               (lambda (&rest _) (error "Should not run shell command")))
              ((symbol-function 'systemctl-start)
               (lambda (u m &optional a) (push (list 'start u m a) calls)))
              ((symbol-function 'systemctl-stop)
               (lambda (u m &optional a) (push (list 'stop u m a) calls)))
              ((symbol-function 'systemctl-restart)
               (lambda (u m &optional r a) (push (list 'restart u m r a) calls)))
              ((symbol-function 'systemctl-reload)
               (lambda (u m &optional a) (push (list 'reload u m a) calls)))
              ((symbol-function 'systemctl-reload-or-restart)
               (lambda (u m &optional r a) (push (list 'reload-or-restart u m r a) calls)))
              ((symbol-function 'systemctl-enable)
               (lambda (u m &optional rt a) (push (list 'enable u m rt a) calls)))
              ((symbol-function 'systemctl-disable)
               (lambda (u m &optional rt a) (push (list 'disable u m rt a) calls)))
              ((symbol-function 'systemctl-mask)
               (lambda (u m &optional rt a) (push (list 'mask u m rt a) calls)))
              ((symbol-function 'systemctl-unmask)
               (lambda (u m &optional rt a) (push (list 'unmask u m rt a) calls))))
      (arch-daemons-systemd-user-start "systemd-user:odem.service")
      (arch-daemons-systemd-user-stop "systemd-user:odem.service")
      (arch-daemons-systemd-user-restart "systemd-user:odem.service")
      (arch-daemons-systemd-user-reload "systemd-user:odem.service")
      (arch-daemons-systemd-user-reload-or-restart "systemd-user:odem.service")
      (arch-daemons-systemd-system-enable "systemd-system:nginx.service")
      (arch-daemons-systemd-system-disable "systemd-system:nginx.service")
      (arch-daemons-systemd-system-mask "systemd-system:nginx.service")
      (arch-daemons-systemd-system-unmask "systemd-system:nginx.service")
      (should (equal (nreverse calls)
                     '((start "odem.service" user nil)
                       (stop "odem.service" user nil)
                       (restart "odem.service" user nil nil)
                       (reload "odem.service" user nil)
                       (reload-or-restart "odem.service" user nil nil)
                       (enable "nginx.service" system nil nil)
                       (disable "nginx.service" system nil nil)
                       (mask "nginx.service" system nil nil)
                       (unmask "nginx.service" system nil nil)))))))

(ert-deftest arch-daemons-test-systemctl-el-tramp-uses-cli ()
  "Remote `arch-host' bypasses `systemctl.el' and uses CLI over TRAMP."
  (let ((arch-host "/ssh:remote.example.com:/")
        (arch-daemons-systemd-backend 'auto)
        (commands nil))
    (cl-letf (((symbol-function 'featurep)
               (lambda (feat &optional _sub) (memq feat '(systemctl dbusbind))))
              ((symbol-function 'arch-daemons--run-command)
               (lambda (cmd) (push cmd commands) "")))
      (should-not (arch-daemons--use-systemctl-el-p))
      (arch-daemons-systemd-system-restart "systemd-system:nginx.service")
      (should (equal (car commands) '("sudo" "systemctl" "restart" "nginx.service"))))))

(ert-deftest arch-daemons-test-systemctl-el-active-unit-specs ()
  "Active unit spec discovery uses `systemctl.el' and D-Bus properties when active."
  (let ((arch-default-backend "pacman"))
    (cl-letf (((symbol-function 'arch-daemons--use-systemctl-el-p) (lambda () t))
              ((symbol-function 'systemctl--bus-for-manager)
               (lambda (mgr) (if (eq mgr 'user) :session :system)))
              ((symbol-function 'systemctl--list-units)
               (lambda (mgr _patterns)
                 (when (eq mgr 'system)
                   '(((unit . "nginx.service")
                      (manager . system)
                      (active-state . "active")
                      (dbus-path . "/org/freedesktop/systemd1/unit/nginx"))
                     ((unit . "stopped.service")
                      (manager . system)
                      (active-state . "inactive")
                      (dbus-path . "/org/freedesktop/systemd1/unit/stopped"))))))
              ((symbol-function 'dbus-get-property)
               (lambda (_bus _svc path iface prop)
                 (when (equal path "/org/freedesktop/systemd1/unit/nginx")
                   (cond
                    ((and (equal iface "org.freedesktop.systemd1.Unit")
                          (equal prop "FragmentPath"))
                     "/usr/lib/systemd/system/nginx.service")
                    ((and (equal iface "org.freedesktop.systemd1.Service")
                          (equal prop "ExecStart"))
                     '(("/usr/bin/nginx" ("/usr/bin/nginx") nil 0 0 0 0 0 0 0)))))))
              ((symbol-function 'arch-daemons--executable-find)
               (lambda (cmd) (unless (member cmd '("checkservices" "needrestart")) "/bin/true")))
              ((symbol-function 'arch-daemons--run-command)
               (lambda (args)
                 (if (equal (car args) "pacman")
                     "nginx /usr/bin/nginx\n"
                   (error "Unexpected CLI systemctl call: %S" args)))))
      (let ((restarts (arch-daemons-detect-restarts '("nginx"))))
        (should (= (length restarts) 1))
        (should (equal (plist-get (car restarts) :id) "systemd-system:nginx.service"))
        (should (equal (plist-get (car restarts) :package) "nginx"))))))

(ert-deftest arch-daemons-test-systemctl-status-and-tools ()
  "Dashboard status, inspect, reload, mask, daemon-reload, and UI tools work."
  (let ((status-calls nil)
        (reload-calls nil)
        (daemon-reloads nil)
        (ui-calls nil)
        (power-called nil)
        (arch-host nil)
        (item (arch-daemons-item--make
               :id "systemd-user:odem.service"
               :name "odem.service"
               :provider 'systemd-user
               :status 'active)))
    (let ((arch-daemons-providers (make-hash-table :test #'equal)))
      (arch-daemons-register-default-providers)
      (cl-letf (((symbol-function 'arch-daemons--use-systemctl-el-p) (lambda () t))
                ((symbol-function 'featurep)
                 (lambda (feat &optional _sub)
                   (memq feat '(systemctl systemctl-status systemctl-ui dbusbind))))
                ((symbol-function 'systemctl-status)
                 (lambda (u m) (push (list u m) status-calls)))
                ((symbol-function 'systemctl-reload)
                 (lambda (u m &optional _a) (push (list 'reload u m) reload-calls)))
                ((symbol-function 'systemctl-reload-or-restart)
                 (lambda (u m &optional _r _a) (push (list 'reload-or-restart u m) reload-calls)))
                ((symbol-function 'systemctl-mask)
                 (lambda (u m &optional _rt _a) (push (list 'mask u m) reload-calls)))
                ((symbol-function 'systemctl-unmask)
                 (lambda (u m &optional _rt _a) (push (list 'unmask u m) reload-calls)))
                ((symbol-function 'systemctl-daemon-reload)
                 (lambda (&optional m) (push m daemon-reloads)))
                ((symbol-function 'systemctl-ui)
                 (lambda (&optional m) (push m ui-calls)))
                ((symbol-function 'systemctl-power-menu)
                 (lambda () (setq power-called t)))
                ((symbol-function 'arch-daemons-refresh) #'ignore))
        (with-temp-buffer
          (arch-daemons-mode)
          (setq tabulated-list-entries (list (arch-daemons--build-entry item)))
          (tabulated-list-print t)
          (goto-char (point-min))

          (arch-daemons-status)
          (arch-daemons-inspect)
          (should (equal status-calls
                         '(("odem.service" user) ("odem.service" user))))

          (arch-daemons-reload)
          (arch-daemons-reload-or-restart)
          (arch-daemons-mask)
          (arch-daemons-unmask)
          (should (equal (nreverse reload-calls)
                         '((reload "odem.service" user)
                           (reload-or-restart "odem.service" user)
                           (mask "odem.service" user)
                           (unmask "odem.service" user))))

          (call-interactively #'arch-daemons-daemon-reload)
          (should (equal daemon-reloads '(user)))

          (call-interactively #'arch-daemons-open-systemctl-ui)
          (should (equal ui-calls '(user)))

          (arch-daemons-systemctl-power-menu)
          (should power-called)))
      (let ((arch-host "/ssh:remote.example.com:/"))
        (should-error (arch-daemons-open-systemctl-ui 'user) :type 'user-error)
        (should-error (arch-daemons-systemctl-power-menu) :type 'user-error)))))

(provide 'test-arch-daemons)
;;; test-arch-daemons.el ends here
