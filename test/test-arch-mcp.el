;;; test-arch-mcp.el --- Tests for arch-mcp -*- lexical-binding: t; -*-

;;; Commentary:
;; Covers the `arch' MCPkit service in `arch-mcp', tool registration,
;; alias resolution from `elpaish_upgrade', ELPA catalog/install/upgrade/stale
;; cleanup tools, and read-only OS backend query tools.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'map)
(require 'arch-mcp)

(ert-deftest arch-mcp-test-provider ()
  "The provider contributes the Arch service."
  (let ((mcpkit-registry nil))
    (should (equal (arch-mcp-provider) '(arch)))
    (should (mcpkit-get-service 'arch))))

(defun arch-mcp-test--call (tool &optional args &rest _ignored)
  "Invoke async MCP TOOL on service `arch' with ARGS and return the result.
Asserts that the handler returns before invoking its completion callback."
  (let* ((svc (mcpkit-get-service 'arch))
         (entry (map-elt (mcpkit-service-tools svc) (symbol-name tool)))
         (finished nil)
         (err-msg nil)
         (result nil))
    (should entry)
    (funcall (mcpkit-tool-handler entry)
             args
             (lambda (err res)
               (setq finished t
                     err-msg err
                     result res)))
    (should-not finished)
    (let ((deadline (+ (float-time) 30)))
      (while (and (not finished) (< (float-time) deadline))
        (accept-process-output nil 0.02)
        (unless finished
          (sleep-for 0.01))))
    (should finished)
    (when err-msg
      (error "%s" err-msg))
    result))

(ert-deftest arch-mcp-test-tools-registered-and-alias-resolves ()
  "All arch MCP tools are registered as `:async t' and `elpaish_upgrade' resolves."
  (let* ((svc (mcpkit-get-service 'arch))
         (names (sort (map-keys (mcpkit-service-tools svc)) #'string<))
         (svcs (list (cons svc 'namespace))))
    (should (equal names '("arch_elpa_clean_stale"
                           "arch_elpa_install"
                           "arch_elpa_list"
                           "arch_elpa_package_info"
                           "arch_elpa_refresh_quickstart"
                           "arch_elpa_upgrade"
                           "arch_list_packages"
                           "arch_package_info")))
    (dolist (name names)
      (let ((tool (map-elt (mcpkit-service-tools svc) name)))
        (should (mcpkit-tool-async tool))
        (should-not (mcpkit-tool-blocking tool))))
    (should (equal (cdr (assoc "elpaish_upgrade" mcpkit-tool-aliases))
                   "arch__arch_elpa_upgrade"))
    (should (equal (mcpkit-resolve-tool-name "elpaish_upgrade" svcs)
                   "arch__arch_elpa_upgrade"))
    (should (equal (mcpkit-resolve-tool-name "elpaish__elpaish_upgrade" svcs)
                   "arch__arch_elpa_upgrade"))))

(ert-deftest arch-mcp-test-elpa-upgrade-delegates ()
  "`arch_elpa_upgrade' defaults to `:all t', forces `:async t', and forwards args."
  (let (seen)
    (cl-letf (((symbol-function 'arch-elpa-ops-upgrade)
               (lambda (&rest args) (setq seen args) (list :status "started"))))
      (arch-mcp-test--call 'arch_elpa_upgrade nil)
      (should (eq (plist-get seen :all) t))
      (should (eq (plist-get seen :async) t))
      (arch-mcp-test--call 'arch_elpa_upgrade
                           '(:packages ["alpha"] :reinstall t :refresh t :async :json-false :pool_size 2))
      (should (equal (plist-get seen :packages) '("alpha")))
      (should-not (plist-get seen :all))
      (should (eq (plist-get seen :async) t))
      (should (eq (plist-get seen :reinstall) t))
      (should (eq (plist-get seen :refresh) t))
      (should (= (plist-get seen :pool-size) 2)))))

(ert-deftest arch-mcp-test-elpa-install-async ()
  "`arch_elpa_install' always dispatches asynchronously without `:sync'."
  (let ((arch-elpa-packages-list '(alpha))
        calls)
    (cl-letf (((symbol-function 'arch-elpa-install-packages)
               (lambda (targets &rest args)
                 (push (cons targets args) calls)
                 nil)))
      (let ((res (arch-mcp-test--call 'arch_elpa_install nil)))
        (should (equal (plist-get res :status) "started"))
        (should (equal (plist-get res :packages) ["alpha"]))
        (should (eq (plist-get (cdar calls) :async) t))
        (should-not (plist-get (cdar calls) :sync)))
      (let ((res (arch-mcp-test--call 'arch_elpa_install
                                      '(:packages ["beta"] :refresh t :async :json-false))))
        (should (equal (plist-get res :status) "started"))
        (should (equal (plist-get res :packages) ["beta"]))
        (should (eq (plist-get (cdar calls) :async) t))
        (should (eq (plist-get (cdar calls) :refresh) t))
        (should-not (plist-get (cdar calls) :sync))))))

(ert-deftest arch-mcp-test-elpa-list-and-package-info ()
  "`arch_elpa_list' and `arch_elpa_package_info' serialize catalog metadata."
  (let* ((tmp (make-temp-file "arch-mcp-elpa-" t))
         (package-user-dir tmp)
         (pkg-dir (expand-file-name "alpha-1.0" tmp))
         (alpha-inst (package-desc-create
                      :name 'alpha :version '(1 0) :archive "elpaish"
                      :summary "Alpha package" :dir pkg-dir
                      :reqs '((beta (0 1)))))
         (alpha-avail (package-desc-create
                       :name 'alpha :version '(2 0) :archive "elpaish"
                       :summary "Alpha package"))
         (beta-inst (package-desc-create
                     :name 'beta :version '(0 1) :archive "gnu"
                     :summary "Beta dep" :dir (expand-file-name "beta-0.1" tmp)))
         (package-alist `((alpha ,alpha-inst) (beta ,beta-inst)))
         (package-archive-contents `((alpha ,alpha-avail) (beta ,beta-inst)))
         (package--initialized t)
         (arch-elpa-packages-list '(alpha))
         (arch-elpa-upgrade-packages-list '(alpha)))
    (unwind-protect
        (progn
          (make-directory pkg-dir t)
          (cl-letf (((symbol-function 'arch-elpa--ensure-initialized) #'ignore)
                    ((symbol-function 'arch-elpa--read-installed-commit)
                     (lambda (sym)
                       (when (eq sym 'alpha)
                         (list :commit "deadbeef" :stream 'snapshot)))))
            (let ((res (arch-mcp-test--call 'arch_elpa_list '(:filter "upgradeable"))))
              (should (= (plist-get res :total) 1))
              (let ((item (aref (plist-get res :packages) 0)))
                (should (equal (plist-get item :name) "alpha"))
                (should (equal (plist-get item :commit) "deadbeef"))
                (should (eq (plist-get item :upgradeable) t))))
            (let ((info (arch-mcp-test--call 'arch_elpa_package_info '(:package "alpha"))))
              (should (equal (plist-get info :package) "alpha"))
              (should (equal (plist-get info :available_version) "2.0"))
              (should (equal (plist-get info :stream) "snapshot"))
              (should (equal (plist-get info :dependencies) ["beta"])))))
      (delete-directory tmp t))))

(ert-deftest arch-mcp-test-elpa-list-and-package-info-cold-cache ()
  "`arch_elpa_list' and `arch_elpa_package_info' refresh a cold cache asynchronously."
  (let* ((package--initialized t)
         (package-archive-contents nil)
         (alpha-inst (package-desc-create
                      :name 'alpha :version '(1 0) :archive "elpaish"
                      :summary "Alpha package"))
         (package-alist `((alpha ,alpha-inst)))
         (refresh-calls 0)
         (saved-cb nil))
    (cl-letf (((symbol-function 'package-refresh-contents)
               (lambda (&rest _) (error "sync package-refresh-contents called")))
              ((symbol-function 'arch-elpa-refresh-archives-async)
               (lambda (cb)
                 (cl-incf refresh-calls)
                 (setq saved-cb cb)
                 nil)))
      (let* ((svc (mcpkit-get-service 'arch))
             (list-tool (map-elt (mcpkit-service-tools svc) "arch_elpa_list"))
             (info-tool (map-elt (mcpkit-service-tools svc) "arch_elpa_package_info"))
             list-res info-err)
        (funcall (mcpkit-tool-handler list-tool)
                 '(:filter "installed")
                 (lambda (err res) (should-not err) (setq list-res res)))
        (should (= refresh-calls 1))
        (should saved-cb)
        (should-not list-res)
        (setq package-archive-contents `((alpha ,alpha-inst)))
        (funcall saved-cb nil)
        (should (= (plist-get list-res :total) 1))
        ;; Error path fails cleanly without sync fallback.
        (setq package-archive-contents nil
              saved-cb nil)
        (funcall (mcpkit-tool-handler info-tool)
                 '(:package "alpha")
                 (lambda (err _res) (setq info-err err)))
        (should (= refresh-calls 2))
        (should-not info-err)
        (funcall saved-cb "network down")
        (should (equal info-err "network down"))))))

(ert-deftest arch-mcp-test-elpa-clean-stale-dry-run-and-delete ()
  "`arch_elpa_clean_stale' reports stale dirs on dry-run and deletes when false."
  (let* ((tmp (make-temp-file "arch-mcp-stale-" t))
         (package-user-dir tmp)
         (package-quickstart-file (expand-file-name "package-quickstart.el" tmp))
         (package-quickstart nil)
         (old-dir (expand-file-name "demo-20260101.100" tmp))
         (new-dir (expand-file-name "demo-20260201.100" tmp))
         (qs-calls 0))
    (unwind-protect
        (progn
          (make-directory old-dir t)
          (make-directory new-dir t)
          (let ((dry (arch-mcp-test--call 'arch_elpa_clean_stale nil)))
            (should (eq (plist-get dry :dry_run) t))
            (should (= (plist-get dry :stale_count) 1))
            (should (file-directory-p old-dir)))
          (cl-letf (((symbol-function 'arch-elpa-schedule-quickstart-refresh)
                     (lambda (&rest _) (cl-incf qs-calls))))
            (let ((clean (arch-mcp-test--call 'arch_elpa_clean_stale '(:dry_run :json-false))))
              (should (eq (plist-get clean :dry_run) :json-false))
              (should (= (plist-get clean :deleted_count) 1))
              (should (= qs-calls 1))
              (should-not (file-directory-p old-dir))
              (should (file-directory-p new-dir)))))
      (delete-directory tmp t))))

(ert-deftest arch-mcp-test-elpa-refresh-quickstart-async ()
  "`arch_elpa_refresh_quickstart' delegates to `arch-elpa-refresh-package-quickstart-async'."
  (let ((package-quickstart-file "/tmp/test-quickstart.el")
        seen-force)
    (cl-letf (((symbol-function 'arch-elpa-refresh-package-quickstart-async)
               (lambda (force cb)
                 (setq seen-force force)
                 (run-at-time 0 nil cb nil t)
                 nil)))
      (let ((res (arch-mcp-test--call 'arch_elpa_refresh_quickstart '(:force t))))
        (should (eq seen-force t))
        (should (equal (plist-get res :status) "ok"))
        (should (eq (plist-get res :refreshed) t))
        (should (equal (plist-get res :quickstart_file) "/tmp/test-quickstart.el"))))
    (cl-letf (((symbol-function 'arch-elpa-refresh-package-quickstart-async)
               (lambda (_force cb)
                 (funcall cb "boom" nil)
                 nil)))
      (should-error (arch-mcp-test--call 'arch_elpa_refresh_quickstart nil)
                    :type 'error))))

(ert-deftest arch-mcp-test-os-list-and-package-info ()
  "`arch_list_packages' and `arch_package_info' query mocked backends."
  (let* ((arch--backends (make-hash-table :test #'equal))
         (arch-default-backend "mock")
         (pkg-a (arch-pkg--make :name "ripgrep" :version "14.1.0" :repo "extra"
                                :description "fast grep" :installed-p t))
         (pkg-b (arch-pkg--make :name "custom-bin" :version "0.1" :repo "aur"
                                :description "local" :installed-p t :aur-p t :upgradeable-p t)))
    (arch-register-backend
     (arch-backend--make
      :name "mock"
      :list-fn (lambda () (list pkg-a pkg-b))
      :info-fn (lambda (name)
                 (when (equal name "ripgrep")
                   '(name "ripgrep" version "14.1.0" depends ("pcre2"))))))
    (let ((foreign (arch-mcp-test--call 'arch_list_packages '(:filter "foreign"))))
      (should (equal (plist-get foreign :backend) "mock"))
      (should (= (plist-get foreign :total) 1))
      (should (equal (plist-get (aref (plist-get foreign :packages) 0) :name) "custom-bin")))
    (let ((info (arch-mcp-test--call 'arch_package_info '(:package "ripgrep"))))
      (should (equal (plist-get info :package) "ripgrep"))
      (should (equal (plist-get (plist-get info :info) :version) "14.1.0"))
      (should (equal (plist-get (plist-get info :info) :depends) ["pcre2"])))))

(ert-deftest arch-mcp-test-os-pacman-and-apt-use-run-async ()
  "`arch_list_packages' and `arch_package_info' use `arch--run-async' for real backends."
  (require 'arch-debian)
  (let (commands)
    (cl-letf (((symbol-function 'arch--run-sync)
               (lambda (&rest _) (error "sync arch--run-sync called")))
              ((symbol-function 'arch--run-async)
               (lambda (args cb &optional _dir)
                 (push args commands)
                 (run-at-time
                  0 nil
                  (lambda ()
                    (pcase args
                      ('("pacman" "--query")
                       (funcall cb 0 "ripgrep 14.1.0-1\nmy-aur 0.1-1\n"))
                      ('("pacman" "--query" "--foreign")
                       (funcall cb 0 "my-aur 0.1-1\n"))
                      ('("pacman" "--query" "--upgrades")
                       (funcall cb 0 "ripgrep 14.1.0-1 -> 14.2.0-1\n"))
                      ('("pacman" "--query" "--info" "ripgrep")
                       (funcall cb 1 ""))
                      ('("pacman" "--sync" "--info" "ripgrep")
                       (funcall cb 0 "Name : ripgrep\nVersion : 14.2.0-1\n"))
                      ('("dpkg-query" "--show"
                         "--showformat=${db:Status-Status}\t${binary:Package}\t${Version}\t${binary:Summary}\t${Depends}, ${Pre-Depends}\n")
                       (funcall cb 0 "installed\tfoo:amd64\t1.0\tFoo pkg\t\n"))
                      ('("apt-get" "--simulate" "dist-upgrade")
                       (funcall cb 0 "Inst foo [1.0] (2.0 Debian)\n"))
                      ('("dpkg" "--print-architecture")
                       (funcall cb 0 "amd64\n"))
                      ('("apt-cache" "--no-all-versions" "show" "--" "foo")
                       (funcall cb 0 "Package: foo\nVersion: 2.0\n"))
                      (_ (funcall cb 1 "")))))
                 nil)))
      (let ((upd (arch-mcp-test--call 'arch_list_packages '(:backend "pacman" :filter "updates"))))
        (should (equal (plist-get upd :backend) "pacman"))
        (should (= (plist-get upd :total) 1))
        (should (equal (plist-get (aref (plist-get upd :packages) 0) :name) "ripgrep")))
      (let ((pinfo (arch-mcp-test--call 'arch_package_info '(:backend "pacman" :package "ripgrep"))))
        (should (equal (plist-get pinfo :package) "ripgrep"))
        (should (equal (plist-get (plist-get pinfo :info) :version) "14.2.0-1")))
      (let ((apt-upd (arch-mcp-test--call 'arch_list_packages '(:backend "apt" :filter "updates"))))
        (should (equal (plist-get apt-upd :backend) "apt"))
        (should (= (plist-get apt-upd :total) 1))
        (should (equal (plist-get (aref (plist-get apt-upd :packages) 0) :name) "foo:amd64")))
      (let ((ainfo (arch-mcp-test--call 'arch_package_info '(:backend "apt" :package "foo"))))
        (should (equal (plist-get ainfo :backend) "apt"))
        (should (equal (plist-get (plist-get ainfo :info) :version) "2.0")))
      (should commands))))

(provide 'test-arch-mcp)
;;; test-arch-mcp.el ends here
