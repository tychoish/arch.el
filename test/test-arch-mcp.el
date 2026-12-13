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

(defun arch-mcp-test--call (tool &optional args)
  "Invoke MCP TOOL on service `arch' with ARGS and return the result."
  (let* ((svc (mcpkit-get-service 'arch))
         (entry (map-elt (mcpkit-service-tools svc) (symbol-name tool)))
         result)
    (should entry)
    (funcall (mcpkit-tool-handler entry)
             args
             (lambda (err res)
               (if err (error "%s" err) (setq result res))))
    result))

(ert-deftest arch-mcp-test-tools-registered-and-alias-resolves ()
  "All arch MCP tools are registered and `elpaish_upgrade' redirects cleanly."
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
    (should (equal (cdr (assoc "elpaish_upgrade" mcpkit-tool-aliases))
                   "arch__arch_elpa_upgrade"))
    (should (equal (mcpkit-resolve-tool-name "elpaish_upgrade" svcs)
                   "arch__arch_elpa_upgrade"))
    (should (equal (mcpkit-resolve-tool-name "elpaish__elpaish_upgrade" svcs)
                   "arch__arch_elpa_upgrade"))))

(ert-deftest arch-mcp-test-elpa-upgrade-delegates ()
  "`arch_elpa_upgrade' defaults to `:all t' and forwards arguments."
  (let (seen)
    (cl-letf (((symbol-function 'arch-elpa-ops-upgrade)
               (lambda (&rest args) (setq seen args) (list :status "ok"))))
      (arch-mcp-test--call 'arch_elpa_upgrade nil)
      (should (eq (plist-get seen :all) t))
      (arch-mcp-test--call 'arch_elpa_upgrade
                           '(:packages ["alpha"] :reinstall t :refresh t :pool_size 2))
      (should (equal (plist-get seen :packages) '("alpha")))
      (should-not (plist-get seen :all))
      (should (eq (plist-get seen :reinstall) t))
      (should (eq (plist-get seen :refresh) t))
      (should (= (plist-get seen :pool-size) 2)))))

(ert-deftest arch-mcp-test-elpa-install-sync-and-async ()
  "`arch_elpa_install' supports synchronous results and async dispatch."
  (let ((arch-elpa-packages-list '(alpha))
        calls)
    (cl-letf (((symbol-function 'arch-elpa-install-packages)
               (lambda (targets &rest args)
                 (push (cons targets args) calls)
                 (when (plist-get args :sync)
                   (list (list :package 'alpha :status :installed :to "1.0"))))))
      (let ((res (arch-mcp-test--call 'arch_elpa_install nil)))
        (should (equal (plist-get res :status) "ok"))
        (should (equal (plist-get (aref (plist-get res :packages) 0) :package) "alpha"))
        (should (equal (plist-get (aref (plist-get res :packages) 0) :status) "installed")))
      (let ((res (arch-mcp-test--call 'arch_elpa_install
                                      '(:packages ["beta"] :refresh t :async t))))
        (should (equal (plist-get res :status) "started"))
        (should (equal (plist-get res :packages) ["beta"]))))))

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

(ert-deftest arch-mcp-test-elpa-clean-stale-dry-run-and-delete ()
  "`arch_elpa_clean_stale' reports stale dirs on dry-run and deletes when false."
  (let* ((tmp (make-temp-file "arch-mcp-stale-" t))
         (package-user-dir tmp)
         (package-quickstart-file (expand-file-name "package-quickstart.el" tmp))
         (package-quickstart nil)
         (old-dir (expand-file-name "demo-20260101.100" tmp))
         (new-dir (expand-file-name "demo-20260201.100" tmp)))
    (unwind-protect
        (progn
          (make-directory old-dir t)
          (make-directory new-dir t)
          (let ((dry (arch-mcp-test--call 'arch_elpa_clean_stale nil)))
            (should (eq (plist-get dry :dry_run) t))
            (should (= (plist-get dry :stale_count) 1))
            (should (file-directory-p old-dir)))
          (cl-letf (((symbol-function 'arch-elpa-schedule-quickstart-refresh) #'ignore))
            (let ((clean (arch-mcp-test--call 'arch_elpa_clean_stale '(:dry_run :json-false))))
              (should (eq (plist-get clean :dry_run) :json-false))
              (should (= (plist-get clean :deleted_count) 1))
              (should-not (file-directory-p old-dir))
              (should (file-directory-p new-dir)))))
      (delete-directory tmp t))))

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

(provide 'test-arch-mcp)
;;; test-arch-mcp.el ends here
