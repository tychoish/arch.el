;;; test-arch-links.el --- ERT tests for arch-links -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'arch-links)

(ert-deftest arch-links-test/expand-and-check-states ()
  "Verify link state classification: ok, missing, missing-target, wrong-target, broken, conflict."
  (let* ((dir (make-temp-file "arch-links-test-" t))
         (target-ok (expand-file-name "target-ok" dir))
         (target-other (expand-file-name "target-other" dir))
         (target-missing (expand-file-name "target-missing" dir))
         (link-ok (expand-file-name "link-ok" dir))
         (link-miss (expand-file-name "link-miss" dir))
         (link-wrong (expand-file-name "link-wrong" dir))
         (link-broken (expand-file-name "link-broken" dir))
         (file-conflict (expand-file-name "conflict" dir)))
    (unwind-protect
        (progn
          (write-region "ok" nil target-ok)
          (write-region "other" nil target-other)
          (write-region "file" nil file-conflict)
          (make-symbolic-link target-ok link-ok)
          (make-symbolic-link target-other link-wrong)
          (make-symbolic-link target-missing link-broken)
          (should (eq 'ok (plist-get (arch-links-check-link
                                      (cons link-ok target-ok))
                                     :status)))
          (should (eq 'missing (plist-get (arch-links-check-link
                                           (cons link-miss target-ok))
                                          :status)))
          (should (eq 'missing-target (plist-get (arch-links-check-link
                                                  (cons link-miss target-missing))
                                                 :status)))
          (should (eq 'wrong-target (plist-get (arch-links-check-link
                                                (cons link-wrong target-ok))
                                               :status)))
          (should (eq 'broken (plist-get (arch-links-check-link
                                          (cons link-broken target-ok))
                                         :status)))
          (should (eq 'conflict (plist-get (arch-links-check-link
                                            (cons file-conflict target-ok))
                                           :status)))
          (should (string-match-p
                   "myhost"
                   (arch-links-expand-path "/etc/{{hostname}}/conf" "myhost"))))
      (delete-directory dir t))))

(ert-deftest arch-links-test/discover-create-and-plan ()
  "Verify untracked discovery with ignores, missing creation, and HITL plan generation."
  (let* ((dir (make-temp-file "arch-links-scope-" t))
         (ignore-dir (expand-file-name "ignored" dir))
         (target (expand-file-name "tgt" dir))
         (managed-missing (expand-file-name "managed" dir))
         (untracked (expand-file-name "stray" dir))
         (ignored-link (expand-file-name "skip" ignore-dir)))
    (unwind-protect
        (progn
          (make-directory ignore-dir t)
          (write-region "data" nil target)
          (make-symbolic-link target untracked)
          (make-symbolic-link target ignored-link)
          (let ((scope (arch-link-scope-create
                        :name 'test-scope
                        :system "testhost"
                        :prefix dir
                        :links (list (arch-link-def-create
                                      :name "managed"
                                      :path managed-missing
                                      :target target))
                        :ignore-paths (list ignore-dir))))
            (let ((untracked-list (arch-links-find-untracked scope "testhost")))
              (should (= 1 (length untracked-list)))
              (should (equal (plist-get (car untracked-list) :path) untracked))
              (should (eq 'untracked (plist-get (car untracked-list) :status))))
            (let ((plan (arch-links-plan scope "testhost")))
              (should (eq 'arch-links (hitl-plan-domain plan)))
              (should (= 1 (length (hitl-plan-steps plan)))))
            (let ((created (arch-links-create-missing scope "testhost")))
              (should (equal created (list (cons managed-missing 'created))))
              (should (equal (file-symlink-p managed-missing) target))
              (should (eq 'ok (plist-get (arch-links-check-link
                                          (cons managed-missing target))
                                         :status))))))
      (delete-directory dir t))))

(provide 'test-arch-links)
;;; test-arch-links.el ends here
