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


(ert-deftest arch-links-test/stale-replacement-preconditions ()
  (let* ((dir (make-temp-file "arch-links-test-" t))
         (path (expand-file-name "link" dir))
         (old (expand-file-name "old" dir))
         (new (expand-file-name "new" dir))
         (info (list :path path :target new :actual old :status 'wrong-target)))
    (unwind-protect
        (progn
          (write-region "new" nil new)
          (write-region "regular" nil path)
          (should-error (arch-links--apply-link info t) :type 'user-error)
          (with-temp-buffer
            (insert-file-contents path)
            (should (equal (buffer-string) "regular")))
          (delete-file path)
          (should-error (arch-links--apply-link info t) :type 'user-error)
          (make-symbolic-link new path)
          (should (eq 'skipped (arch-links--apply-link info t)))
          (delete-file path)
          ;; A dangling old link still names the reviewed destination.
          (make-symbolic-link old path)
          (should (eq 'updated (arch-links--apply-link info t)))
          (should (equal new (file-symlink-p path))))
      (delete-directory dir t))))


(ert-deftest arch-links-test/ignore-prefix-compares-expanded-strings ()
  (cl-letf (((symbol-function 'system-name) (lambda () "fixture-host")))
    (should (arch-links--prefix-match-p "/tmp/fixture-host/cache2/entry"
                                       '("/tmp/{{hostname}}/cache")))
    (should-not (arch-links--prefix-match-p "/tmp/fixture-host/cache2/entry"
                                           '("/tmp/{{hostname}}/cache/")))
    (should (arch-links--prefix-match-p "/tmp/fixture-host/cache/entry"
                                       '("/tmp/{{hostname}}/cache/")))))

(ert-deftest arch-links-test/saved-plan-refuses-regular-file ()
  (let* ((dir (make-temp-file "arch-links-plan-" t))
         (hitl-plan-directory dir)
         (hitl-plan--store (make-hash-table :test #'equal))
         (path (expand-file-name "link" dir))
         (old (expand-file-name "old" dir))
         (new (expand-file-name "new" dir))
         (scope (arch-link-scope-create
                 :name 'saved-plan
                 :links (list (arch-link-def-create :path path :target new :update t)))))
    (unwind-protect
        (progn
          (write-region "old" nil old)
          (write-region "new" nil new)
          (make-symbolic-link old path)
          (let ((plan (arch-links-plan scope)))
            (delete-file path)
            (write-region "replacement" nil path)
            (hitl-plan-execute plan)
            (should (eq 'failed (hitl-plan-step-status (car (hitl-plan-steps plan)))))
            (should-not (file-symlink-p path))
            (with-temp-buffer
              (insert-file-contents path)
              (should (equal "replacement" (buffer-string))))))
      (delete-directory dir t))))

(provide 'test-arch-links)
;;; test-arch-links.el ends here
