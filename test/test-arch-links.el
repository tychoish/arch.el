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

(ert-deftest arch-links-test/model-config-and-validation ()
  "Verify common/host config loading, expansion, and validation issues."
  (let* ((dir (make-temp-file "arch-links-model-" t))
         (cfg-file (expand-file-name "links.eld" dir))
         (existing (expand-file-name "exists" dir))
         (missing (expand-file-name "nope" dir)))
    (unwind-protect
        (progn
          (write-region "ok" nil existing)
          (with-temp-file cfg-file
            (prin1
             `(:common ((:name "shared"
                         :path ,(expand-file-name "{{hostname}}.conf" dir)
                         :target ,existing)
                        (:name "dup-a"
                         :path ,(expand-file-name "dup" dir)
                         :target ,existing)
                        (:name "rel"
                         :path ,(expand-file-name "sub/link" dir)
                         :target "rel-target")
                        (:name "priv"
                         :path "/usr/local/bin/example-tool"
                         :target ,existing))
               :hosts (("alpha"
                        . ((:name "dup-b"
                            :path ,(expand-file-name "dup" dir)
                            :target ,missing)
                           (:name "alpha-only"
                            :path ,(expand-file-name "only-alpha" dir)
                            :target ,existing)))
                       ("beta"
                        . ((:name "beta-only"
                            :path ,(expand-file-name "only-beta" dir)
                            :target ,existing))))
               :discovery (:search (,dir) :skip-missing-targets t))
             (current-buffer)))
          (let* ((cfg (arch-links-load-config cfg-file))
                 (alpha-scope (arch-links-effective-scope "alpha" cfg))
                 (beta-scope (arch-links-effective-scope "beta" cfg))
                 (alpha-issues (arch-links-validate cfg "alpha" t))
                 (beta-issues (arch-links-validate cfg "beta" t)))
            (should (arch-link-scope-skip-missing-targets alpha-scope))
            (should (= 6 (length (arch-link-scope-links alpha-scope))))
            (should (= 5 (length (arch-link-scope-links beta-scope))))
            ;; Duplicate conflict detected on alpha, not beta
            (let ((dup (seq-find (lambda (i) (eq (plist-get i :kind) 'duplicate-destination))
                                 alpha-issues)))
              (should dup)
              (should (plist-get dup :conflict))
              (should (= 2 (length (plist-get dup :entries)))))
            (should-not (seq-find (lambda (i) (eq (plist-get i :kind) 'duplicate-destination))
                                  beta-issues))
            ;; Relative target detected and expanded against link directory
            (should (seq-find (lambda (i) (eq (plist-get i :kind) 'relative-target))
                              alpha-issues))
            (let ((rel-norm (arch-links--normalize-def
                             (list :path (expand-file-name "sub/link" dir)
                                   :target "rel-target")
                             "alpha")))
              (should (equal (arch-link-def-target rel-norm)
                             (expand-file-name "sub/rel-target" dir))))
            ;; Missing target and privileged destination without :sudo
            (should (seq-find (lambda (i) (eq (plist-get i :kind) 'missing-target))
                              alpha-issues))
            (should (seq-find (lambda (i) (eq (plist-get i :kind) 'privileged-destination))
                              alpha-issues))
            ;; Hostname substitution expanded
            (let ((shared (arch-links--normalize-def
                           (car (plist-get cfg :common)) "alpha")))
              (should (equal (arch-link-def-path shared)
                             (expand-file-name "alpha.conf" dir))))
            ;; Invalid def reported without aborting validation
            (let ((bad-issues (arch-links-validate '((:path "" :target "/x") bad-entry)
                                                   "alpha")))
              (should (= 2 (length bad-issues)))
              (should (seq-every-p (lambda (i) (eq (plist-get i :kind) 'invalid-def))
                                   bad-issues)))))
      (delete-directory dir t))))

(ert-deftest arch-links-test/validate-system-filtered-duplicates ()
  "Entries targeting different hosts do not conflict on the same destination."
  (let ((entries (list (arch-link-def-create
                        :name "a" :path "/tmp/shared" :target "/tmp/ta" :system "host-a")
                       (arch-link-def-create
                        :name "b" :path "/tmp/shared" :target "/tmp/tb" :system "host-b"))))
    (should-not (arch-links-validate entries "host-a"))
    (should-not (arch-links-validate entries "host-b"))))

(ert-deftest arch-links-test/prefix-match-respects-system ()
  "Prefix matching passes SYSTEM through hostname expansion."
  (should (arch-links--prefix-match-p
           "/tmp/otherhost/cache/item"
           '("/tmp/{{hostname}}/cache/")
           "otherhost"))
  (should-not (arch-links--prefix-match-p
               "/tmp/otherhost/cache/item"
               '("/tmp/{{hostname}}/cache/")
               "thishost")))

(provide 'test-arch-links)
;;; test-arch-links.el ends here
