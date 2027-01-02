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

(ert-deftest arch-links-test/relative-discovery-and-skip-flags ()
  "Verify relative symlink resolution, target ignores, and skip flags."
  (let* ((dir (make-temp-file "arch-links-inspect-" t))
         (sub (expand-file-name "sub" dir))
         (ignored-target-dir (expand-file-name "ignored-tgt" dir))
         (target (expand-file-name "real" sub))
         (ignored-target (expand-file-name "skip-me" ignored-target-dir))
         (rel-ok (expand-file-name "rel-ok" sub))
         (rel-broken (expand-file-name "rel-broken" sub))
         (skip-tgt-link (expand-file-name "to-ignored" dir)))
    (unwind-protect
        (progn
          (make-directory sub t)
          (make-directory ignored-target-dir t)
          (write-region "real" nil target)
          (write-region "skip" nil ignored-target)
          (make-symbolic-link "real" rel-ok)
          (make-symbolic-link "missing-rel" rel-broken)
          (make-symbolic-link ignored-target skip-tgt-link)
          ;; Default discovery finds both relative links, skips ignored target.
          (let* ((scope (arch-link-scope-create
                         :name 'rel-scope
                         :prefix dir
                         :ignore-targets (list ignored-target-dir)))
                 (all (arch-links-find-untracked scope "testhost"))
                 (ok-rec (seq-find (lambda (i) (equal (plist-get i :path) rel-ok)) all))
                 (brk-rec (seq-find (lambda (i) (equal (plist-get i :path) rel-broken)) all)))
            (should (= 2 (length all)))
            (should ok-rec)
            (should (eq 'untracked (plist-get ok-rec :status)))
            (should (equal (plist-get ok-rec :actual) target))
            (should (equal (plist-get ok-rec :raw-target) "real"))
            (should (plist-get ok-rec :relative-p))
            (should brk-rec)
            (should (eq 'untracked-broken (plist-get brk-rec :status)))
            (should (equal (plist-get brk-rec :actual)
                           (expand-file-name "missing-rel" sub))))
          ;; skip-missing-targets omits dangling link.
          (let* ((scope (arch-link-scope-create
                         :name 'skip-miss
                         :prefix dir
                         :ignore-targets (list ignored-target-dir)
                         :skip-missing-targets t))
                 (found (arch-links-find-untracked scope "testhost")))
            (should (= 1 (length found)))
            (should (equal (plist-get (car found) :path) rel-ok)))
          ;; skip-resolved-targets omits resolved link.
          (let* ((scope (arch-link-scope-create
                         :name 'skip-ok
                         :prefix dir
                         :ignore-targets (list ignored-target-dir)
                         :skip-resolved-targets t))
                 (found (arch-links-find-untracked scope "testhost")))
            (should (= 1 (length found)))
            (should (equal (plist-get (car found) :path) rel-broken))))
      (delete-directory dir t))))

(ert-deftest arch-links-test/inspect-and-format-diff ()
  "Verify structured drift inspection, plist host filtering, and diff text."
  (let* ((dir (make-temp-file "arch-links-diff-" t))
         (target (expand-file-name "tgt" dir))
         (other (expand-file-name "other" dir))
         (missing-link (expand-file-name "miss" dir))
         (wrong-link (expand-file-name "wrong" dir))
         (other-host-link (expand-file-name "other-host" dir)))
    (unwind-protect
        (progn
          (write-region "t" nil target)
          (write-region "o" nil other)
          (make-symbolic-link other wrong-link)
          (let* ((scope (arch-link-scope-create
                         :name 'diff-scope
                         :prefix dir
                         :links (list (list :name "m1" :path missing-link :target target)
                                      (list :name "m2" :path missing-link :target target)
                                      (list :name "w" :path wrong-link :target target)
                                      (list :name "h" :path other-host-link
                                            :target target :system "elsewhere"))))
                 (insp (arch-links-inspect scope "local"))
                 (diff (arch-links-format-diff insp)))
            (should (= 3 (plist-get (plist-get insp :summary) :managed)))
            (should (= 1 (plist-get (plist-get insp :summary) :duplicates)))
            (should (string-match-p "Validation issues:" diff))
            (should (string-match-p "duplicate-destination" diff))
            (should (string-match-p (regexp-quote missing-link) diff))
            (should (string-match-p "expected" diff))
            (should-not (string-match-p (regexp-quote other-host-link) diff))))
      (delete-directory dir t))))

(ert-deftest arch-links-test/apply-selected-outcomes-and-idempotence ()
  "Verify selected application, per-entry errors, idempotence, and duplicate guard."
  (let* ((dir (make-temp-file "arch-links-apply-" t))
         (target (expand-file-name "tgt" dir))
         (keep-missing (expand-file-name "skip-me" dir))
         (create-me (expand-file-name "create-me" dir))
         (raced (expand-file-name "raced" dir)))
    (unwind-protect
        (progn
          (write-region "data" nil target)
          (let* ((scope (arch-link-scope-create
                         :name 'apply-scope
                         :links (list (list :name "a" :path create-me :target target)
                                      (list :name "b" :path keep-missing :target target)
                                      (list :name "c" :path raced :target target))))
                 (outcomes (arch-links-apply-selected scope (list create-me) "local")))
            (should (= 1 (length outcomes)))
            (should (eq 'created (plist-get (car outcomes) :outcome)))
            (should-not (file-symlink-p keep-missing))
            ;; Rerunning on already-created link is idempotent (skipped).
            (let ((rerun (arch-links-apply-selected scope (list create-me) "local")))
              (should (eq 'skipped (plist-get (car rerun) :outcome)))))
          ;; Per-entry failure does not abort sibling outcomes.
          (write-region "occupied" nil raced)
          (let* ((ok-link (expand-file-name "ok-after-err" dir))
                 (sudo-fail (expand-file-name "sudo-fail" dir))
                 (scope (arch-link-scope-create
                         :name 'err-scope
                         :links (list (list :name "bad" :path raced :target target :update t)
                                      (list :name "fail" :path sudo-fail :target target :sudo t)
                                      (list :name "good" :path ok-link :target target)))))
            (cl-letf (((symbol-function 'call-process)
                       (lambda (&rest _args) 1)))
              (let ((outcomes (arch-links-apply-selected
                               scope (list raced sudo-fail ok-link) "local" t)))
                (should (= 3 (length outcomes)))
                (should (eq 'skipped (plist-get (nth 0 outcomes) :outcome)))
                (should (eq 'error (plist-get (nth 1 outcomes) :outcome)))
                (should (string-match-p "sudo" (plist-get (nth 1 outcomes) :error)))
                (should (eq 'created (plist-get (nth 2 outcomes) :outcome))))))
          ;; Duplicate destinations refuse to run.
          (let ((dup-scope (arch-link-scope-create
                            :name 'dup
                            :links (list (list :path create-me :target target)
                                         (list :path create-me :target target)))))
            (should-error (arch-links-apply-selected dup-scope (list create-me) "local")
                          :type 'user-error)
            (should-error (arch-links-plan dup-scope "local")
                          :type 'user-error)))
      (delete-directory dir t))))

(ert-deftest arch-links-test/sudo-plan-escalation-paths ()
  "Verify privileged HITL steps suspend, handle refusal, approve, recheck, and fail."
  (let* ((dir (make-temp-file "arch-links-sudo-" t))
         (hitl-plan-directory dir)
         (hitl-plan--store (make-hash-table :test #'equal))
         (target (expand-file-name "tgt" dir))
         (dest (expand-file-name "priv/sub/link" dir))
         (calls nil))
    (unwind-protect
        (progn
          (write-region "data" nil target)
          (let ((scope (arch-link-scope-create
                        :name 'sudo-scope
                        :links (list (list :name "priv" :path dest :target target :sudo t)))))
            ;; 1. Declining escalation skips without invoking sudo.
            (cl-letf (((symbol-function 'call-process)
                       (lambda (&rest args) (push args calls) 0)))
              (let ((plan (arch-links-plan scope "local")))
                (hitl-plan-execute plan)
                (let ((step (car (hitl-plan-steps plan))))
                  (should (eq 'waiting (hitl-plan-step-status step)))
                  (should (eq 'sudo-escalation
                              (plist-get (hitl-plan-step-request step) :kind)))
                  (hitl-plan-resolve-step plan (hitl-plan-step-id step) nil "tester")
                  (hitl-plan-execute plan)
                  (should (eq 'skipped (hitl-plan-step-status step)))
                  (should (null calls)))))
            ;; 2. Approving escalation calls sudo mkdir -p then sudo ln -sT.
            (setq calls nil)
            (cl-letf (((symbol-function 'call-process)
                       (lambda (&rest args) (push args calls) 0)))
              (let ((plan (arch-links-plan scope "local")))
                (hitl-plan-execute plan)
                (let ((step (car (hitl-plan-steps plan))))
                  (hitl-plan-resolve-step plan (hitl-plan-step-id step) t "tester")
                  (hitl-plan-execute plan)
                  (should (eq 'done (hitl-plan-step-status step)))
                  (should (= 2 (length calls)))
                  (should (equal (nth 4 (cadr calls)) "mkdir"))
                  (should (equal (nth 4 (car calls)) "ln")))))
            ;; 3. Non-zero sudo exit fails step clearly.
            (cl-letf (((symbol-function 'call-process)
                       (lambda (&rest _args) 1)))
              (let ((plan (arch-links-plan scope "local")))
                (hitl-plan-execute plan)
                (let ((step (car (hitl-plan-steps plan))))
                  (hitl-plan-resolve-step plan (hitl-plan-step-id step) t "tester")
                  (hitl-plan-execute plan)
                  (should (eq 'failed (hitl-plan-step-status step)))
                  (should (string-match-p "sudo" (hitl-plan-step-message step))))))
            ;; 4. Race during escalation wait refuses overwrite without calling sudo.
            (setq calls nil)
            (cl-letf (((symbol-function 'call-process)
                       (lambda (&rest args) (push args calls) 0)))
              (let ((plan (arch-links-plan scope "local")))
                (hitl-plan-execute plan)
                (make-directory (file-name-directory dest) t)
                (write-region "raced-file" nil dest)
                (let ((step (car (hitl-plan-steps plan))))
                  (hitl-plan-resolve-step plan (hitl-plan-step-id step) t "tester")
                  (hitl-plan-execute plan)
                  (should (eq 'failed (hitl-plan-step-status step)))
                  (should (null calls)))))))
      (delete-directory dir t))))

(ert-deftest arch-links-test/discovery-plan-is-read-only ()
  "Verify discovery HITL plan inspects without mutating filesystem."
  (let* ((dir (make-temp-file "arch-links-disco-plan-" t))
         (hitl-plan-directory dir)
         (hitl-plan--store (make-hash-table :test #'equal))
         (target (expand-file-name "tgt" dir))
         (missing (expand-file-name "missing" dir)))
    (unwind-protect
        (progn
          (write-region "x" nil target)
          (let* ((scope (arch-link-scope-create
                         :name 'disco-scope
                         :prefix dir
                         :links (list (list :name "m" :path missing :target target))))
                 (plan (arch-links-discovery-plan scope "local")))
            (hitl-plan-execute plan)
            (should (eq 'done (hitl-plan-step-status (car (hitl-plan-steps plan)))))
            (should-not (file-symlink-p missing))
            (should-not (file-exists-p missing))))
      (delete-directory dir t))))

(ert-deftest arch-links-test/import-sardis-yaml-and-write-config ()
  "Verify Sardis import separates duplicates/privileged/relative and adds authinfo."
  (let* ((dir (make-temp-file "arch-links-import-" t))
         (yaml-file (expand-file-name "sardis.yaml" dir))
         (out-file (expand-file-name "links.eld" dir)))
    (unwind-protect
        (progn
          (with-temp-file yaml-file
            (insert
             "system:\n"
             "  links:\n"
             "    discovery:\n"
             "      search: ['~/']\n"
             "      skip_missing_targets: true\n"
             "      ignore_path_prefixes:\n"
             "        - '~/.cache/'\n"
             "    managed:\n"
             "      - name: conf-emacs-dir\n"
             "    links:\n"
             "      - name: gitconfig\n"
             "        path: ~/.gitconfig\n"
             "        target: ~/garen/configs/gitconfig\n"
             "      - name: host-cfg\n"
             "        path: ~/.alacritty.local.toml\n"
             "        target: ~/garen/configs/alacritty.{{hostname}}.toml\n"
             "      - name: dup1\n"
             "        path: ~/.stumpwmrc\n"
             "        target: ~/garen/stumpwm/init.lisp\n"
             "      - name: dup2\n"
             "        path: ~/.stumpwmrc\n"
             "        target: ~/garen/stumpwm/init.lisp\n"
             "      - name: priv-sudo\n"
             "        path: /usr/local/bin/hugo\n"
             "        target: ~/src/hugo/hugo\n"
             "        sudo: true\n"
             "      - name: priv-implicit\n"
             "        path: /usr/local/bin/sardis\n"
             "        target: ~/src/sardis/build/sardis\n"
             "      - name: rel\n"
             "        path: /tmp/sardis/sardis\n"
             "        target: build/sardis\n"))
          (let ((report (arch-links-import-sardis-yaml yaml-file "testhost" t)))
            ;; Common includes gitconfig, host-cfg, and authinfo only.
            (should (= 3 (length (plist-get report :common))))
            (should (seq-some (lambda (e) (equal (plist-get e :path) "~/.authinfo"))
                              (plist-get report :common)))
            ;; Duplicates withheld and reported.
            (should (= 1 (length (plist-get report :duplicates))))
            (should (equal (plist-get (car (plist-get report :duplicates)) :path)
                           (expand-file-name "~/.stumpwmrc")))
            (should-not (plist-get (car (plist-get report :duplicates)) :conflict))
            ;; Privileged (explicit and implicit) withheld into privileged-review.
            (should (= 2 (length (plist-get report :privileged-review))))
            ;; Relative target withheld.
            (should (= 1 (length (plist-get report :relative-targets))))
            ;; Hostname templates tracked.
            (should (= 1 (length (plist-get report :hostname-templates))))
            ;; Unused managed trees preserved.
            (should (plist-get report :managed-trees))
            ;; Discovery skip flag preserved.
            (should (plist-get (plist-get report :discovery) :skip-missing-targets))
            ;; Written .eld reloads cleanly and keeps privileged links inactive.
            (arch-links-write-config report out-file)
            (let* ((loaded (arch-links-load-config out-file))
                   (scope (arch-links-effective-scope "testhost" loaded)))
              (should (= 3 (length (arch-link-scope-links scope))))
              (should-not (arch-links-validate loaded "testhost")))))
      (delete-directory dir t))))

(ert-deftest arch-links-test/status-mode-renders-buffer ()
  "Verify `arch-links-status' renders read-only status buffer."
  (let* ((dir (make-temp-file "arch-links-ui-" t))
         (target (expand-file-name "tgt" dir))
         (missing (expand-file-name "miss" dir)))
    (unwind-protect
        (progn
          (write-region "x" nil target)
          (let ((scope (arch-link-scope-create
                        :name 'ui-scope
                        :prefix dir
                        :links (list (list :name "m" :path missing :target target)))))
            (cl-letf (((symbol-function 'pop-to-buffer) (lambda (b) b)))
              (arch-links-status scope "local")
              (with-current-buffer "*arch-links*"
                (should (derived-mode-p 'arch-links-status-mode))
                (should buffer-read-only)
                (should (string-match-p "Links for ui-scope on local" (buffer-string)))
                (should (string-match-p (regexp-quote missing) (buffer-string)))))))
      (when (get-buffer "*arch-links*")
        (kill-buffer "*arch-links*"))
      (delete-directory dir t))))

(ert-deftest arch-links-test/no-underscore-when-let-bindings ()
  "Guard against `(_ expr)' in `*-let*' forms, which breaks Emacs 29.4."
  (let* ((file (if (and (boundp 'test-helper-root) test-helper-root)
                   (expand-file-name "arch-links.el" test-helper-root)
                 (concat (file-name-sans-extension (locate-library "arch-links"))
                         ".el")))
         (forms nil)
         (bad nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (condition-case nil
          (while t
            (push (read (current-buffer)) forms))
        (end-of-file nil)))
    (let ((stack forms))
      (while stack
        (let ((form (pop stack)))
          (when (consp form)
            (when (and (memq (car form)
                             '(when-let* if-let* and-let* when-let if-let))
                       (consp (cdr form))
                       (listp (cadr form)))
              (let ((bindings (cadr form)))
                (while (consp bindings)
                  (let ((binding (pop bindings)))
                    (when (and (consp binding)
                               (eq (car binding) '_))
                      (push (list (car form) binding) bad))))))
            (let ((tail form))
              (while (consp tail)
                (let ((sub (pop tail)))
                  (when (consp sub)
                    (push sub stack)))))))))
    (should-not (nreverse bad))))

(provide 'test-arch-links)
;;; test-arch-links.el ends here
