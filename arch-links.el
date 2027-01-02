;;; arch-links.el --- Scoped symlink management for arch.el -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (hitl "0.1.0"))
;; Keywords: tools, files, arch
;; URL: https://github.com/tychoish/arch.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Emacs Lisp port of sardis's symlink configuration and discovery tools.
;; Maintains scoped mappings (system-name + path prefix) of symlink paths to
;; their target paths, detects unmanaged symlinks within a scope (with ignore
;; lists), reports link states, creates missing links, and generates
;; `hitl-plan' review/execution plans.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'hitl-plan)

(cl-defstruct (arch-link-def (:constructor arch-link-def-create))
  "A single managed symlink definition."
  name      ; human-readable label (optional; defaults to path)
  path      ; symlink location to manage
  target    ; expected target path
  update    ; non-nil to replace wrong-target symlinks
  sudo      ; non-nil to require sudo for filesystem changes
  system)   ; optional hostname restriction (nil matches all systems)

(cl-defstruct (arch-link-scope (:constructor arch-link-scope-create))
  "A group selected by system name and searched under a path prefix.
Explicitly declared links are managed at their declared paths."
  name                 ; scope identifier string or symbol
  system               ; hostname string (nil matches all systems)
  prefix               ; directory tree prefix for selection and discovery
  links                ; list of `arch-link-def', plist, or (PATH . TARGET)
  ignore-paths         ; path prefixes skipped during untracked discovery
  ignore-targets       ; target prefixes skipped during untracked discovery
  skip-missing-targets ; non-nil skips dangling links during discovery
  skip-resolved-targets) ; non-nil skips resolved links during discovery

(defcustom arch-links-scopes nil
  "List of `arch-link-scope' structs configuring managed symlinks."
  :type '(repeat sexp)
  :group 'arch)

(defcustom arch-links-common-links nil
  "List of managed symlink entries applied on all hosts.
Each entry is an `arch-link-def', a plist with `:path' and `:target',
or a `(PATH . TARGET)' cons cell."
  :type '(repeat sexp)
  :group 'arch)

(defcustom arch-links-host-links nil
  "Alist mapping hostname strings to lists of host-specific link entries.
Entries accept the same forms as `arch-links-common-links'."
  :type '(alist :key-type string :value-type (repeat sexp))
  :group 'arch)

(defcustom arch-links-config-file nil
  "Optional path to a declarative `.eld' symlink configuration file.
The file holds a single Lisp plist with optional keys `:common',
`:hosts', `:scopes', and `:discovery'."
  :type '(choice (const :tag "None" nil) file)
  :group 'arch)

(defcustom arch-links-ignore-path-prefixes nil
  "Global path prefixes ignored when searching for unmanaged symlinks."
  :type '(repeat string)
  :group 'arch)

(defcustom arch-links-ignore-target-prefixes nil
  "Global target prefixes ignored when searching for unmanaged symlinks."
  :type '(repeat string)
  :group 'arch)

(defconst arch-links--privileged-prefixes
  '("/etc/" "/usr/" "/opt/" "/var/" "/boot/" "/lib/" "/lib64/"
    "/sbin/" "/bin/" "/root/")
  "Absolute path prefixes typically requiring elevated privileges.")

;;;; Path expansion & normalization

(defun arch-links-expand-path (path &optional system)
  "Expand `{{hostname}}' using SYSTEM (default `system-name') and `~' in PATH."
  (let ((host (or system (system-name))))
    (expand-file-name
     (replace-regexp-in-string "{{hostname}}" host path t t))))

(defun arch-links--subst-hostname (path &optional system)
  "Replace `{{hostname}}' in PATH with SYSTEM (default `system-name')."
  (replace-regexp-in-string "{{hostname}}" (or system (system-name)) path t t))

(defun arch-links--privileged-path-p (path)
  "Return non-nil when expanded PATH falls under a privileged system prefix."
  (seq-some (lambda (prefix) (string-prefix-p prefix path))
            arch-links--privileged-prefixes))

(defun arch-links--entry-raw-target (entry)
  "Return the unexpanded target string from ENTRY, or nil if invalid."
  (cond
   ((arch-link-def-p entry) (arch-link-def-target entry))
   ((and (consp entry) (stringp (car entry)) (stringp (cdr entry)))
    (cdr entry))
   ((and (plistp entry) (stringp (plist-get entry :target)))
    (plist-get entry :target))
   (t nil)))

(defun arch-links--entry-system (entry)
  "Return the optional hostname restriction from ENTRY."
  (cond
   ((arch-link-def-p entry) (arch-link-def-system entry))
   ((plistp entry) (plist-get entry :system))
   (t nil)))

(defun arch-links--entry-for-system-p (entry system)
  "Return non-nil when ENTRY applies to SYSTEM."
  (let ((entry-sys (arch-links--entry-system entry)))
    (or (null entry-sys) (equal entry-sys system))))

(defun arch-links--relative-target-p (raw-target &optional system)
  "Return non-nil when RAW-TARGET is relative after hostname substitution."
  (when (stringp raw-target)
    (not (file-name-absolute-p (arch-links--subst-hostname raw-target system)))))

(defun arch-links--expand-target (raw-target expanded-path &optional system)
  "Expand RAW-TARGET for SYSTEM, resolving relative paths against EXPANDED-PATH."
  (let ((subst (arch-links--subst-hostname raw-target system)))
    (if (file-name-absolute-p subst)
        (expand-file-name subst)
      (expand-file-name subst (file-name-directory expanded-path)))))

(defun arch-links--prefix-match-p (path prefixes &optional system)
  "Return non-nil when PATH starts with any expanded prefix in PREFIXES.
SYSTEM overrides `system-name' during `{{hostname}}' expansion.
Matching compares strings and does not require a path component boundary."
  (seq-some (lambda (prefix)
              (string-prefix-p (arch-links-expand-path prefix system) path))
            prefixes))

(defun arch-links--non-empty-string-p (value)
  "Return non-nil when VALUE is a non-empty string."
  (and (stringp value) (not (string-empty-p value))))

(defun arch-links--normalize-def (entry &optional system)
  "Normalize ENTRY to an `arch-link-def' for SYSTEM.
Accepts an `arch-link-def', a plist (`:path'/`:target'), or `(PATH . TARGET)'."
  (pcase entry
    ((pred arch-link-def-p)
     (let ((raw-path (arch-link-def-path entry))
           (raw-target (arch-link-def-target entry)))
       (unless (and (arch-links--non-empty-string-p raw-path)
                    (arch-links--non-empty-string-p raw-target))
         (user-error "Invalid symlink definition (empty path or target): %S" entry))
       (let* ((path (arch-links-expand-path raw-path system))
              (target (arch-links--expand-target raw-target path system)))
         (arch-link-def-create
          :name (or (arch-link-def-name entry) path)
          :path path
          :target target
          :update (arch-link-def-update entry)
          :sudo (arch-link-def-sudo entry)
          :system (arch-link-def-system entry)))))
    ((and `(,raw-path . ,raw-target)
          (guard (and (arch-links--non-empty-string-p raw-path)
                      (arch-links--non-empty-string-p raw-target))))
     (let* ((path (arch-links-expand-path raw-path system))
            (target (arch-links--expand-target raw-target path system)))
       (arch-link-def-create :name path :path path :target target)))
    ((and (pred plistp)
          (guard (and (arch-links--non-empty-string-p (plist-get entry :path))
                      (arch-links--non-empty-string-p (plist-get entry :target)))))
     (let* ((path (arch-links-expand-path (plist-get entry :path) system))
            (target (arch-links--expand-target
                     (plist-get entry :target) path system)))
       (arch-link-def-create
        :name (or (plist-get entry :name) path)
        :path path
        :target target
        :update (plist-get entry :update)
        :sudo (plist-get entry :sudo)
        :system (plist-get entry :system))))
    (_
     (user-error "Invalid symlink definition: %S" entry))))

(defun arch-links-load-config (&optional file)
  "Safely read a declarative symlink configuration plist from FILE.
Defaults to `arch-links-config-file'.  Uses `read' without evaluating code."
  (let ((path (expand-file-name
               (or file arch-links-config-file
                   (user-error "No arch-links configuration file configured")))))
    (unless (file-readable-p path)
      (user-error "Symlink configuration file is not readable: %s" path))
    (let ((data (with-temp-buffer
                  (insert-file-contents path)
                  (goto-char (point-min))
                  (read (current-buffer)))))
      (unless (plistp data)
        (user-error "Symlink configuration in %s must be a plist" path))
      data)))

(defun arch-links--config-links (config system)
  "Return combined common and SYSTEM-specific entries from CONFIG."
  (let* ((common (if config
                     (plist-get config :common)
                   arch-links-common-links))
         (hosts (if config
                    (plist-get config :hosts)
                  arch-links-host-links))
         (host-entries (cdr (assoc system hosts)))
         (scopes (if config
                     (plist-get config :scopes)
                   (arch-links-active-scopes system)))
         (scope-links (seq-mapcat
                       (lambda (scope)
                         (when (arch-links--scope-matches-p scope system)
                           (arch-link-scope-links scope)))
                       scopes)))
    (seq-filter (lambda (entry) (arch-links--entry-for-system-p entry system))
                (append common host-entries scope-links))))

(defun arch-links-effective-scope (&optional system config)
  "Build a merged `arch-link-scope' for SYSTEM from CONFIG or customs.
When CONFIG is nil, reads `arch-links-common-links', `arch-links-host-links',
and active entries in `arch-links-scopes'."
  (let* ((sys (or system (system-name)))
         (disco (plist-get config :discovery))
         (search (plist-get disco :search))
         (prefix (cond
                  ((stringp search) search)
                  ((car-safe search) (car search))
                  (t nil)))
         (links (arch-links--config-links config sys)))
    (arch-link-scope-create
     :name (intern (format "effective-%s" sys))
     :system sys
     :prefix prefix
     :links links
     :ignore-paths (plist-get disco :ignore-path-prefixes)
     :ignore-targets (plist-get disco :ignore-target-prefixes)
     :skip-missing-targets (plist-get disco :skip-missing-targets)
     :skip-resolved-targets (plist-get disco :skip-resolved-targets))))

(defun arch-links-validate (target &optional system check-fs)
  "Validate TARGET (scope, config plist, or link list) for SYSTEM.
When CHECK-FS is non-nil, verify expanded targets exist on disk.
Returns a list of issue plists with `:kind', `:message', and context keys.
Issue kinds: `invalid-def', `duplicate-destination', `relative-target',
`missing-target', and `privileged-destination'."
  (let* ((sys (or system (system-name)))
         (entries (cond
                   ((arch-link-scope-p target)
                    (seq-filter (lambda (e) (arch-links--entry-for-system-p e sys))
                                (arch-link-scope-links target)))
                   ((and (plistp target)
                         (or (plist-member target :common)
                             (plist-member target :hosts)
                             (plist-member target :scopes)))
                    (arch-links--config-links target sys))
                   ((listp target)
                    (seq-filter (lambda (e) (arch-links--entry-for-system-p e sys))
                                target))
                   (t (user-error "Invalid validation target: %S" target))))
         (by-path (make-hash-table :test #'equal))
         (issues nil))
    (seq-do
     (lambda (entry)
       (condition-case err
           (let* ((norm (arch-links--normalize-def entry sys))
                  (path (arch-link-def-path norm))
                  (tgt (arch-link-def-target norm))
                  (raw-tgt (arch-links--entry-raw-target entry)))
             (push norm (map-elt by-path path))
             (when (arch-links--relative-target-p raw-tgt sys)
               (push (list :kind 'relative-target
                           :path path
                           :target tgt
                           :raw-target raw-tgt
                           :message (format "Relative target %S for %s"
                                            raw-tgt path))
                     issues))
             (when (and check-fs (not (file-exists-p tgt)))
               (push (list :kind 'missing-target
                           :path path
                           :target tgt
                           :message (format "Missing target %s for %s" tgt path))
                     issues))
             (when (and (arch-links--privileged-path-p path)
                        (not (arch-link-def-sudo norm)))
               (push (list :kind 'privileged-destination
                           :path path
                           :target tgt
                           :message (format "Privileged path %s lacks :sudo" path))
                     issues)))
         (user-error
          (push (list :kind 'invalid-def
                      :entry entry
                      :message (error-message-string err))
                issues))))
     entries)
    (map-do
     (lambda (path defs)
       (when (> (length defs) 1)
         (let* ((ordered (nreverse defs))
                (targets (seq-uniq (seq-map #'arch-link-def-target ordered)
                                   #'equal))
                (conflict (> (length targets) 1)))
           (push (list :kind 'duplicate-destination
                       :path path
                       :entries ordered
                       :conflict conflict
                       :message (format "Duplicate destination %s (%d entries%s)"
                                        path (length ordered)
                                        (if conflict ", conflicting targets" "")))
                 issues))))
     by-path)
    (nreverse issues)))

(defun arch-links--scope-matches-p (scope system &optional prefix)
  "Return non-nil when SCOPE applies to SYSTEM and optional PREFIX."
  (let ((scope-sys (arch-link-scope-system scope))
        (scope-prefix (arch-link-scope-prefix scope)))
    (and (or (null scope-sys) (equal scope-sys system))
         (or (null prefix)
             (and scope-prefix
                  (string-prefix-p
                   (file-name-as-directory (arch-links-expand-path prefix system))
                   (file-name-as-directory (arch-links-expand-path scope-prefix system))))))))

(defun arch-links-active-scopes (&optional system prefix)
  "Return configured `arch-link-scope' entries matching SYSTEM and PREFIX."
  (let ((sys (or system (system-name))))
    (seq-filter (lambda (scope) (arch-links--scope-matches-p scope sys prefix))
                arch-links-scopes)))

;;;; Inspection & state reporting

(defun arch-links-check-link (def &optional system)
  "Inspect symlink DEF for SYSTEM and return a status plist.
Keys: `:name', `:path', `:target', `:actual', `:status', `:update', `:sudo',
`:raw-target', and `:relative-p'.  Status is one of `ok', `missing',
`missing-target', `broken', `wrong-target', or `conflict'."
  (let* ((norm (arch-links--normalize-def def system))
         (path (arch-link-def-path norm))
         (target (arch-link-def-target norm))
         (declared-raw (arch-links--entry-raw-target def))
         (target-exists (file-exists-p target))
         (symlink-target (file-symlink-p path))
         (path-exists (or symlink-target (file-exists-p path)))
         (actual (when symlink-target
                   (expand-file-name symlink-target (file-name-directory path))))
         (relative-p (if symlink-target
                         (not (file-name-absolute-p symlink-target))
                       (arch-links--relative-target-p declared-raw system)))
         (status (cond
                  ((not path-exists)
                   (if target-exists 'missing 'missing-target))
                  ((not symlink-target)
                   'conflict)
                  ((not (file-exists-p path))
                   'broken)
                  ((equal (file-truename actual) (file-truename target))
                   'ok)
                  (t 'wrong-target))))
    (list :name (arch-link-def-name norm)
          :path path
          :target target
          :actual actual
          :raw-target (or symlink-target (and relative-p declared-raw))
          :relative-p (and relative-p t)
          :status status
          :update (arch-link-def-update norm)
          :sudo (arch-link-def-sudo norm))))

(defun arch-links--collect-symlinks
    (dir ignore-paths ignore-targets &optional system skip-missing skip-resolved)
  "Recursively collect symlink records under DIR respecting filters.
Resolves relative targets against each symlink's own directory.
Optional SKIP-MISSING and SKIP-RESOLVED omit broken or resolved links."
  (let ((result nil)
        (stack (list (expand-file-name dir))))
    (while stack
      (let ((cur (pop stack)))
        (unless (arch-links--prefix-match-p cur ignore-paths system)
          (dolist (entry (condition-case nil
                             (directory-files cur t directory-files-no-dot-files-regexp t)
                           (file-error nil)))
            (unless (arch-links--prefix-match-p entry ignore-paths system)
              (let ((sym (file-symlink-p entry)))
                (cond
                 (sym
                  (let* ((resolved (expand-file-name sym (file-name-directory entry)))
                         (exists (file-exists-p resolved))
                         (ignored (or (arch-links--prefix-match-p resolved ignore-targets system)
                                      (and skip-missing (not exists))
                                      (and skip-resolved exists))))
                    (unless ignored
                      (push (list :path entry
                                  :actual resolved
                                  :raw-target sym
                                  :relative-p (not (file-name-absolute-p sym))
                                  :exists exists)
                            result))))
                 ((file-directory-p entry)
                  (push entry stack)))))))))
    (nreverse result)))

(defun arch-links-find-untracked (scope &optional system)
  "Find symlinks under SCOPE's prefix not declared in SCOPE's links.
Respects SCOPE and global ignore prefixes and SCOPE skip flags."
  (let* ((sys (or system (system-name)))
         (prefix (arch-link-scope-prefix scope))
         (managed (make-hash-table :test #'equal))
         (ignore-paths (append arch-links-ignore-path-prefixes
                               (arch-link-scope-ignore-paths scope)))
         (ignore-targets (append arch-links-ignore-target-prefixes
                                 (arch-link-scope-ignore-targets scope))))
    (unless prefix
      (user-error "Scope %S has no prefix directory" (arch-link-scope-name scope)))
    (seq-do (lambda (entry)
              (when (arch-links--entry-for-system-p entry sys)
                (let ((norm (arch-links--normalize-def entry sys)))
                  (setf (map-elt managed (arch-link-def-path norm)) t))))
            (arch-link-scope-links scope))
    (let ((found (arch-links--collect-symlinks
                  (arch-links-expand-path prefix sys)
                  ignore-paths ignore-targets sys
                  (arch-link-scope-skip-missing-targets scope)
                  (arch-link-scope-skip-resolved-targets scope)))
          (untracked nil))
      (seq-do (lambda (rec)
                (let ((path (plist-get rec :path))
                      (actual (plist-get rec :actual)))
                  (unless (map-elt managed path)
                    (push (list :name path
                                :path path
                                :target actual
                                :actual actual
                                :raw-target (plist-get rec :raw-target)
                                :relative-p (plist-get rec :relative-p)
                                :status (if (plist-get rec :exists)
                                            'untracked
                                          'untracked-broken))
                          untracked))))
              found)
      (nreverse untracked))))

(defun arch-links-report (scope &optional system)
  "Return a combined status report for managed and untracked links in SCOPE."
  (let* ((sys (or system (system-name)))
         (managed (seq-map (lambda (entry)
                             (arch-links-check-link entry sys))
                           (seq-filter (lambda (entry)
                                         (arch-links--entry-for-system-p entry sys))
                                       (arch-link-scope-links scope))))
         (untracked (when (arch-link-scope-prefix scope)
                      (arch-links-find-untracked scope sys))))
    (append managed untracked)))

(defun arch-links--count-statuses (items)
  "Return an alist of `(STATUS . COUNT)' for status plists in ITEMS."
  (let ((counts (make-hash-table :test #'eq)))
    (seq-do (lambda (info)
              (let ((st (plist-get info :status)))
                (setf (map-elt counts st) (1+ (or (map-elt counts st) 0)))))
            items)
    (map-pairs counts)))

(defun arch-links-inspect (scope &optional system)
  "Perform a read-only drift inspection of SCOPE for SYSTEM.
Returns a plist with `:scope', `:system', `:managed', `:untracked',
`:issues', `:duplicates', and `:summary'."
  (let* ((sys (or system (system-name)))
         (issues (arch-links-validate scope sys t))
         (duplicates (seq-filter (lambda (i)
                                   (eq (plist-get i :kind) 'duplicate-destination))
                                 issues))
         (managed (seq-map (lambda (entry) (arch-links-check-link entry sys))
                           (seq-filter (lambda (entry)
                                         (arch-links--entry-for-system-p entry sys))
                                       (arch-link-scope-links scope))))
         (untracked (when (arch-link-scope-prefix scope)
                      (arch-links-find-untracked scope sys)))
         (counts (arch-links--count-statuses (append managed untracked))))
    (list :scope (arch-link-scope-name scope)
          :system sys
          :managed managed
          :untracked untracked
          :issues issues
          :duplicates duplicates
          :summary (list :total (+ (length managed) (length untracked))
                         :managed (length managed)
                         :untracked (length untracked)
                         :issues (length issues)
                         :duplicates (length duplicates)
                         :counts counts))))

(defun arch-links--format-drift-line (info)
  "Format one status plist INFO as a compact review line."
  (let* ((status (plist-get info :status))
         (path (plist-get info :path))
         (target (plist-get info :target))
         (actual (plist-get info :actual))
         (marker (pcase status
                   ('missing "+")
                   ('wrong-target "~")
                   ('broken "!")
                   ('conflict "X")
                   ('missing-target "?")
                   ('untracked "U")
                   ('untracked-broken "D")
                   (_ "=")))
         (flags (string-join
                 (delq nil (list (when (plist-get info :sudo) "sudo")
                                 (when (plist-get info :update) "update")
                                 (when (plist-get info :relative-p) "relative")))
                 ","))
         (suffix (if (string-empty-p flags) "" (format " [%s]" flags))))
    (pcase status
      ('wrong-target
       (format "%s %s: expected %s (actual: %s)%s"
               marker path target (or actual "?") suffix))
      ('broken
       (format "%s %s: broken -> %s (expected: %s)%s"
               marker path (or actual "?") target suffix))
      ((or 'untracked 'untracked-broken)
       (format "%s %s -> %s%s" marker path (or actual target) suffix))
      (_
       (format "%s %s -> %s%s" marker path target suffix)))))

(defun arch-links-format-diff (inspection &optional include-ok)
  "Format INSPECTION plist as a human-reviewable drift diff string.
When INCLUDE-OK is non-nil, include matching links."
  (let* ((summary (plist-get inspection :summary))
         (issues (plist-get inspection :issues))
         (managed (plist-get inspection :managed))
         (untracked (plist-get inspection :untracked))
         (drifted (if include-ok
                      managed
                    (seq-remove (lambda (i) (eq (plist-get i :status) 'ok))
                                managed)))
         (lines (list (format "Links for %s on %s"
                              (plist-get inspection :scope)
                              (plist-get inspection :system))
                      (format "Managed: %d | Untracked: %d | Issues: %d | Duplicates: %d"
                              (plist-get summary :managed)
                              (plist-get summary :untracked)
                              (plist-get summary :issues)
                              (plist-get summary :duplicates)))))
    (when issues
      (setq lines (append lines (list "" "Validation issues:")
                          (seq-map (lambda (i)
                                     (format "  ! [%s] %s"
                                             (plist-get i :kind)
                                             (plist-get i :message)))
                                   issues))))
    (when drifted
      (setq lines (append lines (list "" "Managed links:")
                          (seq-map (lambda (i)
                                     (concat "  " (arch-links--format-drift-line i)))
                                   drifted))))
    (when untracked
      (setq lines (append lines (list "" "Untracked symlinks:")
                          (seq-map (lambda (i)
                                     (concat "  " (arch-links--format-drift-line i)))
                                   untracked))))
    (string-join lines "\n")))

;;;; Symlink mutation & HITL plan generation

(defun arch-links--sudo-ensure-dir (dir)
  "Ensure DIR exists using sudo when missing."
  (unless (file-directory-p dir)
    (let ((exit (call-process "sudo" nil nil nil "mkdir" "-p" "--" dir)))
      (unless (zerop exit)
        (error "sudo mkdir -p failed (%d) for %s" exit dir)))))

(defun arch-links--apply-link (info &optional allow-update)
  "Create or update symlink described by status plist INFO.
Returns `created', `updated', or `skipped'.
Signal a user error when the reviewed path has changed."
  (let ((path (plist-get info :path))
        (target (plist-get info :target))
        (status (plist-get info :status))
        (sudo (plist-get info :sudo)))
    (when (or (eq status 'missing) (and allow-update (eq status 'wrong-target)))
      (let* ((link (file-symlink-p path))
             (actual (and link (expand-file-name link (file-name-directory path)))))
        (unless (file-exists-p target)
          (user-error "Symlink target no longer exists: %s" target))
        (cond
         ((and actual (equal (file-truename actual) (file-truename target)))
          (setq status 'ok))
         ((eq status 'missing)
          (when (or actual (file-exists-p path))
            (user-error "Symlink path is no longer missing: %s" path)))
         ((not (and actual (equal actual (plist-get info :actual))))
          (user-error "Symlink path changed since review: %s" path)))))
    (cond
     ((eq status 'missing)
      (if sudo
          (progn
            (arch-links--sudo-ensure-dir (file-name-directory path))
            (let ((exit (call-process "sudo" nil nil nil "ln" "-sT" "--" target path)))
              (unless (zerop exit)
                (error "sudo ln -sT failed (%d) for %s" exit path))))
        (make-directory (file-name-directory path) t)
        (make-symbolic-link target path))
      'created)
     ((and allow-update (eq status 'wrong-target))
      (if sudo
          (let ((exit (call-process "sudo" nil nil nil "ln" "-sfnT" "--" target path)))
            (unless (zerop exit)
              (error "sudo ln -sfnT failed (%d) for %s" exit path)))
        (delete-file path)
        (make-symbolic-link target path))
      'updated)
     (t 'skipped))))

(defun arch-links-create-missing (scope &optional system allow-update)
  "Create missing symlinks in SCOPE for SYSTEM.
When ALLOW-UPDATE is non-nil, replace `wrong-target' links flagged `:update'."
  (let ((results nil))
    (seq-do (lambda (info)
              (let ((status (plist-get info :status))
                    (can-update (and allow-update (plist-get info :update))))
                (when (or (eq status 'missing)
                          (and can-update (eq status 'wrong-target)))
                  (push (cons (plist-get info :path)
                              (arch-links--apply-link info can-update))
                        results))))
            (arch-links-report scope system))
    (nreverse results)))

(defun arch-links-apply-selected (scope selected-paths &optional system allow-update)
  "Apply reviewed changes for SELECTED-PATHS in SCOPE on SYSTEM.
Refuses to run when duplicate destinations exist among SELECTED-PATHS.
Returns a list of per-entry outcome plists with `:path', `:target',
`:status', `:outcome' (`created', `updated', `skipped', or `error'),
and optional `:error'."
  (let* ((sys (or system (system-name)))
         (expanded-selected (seq-map (lambda (p) (arch-links-expand-path p sys))
                                     selected-paths))
         (selected-set (map-into (seq-map (lambda (p) (cons p t)) expanded-selected)
                                 '(hash-table :test equal)))
         (inspection (arch-links-inspect scope sys))
         (dups (seq-filter (lambda (i)
                             (map-elt selected-set (plist-get i :path)))
                           (plist-get inspection :duplicates)))
         (outcomes nil))
    (when dups
      (user-error "Duplicate destinations in selection: %s"
                  (string-join (seq-map (lambda (i) (plist-get i :path)) dups) ", ")))
    (seq-do
     (lambda (info)
       (let ((path (plist-get info :path)))
         (when (map-elt selected-set path)
           (let ((can-update (and allow-update (plist-get info :update))))
             (condition-case err
                 (push (list :path path
                             :target (plist-get info :target)
                             :status (plist-get info :status)
                             :outcome (arch-links--apply-link info can-update))
                       outcomes)
               (error
                (push (list :path path
                            :target (plist-get info :target)
                            :status (plist-get info :status)
                            :outcome 'error
                            :error (error-message-string err))
                      outcomes)))))))
     (plist-get inspection :managed))
    (nreverse outcomes)))

(defun arch-links--format-target (target)
  "Format HITL target plist TARGET for display."
  (if (eq (plist-get target :kind) 'discover)
      (cons "discover"
            (format "%s (%s)"
                    (plist-get target :scope)
                    (or (plist-get target :prefix) "managed-only")))
    (cons (symbol-name (plist-get target :status))
          (format "%s -> %s%s"
                  (plist-get target :path)
                  (plist-get target :target)
                  (if (plist-get target :sudo) " [sudo]" "")))))

(defun arch-links--apply-step ()
  "Apply the current `hitl-plan' step, suspending for sudo escalation."
  (let ((info hitl-plan-current-target))
    (when (and (plist-get info :sudo)
               (eq (hitl-plan-execution hitl-plan-current-plan) 'steps))
      (let ((action (if (eq (plist-get info :status) 'missing) 'create 'update)))
        (hitl-plan-suspend
         (list :kind 'sudo-escalation
               :path (plist-get info :path)
               :target (plist-get info :target)
               :action action
               :prompt (format "Escalate with sudo to %s %s -> %s?"
                               action
                               (plist-get info :path)
                               (plist-get info :target))))))
    (arch-links--apply-link info (plist-get info :update))))

(defun arch-links--resume-step (approved)
  "Resume a suspended privileged symlink step with APPROVED."
  (if (not approved)
      (hitl-plan-skip "Privilege escalation declined")
    (let ((info hitl-plan-current-target))
      (arch-links--apply-link info (plist-get info :update)))))

(defun arch-links--run-discovery-step ()
  "Execute a read-only discovery step and return its formatted diff."
  (let* ((target hitl-plan-current-target)
         (scope (arch-link-scope-create
                 :name (plist-get target :scope)
                 :system (plist-get target :system)
                 :prefix (plist-get target :prefix)
                 :links (plist-get target :links)
                 :ignore-paths (plist-get target :ignore-paths)
                 :ignore-targets (plist-get target :ignore-targets)
                 :skip-missing-targets (plist-get target :skip-missing-targets)
                 :skip-resolved-targets (plist-get target :skip-resolved-targets))))
    (arch-links-format-diff (arch-links-inspect scope (plist-get target :system)))))

(hitl-plan-register-domain 'arch-links
  :label "Managed Symlinks"
  :resolve-target #'identity
  :format-target #'arch-links--format-target)

(hitl-plan-register-op 'arch-links 'apply
  :key ?a
  :label "create or update symlink"
  :describe (lambda ()
              (let ((info hitl-plan-current-target))
                (concat (if (eq (plist-get info :status) 'missing)
                            "create" "update")
                        (if (plist-get info :sudo) " (sudo)" ""))))
  :apply #'arch-links--apply-step
  :resume #'arch-links--resume-step)

(hitl-plan-register-op 'arch-links 'discover
  :key ?d
  :label "discover and inspect symlinks"
  :queueable t
  :describe (lambda () "inspect drift")
  :apply #'arch-links--run-discovery-step)

(defun arch-links--actionable-p (info)
  "Return non-nil when status plist INFO is safe to propose for application."
  (let ((status (plist-get info :status)))
    (or (eq status 'missing)
        (and (eq status 'wrong-target)
             (plist-get info :update)))))

;;;###autoload
(defun arch-links-plan (scope &optional system selected-paths)
  "Generate a `hitl-plan' to create missing and update stale links in SCOPE.
When SELECTED-PATHS is non-nil, restrict the plan to those destinations.
Uses ordered execution so privileged (`:sudo') links suspend for escalation."
  (let* ((sys (or system (system-name)))
         (inspection (arch-links-inspect scope sys))
         (dups (plist-get inspection :duplicates))
         (selected-set (when selected-paths
                         (map-into (seq-map (lambda (p)
                                              (cons (arch-links-expand-path p sys) t))
                                            selected-paths)
                                   '(hash-table :test equal))))
         (actionable (seq-filter (lambda (info)
                                   (and (arch-links--actionable-p info)
                                        (or (null selected-set)
                                            (map-elt selected-set
                                                     (plist-get info :path)))))
                                 (plist-get inspection :managed))))
    (when dups
      (user-error "Cannot plan with duplicate destinations: %s"
                  (string-join (seq-map (lambda (i) (plist-get i :path)) dups) ", ")))
    (hitl-plan-create
     :domain 'arch-links
     :execution 'steps
     :description (format "Manage symlinks for %s on %s (%d action(s))"
                          (arch-link-scope-name scope) sys (length actionable))
     :note (arch-links-format-diff inspection)
     :targets actionable
     :ops '(apply)
     :metadata (list :scope (arch-link-scope-name scope)
                     :system sys
                     :prefix (arch-link-scope-prefix scope)))))

;;;###autoload
(defun arch-links-discovery-plan (scope &optional system)
  "Generate a read-only `hitl-plan' to discover and inspect links in SCOPE."
  (let* ((sys (or system (system-name)))
         (serial-links (seq-map
                        (lambda (entry)
                          (let ((norm (arch-links--normalize-def entry sys)))
                            (list :name (arch-link-def-name norm)
                                  :path (arch-link-def-path norm)
                                  :target (arch-link-def-target norm)
                                  :update (arch-link-def-update norm)
                                  :sudo (arch-link-def-sudo norm)
                                  :system (arch-link-def-system norm))))
                        (seq-filter (lambda (e) (arch-links--entry-for-system-p e sys))
                                    (arch-link-scope-links scope))))
         (target (list :kind 'discover
                       :scope (arch-link-scope-name scope)
                       :system sys
                       :prefix (arch-link-scope-prefix scope)
                       :links serial-links
                       :ignore-paths (arch-link-scope-ignore-paths scope)
                       :ignore-targets (arch-link-scope-ignore-targets scope)
                       :skip-missing-targets (arch-link-scope-skip-missing-targets scope)
                       :skip-resolved-targets (arch-link-scope-skip-resolved-targets scope))))
    (hitl-plan-create
     :domain 'arch-links
     :execution 'steps
     :description (format "Discover symlinks for %s on %s"
                          (arch-link-scope-name scope) sys)
     :targets (list target)
     :ops '(discover)
     :metadata (list :scope (arch-link-scope-name scope)
                     :system sys
                     :prefix (arch-link-scope-prefix scope)))))

(provide 'arch-links)
;;; arch-links.el ends here
