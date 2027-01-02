;;; arch-links.el --- Scoped symlink management for arch.el -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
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
(require 'hitl-plan-ui)
(require 'yaml)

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

(defconst arch-links--status-markers
  '((missing . "+")
    (wrong-target . "~")
    (broken . "!")
    (conflict . "X")
    (missing-target . "?")
    (untracked . "U")
    (untracked-broken . "D"))
  "Alist mapping symlink status symbols to compact diff marker strings.")

;;;; Path expansion & normalization

(defun arch-links-expand-path (path &optional system)
  "Expand `{{hostname}}' using SYSTEM (default function `system-name') in PATH.
Also expands leading `~' via `expand-file-name'."
  (let ((host (or system (system-name))))
    (expand-file-name
     (replace-regexp-in-string "{{hostname}}" host path t t))))

(defun arch-links--subst-hostname (path &optional system)
  "Replace `{{hostname}}' in PATH with SYSTEM (default function `system-name')."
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
  "Return non-nil when RAW-TARGET is relative for SYSTEM."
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
SYSTEM overrides function `system-name' during `{{hostname}}' expansion.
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
  "Return combined common and host-specific entries from CONFIG for SYSTEM."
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

(defun arch-links--extract-search-prefix (disco)
  "Return the primary search directory string from discovery plist DISCO."
  (let ((search (plist-get disco :search)))
    (cond
     ((stringp search) search)
     ((car-safe search) (car search))
     (t nil))))

(defun arch-links-effective-scope (&optional system config)
  "Build a merged `arch-link-scope' for SYSTEM from CONFIG or customs.
When CONFIG is nil, reads `arch-links-common-links', `arch-links-host-links',
and active entries in `arch-links-scopes'."
  (let* ((sys (or system (system-name)))
         (disco (plist-get config :discovery))
         (prefix (arch-links--extract-search-prefix disco))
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

(defun arch-links--validation-entries (target sys)
  "Extract link entries from validation TARGET filtered for host SYS."
  (cond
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

(defun arch-links-validate (target &optional system check-fs)
  "Validate TARGET (scope, config plist, or link list) for SYSTEM.
When CHECK-FS is non-nil, verify expanded targets exist on disk.
Returns a list of issue plists with `:kind', `:message', and context keys.
Issue kinds: `invalid-def', `duplicate-destination', `relative-target',
`missing-target', and `privileged-destination'."
  (let* ((sys (or system (system-name)))
         (entries (arch-links--validation-entries target sys))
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

(defun arch-links--classify-status
    (path target path-exists target-exists symlink-target actual)
  "Classify managed symlink state for PATH against TARGET.
Uses PATH-EXISTS, TARGET-EXISTS, SYMLINK-TARGET, and resolved ACTUAL."
  (cond
   ((not path-exists)
    (if target-exists 'missing 'missing-target))
   ((not symlink-target)
    'conflict)
   ((not (file-exists-p path))
    'broken)
   ((equal (file-truename actual) (file-truename target))
    'ok)
   (t 'wrong-target)))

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
         (status (arch-links--classify-status
                  path target path-exists target-exists symlink-target actual)))
    (list :name (arch-link-def-name norm)
          :path path
          :target target
          :actual actual
          :raw-target (or symlink-target (and relative-p declared-raw))
          :relative-p (and relative-p t)
          :status status
          :update (arch-link-def-update norm)
          :sudo (arch-link-def-sudo norm))))

(defun arch-links--skip-symlink-p
    (resolved exists ignore-targets system skip-missing skip-resolved)
  "Return non-nil when discovered symlink RESOLVED should be skipped.
Uses EXISTS, IGNORE-TARGETS for SYSTEM, SKIP-MISSING, and SKIP-RESOLVED."
  (cond
   ((arch-links--prefix-match-p resolved ignore-targets system) t)
   ((and skip-missing (not exists)) t)
   ((and skip-resolved exists) t)
   (t nil)))

(defun arch-links--symlink-record
    (entry sym ignore-targets system skip-missing skip-resolved)
  "Return a discovery record plist for symlink ENTRY pointing to SYM, or nil.
Skips entries matching IGNORE-TARGETS for SYSTEM or SKIP-MISSING/SKIP-RESOLVED."
  (let* ((resolved (expand-file-name sym (file-name-directory entry)))
         (exists (file-exists-p resolved)))
    (unless (arch-links--skip-symlink-p
             resolved exists ignore-targets system skip-missing skip-resolved)
      (list :path entry
            :actual resolved
            :raw-target sym
            :relative-p (not (file-name-absolute-p sym))
            :exists exists))))

(defun arch-links--list-dir-entries (dir)
  "Return non-dot entries directly inside DIR, or nil on file errors."
  (condition-case nil
      (directory-files dir t directory-files-no-dot-files-regexp t)
    (file-error nil)))

(defun arch-links--classify-dir-entry
    (entry ignore-paths ignore-targets system skip-missing skip-resolved)
  "Inspect directory ENTRY for symlink discovery.
Skips entries matching IGNORE-PATHS or IGNORE-TARGETS for SYSTEM, honoring
SKIP-MISSING and SKIP-RESOLVED.  Returns `(link . RECORD)', `(dir . ENTRY)',
or nil."
  (unless (arch-links--prefix-match-p entry ignore-paths system)
    (if-let* ((sym (file-symlink-p entry)))
        (when-let* ((rec (arch-links--symlink-record
                          entry sym ignore-targets system
                          skip-missing skip-resolved)))
          (cons 'link rec))
      (when (file-directory-p entry)
        (cons 'dir entry)))))

(cl-defun arch-links--collect-symlinks
    (dir ignore-paths ignore-targets &key system skip-missing skip-resolved)
  "Recursively collect symlink records under DIR respecting filters.
Skips paths in IGNORE-PATHS and targets in IGNORE-TARGETS for SYSTEM.
Resolves relative targets against each symlink's own directory.
When SKIP-MISSING or SKIP-RESOLVED is non-nil, omits matching links."
  (let ((result nil)
        (stack (list (expand-file-name dir))))
    (while stack
      (let ((cur (pop stack)))
        (unless (arch-links--prefix-match-p cur ignore-paths system)
          (dolist (entry (arch-links--list-dir-entries cur))
            (pcase (arch-links--classify-dir-entry
                    entry ignore-paths ignore-targets system
                    skip-missing skip-resolved)
              (`(link . ,rec) (push rec result))
              (`(dir . ,sub) (push sub stack)))))))
    (nreverse result)))

(defun arch-links-find-untracked (scope &optional system)
  "Find symlinks under SCOPE's prefix not declared in SCOPE's links.
Uses SYSTEM (default function `system-name') for path expansion.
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
              (when-let* ((_ (arch-links--entry-for-system-p entry sys))
                          (norm (arch-links--normalize-def entry sys)))
                (setf (map-elt managed (arch-link-def-path norm)) t)))
            (arch-link-scope-links scope))
    (let ((found (arch-links--collect-symlinks
                  (arch-links-expand-path prefix sys)
                  ignore-paths ignore-targets
                  :system sys
                  :skip-missing (arch-link-scope-skip-missing-targets scope)
                  :skip-resolved (arch-link-scope-skip-resolved-targets scope)))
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
  "Return a combined status report for SCOPE on SYSTEM."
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
         (marker (or (map-elt arch-links--status-markers status) "="))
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
        (error "Sudo mkdir -p failed (%d) for %s" exit dir)))))

(defun arch-links--apply-link (info &optional allow-update)
  "Create or update symlink described by status plist INFO.
When ALLOW-UPDATE is non-nil, replace reviewed `wrong-target' links.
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
                (error "Sudo ln -sT failed (%d) for %s" exit path))))
        (make-directory (file-name-directory path) t)
        (make-symbolic-link target path))
      'created)
     ((and allow-update (eq status 'wrong-target))
      (if sudo
          (let ((exit (call-process "sudo" nil nil nil "ln" "-sfnT" "--" target path)))
            (unless (zerop exit)
              (error "Sudo ln -sfnT failed (%d) for %s" exit path)))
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
       (when-let* ((path (plist-get info :path))
                   (_ (map-elt selected-set path)))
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
                    outcomes))))))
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
    (when-let* ((_ (plist-get info :sudo))
                (_ (eq (hitl-plan-execution hitl-plan-current-plan) 'steps))
                (action (if (eq (plist-get info :status) 'missing)
                            'create 'update)))
      (hitl-plan-suspend
       (list :kind 'sudo-escalation
             :path (plist-get info :path)
             :target (plist-get info :target)
             :action action
             :prompt (format "Escalate with sudo to %s %s -> %s?"
                             action
                             (plist-get info :path)
                             (plist-get info :target)))))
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
  "Generate a `hitl-plan' for missing and updatable links in SCOPE on SYSTEM.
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
  "Generate a read-only `hitl-plan' to inspect links in SCOPE on SYSTEM."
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

;;;; Sardis YAML migration & interactive UI

(defun arch-links--yaml-get (alist key)
  "Look up symbol or string KEY in YAML-parsed ALIST."
  (cdr (or (assq key alist) (assoc (symbol-name key) alist))))

(defun arch-links--plist-from-yaml-entry (entry)
  "Convert a YAML-parsed link alist ENTRY into a declarative link plist.
Preserves only path metadata; never reads target file contents."
  (let* ((name (arch-links--yaml-get entry 'name))
         (path (arch-links--yaml-get entry 'path))
         (target (arch-links--yaml-get entry 'target))
         (sudo (arch-links--yaml-get entry 'sudo))
         (update (arch-links--yaml-get entry 'update))
         (plist (list :name name :path path :target target)))
    (when update (setq plist (plist-put plist :update t)))
    (when sudo (setq plist (plist-put plist :sudo t)))
    plist))

(defun arch-links--import-discovery (disco-alist)
  "Convert YAML discovery alist DISCO-ALIST into a declarative plist."
  (when disco-alist
    (let ((plist nil))
      (when-let* ((search (arch-links--yaml-get disco-alist 'search)))
        (setq plist (plist-put plist :search search)))
      (when-let* ((ip (arch-links--yaml-get disco-alist 'ignore_path_prefixes)))
        (setq plist (plist-put plist :ignore-path-prefixes ip)))
      (when-let* ((it (arch-links--yaml-get disco-alist 'ignore_target_prefixes)))
        (setq plist (plist-put plist :ignore-target-prefixes it)))
      (when (arch-links--yaml-get disco-alist 'skip_missing_targets)
        (setq plist (plist-put plist :skip-missing-targets t)))
      (when (arch-links--yaml-get disco-alist 'skip_resolved_targets)
        (setq plist (plist-put plist :skip-resolved-targets t)))
      plist)))

(defun arch-links--group-import-entries (raw-entries sys)
  "Partition RAW-ENTRIES for SYS into common, duplicates, relative, privileged.
Returns a plist with `:common', `:duplicates', `:duplicate-names',
`:relative-targets', `:privileged', and `:hostname-templates'."
  (let ((by-path (make-hash-table :test #'equal))
        (by-name (make-hash-table :test #'equal))
        (common nil)
        (duplicates nil)
        (dup-names nil)
        (relative nil)
        (privileged nil)
        (templates nil))
    (seq-do
     (lambda (plist)
       (let* ((raw-path (plist-get plist :path))
              (raw-tgt (plist-get plist :target))
              (name (plist-get plist :name))
              (exp-path (and (arch-links--non-empty-string-p raw-path)
                             (arch-links-expand-path raw-path sys))))
         (when exp-path
           (push plist (map-elt by-path exp-path)))
         (when (arch-links--non-empty-string-p name)
           (push plist (map-elt by-name name)))
         (when (or (and (stringp raw-path) (string-match-p "{{hostname}}" raw-path))
                   (and (stringp raw-tgt) (string-match-p "{{hostname}}" raw-tgt)))
           (push plist templates))))
     raw-entries)
    (map-do
     (lambda (exp-path entries)
       (let ((ordered (nreverse entries)))
         (dolist (entry ordered)
           (when (arch-links--relative-target-p (plist-get entry :target) sys)
             (push entry relative)))
         (cond
          ((> (length ordered) 1)
           (let* ((targets (seq-uniq
                            (seq-map (lambda (e)
                                       (arch-links--expand-target
                                        (plist-get e :target) exp-path sys))
                                     ordered)
                            #'equal))
                  (conflict (> (length targets) 1)))
             (push (list :path exp-path :conflict conflict :entries ordered)
                   duplicates)))
          (t
           (let* ((entry (car ordered))
                  (raw-tgt (plist-get entry :target)))
             (cond
              ((or (plist-get entry :sudo)
                   (arch-links--privileged-path-p exp-path))
               (push entry privileged))
              ((arch-links--relative-target-p raw-tgt sys)
               nil)
              (t
               (push entry common))))))))
     by-path)
    (map-do
     (lambda (name entries)
       (when (> (length entries) 1)
         (push (list :name name :count (length entries)) dup-names)))
     by-name)
    (list :common (nreverse common)
          :duplicates (nreverse duplicates)
          :duplicate-names (nreverse dup-names)
          :relative-targets (nreverse relative)
          :privileged (nreverse privileged)
          :hostname-templates (nreverse templates))))

;;;###autoload
(defun arch-links-import-sardis-yaml (yaml-file &optional system include-authinfo)
  "Import Sardis YAML-FILE for SYSTEM into a reviewable migration report plist.
Never silently picks a duplicate destination or migrates privileged links
into active `:common'.  When INCLUDE-AUTHINFO is non-nil, adds the
`~/.authinfo' -> `~/garen/configs/authinfo' mapping without reading files."
  (let* ((sys (or system (system-name)))
         (content (with-temp-buffer
                    (insert-file-contents (expand-file-name yaml-file))
                    (buffer-string)))
         (parsed (yaml-parse-string content
                                    :object-type 'alist
                                    :sequence-type 'list
                                    :null-object nil
                                    :false-object nil))
         (sys-node (arch-links--yaml-get parsed 'system))
         (links-node (arch-links--yaml-get sys-node 'links))
         (raw-entries (seq-map #'arch-links--plist-from-yaml-entry
                               (arch-links--yaml-get links-node 'links)))
         (grouped (arch-links--group-import-entries raw-entries sys))
         (common (plist-get grouped :common))
         (disco (arch-links--import-discovery
                 (arch-links--yaml-get links-node 'discovery)))
         (managed (arch-links--yaml-get links-node 'managed)))
    (when (and include-authinfo
               (not (seq-some (lambda (e)
                                (equal (arch-links-expand-path (plist-get e :path) sys)
                                       (expand-file-name "~/.authinfo")))
                              common)))
      (setq common (append common
                           (list (list :name "authinfo"
                                       :path "~/.authinfo"
                                       :target "~/garen/configs/authinfo")))))
    (list :source (expand-file-name yaml-file)
          :system sys
          :common common
          :hosts nil
          :discovery disco
          :privileged-review (plist-get grouped :privileged)
          :duplicates (plist-get grouped :duplicates)
          :duplicate-names (plist-get grouped :duplicate-names)
          :relative-targets (plist-get grouped :relative-targets)
          :hostname-templates (plist-get grouped :hostname-templates)
          :managed-trees managed)))

(defun arch-links-write-config (report output-file)
  "Write a reviewable declarative `.eld' config from import REPORT to OUTPUT-FILE.
Privileged links, duplicates, and relative targets are kept out of `:common'."
  (let* ((dest (expand-file-name output-file))
         (data (list :common (plist-get report :common)
                     :hosts (plist-get report :hosts)
                     :discovery (plist-get report :discovery)
                     :privileged-review (plist-get report :privileged-review)))
         (print-level nil)
         (print-length nil))
    (make-directory (file-name-directory dest) t)
    (with-temp-file dest
      (insert ";;; links.eld --- Declarative symlink configuration -*- lisp-data -*-\n")
      (insert ";; Imported from Sardis for review. Do not store credential contents here.\n")
      (insert (format ";; Source: %s\n" (or (plist-get report :source) "manual")))
      (insert (format ";; Common entries: %d | Privileged (review only): %d\n"
                      (length (plist-get report :common))
                      (length (plist-get report :privileged-review))))
      (insert (format ";; Duplicates withheld: %d | Relative targets withheld: %d\n"
                      (length (plist-get report :duplicates))
                      (length (plist-get report :relative-targets))))
      (when (plist-get report :managed-trees)
        (insert (format ";; Unused Sardis managed trees: %S\n"
                        (plist-get report :managed-trees))))
      (dolist (dup (plist-get report :duplicates))
        (insert (format ";; DUPLICATE%s: %s (%d entries)\n"
                        (if (plist-get dup :conflict) " [CONFLICT]" "")
                        (plist-get dup :path)
                        (length (plist-get dup :entries)))))
      (dolist (rel (plist-get report :relative-targets))
        (insert (format ";; RELATIVE TARGET: %s -> %s\n"
                        (plist-get rel :path) (plist-get rel :target))))
      (insert "\n")
      (pp data (current-buffer)))
    dest))

(defvar-local arch-links--buffer-scope nil
  "Scope displayed in the current `arch-links-status-mode' buffer.")

(defvar-local arch-links--buffer-system nil
  "System name displayed in the current `arch-links-status-mode' buffer.")

(defun arch-links--resolve-active-scope (&optional scope system)
  "Return SCOPE, or load the effective scope for SYSTEM from config/customs."
  (or scope
      (let ((cfg (when (and arch-links-config-file
                            (file-readable-p (expand-file-name arch-links-config-file)))
                   (arch-links-load-config arch-links-config-file))))
        (arch-links-effective-scope system cfg))))

(defvar-keymap arch-links-status-mode-map
  :parent special-mode-map
  "g" #'arch-links-status-refresh
  "p" #'arch-links-review
  "d" #'arch-links-discover
  "q" #'quit-window)

(define-derived-mode arch-links-status-mode special-mode "Arch-Links"
  "Major mode for inspecting managed symlink drift and validation issues."
  (setq-local truncate-lines t))

(defun arch-links-status-refresh ()
  "Refresh the current `arch-links-status-mode' buffer."
  (interactive)
  (let* ((scope (arch-links--resolve-active-scope
                 arch-links--buffer-scope arch-links--buffer-system))
         (sys (or arch-links--buffer-system (system-name)))
         (insp (arch-links-inspect scope sys))
         (inhibit-read-only t))
    (erase-buffer)
    (insert (arch-links-format-diff insp t) "\n")
    (goto-char (point-min))))

;;;###autoload
(defun arch-links-status (&optional scope system)
  "Display managed symlink status and drift report for SCOPE on SYSTEM."
  (interactive)
  (let ((buf (get-buffer-create "*arch-links*"))
        (resolved (arch-links--resolve-active-scope scope system))
        (sys (or system (system-name))))
    (with-current-buffer buf
      (arch-links-status-mode)
      (setq arch-links--buffer-scope resolved
            arch-links--buffer-system sys)
      (arch-links-status-refresh))
    (pop-to-buffer buf)))

;;;###autoload
(defun arch-links-review (&optional scope system)
  "Build and open a `hitl-plan' review buffer for SCOPE on SYSTEM."
  (interactive)
  (let* ((resolved (arch-links--resolve-active-scope scope system))
         (plan (arch-links-plan resolved system)))
    (pop-to-buffer (hitl-plan-review plan nil))))

;;;###autoload
(defun arch-links-discover (&optional scope system)
  "Build and open a read-only `hitl-plan' to discover SCOPE on SYSTEM."
  (interactive)
  (let* ((resolved (arch-links--resolve-active-scope scope system))
         (plan (arch-links-discovery-plan resolved system)))
    (pop-to-buffer (hitl-plan-review plan nil))))

(provide 'arch-links)
;;; arch-links.el ends here
