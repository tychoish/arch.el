;;; test-arch-views.el --- Shared package view tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Cached fixtures keep view operations independent of package commands.

;;; Code:

(require 'ert)
(require 'arch)
(require 'arch-elpa)

(ert-deftest arch-views-compose-and-clone-with-host ()
  (let ((arch-list-populate-cache nil)
        (arch-list-enable-notifications nil)
        (dashux-saved-views nil)
        clone)
    (with-temp-buffer
      (arch--init-list-buffer "/ssh:example:/" "pacman")
      (setq arch--view-cached t)
      (setq arch--all-entries
            (seq-map (lambda (pkg) (arch--build-list-entry pkg arch--marked))
                     (list (arch-pkg--make :name "one" :repo "aur" :description "one"
                                          :version "1" :aur-p t :installed-p t :upgradeable-p t)
                           (arch-pkg--make :name "two" :repo "core" :description "two"
                                          :version "1" :installed-p t))))
      (dashux-add-clause '(status + installed))
      (dashux-add-clause '(source + aur))
      (should (= 1 (length tabulated-list-entries)))
      (should (string-match-p "example" (buffer-name)))
      (should-error (dashux-add-clause '(repo + "missing")) :type 'user-error)
      (dashux-save "aur")
      (unwind-protect
          (progn
            (setq clone (save-window-excursion (dashux-clone)))
            (with-current-buffer clone
              (should (equal "/ssh:example:/" arch-host))
              (should (= 1 (length tabulated-list-entries)))
              (setf (map-elt arch--marked "one") t)
              (dashux-add-clause '(status + upgradeable))
              (dashux-reset-to-base)
              (should (= 2 (length (dashux-state-clauses dashux--current)))))
            (should-not (map-elt arch--marked "one")))
        (when (buffer-live-p clone) (kill-buffer clone))))))

(ert-deftest arch-elpa-views-compose-and-preserve-base ()
  (let ((dashux-saved-views nil)
        clone)
    (with-temp-buffer
      (arch-elpa-list-mode)
      (setq arch-elpa--view-cached t)
      (setq arch-elpa--all-entries
            (seq-map #'arch-elpa--build-entry
                     (list (arch-elpa-pkg--make :name 'one :archive "elpaish" :version "1"
                                               :summary "one" :installed-p t :upgradeable-p t)
                           (arch-elpa-pkg--make :name 'two :archive "gnu" :version "1"
                                               :summary "two" :installed-p t))))
      (dashux-add-clause '(archive + "elpaish"))
      (dashux-add-clause '(status + upgradeable))
      (should (= 1 (length tabulated-list-entries)))
      (should-error (dashux-add-clause '(match + "never")) :type 'user-error)
      (dashux-save "upgrades")
      (unwind-protect
          (progn
            (setq clone (save-window-excursion (dashux-clone)))
            (with-current-buffer clone
              (should (equal "upgrades" (dashux-state-name dashux--base)))
              (dashux-clear-all)
              (should (= 2 (length tabulated-list-entries)))
              (dashux-reset-to-base)
              (should (= 1 (length tabulated-list-entries)))
              (setf (map-elt arch-elpa--marked 'one) t))
            (should-not (map-elt arch-elpa--marked 'one)))
        (when (buffer-live-p clone) (kill-buffer clone))))))

(provide 'test-arch-views)
;;; test-arch-views.el ends here
