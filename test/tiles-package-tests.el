;;; tiles-package-tests.el --- Check TILES before it loads  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run in a separate batch Emacs from the other tests, which require TILES.

;;; Code:

(require 'ert)
(require 'package)

(ert-deftest tiles-test-package-autoloads ()
  "Generate the package autoloads and use Org to load TILES on demand."
  (skip-unless noninteractive)
  (should-not (featurep 'tiles))
  (let* ((dir (make-temp-file "tiles-package" t))
         (source (expand-file-name "tiles.el" dir))
         (note (expand-file-name "T20261011120020.org" dir))
         (load-path (cons dir load-path)))
    (unwind-protect
        (progn
          (copy-file "tiles.el" source)
          (with-temp-buffer
            (insert-file-contents source)
            (should (eq (package-desc-name (package-buffer-info)) 'tiles)))
          (package-generate-autoloads "tiles" dir)
          (load "tiles-autoloads")
          (dolist (command '(tiles-new tiles-capture tiles-show-notes tiles-rescan
                             tiles-clear-cache tiles-show-similar tiles-insert-tag
                             tiles-focus-mode tiles-readonly-mode))
            (should (commandp command)))
          (should (eq (lookup-key tiles-command-map "m") 'tiles-show-notes))
          (setq tiles-directory dir tiles-cache-file nil tiles-preload nil
                tiles-watch-files nil tiles-archive-urls nil)
          (with-temp-file note
            (insert "Visible *orbit*.\n\n&& secret\n\nmisc\n"))
          (require 'org)
          (should-not (featurep 'tiles))
          (dolist (type '("tiles-notes" "tiles-files"))
            (with-temp-buffer
              (org-mode)
              (org-dynamic-block-insert-dblock type t)
              (goto-char (point-min))
              (should (looking-at-p (concat "#\\+BEGIN: " type)))
              (end-of-line)
              (insert " :tags \"misc\" :keywords \"orbit\"")
              (beginning-of-line)
              (org-dblock-update)
              (should (string-search "Visible" (buffer-string)))
              (should-not (string-search "secret" (buffer-string)))))
          (should (featurep 'tiles))
          (require 'ox)
          (require 'dired)
          (should (advice-member-p #'tiles--async-export 'org-export-async-start))
          (let ((key [remap dired-find-file]))
            (define-key dired-mode-map key #'ignore)
            (setq tiles-archive-urls t)
            (should (eq (lookup-key dired-mode-map key) #'tiles-warc-dired-find-file))
            (tiles--archive-note-later note)
            (let ((timer (gethash note tiles--archive-scan-timers))
                  (attachments (tiles--note-attach-directory note)))
              (should (memq timer timer-list))
              (make-directory attachments t)
              (with-temp-file (expand-file-name "test.txt" attachments) (insert "Test"))
              (with-temp-buffer
                (org-mode)
                (insert "Unsaved draft")
                (setq-local buffer-file-name note)
                (tiles--enable-tag-line-fontification)
                (tiles--archive-list-show)
                (should tiles--archive-list)
                (unload-feature 'tiles t)
                (should (buffer-modified-p))
                (should (equal (buffer-string) "Unsaved draft"))
                (should-not (assq 'tiles--tag-line-matcher font-lock-keywords)))
              (should-not (memq timer timer-list)))
            (should (eq (lookup-key dired-mode-map key) #'ignore)))
          (should-not (advice-member-p #'tiles--async-export 'org-export-async-start))
          (should-not (memq #'tiles--prepare-export org-export-before-processing-functions))
          (should-not (memq #'tiles--archive-urls-watcher
                            (get-variable-watchers 'tiles-archive-urls)))
          (should-not (memq #'tiles--archive-list-annotate write-region-annotate-functions))
          (should (autoloadp (symbol-function 'org-dblock-write:tiles-files))))
      (delete-directory dir t))))

;;; tiles-package-tests.el ends here
