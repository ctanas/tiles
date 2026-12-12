;;; tiles-benchmark.el --- Time TILES on disposable notes  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; Run after make compile with emacs -Q --batch -L . -l scripts/tiles-benchmark.el
;; Set TILES_BENCHMARK_NOTES=10000 to use a larger collection.

(unless noninteractive (error "Run this benchmark in a fresh batch Emacs"))
(require 'tiles)

(defun tiles-benchmark-time (label function &optional iterations)
  "Print median milliseconds per call of FUNCTION under LABEL."
  (let ((n (or iterations 1)) samples)
    (dotimes (_ 5)
      (garbage-collect)
      (let ((start (float-time)))
        (dotimes (_ n) (funcall function))
        (push (/ (* 1000 (- (float-time) start)) n) samples)))
    (princ (format "%-36s %10.4f ms\n" label (nth 2 (sort samples #'<))))))

(defun tiles-benchmark-seed (count)
  "Write COUNT notes, returning their bodies in memory for parsing."
  (let (bodies)
    (dotimes (i count)
      (let* ((name (format-time-string "T%Y%m%d%H%M%S.org"
                                       (+ 1735689600 (* 3600 i)) t))
             (file (tiles--note-filepath name))
             (text (format (concat "*Mission-%d* on /orbit/ with *Crew-%d* and =v2.3=\n\n"
                                   "See [[https://example.test/a/%d][résumé]] and 2 + 2 = 4. [fn::Log]\n\n"
                                   "  && Private *draft*\ncontinued\n\n")
                           (% i 300) (% i 80) i)))
        (make-directory (file-name-directory file) t)
        (with-temp-file file
          (insert text (format "team%d / topic%d\n" (% i 20) (% i 200))))
        (push text bodies)))
    bodies))

(let* ((count (string-to-number (or (getenv "TILES_BENCHMARK_NOTES") "3000")))
       (root (make-temp-file "tiles-benchmark-" t))
       (tiles-directory (expand-file-name "notes/" root))
       (tiles-year-subfolders "%Y/%m")
       (tiles-cache-file (expand-file-name "cache.el" root))
       (tiles-archive-urls nil)
       (tiles-preload nil)
       (tiles-watch-files nil)
       (tiles-dashboard-limit 50)
       (tiles-preview-raw nil)
       (query (tiles--parse-keyword-query "Mission-137"))
       (lookup (lambda () (tiles--files-matching-keyword-query query))))
  (unwind-protect
      (let* ((bodies (if (> count 137) (tiles-benchmark-seed count)
                       (error "Use at least 138 notes for the benchmark query")))
             (plain (mapcar (lambda (i) (format "A short note about flight number %d." i))
                            (number-sequence 1 count))))
        (princ (format "Emacs %s, %d notes, median of five, EWW loaded: %S\n"
                       emacs-version count (featurep 'eww)))
        (tiles-benchmark-time "Index from files"
                              (lambda ()
                                (tiles--clear-memory-cache)
                                (setq tiles--cache-loaded t)
                                (tiles--ensure-index)))
        (unless (= count (hash-table-count tiles--cache)) (error "Incomplete index"))
        (tiles--save-disk-cache)
        (unless (file-exists-p tiles-cache-file) (error "Cache was not saved"))
        (dolist (reread '(nil t))
          (tiles-benchmark-time
           (if reread "Save after rereading shared cache" "Save unchanged shared cache")
           (lambda ()
             ;; Force the full merge path used after another writer saves.
             (when reread (setq tiles--cache-snapshot nil))
             (setq tiles--cache-dirty t)
             (tiles--save-disk-cache)
             (when tiles--cache-dirty (error "Cache write failed")))))
        (tiles-benchmark-time "Index from persistent cache"
                              (lambda ()
                                (tiles--clear-memory-cache)
                                (setq tiles--cache-loaded nil)
                                (tiles--ensure-index)))
        (tiles-benchmark-time "Strip Org markup, all bodies"
                              (lambda () (mapc #'tiles--strip-org-markup bodies)))
        (tiles-benchmark-time "Strip markup, plain text control"
                              (lambda () (mapc #'tiles--strip-org-markup plain)))
        (let ((files (tiles--get-all-tile-files)))
          (tiles-benchmark-time "Prepare similarity tokens"
                                (lambda ()
                                  (clrhash tiles--content-token-cache)
                                  (mapc #'tiles--file-content-tokens files))))
        (unless (= (ceiling (- count 137) 300) (length (funcall lookup)))
          (error "Unexpected match count"))
        (tiles-benchmark-time "Warm keyword lookup, watches off" lookup 100)
        (let ((page (mapcar #'tiles--parse-note-file
                            (seq-take (tiles--get-all-tile-files) tiles-dashboard-limit))))
          (mapc #'tiles--note-oneline-preview page)
          (tiles-benchmark-time "Warm previews, 50 rows"
                                (lambda () (mapc #'tiles--note-oneline-preview page)) 30))
        (tiles-show-notes)
        (tiles-benchmark-time "Warm dashboard, 50 rows" #'tiles-show-notes 3)
        (setq tiles-watch-files t)
        (tiles--start-file-watch)
        (princ (format "%d watches, mtime fallback: %S\n" (length tiles--file-watches)
                       (bound-and-true-p tiles--check-mtimes)))
        (tiles-benchmark-time "Warm keyword lookup, watches on" lookup 5)
        (let ((buffer-file-name (car (tiles--get-all-tile-files))))
          (tiles-benchmark-time "100,000 disabled archive triplets"
                                (lambda ()
                                  (dotimes (_ 100000)
                                    (tiles--archive-after-save)
                                    (tiles--archive-note buffer-file-name)
                                    (tiles--archive-note-later buffer-file-name)))))
        (when (or tiles--archive-queue tiles--archive-current
                  (> (hash-table-count tiles--archive-scan-timers) 0)
                  (member tiles--warc-file-handler-entry file-name-handler-alist)
                  (member tiles--warc-auto-mode-entry auto-mode-alist))
          (error "Archiving active")))
    (tiles--stop-file-watch)
    (tiles--clear-memory-cache)
    (setq tiles--cache-dirty nil)
    (delete-directory root t)))

;;; tiles-benchmark.el ends here
