;;; tiles-tests.el --- Tests for TILES  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Tests for the notes side of tiles.el (the web archive code has its
;; own, in tiles-warc-tests.el).  Run from the repository root with
;; `make test', or:
;;
;;   emacs -Q --batch -L . -l test/tiles-tests.el -f ert-run-tests-batch-and-exit
;;
;; Each test works in a new temporary notes folder.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'tiles)

(defmacro tiles-test-with-notes (&rest body)
  "Run BODY with `tiles-directory' a new temporary folder.
New notes go in YYYY/MM/ subfolders, and nothing is cached on disk,
watched or archived.  Buffers visiting files in the folder are killed
afterwards, and the folder deleted."
  (declare (indent 0) (debug t))
  `(let* ((dir (file-name-as-directory (make-temp-file "tiles-test" t)))
          (tiles-directory dir)
          (tiles-year-subfolders "%Y/%m")
          (tiles-cache-file nil)
          (tiles-watch-files nil)
          (tiles-archive-urls nil)
          (delete-by-moving-to-trash nil))
     (unwind-protect
         (progn ,@body)
       (dolist (buffer (buffer-list))
         (let ((file (buffer-file-name buffer)))
           (when (and file (string-prefix-p dir (expand-file-name file)))
             (with-current-buffer buffer (set-buffer-modified-p nil))
             (kill-buffer buffer))))
       (delete-directory dir t))))

(defun tiles-test-write (file text)
  "Write TEXT to FILE, making its folder, and return FILE."
  (make-directory (file-name-directory file) t)
  (with-temp-file file (insert text))
  file)

(defun tiles-test-note (name &optional text)
  "Make the note NAME (TYYYYMMDDHHMMSS) where it belongs; return its file.
TEXT is its content, by default a paragraph and the tag misc."
  (tiles-test-write (tiles--note-filepath (concat name ".org"))
                    (or text "A paragraph about *Falcon-9*.\n\nmisc\n")))

(defun tiles-test-outside-file (name content)
  "Make a file NAME holding CONTENT outside the notes; return it."
  (tiles-test-write (expand-file-name name (make-temp-file "tiles-test-src" t)) content))

;;;; Attached files

(ert-deftest tiles-test-attach-directory ()
  "Attachments go in attach/, in the folder where the note belongs."
  (tiles-test-with-notes
    (let ((note (tiles-test-note "T20260924101500")))
      (should (equal (tiles--note-attach-directory note)
                     (expand-file-name "attach/2026/09/T20260924101500/" dir)))
      ;; A note out of place (moved by sync) keeps the same folder.
      (should (equal (tiles--note-attach-directory (expand-file-name "T20260924101500.org" dir))
                     (expand-file-name "attach/2026/09/T20260924101500/" dir)))
      ;; Notes outside `tiles-directory' have none.
      (should-not (tiles--note-attach-directory "/elsewhere/T20260924101500.org")))))

(ert-deftest tiles-test-attach-copies-under-free-names ()
  "A file is copied in, keeping its name, or with -2 when it is taken."
  (tiles-test-with-notes
    (let* ((note (tiles-test-note "T20260924101500"))
           (pdf (tiles-test-outside-file "schedule.pdf" "%PDF-1.4 test"))
           (first (tiles-attach pdf note))
           (second (tiles-attach pdf note)))
      (should (file-exists-p pdf))
      (should (equal (file-name-nondirectory first) "schedule.pdf"))
      (should (equal (file-name-nondirectory second) "schedule-2.pdf"))
      (should (equal (with-temp-buffer (insert-file-contents second) (buffer-string))
                     "%PDF-1.4 test"))
      ;; Hidden files are not attachments.
      (tiles-test-write (expand-file-name ".DS_Store" (tiles--note-attach-directory note)) "x")
      (should (equal (mapcar #'file-name-nondirectory (tiles--note-attachments note))
                     '("schedule-2.pdf" "schedule.pdf")))
      ;; The note itself is untouched.
      (should (equal (with-temp-buffer (insert-file-contents note) (buffer-string))
                     "A paragraph about *Falcon-9*.\n\nmisc\n"))
      (should-error (tiles-attach (file-name-directory pdf) note) :type 'user-error))))

(ert-deftest tiles-test-attach-holds-no-notes ()
  "A file attached under a note's name is never taken for a note."
  (tiles-test-with-notes
    (let* ((note (tiles-test-note "T20260924101500"))
           (lookalike (tiles-test-outside-file "T20250101000000.org" "Not a note.\n\nmisc\n")))
      (tiles-attach lookalike note)
      (should (equal (tiles--get-all-tile-files) (list note)))
      ;; A new folder in attach/ is not a new note folder.
      (let ((tiles--index-complete t))
        (tiles--handle-file-event
         (list nil 'created (directory-file-name (tiles--note-attach-directory note))))
        (should tiles--index-complete)))))

(ert-deftest tiles-test-attach-listed-below-the-note ()
  "Attachments are listed below the note, with archiving off, and never saved."
  (tiles-test-with-notes
    (let* ((note (tiles-test-note "T20260924101500"))
           (image (tiles-test-outside-file "pad-39A.jpg" "JPEG")))
      (tiles-attach image note)
      (with-current-buffer (find-file-noselect note)
        (should tiles--archive-list)
        (goto-char (point-max))
        (should (search-backward "pad-39A.jpg" nil t))
        (should (equal (get-text-property (point) 'tiles-attachment)
                       (expand-file-name "pad-39A.jpg" (tiles--note-attach-directory note))))
        ;; Attaching to a visited note shows the new file at once.
        (tiles-attach (tiles-test-outside-file "orbit.pdf" "%PDF") note)
        (goto-char (point-max))
        (should (search-backward "orbit.pdf" nil t))
        ;; Saving writes the note, not the list.
        (goto-char (point-min))
        (insert "Edited. ")
        (save-buffer))
      (should (equal (with-temp-buffer (insert-file-contents note) (buffer-string))
                     "Edited. A paragraph about *Falcon-9*.\n\nmisc\n")))))

(ert-deftest tiles-test-archive-list-prefixes ()
  "Archived pages are listed after \"URL: \", attached files after \"FILE: \"."
  (tiles-test-with-notes
    (let* ((note (tiles-test-note "T20260924101500"))
           (archive (expand-file-name "T20260924101500a.warc.gz"
                                      (tiles--note-archive-directory note)))
           (tiles-archive-urls t))
      (tiles-attach (tiles-test-outside-file "scan.pdf" "%PDF") note)
      (cl-letf (((symbol-function 'tiles--note-archives) (lambda (_) (list archive)))
                ((symbol-function 'tiles-warc-archived-urls)
                 (lambda (_) '("https://www.nasa.gov/news-release/launch"))))
        (let ((text (tiles--archive-list-text note)))
          (should (equal text "URL: www.nasa.gov/news-release/launch\nFILE: scan.pdf\n"))
          ;; RET works on the whole line, the prefix included.
          (should (equal (get-text-property 0 'tiles-archive text) archive))
          (should (get-text-property (- (length text) 3) 'tiles-attachment text))
          (should (get-text-property (string-search "FILE" text) 'tiles-attachment text)))))))

(ert-deftest tiles-test-attach-open ()
  "RET on an attached file opens it with `org-open-file'."
  (tiles-test-with-notes
    (let* ((note (tiles-test-note "T20260924101500"))
           (attached (tiles-attach (tiles-test-outside-file "scan.pdf" "%PDF") note))
           opened)
      (with-current-buffer (find-file-noselect note)
        (goto-char (point-max))
        (search-backward "scan.pdf")
        (cl-letf (((symbol-function 'org-open-file) (lambda (file &rest _) (setq opened file))))
          (tiles-open-archive))
        (should (equal opened attached))
        (goto-char (point-min))
        (should-error (tiles-open-archive) :type 'user-error)))))

(ert-deftest tiles-test-attach-follows-a-renamed-note ()
  "When a note's date changes, its attachments move with it."
  (tiles-test-with-notes
    (let* ((note (tiles-test-note "T20260924101500"))
           (old-dir (tiles--note-attach-directory note))
           (new-note (tiles--note-filepath "T20261125090000.org")))
      (tiles-attach (tiles-test-outside-file "scan.pdf" "%PDF") note)
      (tiles--rename-note note new-note)
      (should-not (file-exists-p old-dir))
      (should (equal (tiles--note-attach-directory new-note)
                     (expand-file-name "attach/2026/11/T20261125090000/" dir)))
      (should (equal (mapcar #'file-name-nondirectory (tiles--note-attachments new-note))
                     '("scan.pdf"))))))

(ert-deftest tiles-test-attach-deleted-with-the-note ()
  "Deleting a note from the dashboard deletes its attachments too."
  (tiles-test-with-notes
    (let* ((note (tiles-test-note "T20260924101500"))
           (attach-dir (tiles--note-attach-directory note)))
      (tiles-attach (tiles-test-outside-file "scan.pdf" "%PDF") note)
      (with-temp-buffer
        (insert (propertize "a note line\n" 'tiles-filepath note))
        (goto-char (point-min))
        (let (asked)
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (prompt) (setq asked prompt) t))
                    ((symbol-function 'tiles-show-notes) #'ignore))
            (tiles-notes-delete))
          (should (string-match-p "and its attached file" asked))))
      (should-not (file-exists-p note))
      (should-not (file-exists-p attach-dir)))))

(ert-deftest tiles-test-attach-target-note ()
  "`tiles-attach' attaches to the visited note, or to the dashboard's line."
  (tiles-test-with-notes
    (let ((note (tiles-test-note "T20260924101500")))
      (with-temp-buffer
        (setq major-mode 'tiles-notes-view-mode)
        (insert (propertize "a note line\n" 'tiles-filepath note))
        (goto-char (point-min))
        (should (equal (tiles--attach-target-note) note)))
      (with-current-buffer (find-file-noselect note)
        (should (equal (tiles--attach-target-note) note)))
      (with-temp-buffer
        (should-error (tiles--attach-target-note) :type 'user-error)))))

;;;; Saved cache and background preload

(defmacro tiles-test-with-session (&rest body)
  "Run BODY as a new Emacs session would: nothing in memory yet.
The cache tables are fresh, and `tiles-cache-file' (`cache' in BODY)
keeps its value across sessions nested in the same test."
  (declare (indent 0) (debug t))
  `(let ((tiles--cache (make-hash-table :test 'equal))
         (tiles--tag-index (make-hash-table :test 'equal))
         (tiles--keyword-index (make-hash-table :test 'equal))
         (tiles--file-index-record (make-hash-table :test 'equal))
         (tiles--content-token-cache (make-hash-table :test 'equal))
         (tiles--cache-loaded nil)
         (tiles--cache-dirty nil)
         (tiles--cache-save-timer nil)
         (tiles--index-complete nil)
         (tiles--preload-timer nil)
         (tiles--preload-phase nil)
         (tiles--preload-files nil)
         (tiles--preload-stats nil))
     (unwind-protect
         (progn ,@body)
       (tiles--preload-cancel))))

(defmacro tiles-test-with-cache (&rest body)
  "Run BODY with notes as `tiles-test-with-notes' and a saved cache, `cache'."
  (declare (indent 0) (debug t))
  `(tiles-test-with-notes
     (let* ((cache-dir (make-temp-file "tiles-test-cache" t))
            (cache (expand-file-name "tiles-cache.el" cache-dir))
            (tiles-cache-file cache))
       (unwind-protect
           (progn ,@body)
         (delete-directory cache-dir t)))))

(defun tiles-test-cache-files ()
  "Return the notes saved in `tiles-cache-file', sorted."
  (with-temp-buffer
    (insert-file-contents tiles-cache-file)
    (sort (mapcar #'car (plist-get (read (current-buffer)) :entries)) #'string<)))

(defun tiles-test-preload-run ()
  "Run the background preload to its end, as idle timers would.
Return the number of steps it took after loading the cache."
  (let ((steps 0))
    (tiles--preload-start)
    (while tiles--preload-timer
      (cancel-timer tiles--preload-timer)
      (tiles--preload-step)
      (setq steps (1+ steps)))
    steps))

(ert-deftest tiles-test-cache-survives-a-dashboard-session ()
  "A session that only shows the dashboard keeps every note in the saved cache.
It used to save only the notes of the page it showed."
  (tiles-test-with-cache
    (let ((notes (sort (list (tiles-test-note "T20260924101500")
                             (tiles-test-note "T20261001120000")
                             (tiles-test-note "T20261125090000"))
                       #'string<)))
      (tiles-test-with-session
        (tiles--ensure-index)
        (tiles--save-disk-cache))
      (should (equal (tiles-test-cache-files) notes))
      (tiles-test-with-session
        (let ((tiles-dashboard-limit 1))
          (tiles-show-notes)
          (tiles-notes-quit))
        ;; Nothing changed: the file is left alone.
        (should-not tiles--cache-dirty)
        (tiles--save-disk-cache))
      (should (equal (tiles-test-cache-files) notes))
      ;; A new note read in the next session is added.
      (let ((new (tiles-test-note "T20261202100000")))
        (tiles-test-with-session
          (tiles--parse-note-file new)
          (should tiles--cache-dirty)
          (tiles--save-disk-cache)
          (should-not tiles--cache-dirty))
        (should (equal (tiles-test-cache-files) (sort (cons new notes) #'string<)))))))

(ert-deftest tiles-test-cache-not-saved-before-loading ()
  "Notes in memory are not saved over a cache that was never loaded."
  (tiles-test-with-cache
    (let ((note (tiles-test-note "T20260924101500")))
      (tiles-test-write cache "(:version 1 :entries nil)")
      (tiles-test-with-session
        (puthash note (cons nil (list :content "x")) tiles--cache)
        (setq tiles--cache-dirty t)
        (tiles--save-disk-cache))
      (should (equal (with-temp-buffer (insert-file-contents cache) (buffer-string))
                     "(:version 1 :entries nil)")))))

(ert-deftest tiles-test-cache-round-trip ()
  "Any text a note holds comes back from the saved cache as it was read."
  (tiles-test-with-cache
    (let ((note (let ((coding-system-for-write 'utf-8-unix))
                  (tiles-test-note
                   "T20260924101500"
                   "Lansare de la *Baikonur*: ăîșțâ, 打ち上げ 🚀, «Союз»\n\n&&privat\n\nmisc/lx2026\n")))
          parsed)
      (tiles-test-with-session
        (setq parsed (tiles--parse-note-file note))
        (tiles--save-disk-cache))
      ;; Written in one piece: no temporary file is left next to it.
      (should (equal (directory-files (file-name-directory cache) nil "\\`[^.]")
                     '("tiles-cache.el")))
      (tiles-test-with-session
        (tiles--load-disk-cache-once)
        (should (equal (cdr (gethash note tiles--cache)) parsed))
        (should (equal (gethash "Baikonur" tiles--keyword-index) (list note)))
        ;; Revalidated by mtime: a hit, nothing to save.
        (should (equal (tiles--parse-note-file note) parsed))
        (should-not tiles--cache-dirty)))))

(ert-deftest tiles-test-cache-drops-deleted-notes ()
  "Notes deleted between sessions are dropped from the saved cache."
  (tiles-test-with-cache
    (let ((kept (tiles-test-note "T20260924101500"))
          (gone (tiles-test-note "T20261001120000")))
      (tiles-test-with-session
        (tiles--ensure-index)
        (tiles--save-disk-cache))
      (delete-file gone)
      (tiles-test-with-session
        (tiles--load-disk-cache-once)
        (should-not (gethash gone tiles--cache))
        (should-not (gethash gone tiles--file-index-record))
        (should tiles--cache-dirty)
        (tiles--save-disk-cache))
      (should (equal (tiles-test-cache-files) (list kept))))))

(ert-deftest tiles-test-preload-reads-everything ()
  "The preload loads the saved cache, completes the index, prepares the words."
  (tiles-test-with-cache
    (let ((cached (tiles-test-note "T20260924101500"))
          (uncached (tiles-test-note "T20261001120000" "Second *Starship* note.\n\nmisc\n"))
          (tiles-preload 5))
      (tiles-test-with-session
        (tiles--parse-note-file cached)
        (tiles--save-disk-cache))
      (tiles-test-with-session
        (tiles-test-preload-run)
        (should tiles--index-complete)
        (should-not tiles--preload-phase)
        (should (equal (sort (hash-table-keys tiles--cache) #'string<)
                       (list cached uncached)))
        (should (equal (gethash "Starship" tiles--keyword-index) (list uncached)))
        (should (equal (sort (hash-table-keys tiles--content-token-cache) #'string<)
                       (list cached uncached)))
        (should (member "starship" (cdr (gethash uncached tiles--content-token-cache))))))))

(ert-deftest tiles-test-preload-yields ()
  "The preload does one note per step while input is pending, and still ends."
  (tiles-test-with-notes
    (dotimes (i 5)
      (tiles-test-note (format "T202609241015%02d" i)))
    (let ((tiles-preload 5))
      (tiles-test-with-session
        (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) t)))
          ;; 5 notes, completing the index, 5 notes' words, the end.
          (should (= (tiles-test-preload-run) 12)))
        (should tiles--index-complete)
        (should (= (hash-table-count tiles--content-token-cache) 5))))))

(ert-deftest tiles-test-preload-sees-notes-added-meanwhile ()
  "A note that comes while the preload works is in the index at the end."
  (tiles-test-with-notes
    (tiles-test-note "T20260924101500")
    (let ((tiles-preload 5)
          (tiles--preload-slice 0)
          late)
      (tiles-test-with-session
        (tiles--preload-start)
        (setq late (tiles-test-note "T20261202100000" "Late *Vega* note.\n\nmisc\n"))
        (while tiles--preload-timer
          (cancel-timer tiles--preload-timer)
          (tiles--preload-step))
        (should (equal (gethash "Vega" tiles--keyword-index) (list late)))))))

(ert-deftest tiles-test-preload-off ()
  "No preload when `tiles-preload' is nil, in batch mode, or after a clear."
  (tiles-test-with-notes
    (tiles-test-note "T20260924101500")
    (tiles-test-with-session
      (let ((tiles-preload nil))
        (tiles--preload-start)
        (should-not tiles--preload-phase)
        (should (= (hash-table-count tiles--cache) 0)))
      ;; Idle timers never run in batch mode, so none is set.
      (let ((tiles-preload 5))
        (tiles--preload-schedule)
        (should-not tiles--preload-timer)
        (let ((tiles--preload-slice 0))
          (tiles--preload-start))
        (should tiles--preload-timer)
        (tiles--clear-memory-cache)
        (should-not tiles--preload-timer)
        (should-not tiles--preload-phase)))))

(provide 'tiles-tests)
;;; tiles-tests.el ends here
