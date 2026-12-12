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
          ;; The exit hook runs after the temporary directory is gone.
          (tiles--cache-loaded nil)
          (tiles--cache-snapshot nil)
          (tiles--cache-dirty nil)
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

(defun tiles-test-read (file)
  "Return the contents of FILE on disk, ignoring visiting buffers."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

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

(ert-deftest tiles-test-attach-short-copy ()
  "A failed attachment copy never publishes a fragment."
  (tiles-test-with-notes
    (let ((note (tiles-test-note "T20261011120020"))
          (source (tiles-test-write (expand-file-name "source.pdf" dir) "Original"))
          attempted)
      (cl-letf (((symbol-function 'copy-file)
                 (lambda (_source target &rest _)
                   (setq attempted target)
                   (tiles-test-write target "Partial")
                   (signal 'file-error '("No space left on device")))))
        (should-error (tiles-attach source note) :type 'file-error))
      (should attempted)
      (should-not (file-exists-p attempted))
      (should-not (tiles--note-attachments note))
      (should (equal (tiles-test-read source) "Original")))))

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
          (should (string-search (file-name-nondirectory note) asked))
          (should-not (string-search "A paragraph" asked))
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
         (tiles--preview-cache (make-hash-table :test 'eq :weakness 'key))
         (tiles--cache-loaded nil)
         (tiles--cache-snapshot nil)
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

(ert-deftest tiles-test-cache-reuse-and-replacement ()
  "Only reread the cache after a replacement, preserving the other writer's notes."
  (tiles-test-with-cache
    (tiles-test-with-session
      (let ((a (tiles-test-note "T20261011120020"))
            (b (tiles-test-note "T20261011120021"))
            (read-record (symbol-function 'tiles--read-record))
            (reads 0))
        (tiles--parse-note-file a)
        (tiles--save-disk-cache)
        (cl-letf (((symbol-function 'tiles--read-record)
                   (lambda (path) (cl-incf reads) (funcall read-record path))))
          (tiles-test-write a "Changed *orbit*.\n\nmisc/misc\n")
          (tiles--reindex-file a)
          (should (equal (gethash "misc" tiles--tag-index) (list a)))
          (tiles--save-disk-cache)
          (should (zerop reads))
          (let ((mtime (file-attribute-modification-time (file-attributes cache))))
            (tiles-test-with-session
              (tiles--parse-note-file b)
              (tiles--save-disk-cache)
              (should (= reads 1)))
            (set-file-times cache mtime))
          (tiles--reindex-file a)
          (tiles--save-disk-cache)
          (should (= reads 2))
          (should-not (gethash b tiles--cache))
          (should (equal (tiles-test-cache-files) (list a b)))
          (delete-file a)
          (tiles--evict-file a)
          (tiles--save-disk-cache)
          (should (= reads 2))
          (should (equal (tiles-test-cache-files) (list b)))
          (tiles--clear-memory-cache)
          (should-not tiles--cache-snapshot))))))

(ert-deftest tiles-test-cache-overlapping-sessions ()
  "The older writer preserves another session's additions and edits."
  (tiles-test-with-cache
    (let ((a (tiles-test-note "T20261011120020"))
          (b (tiles-test-note "T20261011120021"))
          (gone (tiles-test-note "T20261011120022"))
          (added (tiles-test-note "T20261011120023")))
      (tiles-test-with-session
        (mapc #'tiles--parse-note-file (list a b gone))
        (tiles-test-with-session
          (tiles-test-write b "Changed *orbit*.\n\nmission\n")
          (set-file-times b (time-subtract (current-time) 60))
          (delete-file gone)
          (mapc #'tiles--parse-note-file (list b added))
          (tiles--save-disk-cache))
        (let ((create-lockfiles nil))
          (tiles--save-disk-cache))
        (should-not tiles--cache-dirty))
      (should (equal (tiles-test-cache-files) (list a b added)))
      (tiles-test-with-session
        (tiles--load-disk-cache-once)
        (should (equal (gethash "mission" tiles--tag-index) (list b)))
        (should (equal (gethash "orbit" tiles--keyword-index) (list b)))
        (dolist (file (list a b added))
          (delete-file file)
          (tiles--evict-file file))
        (tiles--save-disk-cache)
        (should-not (tiles-test-cache-files))))))

(ert-deftest tiles-test-corrupt-cache-rebuilds ()
  "Truncation, altered text and malformed records never enter the index."
  (tiles-test-with-cache
    (let ((file (tiles-test-note "T20261011120020")))
      (tiles-test-with-session
        (tiles--ensure-index)
        (tiles--save-disk-cache))
      (let ((valid (tiles-test-read cache)))
        (dolist (broken (list "" (substring valid 0 (/ (length valid) 2))
                              (replace-regexp-in-string "Falcon" "Broken" valid)
                              (concat valid "extra") nil))
          (if broken (tiles-test-write cache broken)
            (tiles--write-record cache (list :version tiles--cache-version
                                             :entries (list (list file '(0 0) :tags 12)))))
          (tiles-test-with-session
            (tiles--load-disk-cache-once)
            (should-not (gethash file tiles--cache))
            (tiles--ensure-index)
            (should (equal (gethash "Falcon 9" tiles--keyword-index) (list file)))
            (tiles--save-disk-cache)
            (should-not tiles--cache-dirty))
          (tiles-test-with-session
            (tiles--load-disk-cache-once)
            (should (equal (gethash "misc" tiles--tag-index) (list file)))
            (should-not tiles--cache-dirty)))))))

(ert-deftest tiles-test-cache-read-denied ()
  "If the shared cache cannot be read, a writer does not overwrite it."
  (tiles-test-with-cache
    (tiles-test-with-session
      (let ((read-file (symbol-function 'insert-file-contents)))
        (tiles-test-note "T20261011120020")
        (tiles--ensure-index)
        (tiles-test-write cache "Preserve this")
        (cl-letf (((symbol-function 'insert-file-contents)
                   (lambda (path &rest args)
                     (if (equal path cache) (signal 'file-error '("Permission denied"))
                       (apply read-file path args)))))
          (tiles--save-disk-cache))
        (should tiles--cache-dirty)
        (should (equal (tiles-test-read cache) "Preserve this"))))))

(ert-deftest tiles-test-cache-contention-and-write-failure ()
  "A busy writer or failed replacement leaves the old cache and allows retry."
  (tiles-test-with-cache
    (tiles-test-with-session
      (let ((a (tiles-test-note "T20261011120020"))
            (b (tiles-test-note "T20261011120021")))
        (tiles--parse-note-file a)
        (tiles--save-disk-cache)
        (tiles--parse-note-file b)
        (cl-letf (((symbol-function 'file-locked-p) (lambda (_) "another writer"))
                  ((symbol-function 'sleep-for) #'ignore))
          (tiles--save-disk-cache))
        (should tiles--cache-dirty)
        (should (equal (tiles-test-cache-files) (list a)))
        (cl-letf (((symbol-function 'rename-file) (lambda (&rest _) (error "Write failed"))))
          (tiles--save-disk-cache))
        (should tiles--cache-dirty)
        (should (equal (tiles-test-cache-files) (list a)))
        (should (equal (directory-files cache-dir nil directory-files-no-dot-files-regexp)
                       '("tiles-cache.el")))
        (tiles--save-disk-cache)
        (should-not tiles--cache-dirty)
        (should (equal (tiles-test-cache-files) (list a b)))))))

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

(ert-deftest tiles-test-archive-off-skips-work ()
  "Disabled archiving skips discovery, archive reads and delayed scans."
  (tiles-test-with-notes
    (tiles-test-with-session
      (let ((file (tiles-test-note "T20261011120020" "See https://example.test/\n\nmisc\n"))
            (tiles--archive-scan-timers (make-hash-table :test 'equal))
            (tiles--archive-queue nil)
            (tiles--archive-current nil)
            (calls 0))
        (cl-letf (((symbol-function 'tiles--note-urls) (lambda (_) (cl-incf calls) nil))
                  ((symbol-function 'tiles--note-archives) (lambda (_) (cl-incf calls) nil))
                  ((symbol-function 'tiles--archive-next) (lambda () (cl-incf calls))))
          (tiles--ensure-index)
          (tiles--archive-note file)
          (tiles--archive-note-later file)
          (with-current-buffer (find-file-noselect file)
            (goto-char (point-min))
            (insert "Edited. ")
            (save-buffer)))
        (should (zerop calls))
        (should (zerop (hash-table-count tiles--archive-scan-timers)))
        (should-not tiles--archive-queue)
        (should-not (member tiles--warc-file-handler-entry file-name-handler-alist))
        (should-not (member tiles--warc-auto-mode-entry auto-mode-alist))
        (should-not (file-exists-p (tiles--archive-directory)))))))

(ert-deftest tiles-test-rename-rollback ()
  "Restore note, archives and a partial attachment merge without overwriting."
  (tiles-test-with-notes
    (tiles-test-with-session
      (let* ((old (tiles-test-note "T20261011120020"))
             (new (tiles--note-filepath "T20261111120020.org"))
             (old-dir (tiles--note-attach-directory old))
             (new-dir (tiles--note-attach-directory new))
             (archive (tiles-test-write (tiles--new-archive-file old) "archive"))
             (a (tiles-test-write (expand-file-name "a.pdf" old-dir) "first"))
             (b (tiles-test-write (expand-file-name "b.pdf" old-dir) "second"))
             (other (tiles-test-write (expand-file-name "a.pdf" new-dir) "existing"))
             (hidden (tiles-test-write (expand-file-name ".hidden" old-dir) "hidden"))
             (rename (symbol-function 'rename-file))
             (tiles--archive-queue (list (cons old "https://example.test")))
             (tiles--archive-results (make-hash-table :test 'equal)))
        (puthash old 'done tiles--archive-results)
        (tiles--ensure-index)
        (with-current-buffer (find-file-noselect old)
          (goto-char (point-min))
          (insert "Unsaved. ")
          (cl-letf (((symbol-function 'rename-file)
                     (lambda (from to &optional ok)
                       (if (equal from b)
                           (signal 'file-error '("Cannot move attachment"))
                         (funcall rename from to ok)))))
            (should-error (tiles--rename-note old new) :type 'file-error))
          (should (equal buffer-file-name old))
          (should (buffer-modified-p))
          (should (string-prefix-p "Unsaved. " (buffer-string))))
        (should (file-exists-p old))
        (should-not (file-exists-p new))
        (should (equal (tiles-test-read archive) "archive"))
        (should-not (tiles--note-archives new))
        (should (equal (tiles-test-read a) "first"))
        (should (equal (tiles-test-read b) "second"))
        (should (equal (tiles-test-read other) "existing"))
        (should (equal (tiles-test-read hidden) "hidden"))
        (should (equal (tiles--note-attachments new) (list other)))
        (should (equal (gethash "misc" tiles--tag-index) (list old)))
        (should (equal (caar tiles--archive-queue) old))
        (should (eq (gethash old tiles--archive-results) 'done))
        ;; Retrying successfully should commit every part exactly once.
        (tiles--rename-note old new)
        (should (equal (tiles-test-read other) "existing"))
        (should (equal (tiles-test-read (expand-file-name "a-2.pdf" new-dir)) "first"))
        (should (equal (tiles-test-read (expand-file-name ".hidden" new-dir)) "hidden"))
        (should (equal (gethash "misc" tiles--tag-index) (list new)))
        (should (equal (caar tiles--archive-queue) new))
        (should (eq (gethash new tiles--archive-results) 'done))))))

;;;; Private paragraphs and generated text

(ert-deftest tiles-test-private-blank-lines ()
  "Whitespace on blank lines does not make private text public."
  (tiles-test-with-notes
    (tiles-test-with-session
      (let* ((file (tiles-test-note "T20261011120020"
                                    "Public\n \t\n  && *hidden*\ncontinued\n\t\n\nLast\n\nmisc\n"))
             (data (tiles--parse-note-file file))
             (content (plist-get data :content))
             (tiles-preview-raw nil))
        (should (equal (tiles--extract-private-paragraphs content) '("*hidden*\ncontinued")))
        (should (string-search "&Public" (tiles--render-note-line file)))
        (should-not (plist-get data :keywords))
        (should-not (member "hidden" (tiles--file-content-tokens file)))
        (with-temp-buffer
          (org-dblock-write:tiles-files nil)
          (should (equal (buffer-string) "Public\n\nLast\n")))))))

(ert-deftest tiles-test-private-keywords-in-old-cache ()
  "Discard keywords indexed by the old parser even when the mtime matches."
  (tiles-test-with-cache
    (let* ((file (tiles-test-note "T20261011120020" "Public\n \n&& *secret*\n\nmisc\n"))
           (mtime (file-attribute-modification-time (file-attributes file))))
      (tiles-test-write cache
                        (prin1-to-string
                         (list :version 1 :entries
                               (list (list file mtime :tags '("misc") :keywords '("secret"))))))
      (tiles-test-with-session
        (tiles--ensure-index)
        (should (equal (list file) (gethash "misc" tiles--tag-index)))
        (should-not (gethash "secret" tiles--keyword-index))))))

(ert-deftest tiles-test-doi-preserves-private-paragraph ()
  "Even inside the && prefix or on a continuation, keep the paragraph whole."
  (tiles-test-with-notes
    (let* ((body "Public\n \n  && secret\ncontinued here")
           (tail "\n\nLast\n\nmisc\n")
           (file (tiles-test-note "T20261011120020" (concat body tail))))
      (with-current-buffer (find-file-noselect file)
        (dolist (prefix '("&" "sec" "secret\n" "continued"))
          (goto-char (point-min))
          (search-forward prefix)
          (cl-letf (((symbol-function 'tiles--doi-reference) (lambda (_) "Reference")))
            (let ((doi (tiles-attach-doi "10.1234/abc")))
              (should (looking-back "Reference" nil))
              (should (equal (tiles-test-read file) (concat body "\n\n" doi tail)))
              (should (equal (tiles--strip-private-paragraphs
                              (plist-get (tiles--parse-note-file-uncached file) :content))
                             "Public\n\nLast"))))
          (tiles-test-write file (concat body tail))
          (revert-buffer t t))))))

(ert-deftest tiles-test-similar-never-saved ()
  "A reference saved with similar notes visible writes only note text."
  (tiles-test-with-notes
    (tiles-test-with-session
      (let* ((text "A shared thought.\n\nmisc")
             (file (tiles-test-note "T20261011120020" text)))
        (tiles-test-note "T20261011120021" "Another shared paragraph.\n\nother\n")
        (tiles-test-note "T20261011120022" "Unrelated.\n\nthird\n")
        (with-current-buffer (find-file-noselect file)
          (read-only-mode 1)
          (tiles-readonly-mode 1)
          (tiles-show-similar)
          (should (string-search "Another shared" (buffer-string)))
          (should-not (buffer-modified-p))
          (should (equal (tiles--note-text file) text))
          (tiles-show-similar)
          (should (equal (buffer-string) text))
          (tiles-show-similar)
          (goto-char (point-max))
          (cl-letf (((symbol-function 'tiles--doi-reference) (lambda (_) "Reference")))
            (let ((doi (tiles-attach-doi "10.1234/abc")))
              (should (equal (tiles-test-read file)
                             (concat "A shared thought.\n\n" doi "\n\nmisc")))))
          (revert-buffer t t)
          (should-not tiles--similar-region)
          (should (equal (plist-get (tiles--parse-note-file file) :tags) '("misc"))))))))

(ert-deftest tiles-test-similar-and-attachments ()
  "Both lists stay out of saves and Org exports, even after resetting Org mode."
  (require 'ox-ascii)
  (tiles-test-with-notes
    (let ((file (tiles-test-note "T20261011120020" "First.\n\nmisc\n"))
          (other (tiles-test-note "T20261011120021" "Second.\n\nother\n")))
      (tiles-attach (tiles-test-outside-file "scan.pdf" "scan") file)
      (with-current-buffer (find-file-noselect file)
        (cl-letf (((symbol-function 'tiles--similar-notes) (lambda (_) (list (cons 1 other)))))
          (tiles-show-similar))
        (org-mode)
        (should (string-search "FILE: scan.pdf" (buffer-string)))
        (should (string-search "Second." (buffer-string)))
        (goto-char (point-min))
        (insert "Edited. ")
        (save-buffer)
        (should (equal (tiles-test-read file) "Edited. First.\n\nmisc\n"))
        (let ((export (org-export-as 'ascii nil nil t)))
          (should (string-search "First." export))
          (should-not (string-search "scan.pdf" export))
          (should-not (string-search "Second." export)))))))

(ert-deftest tiles-test-private-org-export ()
  "Direct Org exports omit whole private paragraphs, even in a region."
  (require 'ox-ascii)
  (require 'ox-html)
  (tiles-test-with-notes
    (let* ((body "&& Secret one\n\nPublic.\n \t\n  && Secret two\nContinuation.\n\nLast.\n\nmisc\n")
           (file (tiles-test-note "T20261011120020" body)))
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-min))
        (insert "  ")
        (dolist (backend '(ascii html))
          (let ((export (org-export-as backend nil nil t)))
            (should (string-search "Public." export))
            (should (string-search "Last." export))
            (should-not (string-search "Secret" export))
            (should-not (string-search "Continuation" export))))
        (save-restriction
          (goto-char (point-min))
          (search-forward "Secret two\n")
          (narrow-to-region (point) (point-max))
          (let ((export (org-export-as 'ascii nil nil t)))
            (should (string-search "Last." export))
            (should-not (string-search "Continuation" export))))
        (should (equal (buffer-string) (concat "  " body)))
        (should (buffer-modified-p))
        (should (equal (tiles-test-read file) body)))
      (dolist (name '("ordinary.org" "attach/T20261011120020.org"
                      "warc/T20261011120020.org"))
        (with-current-buffer (find-file-noselect (tiles-test-write (expand-file-name name dir) body))
          (should (string-search "Secret" (org-export-as 'ascii nil nil t))))))))

(defvar org-export-async-init-file)

(ert-deftest tiles-test-private-async-export ()
  "The subprocess needs no TILES setup and never receives private text."
  (require 'ox-ascii)
  (tiles-test-with-notes
    (let* ((body "Public.\n\n  && Secret.\nContinuation.\n\nLast.\n\nmisc\n")
           (file (tiles-test-note "T20261011120020" body))
           (org-export-async-init-file
            (tiles-test-write (expand-file-name "async-init.el" dir)
                              "(require 'ox-ascii)\n"))
           result)
      (tiles-test-write (expand-file-name "scan.pdf" (tiles--note-attach-directory file)) "PDF")
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-min))
        (insert "Edited. ")
        (should (string-search "scan.pdf" (buffer-string)))
        (search-forward "Secret.\n")
        (let ((original (buffer-string)))
          (save-restriction
            (narrow-to-region (point) (point-max))
            (org-export-async-start
             (lambda (value) (setq result value))
             '(list (featurep 'tiles)
                    (save-restriction (widen) (buffer-string))
                    (org-export-as 'ascii nil nil t)))
            (let ((deadline (+ (float-time) 15)))
              (while (and (not result) (< (float-time) deadline))
                (accept-process-output nil 0.05))))
          (should result)
          (should-not (car result))
          (should (string-search "Edited. Public." (cadr result)))
          (should (string-search "Last." (caddr result)))
          (should-not (string-search "Public." (caddr result)))
          (dolist (text (cdr result))
            (dolist (secret '("Secret." "Continuation." "scan.pdf"))
              (should-not (string-search secret text))))
          (should (equal (buffer-string) original))
          (should (buffer-modified-p))
          (should (equal body (tiles-test-read file))))))))

(ert-deftest tiles-test-list-rename-preflight ()
  "An unsaved last match stops the entire rename.  Clean buffers refresh."
  (dolist (type '(tag keyword))
    (tiles-test-with-notes
      (tiles-test-with-session
        (let* ((body "A *Falcon-9*.\n\nmisc\n")
               (item (if (eq type 'tag) "misc" "Falcon 9"))
               (index (if (eq type 'tag) tiles--tag-index tiles--keyword-index))
               (a (tiles-test-note "T20261011120020" body))
               (b (tiles-test-note "T20261011120021" body)))
          (tiles--ensure-index)
          (let ((last (find-file-noselect (car (last (gethash item index))))))
            (with-current-buffer last
              (goto-char (point-min))
              (insert "Draft. "))
            (with-temp-buffer
              (setq-local tiles--list-type type)
              (insert "[2] " item)
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Launch")))
                (should-error (tiles-list-rename) :type 'user-error)
                (should (equal (tiles-test-read a) body))
                (should (equal (tiles-test-read b) body))
                (with-current-buffer last
                  (should (buffer-modified-p))
                  (should (equal (buffer-string) (concat "Draft. " body)))
                  (save-buffer))
                (tiles-list-rename)))
            (should (= (length (gethash "Launch" index)) 2))
            (should-not (gethash item index))
            (with-current-buffer last
              (should-not (buffer-modified-p))
              (should (equal (buffer-string) (tiles-test-read buffer-file-name)))
              (should (string-search "Launch" (buffer-string)))
              (should (string-prefix-p "Draft. " (buffer-string))))))))))

(ert-deftest tiles-test-bulk-rename-unicode-and-permissions ()
  "Preserve file permissions and line endings when renaming a tag."
  (tiles-test-with-notes
    (tiles-test-with-session
      (let ((file (let ((coding-system-for-write 'utf-8-dos))
                    (tiles-test-note "T20261112130720" "Café.\n\nmisc\n"))))
        (set-file-modes file #o600)
        (should (= (tiles--bulk-rename (list file) 'tag "misc" "București") 1))
        (should (= #o600 (file-modes file)))
        (with-temp-buffer
          (insert-file-contents-literally file)
          (should (equal (decode-coding-string (buffer-string) 'utf-8-unix)
                         "Café.\r\n\r\nBucurești\r\n")))))))

(ert-deftest tiles-test-bulk-rename-aborts ()
  "A quit or permission error on the second note rolls back the first."
  (dolist (failure '(quit file-error))
    (tiles-test-with-notes
      (tiles-test-with-session
        (let* ((body "A *Falcon-9*.\n\nmisc\n")
               (a (tiles-test-note "T20261011120020" body))
               (b (tiles-test-note "T20261011120021" body))
               (move (symbol-function 'rename-file))
               interrupted)
          (tiles--ensure-index)
          (cl-letf (((symbol-function 'rename-file)
                     (lambda (from to &optional ok)
                       (if (equal (file-name-nondirectory from) "1.after")
                           (progn
                             (setq interrupted (tiles-test-read a))
                             (signal failure '("Permission denied")))
                         (funcall move from to ok)))))
            (should (eq failure
                        (condition-case err
                            (tiles--bulk-rename (list a b) 'tag "misc" "work")
                          ((quit file-error) (car err))))))
          (should (string-search "work" interrupted))
          (should (equal (tiles-test-read a) body))
          (should (equal (tiles-test-read b) body))
          (should-not (file-exists-p (tiles--rename-directory)))
          (should (= (length (tiles--files-matching-tag-query '(("misc")))) 2))
          (should-not (gethash "work" tiles--tag-index)))))))

(ert-deftest tiles-test-bulk-rename-recover-after-restart ()
  "Recovery can be retried, preserves later edits and restores exact bytes."
  (tiles-test-with-notes
    (let* ((body "A *Falcon-9*.\n\nmisc\n")
           (a (tiles-test-note "T20261011120020" body))
           (b (tiles-test-note "T20261011120021" body))
           (move (symbol-function 'rename-file))
           (dir (tiles--rename-directory)))
      (tiles-test-with-session
        (cl-letf (((symbol-function 'rename-file)
                   (lambda (from to &optional ok)
                     (if (member (file-name-nondirectory from) '("1.after" "0.before"))
                         (signal 'file-error '("Unavailable"))
                       (funcall move from to ok)))))
          (should-error (tiles--bulk-rename (list a b) 'keyword "Falcon 9" "Starship")
                        :type 'user-error)))
      (tiles-test-with-session
        (should (file-exists-p (expand-file-name "pending" dir)))
        (should (equal (tiles-test-read a) "A *Starship*.\n\nmisc\n"))
        (should-error (tiles--bulk-rename (list b) 'tag "misc" "work") :type 'user-error)
        (tiles-test-write a "Edited later.\n\nmisc\n")
        (should-error (tiles-recover-rename) :type 'user-error)
        (should (equal (tiles-test-read a) "Edited later.\n\nmisc\n"))
        (should (file-exists-p (expand-file-name "0.before" dir)))
        (tiles-test-write a "A *Starship*.\n\nmisc\n")
        (tiles-recover-rename)
        (should (equal (tiles-test-read a) body))
        (should (equal (tiles-test-read b) body))
        (should-not (file-exists-p dir))
        (should-not (gethash "Starship" tiles--keyword-index))))))

(ert-deftest tiles-test-disk-full ()
  "Partial writes never replace a note, publish a fragment or discard a draft."
  (tiles-test-with-notes
    (tiles-test-with-session
      (let* ((body "An original.\n\nmisc\n")
             (file (tiles-test-note "T20261011120020" body))
             (write (symbol-function 'write-region)))
        (cl-letf (((symbol-function 'write-region)
                   (lambda (_beg _end path &rest _)
                     (funcall write "Partial" nil path nil 'silent)
                     (signal 'file-error (list "No space left on device" path)))))
          (with-temp-buffer
            (insert "New draft.\n\nwork\n")
            (should-error (tiles-capture-save) :type 'file-error)
            (should (equal (buffer-string) "New draft.\n\nwork\n")))
          (should-error (tiles--note-add-paragraph file "&& Reference") :type 'file-error)
          (should-error (tiles--bulk-rename (list file) 'tag "misc" "work") :type 'file-error))
        (should (equal (tiles-test-read file) body))
        (should (equal (tiles--get-all-tile-files) (list file)))
        (should-not (file-exists-p (tiles--rename-directory)))
        (should-not (directory-files-recursively tiles-directory "^\\.tiles-"))))))

;;;; Capture and date changes

(ert-deftest tiles-test-new-resumes-capture ()
  "Starting capture again preserves the draft and the editing position."
  (skip-unless (not (get-buffer "*TILES New Note*")))
  (tiles-test-with-notes
    (save-window-excursion
      (tiles-new)
      (let ((draft (current-buffer)))
        (unwind-protect
            (progn
              (insert "Unfinished")
              (switch-to-buffer (other-buffer))
              (tiles-new)
              (should (eq (current-buffer) draft))
              (should tiles-capture-mode)
              (should (equal (buffer-string) "Unfinished\n\n"))
              (should (looking-back "Unfinished" nil)))
          (kill-buffer draft))))))

(ert-deftest tiles-test-change-date ()
  "Invalid dates leave the original note intact and the default keeps seconds."
  (tiles-test-with-notes
    (let ((note (tiles-test-note "T20260924101527")))
      (with-temp-buffer
        (insert (propertize "a note line\n" 'tiles-filepath note))
        (goto-char (point-min))
        (cl-letf (((symbol-function 'tiles-show-notes) #'ignore))
          (dolist (date '("2026-9-24 10:15" "2026-02-29 10:15" "2026-09-24 24:00"
                          "2026-09-24 10:60" "2026-09-24 10:15:61" "2026-09-24 10:xx"))
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) date)))
              (should-error (tiles-notes-change-date) :type 'user-error)
              (should (file-exists-p note))))
          (cl-letf (((symbol-function 'read-string) (lambda (_ initial &rest _) initial)))
            (tiles-notes-change-date)
            (should (file-exists-p note)))
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "2028-02-29 12:45")))
            (tiles-notes-change-date)
            (should (equal (tiles--get-all-tile-files)
                           (list (tiles--note-filepath "T20280229124500.org"))))))))))

;;;; Updating notes and their indices

(ert-deftest tiles-test-index-file-events ()
  "A sync edit can change the tags and keywords without changing the mtime."
  (tiles-test-with-notes
    (tiles-test-with-session
      (let* ((file (tiles-test-note "T20261011120020"))
             (mtime (file-attribute-modification-time (file-attributes file))))
        (tiles--ensure-index)
        (tiles--file-content-tokens file)
        (tiles-test-write file "A *Vega* launch.\n\nspace\n")
        (set-file-times file mtime)
        (tiles--handle-file-event (list nil 'changed file))
        (should-not (tiles--files-matching-tag-query '(("misc"))))
        (should-not (gethash "Falcon 9" tiles--keyword-index))
        (should (equal (gethash "Vega" tiles--keyword-index) (list file)))
        (should (member "vega" (tiles--file-content-tokens file)))
        (delete-file file)
        (tiles--handle-file-event (list nil 'changed file))
        (should-not (gethash "space" tiles--tag-index))
        (should-not (gethash file tiles--file-index-record))))))

(ert-deftest tiles-test-index-missed-write ()
  "An indexed search checks for in-place writes on directory-only backends."
  (tiles-test-with-notes
    (tiles-test-with-session
      (let ((file (tiles-test-note "T20261011120020")))
        (tiles--ensure-index)
        (let ((tiles-watch-files t)
              (tiles--check-mtimes t))
          (tiles-test-write file "A *probe*.\n\nmission\n")
          (set-file-times file (time-subtract (current-time) 60))
          (should (equal (tiles--files-matching-tag-query '(("mission"))) (list file)))
          (should-not (gethash "Falcon 9" tiles--keyword-index))
          (should (equal (gethash "probe" tiles--keyword-index) (list file))))))))

(ert-deftest tiles-test-batched-mtime-checks ()
  "Scan nested notes without sorting the tree, and catch edits between queries."
  (tiles-test-with-notes
    (tiles-test-with-session
      (let ((file (tiles-test-note "T20261011120020")))
        (tiles--ensure-index)
        (let ((tiles-watch-files t)
              (tiles--check-mtimes t)
              (added (tiles-test-note "T20271110121314" "Fresh.\n\nnew\n")))
          (tiles-test-write (expand-file-name "attach/T20271111121314.org" dir)
                            "Attachment.\n\nskip\n")
          (tiles-test-write (expand-file-name "warc/T20271112121314.org" dir)
                            "Archive.\n\nskip\n")
          (cl-letf (((symbol-function 'tiles--get-all-tile-files)
                     (lambda () (ert-fail "Redundant sorted directory scan"))))
            (should (equal (tiles--files-matching-tag-query '(("new"))) (list added)))
            (should-not (gethash "skip" tiles--tag-index))
            (tiles-test-write file "*First* update.\n\nupdates\n")
            (set-file-times file (time-subtract (current-time) 120))
            (should (equal (tiles--files-matching-keyword-query '(((nil . "First")))) (list file)))
            (tiles-test-write file "*Second* update.\n\nupdates\n")
            (set-file-times file (time-subtract (current-time) 60))
            (should (equal (tiles--files-matching-keyword-query '(((nil . "Second")))) (list file)))
            (should-not (gethash "First" tiles--keyword-index)))
          (delete-file added)
          (cl-letf (((symbol-function 'tiles--start-file-watch) #'ignore))
            (should-not (tiles--files-matching-tag-query '(("new")))))
          (should-not (gethash added tiles--cache)))))))

(ert-deftest tiles-test-index-without-watches ()
  "Captures, saves and date changes update search without file notifications."
  (tiles-test-with-notes
    (tiles-test-with-session
      (tiles--ensure-index)
      (tiles--quick-save "A *launch*." "space")
      (let ((file (car (tiles--get-all-tile-files)))
            (new (tiles--note-filepath "T20240802120000.org")))
        (should (equal (gethash "space" tiles--tag-index) (list file)))
        (with-current-buffer (find-file-noselect file)
          (erase-buffer)
          (insert "A *probe*.\n\nmission\n")
          (save-buffer)
          (kill-buffer))
        (should-not (gethash "launch" tiles--keyword-index))
        (should (equal (gethash "mission" tiles--tag-index) (list file)))
        (tiles--rename-note file new)
        (should (equal (gethash "probe" tiles--keyword-index) (list new)))))))

;;;; Capture and markup

(ert-deftest tiles-test-required-tag-all-capture-paths ()
  "Only a matching required tag permits any kind of capture."
  (tiles-test-with-notes
    (tiles-test-with-session
      (let ((tiles-tag-mode '(required-one-of "work" (regexp "y[0-9]+")))
            (kill-ring '("From clipboard")))
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "New note"))
                  ((symbol-function 'completing-read) (lambda (&rest _) "misc/WORK")))
          (should-error (tiles-quick) :type 'user-error)
          (should-error (tiles-yank) :type 'user-error))
        (with-temp-buffer
          (insert "New note\n\nmisc/WORK\n")
          (should-error (tiles-capture-save) :type 'user-error)
          (should (equal (buffer-string) "New note\n\nmisc/WORK\n")))
        (should-not (tiles--get-all-tile-files))
        (tiles--quick-save "Accepted" "misc/y2026")
        (should (gethash "y2026" tiles--tag-index))))))

(ert-deftest tiles-test-capture-tag-key-and-placeholder ()
  "Bind tag insertion locally and keep a single-word last paragraph in inhibit mode."
  (tiles-test-with-notes
    (tiles-test-with-session
      (let ((tiles-tag-mode 'inhibit))
        (with-temp-buffer
          (org-mode)
          (tiles-capture-mode 1)
          (should (eq (key-binding (kbd "C-c m t")) #'tiles-insert-tag))
          (insert "First paragraph.\n\nConclusion\n\n")
          (tiles-capture-save))
        (let ((file (car (tiles--get-all-tile-files))))
          (should (equal (tiles-test-read file) "First paragraph.\n\nConclusion\n\n-\n"))
          (should (equal (list file) (gethash "-" tiles--tag-index))))))))

(ert-deftest tiles-test-markup-preserves-literal-punctuation ()
  "Only Org emphasis changes in plain text and formatted previews."
  (let* ((literal "2026/12/12 a_b_c x = 1, y = 2 a+b+c 2*3*4 https://a.org/a/b?x=1&y=2")
         (text (concat literal " *bold* /italic/ _line_ +old+ ~a_b_c~ =a/b/c= [[url][name]][fn::ref]"))
         (plain (concat literal " bold italic line old a_b_c a/b/c name"))
         (tiles-preview-raw nil))
    (should (equal plain (tiles--strip-org-markup text)))
    (let ((preview (tiles--render-org-preview text)))
      (should (equal plain preview))
      (should (eq 'bold (get-text-property (string-search "bold" preview) 'face preview))))))

(ert-deftest tiles-test-markup-no-cache-timer-buildup ()
  "Repeated previews and plain-text extraction leave no extra Org sync timers."
  (let ((org-element-use-cache t)
        (tiles-preview-raw nil))
    (cl-flet ((sync-timers ()
                (cl-count 'org-element--cache-sync timer-idle-list :key #'timer--function)))
      (let ((before (sync-timers)))
        (dotimes (_ 20)
          (should (equal "Orbit" (tiles--strip-org-markup "*Orbit*")))
          (should (equal "Orbit" (tiles--render-org-preview "/Orbit/"))))
        (should org-element-use-cache)
        (should (<= (sync-timers) before))))))

(ert-deftest tiles-test-preview-cache ()
  "Reuse the rendered line across widths and invalidate on edits and mode changes."
  (tiles-test-with-notes
    (tiles-test-with-session
      (let* ((file (tiles-test-note "T20261011120020" "&& Private\n\n*Orbit* update.\n\nmisc\n"))
             (data (tiles--parse-note-file file))
             (mtime (file-attribute-modification-time (file-attributes file)))
             (tiles-preview-raw nil)
             (tiles--preview-width 6)
             (render (symbol-function 'tiles--render-org-preview))
             (calls 0))
        (cl-letf (((symbol-function 'tiles--render-org-preview)
                   (lambda (text) (cl-incf calls) (funcall render text))))
          (should (<= (string-width (tiles--note-oneline-preview data)) 6))
          (setq tiles--preview-width 80)
          (let ((wide (tiles--note-oneline-preview (tiles--parse-note-file file))))
            (should (equal wide "Orbit update."))
            (should (eq (get-text-property 0 'face wide) 'bold)))
          (should (= calls 1))
          (let ((tiles-preview-raw t))
            (should-not (get-text-property 0 'face (tiles--note-oneline-preview data))))
          (should (= calls 2))
          (tiles-test-write file "*Changed* text.\n\nmisc\n")
          (set-file-times file mtime)
          (tiles--handle-file-event (list nil 'changed file))
          (let ((tiles-preview-raw t))
            (should (equal (tiles--note-oneline-preview (tiles--parse-note-file file))
                           "Changed text.")))
          (should (= calls 3))
          (tiles--clear-memory-cache)
          (should (zerop (hash-table-count tiles--preview-cache))))))))

;;;; Dashboard and search

(defmacro tiles-test-with-dashboard (&rest body)
  "Run BODY with independent dashboard, search and preview buffers."
  (declare (indent 0) (debug t))
  `(tiles-test-with-notes
     (tiles-test-with-session
       (let ((tiles--notes-buffer-name (generate-new-buffer-name "*Test Tiles*"))
             (tiles--search-buffer-name (generate-new-buffer-name "*Test Search*"))
             (tiles--preview-buffer-name (generate-new-buffer-name "*Test Preview*"))
             (tiles--stitched-buffer-name (generate-new-buffer-name "*Test Stitched*"))
             (tiles--notes-filter nil) (tiles--notes-exclude nil) (tiles--notes-page 0)
             (tiles--preview-window nil) (tiles--preview-file nil)
             (tiles--current-search-results nil)
             (tiles--current-search-type nil))
         (save-window-excursion
           (unwind-protect (progn ,@body)
             (dolist (name (list tiles--notes-buffer-name tiles--search-buffer-name
                                 tiles--preview-buffer-name tiles--stitched-buffer-name))
               (when (get-buffer name) (kill-buffer name)))))))))

(ert-deftest tiles-test-dashboard-read-then-edit ()
  "RET opens the reader and e restores normal typing without moving point."
  (tiles-test-with-dashboard
    (let* ((view-read-only t)
           (tiles-focus-default t)
           (body (concat (make-string 45 ?\n) "A shared thought.\n\nmisc\n"))
           (file (tiles-test-note "T20261011120022" body)))
      (tiles-test-note "T20261011120021" "Another shared paragraph.\n\nother\n")
      (tiles-test-note "T20261011120020" "Unrelated.\n\nthird\n")
      (tiles-show-notes)
      (call-interactively (key-binding (kbd "RET")))
      (should (equal buffer-file-name file))
      (should (and buffer-read-only tiles-readonly-mode tiles-focus-mode))
      (should (eq (key-binding "e") 'tiles-readonly-edit))
      (should (eq (key-binding "m") 'tiles-show-similar))
      (should (eq (key-binding "q") 'tiles-readonly-quit))
      (search-forward "shared")
      (set-window-start (selected-window) (line-beginning-position))
      (let ((buf (current-buffer)) (win (selected-window))
            (pos (point)) (start (window-start)))
        (call-interactively (key-binding "m"))
        (should tiles--similar-region)
        (call-interactively (key-binding "e"))
        (should (eq win (selected-window)))
        (should (eq buf (current-buffer)))
        (should (= (point) pos))
        (should (= (window-start) start))
        (should tiles-focus-mode)
        (should-not (or tiles-readonly-mode buffer-read-only tiles--similar-region))
        (should-not (buffer-modified-p))
        (should (equal (buffer-string) body))
        (execute-kbd-macro "emq")
        (save-buffer)
        (should (string-search "sharedemq thought" (tiles-test-read file)))))))

(ert-deftest tiles-test-dashboard-reader-quit ()
  "Quit to the dashboard and preserve an existing editable preview."
  (tiles-test-with-dashboard
    (let ((file (tiles-test-note "T20261011120020")))
      (tiles-show-notes)
      (let ((dashboard (current-buffer)))
        (execute-kbd-macro (kbd "RET q"))
        (should (eq dashboard (current-buffer)))
        (tiles-notes-preview)
        (let ((buf (get-file-buffer file))
              (preview (tiles--live-preview)))
          (with-current-buffer buf
            (goto-char (point-min))
            (insert "Draft. "))
          (execute-kbd-macro (kbd "RET q"))
          (should (eq dashboard (current-buffer)))
          (should (eq (tiles--live-preview) preview))
          (with-current-buffer buf
            (should-not (or tiles-readonly-mode buffer-read-only))
            (should (buffer-modified-p))
            (should (string-prefix-p "Draft. " (buffer-string)))))))))

(ert-deftest tiles-test-dashboard-edit-reused-note ()
  "Both Meta-Return events and SPC open editable notes after reading."
  (tiles-test-with-dashboard
    (let ((tiles-focus-default nil)
          (file (tiles-test-note "T20261011120020")))
      (tiles-show-notes)
      (let ((dashboard (current-buffer)))
        (dolist (key '("M-RET" "<M-return>"))
          (should (eq (key-binding (kbd key)) 'tiles-notes-open))
          (call-interactively (key-binding (kbd key)))
          (should (equal buffer-file-name file))
          (should-not (or tiles-readonly-mode buffer-read-only tiles-focus-mode))
          (switch-to-buffer dashboard)
          (call-interactively (key-binding (kbd "RET")))
          (should buffer-read-only)
          (switch-to-buffer dashboard))
        (tiles-notes-preview)
        (with-current-buffer (window-buffer (tiles--live-preview))
          (should-not (or tiles-readonly-mode buffer-read-only)))))))

(ert-deftest tiles-test-dashboard-shortcut-lines ()
  "The two full dashboard shortcut lines have the same display width."
  (tiles-test-with-dashboard
    (let* ((tiles-tag-mode 'unrestricted)
           (tiles--dashboard-width 160)
           (tiles--line-target-width 142)
           (lines (split-string (tiles--dashboard-header 1 1 1 0) "\n"))
           (keys (nth 2 lines)))
      (should (string-search "[M-RET] edit note" keys))
      (should (string-search "[d] chng date" keys))
      (should (= (string-width keys) (string-width (nth 3 lines)))))))

(ert-deftest tiles-test-dashboard-expanded-save ()
  "Refreshing a saved note keeps exactly one row with updated details."
  (tiles-test-with-dashboard
    (let ((file (tiles-test-note "T20261011120020")))
      (tiles-show-notes)
      (tiles-notes-toggle-expand)
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-min)) (insert "New *probe*. ") (save-buffer))
      (should (equal (tiles--notes-displayed-files) (list file)))
      (should (string-search "[probe, Falcon 9]" (buffer-string)))
      (tiles-notes-toggle-expand)
      (should-not (tiles--notes-has-expansion-p)))))

(ert-deftest tiles-test-dashboard-collapse-from-details ()
  "TAB collapses all details even on the last line of the expansion."
  (tiles-test-with-dashboard
    (let ((file (tiles-test-note "T20261011120020")))
      (tiles-show-notes)
      (tiles-notes-toggle-expand)
      (forward-line 2)
      (should (get-text-property (point) 'tiles-expanded))
      (tiles-notes-toggle-expand)
      (should-not (tiles--notes-has-expansion-p))
      (should (equal (tiles--notes-current-file) file)))))

(ert-deftest tiles-test-list-sort-and-non-item-rows ()
  "Sort counts with alphabetical ties and ignore headers and empty lines."
  (tiles-test-with-dashboard
    (tiles-test-note "T20261011120020" "One.\n\nz/b/a\n")
    (tiles-test-note "T20261011120021" "Two.\n\nz\n")
    (with-temp-buffer
      (tiles-list-mode)
      (setq tiles--list-type 'tag)
      (tiles--list-refresh)
      (tiles-list-sort-occurrence)
      (should (looking-at-p "\\[2\\] z"))
      (goto-char (point-min))
      (should (looking-at-p "3 unique tags"))
      (should-error (tiles-list-select) :type 'user-error)
      (forward-line 1)
      (should-error (tiles-list-rename) :type 'user-error)
      (tiles-list-toggle-direction)
      (should (equal (tiles--list-current-item) "a"))
      (forward-line 1)
      (should (equal (tiles--list-current-item) "b")))))

(ert-deftest tiles-test-index-and-dblock-queries ()
  "Indexed searches and Org blocks agree on literal, compound and negative terms."
  (tiles-test-with-dashboard
    (let ((a (tiles-test-note "T20261011120020" "*Falcon-9*.\n\nv2.1/flight\n"))
          (b (tiles-test-note "T20261011120021" "*Falcon-9* *draft*.\n\nv2x1/flight\n"))
          (c (tiles-test-note "T20261011120022" "*Other*.\n\nmisc\n")))
      (dolist (case (list (list 'tag "v2.1/flight misc" (list c a))
                          (list 'keyword "Falcon-9/!draft" (list a))
                          (list 'keyword "!draft" (list c a))
                          (list 'keyword "draft Other" (list c b))))
        (pcase-let ((`(,type ,query ,expected) case))
          (let ((tiles--notes-filter (cons type query))
                (params (list (if (eq type 'tag) :tags :keywords) query)))
            (should (equal (tiles--apply-filter (list c b a)) expected))
            (should (equal (tiles--dblock-get-files params) expected))))))))

(ert-deftest tiles-test-list-select-exact-keyword ()
  "List selection uses the index key while typed searches retain OR syntax."
  (tiles-test-with-dashboard
    (let ((file (tiles-test-note "T20261011120020")))
      (tiles-test-note "T20261011120021" "Another *Falcon*.\n\nmisc\n")
      (tiles-test-note "T20261011120022" "Number *9*.\n\nmisc\n")
      (with-temp-buffer
        (tiles-list-mode)
        (setq tiles--list-type 'keyword)
        (let ((inhibit-read-only t)) (insert "[1] Falcon 9"))
        (cl-letf (((symbol-function 'quit-window) #'ignore))
          (tiles-list-select)
          (should (equal (tiles--notes-displayed-files) (list file)))
          (tiles-notes-filter-keyword "Falcon 9")
          (should (= (length (tiles--notes-displayed-files)) 3)))))))

(ert-deftest tiles-test-dashboard-no-note-tooltips ()
  "Truncated rows and expanded details never echo note text on hover."
  (tiles-test-with-dashboard
    (let ((file (tiles-test-note "T20261011120020"
                                 (concat "*Orbit* " (make-string 100 ?a)
                                         "\n\n&& " (make-string 100 ?b)
                                         "\n\n" (make-string 80 ?c) "\n"))))
      (tiles-show-notes)
      (dolist (tiles-preview-raw '(nil t))
        (tiles--render-dashboard (list file) 60 (list file))
        (let ((start (line-beginning-position)))
          (should (search-forward "Orbit" (line-end-position) t))
          (should (search-forward "…" (line-end-position) t))
          (should (tiles--notes-has-expansion-p))
          (should-not (text-property-not-all start (point-max) 'help-echo nil))
          (should-not (text-property-not-all start (point-max) 'mouse-face nil)))))))

(ert-deftest tiles-test-dashboard-resize ()
  "Keep the ordering, details and selection while fitting different widths."
  (tiles-test-with-dashboard
    (let ((first (tiles-test-note "T20261011120020"
                                  (concat (make-string 90 ?月) "\n\n&& Private\ncontinued\n\n"
                                          "topic/long-tag/another-tag\n")))
          (second (tiles-test-note "T20261011120121")))
      (tiles-show-notes)
      (tiles-notes-move-down)
      (tiles-notes-prev)
      (tiles-notes-toggle-expand)
      (dolist (width '(25 40 60 80 160))
        (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) width)))
          (tiles--resize-dashboard (selected-window)))
        (should (equal (tiles--notes-displayed-files) (list first second)))
        (should (equal (tiles--notes-current-file) first))
        (should (= (current-column) 0))
        (should (tiles--notes-has-expansion-p))
        (dolist (line (split-string (buffer-string) "\n"))
          (should (< (string-width line) width)))))))

(ert-deftest tiles-test-dashboard-help ()
  "The help lists every bound command, omitting tag actions in inhibit mode."
  (skip-unless (not (get-buffer "*Tiles Keys*")))
  (tiles-test-with-dashboard
    (tiles-test-note "T20261011120020")
    (tiles-show-notes)
    (let ((dashboard (current-buffer)))
      (unwind-protect
          (dolist (tiles-tag-mode '(unrestricted inhibit))
            (tiles-notes-help)
            (dolist (entry tiles--dashboard-commands)
              (should (eq (lookup-key tiles-notes-view-mode-map (kbd (car entry)))
                          (cadr entry)))
              (should (eq (not (string-search (nth 2 entry) (buffer-string)))
                          (and (tiles--tags-inhibited-p) (eq (nth 3 entry) 'tags)))))
            (quit-window)
            (should (eq dashboard (current-buffer))))
        (when (get-buffer "*Tiles Keys*") (kill-buffer "*Tiles Keys*"))))))

(ert-deftest tiles-test-preview-touch-closes-split ()
  "Touch a note from the dashboard without leaving an untracked preview."
  (tiles-test-with-dashboard
    (let ((old (tiles-test-note "T20261011120020"))
          (new (tiles--note-filepath "T20261011121500.org")))
      (tiles-show-notes)
      (tiles-notes-preview)
      (let ((preview tiles--preview-window)
            (buf (get-file-buffer old)))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'tiles--generate-filename)
                   (lambda () (file-name-nondirectory new))))
          (tiles-notes-touch))
        (should-not (window-live-p preview))
        (should-not tiles--preview-file)
        (should (eq (get-file-buffer new) buf))
        (tiles-notes-preview)
        (should (eq (window-buffer (tiles--live-preview)) buf))))))

(ert-deftest tiles-test-preview-rename-keeps-edits ()
  "A dashboard date change keeps unsaved preview edits on the renamed note."
  (tiles-test-with-dashboard
    (let ((old (tiles-test-note "T20261011120020"))
          (new (tiles--note-filepath "T20261011121500.org")))
      (tiles-show-notes)
      (tiles-notes-preview)
      (let ((preview (get-file-buffer old)))
        (with-current-buffer preview
          (goto-char (point-min))
          (insert "Extra. "))
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "2026-10-11 12:15")))
          (tiles-notes-change-date))
        (with-current-buffer preview
          (should (equal buffer-file-name new))
          (should (buffer-modified-p))
          (save-buffer))
        (should-not (file-exists-p old))
        (should (string-prefix-p "Extra. " (tiles-test-read new)))))))

(ert-deftest tiles-test-window-layout ()
  "Dashboard, search, preview and stitched views leave other splits alone."
  (tiles-test-with-dashboard
    (tiles-test-note "T20261011120020")
    (delete-other-windows)
    (let ((other (split-window-right)))
      ;; Settle the initial menu bar height in batch Emacs.
      (set-window-configuration (current-window-configuration))
      (let ((layout (current-window-configuration))
            (untouched (window-buffer other)))
        (tiles-show-notes)
        (tiles-notes-preview)
        (tiles-show-notes)
        (should (eq untouched (window-buffer other)))
        (tiles-notes-quit)
        (should (compare-window-configurations layout (current-window-configuration)))
        (tiles-tag-search "misc")
        (tiles-toggle-view)
        (should (eq untouched (window-buffer other)))
        (tiles-stitched-toggle-view)
        (tiles-quit)
        (should (compare-window-configurations layout (current-window-configuration)))))))

(provide 'tiles-tests)
;;; tiles-tests.el ends here
