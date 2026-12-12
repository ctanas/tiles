;;; tiles.el --- Tagged Instant Lightweight Emacs Snippets -*- lexical-binding: t; -*-

;; Author: Claudiu Tănăselia <https://www.tanaselia.ro>
;; Version: 0.8
;; Package-Requires: ((emacs "29.1"))
;; Keywords: files, text, convenience
;; URL: https://github.com/ctanas/tiles

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; TILES (Tagged Instant Lightweight Emacs Snippets) is a note-taking
;; system where each note is a title-less, single paragraph stored
;; in its own file.  Notes are organized through tags and bold keywords
;; rather than hierarchies or titles.  A dashboard offers a bird's-eye
;; view of notes and allows note manipulation: create, edit, delete,
;; stitch view mode, and more.
;;
;; Note file format (TYYYYMMDDHHMMSS.org):
;;
;;   This is the paragraph.  *Bold words* are searchable keywords.
;;   /Italic/ and [[links]] are supported.  Inline footnotes[fn:: like
;;   this] are stripped from previews.  Org Mode format is recommended.
;;
;;   && This is a private paragraph.  It is hidden from previews,
;;   stitched views, and dynamic blocks.  Press TAB in the dashboard
;;   or open the note to see it.
;;
;;   tag1/tag2/tag3
;;
;; The last non-empty line is always the tag line; everything above it
;; (separated by a blank line) is content.  Multi-paragraph notes work,
;; but they are discouraged and not considered to be in the spirit of
;; TILES.  Open a note or expand it with TAB to see its private
;; paragraphs (those starting with &&).
;;
;; Features:
;; - Atomic notes: one paragraph per file, no titles required
;; - Timestamp naming: files named TYYYYMMDDHHMMSS.org
;; - Tag-based organization via slash-separated tag lines
;; - Keyword extraction: bold words (*word*) are searchable; hyphens
;;   are normalized to spaces for matching (e.g. *Falcon-9* and
;;   *Falcon 9* are the same keyword) but note content is unchanged
;; - Dashboard (tiles-show-notes): chronological listing with
;;   color-coded timestamps, inline org preview, editable split,
;;   tag/keyword filtering, tag exclusion, and date editing
;; - Moon phase in dashboard status line (days until next New/Full Moon)
;; - Tag search with AND/OR logic (/ = AND, space = OR)
;; - Keyword search with AND/OR/NOT (/ = AND, space = OR, ! = NOT)
;; - Two-panel search view with live preview
;; - Stitched view: search results as flowing text
;; - Quick capture via minibuffer (tiles-quick, tiles-yank)
;; - Touch command to bump a note's timestamp (tiles-touch)
;; - Private paragraphs stay out of previews, keyword searches, stitched
;;   views, dynamic blocks and Org exports while TILES is loaded
;; - Focus mode: distraction-free editing with centered ~80-char
;;   body, (tiles-focus-mode, enabled by default)
;; - Tag and keyword lists with counts, sorting and recoverable bulk rename
;; - Tag-line fontification: tag line shown in red when editing notes
;; - Unicode box-drawing dashboard separators (tiles-fancy-separators)
;; - In-memory cache with mtime invalidation for fast repeated access
;; - Persistent cache, and the notes read in the background a few
;;   seconds after startup (tiles-preload)
;; - Subfolders for new notes (tiles-year-subfolders), e.g. YYYY/MM/
;; - Org dynamic blocks for embedding note lists/contents in org files
;; - Optional archiving of the web pages notes link to, as WARC files
;;   next to the notes, with a built-in viewer for them.  Off by
;;   default; turn it on with (setq tiles-archive-urls t).
;; - Attached files (PDFs, images...): kept in attach/, next to the notes,
;;   listed below the note, never written into it (tiles-attach)
;; - A web page archived with a note without linking to it
;;   (tiles-attach-url), and the note's missing links archived on
;;   request (tiles-archive-links); both need archiving on
;; - References from DOIs: a doi: line and the DOI's reference (APA),
;;   added as a private && paragraph (tiles-attach-doi)
;;
;; Global keybindings (under C-c m):
;;   C-c m m   - Dashboard (tiles-show-notes)
;;   C-c m n   - New note (tiles-new)
;;   C-c m q   - Quick capture via minibuffer (tiles-quick)
;;   C-c m y   - Quick capture from clipboard (tiles-yank)
;;   C-c m t   - Tag search (tiles-tag-search); insert tag at point in capture buffers
;;   C-c m k   - Keyword search (tiles-keyword-search)
;;
;; Dashboard keybindings:
;;   n/p       - Navigate notes
;;   SPC       - Open editable preview split (updates on navigation)
;;   RET       - Open note read-only
;;   M-RET     - Edit note
;;   TAB       - Toggle expanded view (private &&, keywords, stats)
;;   ?         - Show all dashboard keys
;;   M-up/down - Reorder notes
;;   d         - Change note date/timestamp
;;   u         - Touch (update timestamp to now)
;;   D         - Delete note (with confirmation)
;;   t         - Filter by tag
;;   k         - Filter by keyword
;;   T         - List all tags
;;   K         - List all keywords
;;   F         - Exclude tags (hide notes with specified tags)
;;   c         - Clear search filter (keeps exclusion)
;;   C         - Clear tag exclusion (keeps search filter)
;;   f         - Toggle raw preview (strip org formatting)
;;   +         - Load next batch of notes
;;   0         - Stitch displayed notes (respects reordering)
;;   l         - New note (same as C-c m n)
;;   w         - Copy note to the kill ring (markup kept)
;;   W         - Copy note to the kill ring as plain text
;;   a         - Attach a file to the note (tiles-attach)
;;   g         - Refresh
;;   G         - Rescan all notes from disk (tiles-rescan)
;;   q         - Quit
;;
;; Read-only note keybindings:
;;   e         - Edit the note in place
;;   m         - Toggle similar notes
;;   q         - Return to the dashboard
;;
;; Capture keybindings:
;;   C-c C-c   - Save note (prompts for tags if missing)
;;   C-c C-k   - Cancel and discard
;;
;; Search view keybindings:
;;   n/p       - Navigate results
;;   RET       - Open note
;;   SPC       - Toggle to stitched view
;;   r         - Refine search
;;   t/k       - Switch to tag/keyword search
;;   q         - Quit
;;
;; Stitched view keybindings:
;;   n/p       - Jump between note boundaries
;;   RET/e     - Open source file at point
;;   SPC       - Toggle back to two-panel view
;;   r         - Refine search
;;   q         - Quit
;;
;; Tag search syntax:
;;   /         - AND (all tags in group must match)
;;   space     - OR (any group matches)
;;   Example: "b218/lx2026 misc" = (b218 AND lx2026) OR misc
;;
;; Keyword search syntax:
;;   /         - AND (all terms in group must match)
;;   space     - OR (any group matches)
;;   !prefix   - NOT (term must NOT match)
;;   Example: "emacs Lisp" = Emacs OR Lisp
;;   Example: "emacs/Lisp" = Emacs AND Lisp
;;   Example: "emacs/!Lisp" = Emacs but not Lisp
;;
;; Other commands (M-x):
;;   tiles-touch       - Update a note's timestamp to now (renames file)
;;   tiles-focus-mode  - Toggle distraction-free editing (~80-char centered)
;;   tiles-list-tags   - Browse all unique tags with occurrence counts
;;   tiles-list-keywords - Browse all unique keywords with occurrence counts
;;   tiles-list-rename - Rename a tag or keyword across notes (R in either list)
;;   tiles-recover-rename - Restore notes after an interrupted bulk rename
;;   tiles-clear-cache - Clear the in-memory and saved note caches
;;   tiles-rescan      - Re-read every note and rebuild the indices (G)
;;   tiles-attach      - Attach a file to the note (a in the dashboard)
;;   tiles-attach-url  - Archive a web page with the note, not linking to it
;;   tiles-attach-doi  - Add a DOI's reference to the note, as an && paragraph
;;   tiles-archive-links - Archive the note's links not archived yet, now
;;   tiles-warc-open   - Open a WARC web archive in the viewer
;;   tiles-warc-capture - Save a web page in a new WARC archive
;;   tiles-show-notes  - Open the dashboard (also C-c m m)
;;   tiles-new         - Create a new note (also C-c m n)
;;   tiles-capture     - Alias for tiles-new
;;   tiles-quick       - Quick capture via minibuffer (also C-c m q)
;;   tiles-yank        - Quick capture from clipboard (also C-c m y)
;;   tiles-tag-search  - Search by tags (also C-c m t)
;;   tiles-keyword-search - Search by keywords (also C-c m k)
;;
;; Org dynamic blocks:
;;   #+BEGIN: tiles-notes :tags "b218/lx2026" :sort "newest" :limit 10
;;   (generates a linked list of matching notes)
;;   #+END:
;;
;;   #+BEGIN: tiles-files :tags "journal" :separator "\n-----\n"
;;   (embeds note contents directly)
;;   #+END:
;;
;; Update blocks with C-c C-x C-u, insert with C-c C-x x.
;;
;; Changelog:
;;
;;   0.8   - Dashboard keys changed.  RET opens a note read-only, e edits
;;           it in place and M-RET opens it directly for editing.  Press
;;           ? for help.  Resizing preserves selection and expanded rows.
;;           TILES resumes unfinished captures.  List selections match
;;           exact tags and keywords, including multiword keywords.
;;           Private paragraphs stay out of keyword searches and direct
;;           Org exports, including asynchronous exports.
;;           Bulk renames check for unsaved edits and locks before writing.
;;           Run tiles-recover-rename after an interrupted bulk rename.
;;           Failed moves roll back notes, attachments and web archives.
;;           The saved cache is checksummed and shared across sessions.
;;           Reuse rendered previews and avoid accumulating Org timers.
;;           Fix dynamic block insertion, command autoloads and incomplete
;;           web archive downloads and writes.
;;   0.7   - Attached files: tiles-attach (a in the dashboard) copies a
;;           file into the note's own folder in attach/, next to the
;;           notes; the files are listed below the note's tag line, open
;;           with RET, follow the note when its date changes and are
;;           deleted with it.  The note file is never changed.
;;           tiles-attach-doi adds a DOI's reference (APA, from doi.org)
;;           as a private && paragraph under a doi: line.  With archiving
;;           on, tiles-attach-url archives a page with a note without
;;           linking to it, and tiles-archive-links retries a note's
;;           missing links without editing it.  The lines listed below a
;;           note say what they are (URL:, FILE:).  tiles-preload
;;           (default 5): the notes are read in the background a few idle
;;           seconds after startup, in slices that stop when you type.
;;           Fix: the saved cache no longer loses most of its notes after
;;           a session that only opened the dashboard; it is saved after
;;           30 s of idle time as well as on exit, written atomically.
;;   0.6   - Optional archiving of linked web pages: with
;;           (setq tiles-archive-urls t), saving a note downloads the
;;           pages it links to into WARC files in warc/ next to the
;;           notes, lists them below the note's tag line, and opens them
;;           in a built-in viewer (Org or EWW view, main-content reading
;;           mode, record list).  Off by default.  Exclusions via
;;           tiles-archive-exclude-hosts and tiles-archive-exclude-file-types;
;;           tiles-warc-capture saves any page by hand.  The WARC code,
;;           formerly the separate warcel package, is part of tiles.el, so
;;           TILES stays a single file; it now requires Emacs 29.1.
;;           tiles-year-subfolders accepts a format-time-string template
;;           such as "%Y/%m", and changing a note's date moves it to the
;;           matching subfolder.  tiles-rescan (G in the dashboard)
;;           re-reads every note.  W in the dashboard copies a note as
;;           plain text.  required-one-of tag mode accepts patterns,
;;           (regexp RE).  tiles-files dblocks take :link-from-btag.
;;           Fixes: dashboard columns line up by display width (wide
;;           characters such as CJK no longer break alignment); focus-mode
;;           margins take the frame's background instead of showing as
;;           gray bars.
;;   0.5.2 - Keyword search now supports AND (/) and NOT (!) alongside the
;;           existing space-as-OR.  Tag rename: R in the tag list renames a
;;           tag across all notes (parallel to keyword rename).  New
;;           dashboard key w copies the selected note (private && stripped)
;;           to the kill ring.  HTML anchor in tiles-files dblocks is now
;;           opt-in via tiles-dblock-html-anchor, with per-tag suppression
;;           via tiles-dblock-no-anchor-tags.  Polish: g refresh preserves
;;           cursor position; tiles--strip-org-markup also handles
;;           underline/strikethrough/code/verbatim; touch logic deduplicated.
;;   0.5.1 - Similar notes: press m in a read-only tile to list the top
;;           tiles-similar-count notes most similar to it (TF-IDF over
;;           shared content tokens, bold *keywords* boosted).  q closes
;;           the read-only buffer.
;;   0.5   - Persistent on-disk cache (tiles-cache-file), reverse tag and
;;           keyword indices for O(matching) search and dashboard filter,
;;           file-notify watch (tiles-watch-files) to catch external edits.
;;   0.4   - First MELPA release;
;;   0.3.5 - Tag mode control: tiles-tag-mode can be `unrestricted' (default),
;;           `inhibit' (no tags, tag search/filter disabled), a list of allowed
;;           tag strings (completion-based, first element is default), or
;;           (required-one-of TAG...) where any tags are accepted but at least
;;           one from the list must be present.
;;           Fix: deleting the last note now refreshes the dashboard to an empty
;;           state instead of leaving the deleted note visible.
;;   0.3.4 - Keyword rename: R in keyword list renames a keyword across all notes.
;;   0.3.3 - Unicode box-drawing dashboard separators, tag-line fontification,
;;           focus mode from stitched view.
;;   0.3.2 - Focus mode for distraction-free editing (~80-char centered).
;;           Interactive tag/keyword lists with occurrence counts and
;;           sorting (alphabetical/occurrence, ascending/descending).
;;           Dashboard keybindings: T list tags, K list keywords,
;;           u touch, L new note with focus mode.  Stitch confirmation
;;           when no filter is active.
;;   0.3.1 - Red & indicator for notes with private paragraphs.
;;   0.3   - Private paragraphs: paragraphs starting with && are hidden
;;           from dashboard previews, stitched views, search panels, and
;;           dynamic blocks.  Only visible when expanding a note with TAB
;;           in the dashboard or editing the file directly.
;;   0.2   - Initial public release.

;;; Code:

(require 'org)
(require 'org-element)
(require 'lunar)
(require 'face-remap)
(require 'url-parse)
(require 'mailcap)
;; For the web archives (see "Web archives (WARC)" below).
(require 'cl-lib)
(require 'subr-x)
(require 'browse-url)
(require 'dom)
(require 'tabulated-list)
(require 'url-expand)
(require 'url-util)

(declare-function file-notify-add-watch "filenotify" (file flags callback))
(declare-function file-notify-rm-watch "filenotify" (descriptor))

(defconst tiles-version "0.8"
  "Current version of TILES.")

;;; Customization

(defgroup tiles nil
  "Tagged Instant Lightweight Emacs Snippets."
  :group 'text
  :prefix "tiles-")

(defcustom tiles-directory "~/notes/tiles/"
  "Directory where TILES notes are stored.
Notes are loaded recursively from subdirectories."
  :type 'directory
  :group 'tiles)

(defcustom tiles-preview-length 105
  "Maximum preview width in columns.  Narrow windows use less space."
  :type 'integer
  :group 'tiles)

(defcustom tiles-preview-raw t
  "When non-nil, strip all `org-mode' formatting from dashboard previews.
Shows plain text without bold, italic, links, or footnotes markup."
  :type 'boolean
  :group 'tiles)

(defcustom tiles-dashboard-limit 50
  "Maximum number of notes to display per page in the dashboard.
Press `+' to load the next batch.  Set to nil for unlimited."
  :type '(choice integer (const nil))
  :group 'tiles)

(defcustom tiles-line-padding 22
  "Extra columns beyond preview and tags when the window has room.
At least 22 columns are reserved for the timestamp and alignment."
  :type 'integer
  :group 'tiles)

(defcustom tiles-focus-default t
  "Whether to enable focus mode when capturing or opening a note.
This applies to captures and notes opened from the dashboard or stitched view."
  :type 'boolean
  :group 'tiles)

(defcustom tiles-fancy-separators t
  "When non-nil, use Unicode box-drawing characters for dashboard separators.
Uses ═ and ─ instead of = and -.  Set to nil for plain ASCII."
  :type 'boolean
  :group 'tiles)

(defcustom tiles-year-subfolders nil
  "Subfolder layout for notes inside `tiles-directory'.
When nil, new notes are saved directly in `tiles-directory'.
When t, they go in a per-year subfolder: a note created in 2026 is
saved to TILES-DIR/2026/.
When a string, it is a `format-time-string' template applied to the
note's timestamp.  For example \"%Y/%m\" saves a note created in
September 2026 to TILES-DIR/2026/09/.
When non-nil, changing a note's date (`tiles-touch', `u' and `d' in the
dashboard) also moves it to the subfolder matching its new date.
Existing notes in any location are always found (loading is always
recursive)."
  :type '(choice (const :tag "No subfolders" nil)
                 (const :tag "Per year (YYYY/)" t)
                 (string :tag "Format string, e.g. \"%Y/%m\""))
  :group 'tiles)

(defcustom tiles-cache-file
  (locate-user-emacs-file "tiles-cache.el")
  "File used to persist the parsed-note cache between Emacs sessions.
Set to nil to disable persistence; the cache will then be rebuilt on
demand each session.  Entries are revalidated against file mtime on
access, so a stale cache file is always safe."
  :type '(choice file (const :tag "Disabled" nil))
  :group 'tiles)

(defcustom tiles-watch-files t
  "When non-nil, use `file-notify' to watch `tiles-directory' for changes.
Lets TILES detect external edits (e.g. from another Emacs, mobile sync,
or git pull) and invalidate its caches automatically."
  :type 'boolean
  :group 'tiles)

(defcustom tiles-preload 5
  "Seconds of idle time after startup before TILES reads the notes.
TILES then loads `tiles-cache-file', reads the notes it lacks or that
changed, builds the tag and keyword indices, starts the file watches of
`tiles-watch-files', and prepares the words that `tiles-show-similar'
compares.  It works a little at a time, only while Emacs is idle, and
stops whenever you type, so the first dashboard, search or list of a
session finds everything ready.  With `tiles-archive-urls' on, the
watches also archive the links of notes changed outside Emacs from then
on.  Set to nil to read the notes only when a command first needs them."
  :type '(choice (const :tag "Never" nil)
                 (number :tag "Idle seconds"))
  :group 'tiles)

(defcustom tiles-tag-mode 'unrestricted
  "Controls how tags are handled in TILES.

Possible values:
- `unrestricted' (default): tags work normally; any tag string is accepted.
- `inhibit': tags are disabled.  Capture does not prompt for tags, notes
  are saved with a placeholder tag internally, and tag-based search and
  filtering in the dashboard are disabled.
- A list of strings: only those tags are accepted.  Prompts use completion
  restricted to the list.  The first element is applied as the default when
  the user provides no input.
- (required-one-of TAG...): any tags are accepted, but at least one from
  the list must be present.  Prompts suggest the required tags via
  completion (free input is still allowed).  Example:
  (required-one-of \"work\" \"personal\" \"journal\")
  A TAG may also be (regexp RE), which every tag RE matches as a whole
  satisfies (case-sensitively); prompts show RE and suggest the tags
  in use that it matches.  Example, any year tag such as y2026:
  (required-one-of \"work\" (regexp \"y20[0-9][0-9]\"))"
  :type '(choice (const :tag "Unrestricted (default)" unrestricted)
                 (const :tag "Inhibit tags" inhibit)
                 (repeat :tag "Allowed tags list (only these accepted)" string)
                 (sexp :tag "At least one required (free input otherwise): (required-one-of \"tag1\" ...)"))
  :group 'tiles)

(defcustom tiles-dblock-html-anchor nil
  "When non-nil, `tiles-files' dblocks emit an HTML anchor before each note.
The anchor is an `@@html:<a id=\"...\">@@' Org export snippet that lets
exported HTML link to individual notes by timestamp.  Notes whose tags
include any member of `tiles-dblock-no-anchor-tags' skip the anchor."
  :type 'boolean
  :group 'tiles)

(defcustom tiles-dblock-no-anchor-tags nil
  "List of tag strings that suppress the HTML anchor in `tiles-files' dblocks.
Only meaningful when `tiles-dblock-html-anchor' is non-nil.  A note that
has any of these tags will not get an HTML anchor."
  :type '(repeat string)
  :group 'tiles)

(defcustom tiles-archive-urls nil
  "When non-nil, archive the web pages that notes link to.
Off by default; turn it on with (setq tiles-archive-urls t).

Each time a note is saved, the http and https links in it that are not
archived yet are fetched in the background and saved, one WARC file
per link.  The files go in the warc/ folder of
`tiles-directory', in the same subfolders as the notes, and are named
after the note with letters added: the links of T20260924101500.org
are saved in T20260924101500a.warc.gz, T20260924101500b.warc.gz, and so
on.  Pages that fail to download are tried again the next time the
note is saved.  Links to `tiles-archive-exclude-hosts' are skipped.
A note visited in a buffer lists its archives below its tag line;
RET on one shows the archived page.

While it is on, Emacs also opens the WARC files it visits with
`tiles-warc-visit', and RET in Dired opens them with `tiles-warc-open'.
While it is nil, nothing of this runs: no page is fetched, no list is
shown, and Emacs opens WARC files as any other file."
  :type 'boolean
  :group 'tiles)

(defcustom tiles-archive-exclude-hosts nil
  "Host names whose pages `tiles-archive-urls' does not archive.
A host name also covers its subdomains: \"example.com\" excludes
links to www.example.com as well."
  :type '(repeat string)
  :group 'tiles)

(defcustom tiles-archive-exclude-file-types nil
  "File types that `tiles-archive-urls' does not archive.
They are given as file name extensions, such as \"pdf\".  A link whose
URL ends in one of them is not downloaded at all; any other link is
not saved if the server says it is a file of one of these types, and
it is not downloaded again for the rest of the Emacs session."
  :type '(repeat string)
  :group 'tiles)

;;; Internal Variables

(defvar tiles--current-search-results nil
  "Current list of search results (file paths).")

(defvar tiles--current-search-type nil
  "Current search type: `tag' or `keyword'.")

(defvar tiles--cache (make-hash-table :test 'equal)
  "Cache of parsed note data, keyed by filepath.
Values are (MTIME . PARSED-DATA).")

(defvar tiles--tag-index (make-hash-table :test 'equal)
  "Reverse index mapping each tag string to a list of filepaths.")

(defvar tiles--keyword-index (make-hash-table :test 'equal)
  "Reverse index mapping each normalized keyword to a list of filepaths.")

(defvar tiles--file-index-record (make-hash-table :test 'equal)
  "Snapshot of the (TAGS . KEYWORDS) indexed for each filepath.
Used to remove a file cleanly from `tiles--tag-index' and
`tiles--keyword-index' when it is re-parsed or evicted.")

(defvar tiles--content-token-cache (make-hash-table :test 'equal)
  "Cache of (MTIME . TOKEN-LIST) per filepath for content-token similarity.")

(defvar tiles--preview-cache (make-hash-table :test 'eq :weakness 'key)
  "Untruncated previews keyed by the parsed note object.
Reparsing replaces that object, so even same-mtime edits invalidate it.")

(defvar tiles--cache-loaded nil
  "Non-nil after the persistent cache has been loaded this session.")

(defvar tiles--cache-snapshot nil
  "Last validated (FILE-STATE . DATA) for merging under the writer lock.
Entries share parsed notes with the in-memory cache.  This also keeps
entries contributed by another writer until the next merge.")

(defconst tiles--cache-version 3
  "Version of saved note data.  Version 3 checks the complete file.")

(defvar tiles--index-complete nil
  "Non-nil when the reverse index is known to cover every on-disk note.")

(defvar tiles--cache-dirty nil
  "Non-nil when `tiles--cache' has changed since it was last saved.")

(defvar tiles--cache-save-timer nil
  "Idle timer that saves `tiles--cache' after a change, or nil.")

(defvar tiles--cache-save-delay 30
  "Seconds of idle time after a change before `tiles--cache' is saved.")

(defvar tiles--preload-timer nil
  "Timer for the next step of the background preload, or nil.")

(defvar tiles--preload-phase nil
  "What the background preload is doing, or nil when it is not running.
`parse' while it reads the notes, `tokens' while it prepares the words
compared by `tiles-show-similar'.")

(defvar tiles--preload-files nil
  "Notes the current phase of the background preload has yet to do.")

(defvar tiles--preload-slice 0.05
  "Seconds of work in one step of the background preload.")

(defvar tiles--preload-stats nil
  "Statistics of the background preload, for `tiles-debug'.
A list (START-TIME WORK-SECONDS . STEPS).")

(defvar tiles--file-watches nil
  "Alist of (DIR . DESCRIPTOR) for active `file-notify' watches.")

(defvar tiles--check-mtimes nil
  "Non-nil if directory watches cannot reliably report in-place edits.")

(defvar tiles--archive-queue nil
  "Links waiting to be archived, oldest first.
Each element is a cons (NOTE . URL), NOTE being the note's filepath.")

(defvar tiles--archive-current nil
  "The (NOTE . URL) link being archived, or nil.")

(defvar tiles--archive-results (make-hash-table :test 'equal)
  "Results so far of the notes whose links are being archived.
Maps a note's filepath to (ARCHIVED . NOT-ARCHIVED), the number of its
links archived and a list of (URL . REASON) for the others, until its
summary is shown.")

(defvar tiles--archive-skipped (make-hash-table :test 'equal)
  "Links found to be of a type in `tiles-archive-exclude-file-types'.
Maps each URL to its media type, so it is not downloaded again during
the session.")

(defvar tiles--archive-idle-delay 1
  "Seconds Emacs must be idle before the download of a link starts.
Looking up the host name of a link can pause Emacs briefly, so it waits
for a pause in typing.")

(defvar tiles-debug nil
  "When non-nil, display performance diagnostics after each dashboard load.
Enable at runtime with (setq tiles-debug t).  Off by default.")

(defvar tiles--debug-cache-hits 0
  "Cache hit count during the last dashboard load.  Internal debug counter.")

(defvar tiles--debug-cache-misses 0
  "Cache miss count (disk reads) during the last dashboard load.
Internal debug counter.")

(defvar tiles--preview-buffer-name "*Tile Preview*"
  "Name of the preview buffer.")

(defvar tiles--search-buffer-name "*Tiles Search Results*"
  "Name of the search results buffer.")

(defvar tiles--stitched-buffer-name "*Tiles Stitched View*"
  "Name of the stitched view buffer.")

(defvar tiles--notes-buffer-name "*Tiles Notes*"
  "Name of the notes viewer buffer.")

(defvar tiles--notes-filter nil
  "Current dashboard filter as (TYPE . QUERY) or nil.
TYPE is `tag' or `keyword' for queries, `exact-tag' or `exact-keyword'
for items selected from a list.")

(defvar tiles--notes-exclude nil
  "List of tags to exclude from dashboard display and search.
Set by F in the dashboard, cleared by c.")

(defvar-local tiles--line-target-width 135
  "Display width of dashboard rows in columns.")

(defvar-local tiles--dashboard-width nil
  "Window body width at the last dashboard render.")

(defvar-local tiles--dashboard-counts nil
  "Total and filtered file counts for the current page.")

(defvar-local tiles--preview-width nil
  "Space available for preview text in the current dashboard.")

(defvar-local tiles--return-layout nil
  "Window configuration to restore when leaving this TILES view.")

(defvar tiles--notes-page 0
  "Current page offset in the dashboard (0-indexed).")

(defvar tiles--preview-file nil
  "Filepath currently shown in the preview split.")

(defvar tiles--preview-window nil
  "Window created by the dashboard for the editable preview.")

;;; Utility Functions

(defun tiles--next-lunar-event ()
  "Return a string describing the next New Moon or Full Moon.
Uses Emacs's built-in lunar phase computation."
  (let* ((now (current-time))
         (today (decode-time now))
         (month (nth 4 today))
         (year (nth 5 today))
         (best-name nil)
         (best-date nil)
         (best-days nil))
    ;; Check this month and next 2 months
    (catch 'found
      (dolist (m (list (list month year)
                       (list (1+ (mod month 12)) (if (= month 12) (1+ year) year))
                       (list (1+ (mod (1+ month) 12)) (if (>= month 11) (1+ year) year))))
        (let ((phases (lunar-phase-list (car m) (cadr m))))
          (dolist (phase phases)
            (let* ((date-list (car phase))
                   (raw-phase (nth 2 phase))
                   (name (if (stringp raw-phase) raw-phase
                           (nth raw-phase '("New Moon" "First Quarter Moon"
                                            "Full Moon" "Last Quarter Moon"))))
                   (phase-time (encode-time 0 0 12
                                            (nth 1 date-list)
                                            (nth 0 date-list)
                                            (nth 2 date-list)))
                   (today-days (time-to-days now))
                   (phase-days (time-to-days phase-time))
                   (diff-days (- phase-days today-days)))
              (when (and name (>= diff-days 0)
                         (or (string-match-p "New Moon" name)
                             (string-match-p "Full Moon" name))
                         (or (not best-days) (< diff-days best-days)))
                (setq best-name name
                      best-date (format-time-string "%a, %d %B %Y" phase-time)
                      best-days diff-days)))))))
    (when best-name
      (let ((short (if (string-match-p "New" best-name) "NEW" "FULL")))
        (cond
         ((= best-days 0)
          (format "%s MOON TODAY!" short))
         ((= best-days 1)
          (format "%s MOON TOMORROW!" short))
         (t
          (format "%d days until %s: %s" best-days best-name best-date)))))))

(defun tiles--ensure-directory ()
  "Ensure `tiles-directory' exists."
  (unless (file-exists-p tiles-directory)
    (make-directory tiles-directory t)))

(defun tiles--filename-to-time (filename)
  "Return the local time encoded in FILENAME (TYYYYMMDDHHMMSS.org), or nil."
  (when (string-match "T\\([0-9]\\{4\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)" filename)
    (encode-time (append (mapcar (lambda (i) (string-to-number (match-string i filename)))
                                 '(6 5 4 3 2 1))
                         '(nil -1 nil)))))

(defun tiles--note-filepath (filename &optional current)
  "Return the full path where the note named FILENAME belongs.
When `tiles-year-subfolders' is non-nil, that is the subfolder of
`tiles-directory' matching the timestamp in FILENAME.  Otherwise it is
the directory of CURRENT (the note's existing path) or, for a new
note, `tiles-directory'."
  (let ((time (and tiles-year-subfolders (tiles--filename-to-time filename))))
    (expand-file-name
     filename
     (cond (time (expand-file-name
                  (format-time-string (if (stringp tiles-year-subfolders)
                                          tiles-year-subfolders
                                        "%Y")
                                      time)
                  tiles-directory))
           (current (file-name-directory current))
           (t (expand-file-name tiles-directory))))))

(defun tiles--new-note-filepath ()
  "Return an unused path for a new note, creating its directory if needed."
  (let ((filepath (tiles--note-filepath (tiles--generate-filename))))
    (while (file-exists-p filepath)
      (sleep-for 0.1)
      (setq filepath (tiles--note-filepath (tiles--generate-filename))))
    (make-directory (file-name-directory filepath) t)
    filepath))

(defun tiles--rename-note (filepath new-filepath)
  "Rename note FILEPATH to NEW-FILEPATH and evict the old path from the cache.
Creates the directory of NEW-FILEPATH if needed.  The web archives and
the attached files of the note are renamed with it."
  (make-directory (file-name-directory new-filepath) t)
  ;; Record each completed move, including individual files merged into
  ;; a pre-existing attachment directory.  Never undo unrelated files.
  (let (moves)
    (cl-labels ((move (from to)
                  (let ((inhibit-quit t))
                    (when (file-directory-p to)
                      (signal 'file-already-exists (list "Directory exists" to)))
                    (rename-file from to)
                    (push (cons from to) moves))))
      (condition-case err
          (progn
            (move filepath new-filepath)
            (tiles--archive-rename filepath new-filepath #'move)
            (tiles--attach-rename filepath new-filepath #'move))
        ((error quit)
         (let ((inhibit-quit t) failures)
           (pcase-dolist (`(,from . ,to) moves)
             (condition-case undo-error
                 (rename-file to from)
               (error (push (format "%s -> %s (%s)" to from
                                    (error-message-string undo-error))
                            failures))))
           (when failures
             (setq tiles--index-complete nil)
             (error "%s. Could not restore %s"
                    (error-message-string err) (string-join failures ", ")))
           (signal (car err) (cdr err)))))))
  ;; Only publish the new name once all the files are in place.
  (tiles--archive-retarget filepath new-filepath)
  (tiles--evict-file filepath)
  (tiles--reindex-file new-filepath)
  ;; A preview can have unsaved edits.  Future saves must use the new path.
  (when-let* ((buf (get-file-buffer filepath)))
    (with-current-buffer buf
      (set-visited-file-name new-filepath t t)
      (tiles--archive-list-show)))
  (when (equal tiles--preview-file filepath)
    (setq tiles--preview-file new-filepath)))

(defun tiles--generate-timestamp ()
  "Generate a timestamp string for file naming."
  (format-time-string "T%Y%m%d%H%M%S"))

(defun tiles--generate-filename ()
  "Generate a new filename with timestamp."
  (concat (tiles--generate-timestamp) ".org"))

(defun tiles--get-all-tile-files ()
  "Get all tile files from `tiles-directory' and subdirectories.
Returned list is sorted newest first."
  (when (file-exists-p tiles-directory)
    (let ((files (directory-files-recursively
                  tiles-directory "^T[0-9]\\{14\\}\\.org$" nil
                  ;; Do not even list the web archives and the attached
                  ;; files: they hold no notes.
                  (lambda (dir) (not (tiles--no-notes-path-p dir))))))
      (sort files (lambda (a b)
                    (string> (file-name-nondirectory a)
                             (file-name-nondirectory b)))))))

(defun tiles--parse-note-file (filepath)
  "Parse a TILES note file at FILEPATH.
Returns a plist with :content, :tags, and :keywords.
Results are cached and only re-parsed when the file's mtime changes."
  ;; The saved cache comes first, also when only the dashboard reads
  ;; notes: what is in memory is what gets saved.
  (tiles--load-disk-cache-once)
  (when-let* ((mtime (file-attribute-modification-time (file-attributes filepath))))
    (let ((cached (gethash filepath tiles--cache)))
      (if (and cached (equal (car cached) mtime))
          (progn
            (when tiles-debug
              (setq tiles--debug-cache-hits (1+ tiles--debug-cache-hits)))
            (cdr cached))
        (progn
          (when tiles-debug
            (setq tiles--debug-cache-misses (1+ tiles--debug-cache-misses)))
          (let ((result (tiles--parse-note-file-uncached filepath)))
            (puthash filepath (cons mtime result) tiles--cache)
            (tiles--index-record filepath result)
            (tiles--cache-changed)
            result))))))

(defun tiles--parse-note-file-uncached (filepath)
  "Parse a TILES note file at FILEPATH without caching.
The last non-empty line is always treated as the tag line.
Everything before it (minus the trailing blank separator) is content."
  (with-temp-buffer
    (insert-file-contents filepath)
    (let* ((content (buffer-string))
           (lines (split-string content "\n"))
           (tag-line nil)
           (paragraph-lines nil))
      ;; Find the last non-empty line as the tag line
      (let ((i (1- (length lines))))
        (while (and (>= i 0) (string-empty-p (string-trim (nth i lines))))
          (setq i (1- i)))
        (when (>= i 0)
          (setq tag-line (string-trim (nth i lines)))
          ;; Everything before it is content (strip trailing blank lines)
          (setq i (1- i))
          (while (and (>= i 0) (string-empty-p (string-trim (nth i lines))))
            (setq i (1- i)))
          (setq paragraph-lines (seq-take lines (1+ i)))))
      (let* ((paragraph (mapconcat #'identity paragraph-lines "\n"))
             (tags (when tag-line
                     (split-string tag-line "/" t "[ \t]+")))
             (keywords (tiles--extract-keywords
                       (tiles--strip-private-paragraphs paragraph))))
        (list :content paragraph
              :tags tags
              :keywords keywords
              :filepath filepath)))))

(defun tiles--clear-memory-cache ()
  "Empty the in-memory note cache and reverse indices."
  (clrhash tiles--cache)
  (clrhash tiles--tag-index)
  (clrhash tiles--keyword-index)
  (clrhash tiles--file-index-record)
  (clrhash tiles--content-token-cache)
  (clrhash tiles--preview-cache)
  (setq tiles--index-complete nil tiles--cache-snapshot nil)
  (tiles--preload-cancel))

;;;###autoload
(defun tiles-clear-cache ()
  "Clear the tiles note cache and reverse index.
Removes the persistent cache file as well."
  (interactive)
  (when (and tiles-cache-file (file-exists-p tiles-cache-file))
    (tiles--with-writer-lock
     (expand-file-name tiles-cache-file)
     (lambda ()
       (when (file-exists-p tiles-cache-file)
         (delete-file tiles-cache-file)))))
  (tiles--clear-memory-cache)
  (setq tiles--cache-loaded nil tiles--cache-dirty nil)
  (message "Tiles cache cleared"))

;;;###autoload
(defun tiles-rescan ()
  "Rescan `tiles-directory' from scratch.
Re-reads every note, rebuilds the tag and keyword indices, and
re-installs the file watches so folders created since the last scan
are watched too.  Use it after moving or editing many notes outside
Emacs.  Refreshes the dashboard when called from it."
  (interactive)
  (tiles--clear-memory-cache)
  ;; Skip the persistent cache: it may still list notes at their old paths.
  (setq tiles--cache-loaded t)
  (tiles--ensure-index)
  (when (string= (buffer-name) tiles--notes-buffer-name)
    (tiles-show-notes))
  (message "Tiles: rescanned %d notes" (hash-table-count tiles--cache)))

;;; Reverse index, persistent cache, and file-notify

(defun tiles--index-record (filepath note-data)
  "Add or refresh FILEPATH's entries in the reverse indices using NOTE-DATA."
  (tiles--index-forget filepath)
  ;; Deduplicate within this note instead of scanning the entire list of
  ;; files for every common tag.  The old entries have already been removed.
  (let ((tags (delete-dups (copy-sequence (plist-get note-data :tags))))
        (keywords (delete-dups (copy-sequence (plist-get note-data :keywords)))))
    (dolist (tag tags)
      (push filepath (gethash tag tiles--tag-index)))
    (dolist (kw keywords)
      (push filepath (gethash kw tiles--keyword-index)))
    (puthash filepath (cons tags keywords) tiles--file-index-record)))

(defun tiles--index-forget (filepath)
  "Remove FILEPATH from the tag and keyword indices."
  (let ((rec (gethash filepath tiles--file-index-record)))
    (when rec
      (dolist (tag (car rec))
        (let ((files (delete filepath (gethash tag tiles--tag-index))))
          (if files
              (puthash tag files tiles--tag-index)
            (remhash tag tiles--tag-index))))
      (dolist (kw (cdr rec))
        (let ((files (delete filepath (gethash kw tiles--keyword-index))))
          (if files
              (puthash kw files tiles--keyword-index)
            (remhash kw tiles--keyword-index))))
      (remhash filepath tiles--file-index-record))))

(defun tiles--evict-file (filepath)
  "Remove FILEPATH from cache and reverse indices entirely."
  (tiles--index-forget filepath)
  (remhash filepath tiles--content-token-cache)
  (when (gethash filepath tiles--cache)
    (remhash filepath tiles--cache)
    (tiles--cache-changed)))

(defun tiles--reindex-file (filepath)
  "Replace all cached data for FILEPATH, even if its mtime is unchanged."
  (tiles--load-disk-cache-once)
  (tiles--evict-file filepath)
  (tiles--parse-note-file filepath))

(defun tiles--run-when-idle (secs function)
  "Call FUNCTION once Emacs has been idle for SECS seconds; return the timer.
When Emacs is already idle, as in a timer, SECS count from now: a plain
idle timer for less than the time Emacs has been idle would run at once."
  (run-with-idle-timer (let ((idle (current-idle-time)))
                         (if idle (time-add idle secs) secs))
                       nil function))

(defun tiles--cache-changed ()
  "Note that `tiles--cache' changed, and save it after a pause in use.
The cache is also saved when Emacs exits, but a crash would lose it."
  (setq tiles--cache-dirty t)
  (when (and tiles-cache-file
             (not noninteractive)
             (not tiles--cache-save-timer))
    (setq tiles--cache-save-timer
          (tiles--run-when-idle tiles--cache-save-delay
                                #'tiles--save-disk-cache))))

(defun tiles--write-record (file data)
  "Write DATA and a checksum to the unpublished FILE."
  (with-temp-buffer
    (let ((coding-system-for-write 'utf-8-emacs-unix)
          (print-level nil) (print-length nil) (print-circle nil))
      (insert ";; -*- coding: utf-8-emacs-unix -*-\n")
      (prin1 data (current-buffer))
      (insert "\n")
      (insert ";; sha256 " (secure-hash 'sha256 (current-buffer)) "\n")
      (write-region nil nil file nil 'silent))))

(defun tiles--read-record (file)
  "Read one checksummed data record from FILE, or signal an error."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-emacs-unix)
          (coding-system-for-write 'utf-8-emacs-unix)
          (read-circle nil))
      (insert-file-contents file)
      (goto-char (point-max))
      (forward-line -1)
      (unless (and (looking-at ";; sha256 \\([0-9a-f]\\{64\\}\\)\n\\'")
                   (equal (match-string 1)
                          (secure-hash 'sha256 (current-buffer) (point-min) (point))))
        (error "Missing or incorrect checksum"))
      (narrow-to-region (point-min) (point))
      (goto-char (point-min))
      (prog1 (read (current-buffer))
        (skip-chars-forward " \t\r\n")
        (unless (eobp) (error "Unexpected trailing data"))))))

(defun tiles--valid-cache-entry-p (entry)
  "Return non-nil for a well-formed cache ENTRY."
  (and (proper-list-p entry)
       (stringp (car entry))
       (consp (cadr entry))
       (proper-list-p (cadr entry))
       (seq-every-p #'integerp (cadr entry))
       (let ((note (cddr entry)))
         (and (equal (plist-get note :filepath) (car entry))
              (stringp (plist-get note :content))
              (cl-every (lambda (key)
                          (let ((words (plist-get note key)))
                            (and (proper-list-p words) (seq-every-p #'stringp words))))
                        '(:tags :keywords))))))

(defun tiles--cache-file-state (file)
  "Identify the current revision of FILE, including atomic replacements."
  (when-let* ((attrs (file-attributes file)))
    (list (expand-file-name file)
          (file-attribute-device-number attrs)
          (file-attribute-inode-number attrs)
          (file-attribute-size attrs)
          (file-attribute-modification-time attrs)
          (file-attribute-status-change-time attrs))))

(defun tiles--read-disk-cache (file &optional merging)
  "Read FILE, ignoring damaged data.  While MERGING, propagate I/O errors.
A writer must not overwrite a shared cache it lacks permission to read."
  (let ((state (tiles--cache-file-state file)))
    (cond
     ((and merging state (equal state (car tiles--cache-snapshot))
           (file-readable-p file))
      (cdr tiles--cache-snapshot))
     ((or state (file-exists-p file))
      (condition-case err
          (let* ((data (tiles--read-record file))
                 (entries (plist-get data :entries)))
            (unless (and (proper-list-p data) (plist-member data :entries)
                         (proper-list-p entries)
                         (seq-every-p #'tiles--valid-cache-entry-p entries))
              (error "Malformed cache entries"))
            (setq tiles--cache-snapshot (cons state data))
            data)
        (file-error
         (if merging (signal (car err) (cdr err))
           (message "Tiles: cannot read cache: %s" (error-message-string err))
           nil))
        (error
         (unless merging
           (message "Tiles: rebuilding cache %s (%s)" file (error-message-string err))
           (tiles--cache-changed))
         nil))))))

(defun tiles--load-disk-cache-once ()
  "Load the persistent cache on first use, keeping notes already in memory.
Drop missing notes and validate the rest by mtime on first access."
  (unless tiles--cache-loaded
    (setq tiles--cache-loaded t)
    (let ((dir (tiles--rename-directory)))
      (when (and (file-exists-p (expand-file-name "pending" dir))
                 (not (file-locked-p (concat dir ".writer"))))
        (message "TILES: interrupted bulk rename. Run M-x tiles-recover-rename")))
    (when-let* ((file tiles-cache-file)
                (data (tiles--read-disk-cache file)))
      (if (not (eq (plist-get data :version) tiles--cache-version))
          (tiles--cache-changed)
        (dolist (entry (plist-get data :entries))
          (let ((path (car entry)))
            (cond
             ((not (and (stringp path) (file-exists-p path)))
              (tiles--cache-changed))
             ((not (gethash path tiles--cache))
              (puthash path (cdr entry) tiles--cache)
              (tiles--index-record path (cddr entry))))))))))

(defun tiles--with-writer-lock (file function)
  "Run FUNCTION with an exclusive writer lock for FILE.
Use Emacs file locks so dead local writers can be detected.  Wait
briefly for another writer, without prompting or stealing its lock."
  (let ((lock (concat file ".writer"))
        (create-lockfiles t)
        (lock-file-name-transforms nil)
        (tries 25)
        acquired)
    (unwind-protect
        (progn
          (while (and (not acquired) (> tries 0))
            (unless (file-locked-p lock)
              ;; Another writer may win between the check and lock-file.
              (cl-letf (((symbol-function 'ask-user-about-lock) #'ignore))
                (lock-file lock))
              (setq acquired (eq t (file-locked-p lock))))
            (unless acquired
              (setq tries (1- tries))
              (sleep-for 0.02)))
          (unless acquired (error "Another writer is busy: %s" file))
          (funcall function))
      (when acquired (unlock-file lock)))))

(defun tiles--merged-cache-entries (file)
  "Combine the latest cache in FILE with current notes while locked.
Only keep entries matching the note on disk.  A stale session must
not resurrect a deleted note or overwrite another session's edit."
  (let ((data (tiles--read-disk-cache file t))
        (merged (make-hash-table :test 'equal :size (hash-table-count tiles--cache)))
        entries)
    (cl-labels ((keep (path value)
                  (when (and (stringp path) (car-safe value)
                             (equal (car value)
                                    (file-attribute-modification-time (file-attributes path))))
                    (puthash path value merged))))
      (maphash #'keep tiles--cache)
      (when (eq (plist-get data :version) tiles--cache-version)
        (dolist (entry (plist-get data :entries))
          (unless (gethash (car entry) merged)
            (keep (car entry) (cdr entry))))))
    (maphash (lambda (path value) (push (cons path value) entries)) merged)
    entries))

(defun tiles--write-disk-cache (file)
  "Merge and atomically replace FILE while holding its writer lock."
  (let ((data (list :version tiles--cache-version
                    :entries (tiles--merged-cache-entries file)))
        (tmp (make-temp-file (concat file "."))))
    (unwind-protect
        (progn
          (tiles--write-record tmp data)
          (rename-file tmp file t)
          (setq tmp nil tiles--cache-dirty nil
                tiles--cache-snapshot (cons (tiles--cache-file-state file) data)))
      (when tmp (ignore-errors (delete-file tmp))))))

(defun tiles--save-disk-cache ()
  "Persist changes after loading the saved cache, even for an empty index."
  (when tiles--cache-save-timer
    (cancel-timer tiles--cache-save-timer)
    (setq tiles--cache-save-timer nil))
  (when (and tiles-cache-file tiles--cache-loaded tiles--cache-dirty)
    (let ((file (expand-file-name tiles-cache-file)))
      (condition-case err
          (progn
            (make-directory (file-name-directory file) t)
            (tiles--with-writer-lock file (lambda () (tiles--write-disk-cache file))))
        (error
         (tiles--cache-changed)
         (message "Tiles: failed to save cache to %s: %s"
                  file (error-message-string err)))))))

(defun tiles--ensure-index (&optional files)
  "Ensure the reverse index covers the current notes, optionally given as FILES.
On kqueue a directory watch misses writes to an existing file.  Check
mtimes there and when watches could not be installed, without opening a
separate file descriptor for every note."
  (tiles--load-disk-cache-once)
  (cond
   ((not tiles--index-complete)
    (let ((notes (or files (tiles--get-all-tile-files))))
      (dolist (file notes) (tiles--parse-note-file file))
      (tiles--index-finish notes)))
   ((and tiles-watch-files tiles--check-mtimes)
    (tiles--check-index-mtimes files))))

(defun tiles--check-index-mtimes (files)
  "Refresh changed notes in FILES, or walk the note directories if nil.
Reading names and attributes together avoids sorting the whole tree
and calling `file-attributes' separately for every note on each search."
  (let ((count 0))
    (cl-labels
        ((check (file attrs)
           (when-let* ((mtime (file-attribute-modification-time attrs)))
             (cl-incf count)
             (unless (equal mtime (car (gethash file tiles--cache)))
               (tiles--reindex-file file)
               (tiles--archive-note-later file))))
         (walk (dir)
           (dolist (entry (directory-files-and-attributes
                           dir t directory-files-no-dot-files-regexp t 'integer))
             (let ((path (car entry)) (attrs (cdr entry)))
               (cond
                ((eq t (file-attribute-type attrs))
                 (unless (tiles--no-notes-path-p path) (walk path)))
                ((tiles--tile-file-p path) (check path attrs)))))))
      (cond (files (dolist (file files) (check file (file-attributes file))))
            ((file-directory-p tiles-directory) (walk tiles-directory))))
    ;; Additions have already been indexed.  Only deletions need a list
    ;; of surviving paths to evict the obsolete entries.
    (when (> (hash-table-count tiles--cache) count)
      (tiles--index-finish (or files (tiles--get-all-tile-files))))))

(defun tiles--index-finish (files)
  "Mark the index complete, FILES being every note on disk, all parsed.
Evicts the cached notes not in FILES and installs the file watches."
  (let ((current (make-hash-table :test 'equal :size (length files)))
        stale)
    (dolist (file files)
      (puthash file t current))
    (maphash (lambda (file _)
               (unless (gethash file current)
                 (push file stale)))
             tiles--cache)
    (dolist (file stale)
      (tiles--evict-file file))
    (setq tiles--index-complete t)
    (when tiles-watch-files
      (tiles--start-file-watch))))

(defun tiles--files-with-substring (index text)
  "Return files whose keys in INDEX contain the literal substring TEXT."
  (let ((pattern (regexp-quote text)) out)
    (maphash (lambda (key files)
               (when (string-match-p pattern key)
                 (setq out (append files out))))
             index)
    (delete-dups out)))

(defun tiles--files-with-keyword-substring (keyword)
  "Return files matching KEYWORD after normalization."
  (tiles--files-with-substring tiles--keyword-index (tiles--normalize-keyword keyword)))

(defun tiles--files-matching-tag-query (query-and-groups &optional all-files)
  "Return files matching tag QUERY-AND-GROUPS via the reverse index.
ALL-FILES, if supplied, lists all notes for index validation.
AND within each group, OR across groups."
  (tiles--ensure-index all-files)
  (let (result)
    (dolist (and-group query-and-groups)
      (when and-group
        (let ((files (tiles--files-with-substring tiles--tag-index (car and-group))))
          (dolist (qtag (cdr and-group))
            (setq files (seq-intersection
                         files
                         (tiles--files-with-substring tiles--tag-index qtag)
                         #'equal)))
          (setq result (append files result)))))
    (delete-dups result)))

(defun tiles--files-matching-keyword-and-group (and-group)
  "Return files matching every term in AND-GROUP.
AND-GROUP is a list of (NEGATE . TERM) pairs as produced by
`tiles--parse-keyword-query'.  Positive terms intersect; negative terms
are subtracted.  An all-negative group starts from the universe of all
indexed files."
  (let ((positive (seq-filter (lambda (t1) (not (car t1))) and-group))
        (negative (seq-filter #'car and-group))
        files)
    (cond
     (positive
      (setq files (tiles--files-with-keyword-substring (cdr (car positive))))
      (dolist (term (cdr positive))
        (setq files (seq-intersection
                     files
                     (tiles--files-with-keyword-substring (cdr term))
                     #'equal))))
     (negative
      (setq files (hash-table-keys tiles--file-index-record))))
    (dolist (term negative)
      (let ((excluded (tiles--files-with-keyword-substring (cdr term))))
        (setq files (seq-difference files excluded #'equal))))
    files))

(defun tiles--files-matching-keyword-query (query-and-groups &optional all-files)
  "Return files matching keyword QUERY-AND-GROUPS via the reverse index.
ALL-FILES, if supplied, lists all notes for index validation.
QUERY-AND-GROUPS is the output of `tiles--parse-keyword-query'.
AND within each group, OR across groups; `!'-prefixed terms negate."
  (tiles--ensure-index all-files)
  (let (out)
    (dolist (and-group query-and-groups)
      (when and-group
        (setq out (append (tiles--files-matching-keyword-and-group and-group)
                          out))))
    (delete-dups out)))

(defun tiles--sort-newest-first (files)
  "Return FILES sorted by filename descending (newest first)."
  (sort (copy-sequence files)
        (lambda (a b)
          (string> (file-name-nondirectory a)
                   (file-name-nondirectory b)))))

(defun tiles--watched-directories ()
  "Return the list of directories that should be watched for changes.
That is `tiles-directory', every directory containing tile files, and
every directory in between (e.g. YYYY/ for notes in YYYY/MM/), so a
new subfolder created inside one of them is noticed."
  (let ((root (directory-file-name (expand-file-name tiles-directory)))
        dirs)
    (when (file-exists-p root)
      (push root dirs)
      (dolist (file (tiles--get-all-tile-files))
        (let ((dir (directory-file-name
                    (file-name-directory (expand-file-name file)))))
          (while (and (not (member dir dirs))
                      (string-prefix-p root dir))
            (push dir dirs)
            (setq dir (directory-file-name (file-name-directory dir)))))))
    dirs))

(defun tiles--start-file-watch ()
  "Install `file-notify' watches for all current note directories.
Replaces any watches installed by a previous call."
  (setq tiles--check-mtimes t)
  (when (require 'filenotify nil t)
    (setq tiles--check-mtimes (featurep 'kqueue))
    (tiles--stop-file-watch)
    (dolist (dir (tiles--watched-directories))
      (condition-case nil
          (let ((desc (file-notify-add-watch
                       dir '(change attribute-change)
                       #'tiles--handle-file-event)))
            (push (cons dir desc) tiles--file-watches))
        (file-notify-error (setq tiles--check-mtimes t))))))

(defun tiles--stop-file-watch ()
  "Remove all active `file-notify' watches."
  (dolist (entry tiles--file-watches)
    (ignore-errors (file-notify-rm-watch (cdr entry))))
  (setq tiles--file-watches nil))

(defun tiles--tile-file-p (path)
  "Return non-nil if PATH names a TILES note file."
  (and (stringp path)
       (string-match-p "\\`T[0-9]\\{14\\}\\.org\\'" (file-name-nondirectory path))))

(defun tiles--handle-file-event (event)
  "React to a `file-notify' EVENT touching a tile file."
  (let* ((action (nth 1 event))
         (old (nth 2 event))
         (file (if (eq action 'renamed) (nth 3 event) old)))
    (when (memq action '(deleted renamed))
      (cond ((tiles--tile-file-p old) (tiles--evict-file old))
            ((assoc old tiles--file-watches) (setq tiles--index-complete nil))))
    (when (and (memq action '(created renamed changed attribute-changed))
               file (not (tiles--no-notes-path-p file)))
      (cond
       ((tiles--tile-file-p file)
        (when (and (tiles--reindex-file file) (not (eq action 'attribute-changed)))
          (tiles--archive-note-later file)))
       ((and (memq action '(created renamed)) (file-directory-p file))
        ;; The directory may have arrived with notes before a watch was set.
        (setq tiles--index-complete nil)
        (when tiles-archive-urls
          (dolist (note (directory-files-recursively file "^T[0-9]\\{14\\}\\.org$"))
            (tiles--archive-note-later note))))))))

(add-hook 'kill-emacs-hook #'tiles--save-disk-cache)

;;; Background preload (`tiles-preload')

(defun tiles--preload-schedule ()
  "Start the background preload after `tiles-preload' idle seconds.
Not in batch mode, where idle timers never run."
  (tiles--preload-cancel)
  (when (and tiles-preload (not noninteractive))
    (setq tiles--preload-timer
          (tiles--run-when-idle tiles-preload #'tiles--preload-start))))

(defun tiles--preload-cancel ()
  "Stop the background preload."
  (when tiles--preload-timer
    (cancel-timer tiles--preload-timer))
  (setq tiles--preload-timer nil
        tiles--preload-phase nil
        tiles--preload-files nil))

(defun tiles--preload-start ()
  "Begin the background preload: load the saved cache, list the notes."
  (setq tiles--preload-timer nil)
  (when (and tiles-preload (file-directory-p tiles-directory))
    (setq tiles--preload-stats (cons (float-time) (cons 0.0 0)))
    (let ((t0 (float-time)))
      (tiles--load-disk-cache-once)
      (setq tiles--preload-phase 'parse
            tiles--preload-files (unless tiles--index-complete
                                   (tiles--get-all-tile-files)))
      (setcar (cdr tiles--preload-stats) (- (float-time) t0)))
    ;; Loading the cache was a step of its own.
    (setq tiles--preload-timer
          (tiles--run-when-idle 0.01 #'tiles--preload-step))))

(defun tiles--preload-step ()
  "Do one slice of the background preload, then schedule the next.
A slice lasts `tiles--preload-slice' seconds, or until input arrives.
Phase `parse' reads the notes, then completes the index (the watches
included); phase `tokens' prepares the words of each note for
`tiles-show-similar'.  The next slice follows at once while Emacs stays
idle; once the user types, it waits for as much idle time as Emacs had
had when it stopped."
  (setq tiles--preload-timer nil)
  (let* ((t0 (float-time))
         (deadline (+ t0 tiles--preload-slice)))
    ;; At least one note per step, so that it always moves on.
    (while (progn (tiles--preload-advance)
                  (and tiles--preload-phase
                       (< (float-time) deadline)
                       (not (input-pending-p)))))
    (when tiles--preload-stats
      (setcar (cdr tiles--preload-stats)
              (+ (cadr tiles--preload-stats) (- (float-time) t0)))
      (setcdr (cdr tiles--preload-stats) (1+ (cddr tiles--preload-stats)))))
  (cond
   (tiles--preload-phase
    (setq tiles--preload-timer
          (tiles--run-when-idle 0.01 #'tiles--preload-step)))
   ((and tiles-debug tiles--preload-stats)
    (message "[TILES debug] preload: %d notes, %.1fms of work in %d steps over %.1fs"
             (hash-table-count tiles--cache)
             (* 1000 (cadr tiles--preload-stats))
             (cddr tiles--preload-stats)
             (- (float-time) (car tiles--preload-stats))))))

(defun tiles--preload-advance ()
  "Do the next unit of work of the background preload: one note."
  (pcase tiles--preload-phase
    ('parse
     (if (and tiles--preload-files (not tiles--index-complete))
         (tiles--parse-note-file (pop tiles--preload-files))
       (tiles--preload-finish-index)
       (setq tiles--preload-phase 'tokens
             tiles--preload-files (hash-table-keys tiles--file-index-record))))
    ('tokens
     (if tiles--preload-files
         (let ((file (pop tiles--preload-files)))
           (when (file-exists-p file)
             (tiles--file-content-tokens file)))
       (setq tiles--preload-phase nil)))))

(defun tiles--preload-finish-index ()
  "Complete the index once the background preload has read the notes.
Lists the notes again, for those that came while it worked, which are
the only ones read here."
  (unless tiles--index-complete
    (let ((files (tiles--get-all-tile-files)))
      (dolist (file files)
        (unless (gethash file tiles--cache)
          (tiles--parse-note-file file)))
      (tiles--index-finish files))))

(defconst tiles--paragraph-separator "\n\\(?:[ \t\r]*\n\\)+"
  "One or more blank lines between paragraphs, including indented lines.")

(defun tiles--private-paragraph-p (paragraph)
  "Return non-nil if PARAGRAPH starts with &&."
  (string-prefix-p "&&" (string-trim-left paragraph)))

(defun tiles--strip-private-paragraphs (content)
  "Remove paragraphs starting with && from CONTENT."
  (let* ((paras (split-string content tiles--paragraph-separator t))
         (public (seq-remove #'tiles--private-paragraph-p paras)))
    (mapconcat #'identity public "\n\n")))

(defun tiles--extract-private-paragraphs (content)
  "Extract paragraphs starting with && from CONTENT, with && prefix removed."
  (let* ((paras (split-string content tiles--paragraph-separator t))
         (private (seq-filter #'tiles--private-paragraph-p paras)))
    (mapcar (lambda (p) (string-trim (substring (string-trim-left p) 2)))
            private)))

(defun tiles--normalize-keyword (kw)
  "Normalize keyword KW by replacing hyphens with spaces."
  (replace-regexp-in-string "-" " " kw))

(defun tiles--extract-keywords (text)
  "Extract bold keywords from TEXT.
Bold words in `org-mode' are surrounded by *asterisks*.
Hyphens are normalized to spaces so \"Falcon-9\" and \"Falcon 9\" are equivalent."
  (let ((keywords nil)
        (pos 0))
    (while (string-match "\\*\\([^*\n]+\\)\\*" text pos)
      (push (tiles--normalize-keyword (match-string 1 text)) keywords)
      (setq pos (match-end 0)))
    (delete-dups (nreverse keywords))))

(defun tiles--parse-tag-query (query)
  "Parse QUERY into AND-groups for tag matching.
`/' means AND (all tags must match), space means OR (any group matches).
\"b218/lx2026 misc\" becomes ((\"b218\" \"lx2026\") (\"misc\"))."
  (let ((or-parts (split-string query " " t)))
    (mapcar (lambda (part) (split-string part "/" t))
            or-parts)))

(defun tiles--contains-term-p (term words)
  "Return non-nil if TERM occurs as a literal substring of any of WORDS."
  (let ((pattern (regexp-quote term)))
    (seq-some (lambda (word) (string-match-p pattern word)) words)))

(defun tiles--note-matches-tag-p (note-data query-and-groups)
  "Check if NOTE-DATA matches QUERY-AND-GROUPS.
QUERY-AND-GROUPS is a list of AND-groups.  Each AND-group is a list of tags
that must all be present.  Groups are combined with OR logic.
For example, ((\"b218\" \"lx2026\") (\"misc\")) means:
notes with both b218 AND lx2026, OR notes with misc."
  (let ((note-tags (plist-get note-data :tags)))
    (seq-some (lambda (and-group)
                (seq-every-p (lambda (qtag)
                               (tiles--contains-term-p qtag note-tags))
                             and-group))
              query-and-groups)))

(defun tiles--parse-keyword-query (query)
  "Parse QUERY into AND-groups for keyword matching.
`/' means AND (all terms in the group must match), space means OR (any
group matches).  A `!' prefix on a term negates it (the keyword must
NOT be present in the note).  Hyphens inside a term are preserved here;
normalization happens at match time.

Each AND-group is returned as a list of (NEGATE . TERM) cons cells.
For example, \"foo/!bar baz\" parses to
\((nil . \"foo\") (t . \"bar\")) ((nil . \"baz\"))."
  (mapcar (lambda (part)
            (mapcar (lambda (term)
                      (if (string-prefix-p "!" term)
                          (cons t (substring term 1))
                        (cons nil term)))
                    (split-string part "/" t)))
          (split-string query " " t)))

(defun tiles--note-matches-keyword-p (note-data query-and-groups)
  "Check if NOTE-DATA matches QUERY-AND-GROUPS.
QUERY-AND-GROUPS is the output of `tiles--parse-keyword-query': a list
of AND-groups, each a list of (NEGATE . TERM) pairs.  All terms in a
group must match (positive terms present, negative terms absent);
groups are OR'd together."
  (let ((note-keywords (plist-get note-data :keywords)))
    (seq-some
     (lambda (and-group)
       (seq-every-p
        (lambda (term)
          (let ((has (tiles--contains-term-p (tiles--normalize-keyword (cdr term))
                                             note-keywords)))
            (if (car term) (not has) has)))
        and-group))
     query-and-groups)))

(defun tiles--validate-note-format (content)
  "Validate that CONTENT follows the TILES note format.
Returns t if valid, or an error message string.
Checks that the last non-empty line is a tag line preceded by a blank line."
  (let* ((lines (split-string content "\n"))
         (i (1- (length lines))))
    ;; Skip trailing empty lines
    (while (and (>= i 0) (string-empty-p (string-trim (nth i lines))))
      (setq i (1- i)))
    (cond
     ((< i 0)
      "Note is empty")
     ((< i 2)
      "Note must have at least content, a blank line, and tags")
     ((not (string-match-p "^[a-zA-Z0-9/_-]+$" (string-trim (nth i lines))))
      "Last line must be tags (letters, numbers, hyphens, separated by /)")
     ((not (string-empty-p (string-trim (nth (1- i) lines))))
      "Tags must be preceded by a blank line")
     (t t))))

;;; Link archiving

;; Off unless `tiles-archive-urls' is set.  Pages are fetched and saved
;; by the WARC code near the end of this file (prefix `tiles-warc-'),
;; which also sets up how Emacs opens WARC files while archiving is on
;; (`tiles--warc-setup', called by `tiles--archive-urls-watcher').

(defvar tiles-warc-capture-compress)

(defun tiles--archive-enabled-p ()
  "Return non-nil if the web pages linked from notes are to be archived."
  tiles-archive-urls)

(defun tiles--archive-check-enabled ()
  "Signal a `user-error' unless archiving is on."
  (unless (tiles--archive-enabled-p)
    (user-error "Archiving is off: set `tiles-archive-urls' to t to turn it on")))

(defun tiles--note-label (note)
  "Return how messages name NOTE: its date and time, such as 2026-09-24 10:15."
  (or (tiles--filename-to-timestamp (file-name-nondirectory note))
      (file-name-base note)))

(defun tiles--archive-directory ()
  "Return the directory holding the web archives of linked pages."
  (expand-file-name "warc" tiles-directory))

(defun tiles--archive-path-p (path)
  "Return non-nil if PATH is `tiles--archive-directory' or inside it."
  (string-prefix-p (file-name-as-directory (tiles--archive-directory))
                   (file-name-as-directory (expand-file-name path))))

(defun tiles--note-mirror-directory (note base)
  "Return the folder mirroring, inside BASE, the folder where NOTE belongs.
That is the folder `tiles--note-filepath' gives, from the note's date
when `tiles-year-subfolders' is set, not the one the note is in: a note
moved by sync keeps its archives and attachments.  Return nil if NOTE
is not in `tiles-directory'."
  (let* ((root (expand-file-name tiles-directory))
         (note (expand-file-name note))
         (relative (file-relative-name (file-name-directory note) root)))
    (unless (or (string-prefix-p "../" relative)
                (file-name-absolute-p relative))
      (let ((home (file-name-directory
                   (tiles--note-filepath (file-name-nondirectory note) note))))
        (file-name-as-directory
         (expand-file-name (file-relative-name home root) base))))))

(defun tiles--note-archive-directory (note)
  "Return the directory for the web archives of NOTE, or nil.
It mirrors, inside `tiles--archive-directory', the folder where NOTE
belongs (see `tiles--note-mirror-directory'): warc/2026/09/ for a note
of September 2026 when `tiles-year-subfolders' is \"%Y/%m\".  Return
nil if NOTE is not in `tiles-directory'."
  (tiles--note-mirror-directory note (tiles--archive-directory)))

(defun tiles--no-notes-path-p (path)
  "Return non-nil if PATH is in a folder where no note is ever kept.
Skip web archives, attachments and temporary bulk rename files."
  (or (tiles--archive-path-p path)
      (tiles--attach-path-p path)
      (string-prefix-p (file-name-as-directory (tiles--rename-directory))
                       (file-name-as-directory (expand-file-name path)))))

(defun tiles--note-in-directory-p (file)
  "Return non-nil if FILE is a note under `tiles-directory'."
  (and (tiles--tile-file-p file)
       (string-prefix-p (file-name-as-directory (expand-file-name tiles-directory))
                        (expand-file-name file))
       (not (tiles--no-notes-path-p file))))

(defun tiles--archive-suffix (n)
  "Return the letters added to the name of a note for its Nth web archive.
N counts from 0: the letters are a to z, then aa, ab, and so on."
  (let ((suffix ""))
    (setq n (1+ n))
    (while (> n 0)
      (setq n (1- n)
            suffix (concat (string (+ ?a (% n 26))) suffix)
            n (/ n 26)))
    suffix))

(defun tiles--note-archives (note)
  "Return the web archive files of NOTE."
  (let ((dir (tiles--note-archive-directory note)))
    (when (and dir (file-directory-p dir))
      (directory-files dir t (concat "\\`" (regexp-quote (file-name-base note))
                                     "[a-z]+\\.warc\\(?:\\.gz\\)?\\'")))))

(defun tiles--new-archive-file (note)
  "Return the file for a new web archive of NOTE, or nil.
It is named after NOTE, with the first unused suffix letters."
  (when-let* ((dir (tiles--note-archive-directory note)))
    (let ((base (expand-file-name (file-name-base note) dir))
          (n 0))
      (while (let ((suffix (tiles--archive-suffix n)))
               (or (file-exists-p (concat base suffix ".warc"))
                   (file-exists-p (concat base suffix ".warc.gz"))))
        (setq n (1+ n)))
      (concat base (tiles--archive-suffix n)
              (if tiles-warc-capture-compress ".warc.gz" ".warc")))))

(defun tiles--note-urls (content)
  "Return the http and https URLs linked from CONTENT, without duplicates.
Both Org bracket links and plain URLs count.  They are returned in the
order they appear in CONTENT."
  (with-temp-buffer
    (insert content)
    (let (found)
      (goto-char (point-min))
      (while (re-search-forward "\\[\\[\\(https?://[^][]+\\)\\]" nil t)
        (push (cons (match-beginning 0) (match-string-no-properties 1)) found)
        ;; Hide the link from the search for plain URLs below.
        (replace-match (make-string (- (match-end 0) (match-beginning 0)) ?\s) t t))
      (goto-char (point-min))
      (while (re-search-forward "https?://[^][ \t\n<>\"]+" nil t)
        (let ((url (match-string-no-properties 0)))
          ;; Leave out the punctuation that follows a URL in a sentence.
          (while (or (string-match-p "[.,;:!?'\"]\\'" url)
                     (and (string-suffix-p ")" url)
                          (not (string-match-p "(" url))))
            (setq url (substring url 0 -1)))
          (push (cons (match-beginning 0) url) found)))
      (delete-dups (mapcar #'cdr (sort found (lambda (a b) (< (car a) (car b)))))))))

(defun tiles--archive-excluded-p (url)
  "Return non-nil if the page at URL is not to be archived.
That is if URL is on a host in `tiles-archive-exclude-hosts', or ends
in an extension in `tiles-archive-exclude-file-types'."
  (let* ((parsed (url-generic-parse-url url))
         (host (downcase (or (url-host parsed) "")))
         (path (car (url-path-and-query parsed)))
         (extension (and path (file-name-extension path))))
    (or (seq-some (lambda (excluded)
                    (let ((excluded (downcase excluded)))
                      (or (string= host excluded)
                          (string-suffix-p (concat "." excluded) host))))
                  tiles-archive-exclude-hosts)
        (and extension
             (member-ignore-case extension tiles-archive-exclude-file-types)
             t))))

(defun tiles--archive-excluded-type-p (type)
  "Return non-nil if the media TYPE is in `tiles-archive-exclude-file-types'."
  (seq-some (lambda (extension)
              (equal type (mailcap-extension-to-mime (concat "." extension))))
            tiles-archive-exclude-file-types))

(defun tiles--note-pending-urls (note)
  "Return the URLs linked from NOTE that still need to be archived.
They are the links to archive, in the form `tiles-warc-canonical-url'
gives, minus those archived already or queued for NOTE."
  (when (and (tiles--tile-file-p note)
             (file-exists-p note)
             (tiles--note-archive-directory note))
    (let* ((note (expand-file-name note))
           (urls (seq-remove
                  #'tiles--archive-excluded-p
                  (delete-dups
                   (delq nil (mapcar (lambda (url)
                                       (ignore-errors (tiles-warc-canonical-url url)))
                                     (tiles--note-urls
                                      (with-temp-buffer
                                        (insert-file-contents note)
                                        (buffer-string)))))))))
      (when urls
        (let ((known (tiles--note-known-urls note)))
          (seq-remove (lambda (url)
                        (or (member url known)
                            (gethash url tiles--archive-skipped)))
                      urls))))))

(defun tiles--note-jobs (note)
  "Return the links of NOTE being archived or queued, as (NOTE . URL)."
  (let ((note (expand-file-name note)))
    (seq-filter (lambda (job) (equal (car job) note))
                (cons tiles--archive-current tiles--archive-queue))))

(defun tiles--note-known-urls (note)
  "Return the URLs NOTE has archives of, or that are queued for it.
The archives' URLs include the redirects that led to their pages."
  (append (mapcan (lambda (file)
                    (ignore-errors (tiles-warc-archived-urls file)))
                  (tiles--note-archives note))
          (mapcar #'cdr (tiles--note-jobs note))))

(defun tiles--archive-note (note)
  "Archive the web pages linked from NOTE that are not archived yet.
They are queued and fetched in the background, one at a time.  Does
nothing unless `tiles-archive-urls' is non-nil."
  (when (tiles--archive-enabled-p)
    (when-let* ((note (expand-file-name note))
                (new (tiles--note-pending-urls note)))
      (setq tiles--archive-queue
            (append tiles--archive-queue
                    (mapcar (lambda (url) (cons note url)) new)))
      (tiles--archive-next))))

(defun tiles--archive-next ()
  "Archive the next queued link, unless one is being archived.
Its download starts once Emacs has been idle for
`tiles--archive-idle-delay' seconds."
  (unless tiles--archive-current
    (when-let* ((job (pop tiles--archive-queue)))
      (setq tiles--archive-current job)
      (let ((idle (current-idle-time)))
        (if (or (<= tiles--archive-idle-delay 0)
                (and idle (>= (float-time idle) tiles--archive-idle-delay)))
            (run-at-time 0 nil #'tiles--archive-start job)
          (run-with-idle-timer tiles--archive-idle-delay nil
                               #'tiles--archive-start job))))))

(defun tiles--archive-start (job)
  "Start archiving JOB, a (NOTE . URL) cons, then the next queued link."
  (condition-case err
      (tiles-warc-capture-in-background
       (cdr job)
       ;; Chosen once the page is fetched: the note may have been
       ;; renamed meanwhile (which updates JOB), or deleted.
       (lambda (status type)
         (when (<= 200 status 299)
           (if (tiles--archive-excluded-type-p type)
               (ignore (puthash (cdr job) type tiles--archive-skipped))
             (and (file-exists-p (car job))
                  (tiles--new-archive-file (car job))))))
       (lambda (file status problem)
         (let ((skipped (gethash (cdr job) tiles--archive-skipped)))
           ;; The link is done whatever goes wrong while reporting it:
           ;; otherwise no other link would be archived this session.
           (unwind-protect
               (condition-case err
                   (cond
                    (file
                     (tiles--archive-log "Tiles: archived %s in %s"
                                         (cdr job) (file-name-nondirectory file))
                     (when-let* ((buffer (get-file-buffer (car job))))
                       (with-current-buffer buffer
                         (tiles--archive-list-show))))
                    (problem
                     (tiles--archive-log "Tiles: could not archive %s: %s" (cdr job) problem))
                    (skipped
                     (tiles--archive-log "Tiles: did not archive %s: it is %s" (cdr job) skipped))
                    ((not (<= 200 status 299))
                     (tiles--archive-log "Tiles: did not archive %s: the server answered %d"
                                         (cdr job) status)))
                 (error
                  (tiles--archive-log "Tiles: error after archiving %s: %s"
                                      (cdr job) (error-message-string err))))
             (tiles--archive-done job (unless file
                                        (tiles--archive-reason status problem skipped)))))))
    (error
     (tiles--archive-log "Tiles: could not archive %s: %s"
                         (cdr job) (error-message-string err))
     (tiles--archive-done job "error"))))

(defun tiles--archive-log (format-string &rest args)
  "Log a message about one link, formatted from FORMAT-STRING and ARGS.
It goes to the *Messages* buffer without being shown: the echo area
shows one summary per note instead (see `tiles--archive-summary').  In
batch mode, where there is no echo area, it is printed."
  (let ((inhibit-message (not noninteractive)))
    (apply #'message format-string args)))

(defun tiles--archive-reason (status problem skipped)
  "Return why a link was not archived, in a word or two, for the summary.
STATUS, PROBLEM and SKIPPED are the status code, error message and
excluded media type of the attempt, when there are."
  (let ((case-fold-search t))
    (cond
     (skipped (upcase (car (last (split-string skipped "/")))))
     (problem
      (cond ((string-prefix-p "Cannot connect" problem) "cannot connect")
            ((string-prefix-p "No data" problem) "timed out")
            ((string-prefix-p "No HTTP response" problem) "no response")
            ((string-match-p "redirect" problem) "redirects")
            (t "error")))
     ((and status (not (<= 200 status 299))) (number-to-string status))
     (t "note deleted"))))

(defun tiles--archive-done (job reason)
  "Count JOB as archived, or as not archived for REASON, and go on.
Once the last queued link of the note is done, show the summary, then
start archiving the next link."
  (let* ((note (car job))
         (result (or (gethash note tiles--archive-results) (list 0))))
    (if reason
        (setcdr result (append (cdr result) (list (cons (cdr job) reason))))
      (setcar result (1+ (car result))))
    (puthash note result tiles--archive-results)
    (setq tiles--archive-current nil)
    (unless (assoc note tiles--archive-queue)
      (remhash note tiles--archive-results)
      (tiles--archive-summary note result))
    (tiles--archive-next)))

(defun tiles--archive-summary (note result)
  "Show how many links of NOTE were archived.
RESULT is (ARCHIVED . NOT-ARCHIVED): the number of links archived, and
a list of (URL . REASON) for the others."
  (let* ((archived (car result))
         (missed (cdr result))
         (total (+ archived (length missed))))
    (message "Tiles: note %s: %d of %d link%s archived%s"
             (tiles--note-label note)
             archived total (if (= total 1) "" "s")
             (if missed
                 (concat "; not archived: "
                         (mapconcat (lambda (miss)
                                      (format "%s (%s)"
                                              (or (url-host (url-generic-parse-url (car miss)))
                                                  (car miss))
                                              (cdr miss)))
                                    missed ", "))
               ""))))

(defun tiles--archive-rename (note new-note move)
  "Use MOVE to rename each web archive of NOTE after NEW-NOTE."
  (let ((dir (tiles--note-archive-directory new-note))
        (base (file-name-base note)))
    (when dir
      (dolist (file (tiles--note-archives note))
        (make-directory dir t)
        (funcall move file
                 (expand-file-name
                  (concat (file-name-base new-note)
                          (substring (file-name-nondirectory file) (length base)))
                  dir))))))

(defun tiles--archive-retarget (note new-note)
  "Retarget downloads and results from NOTE to NEW-NOTE."
  (let ((note (expand-file-name note)))
    (dolist (job (cons tiles--archive-current tiles--archive-queue))
      (when (equal (car job) note)
        (setcar job (expand-file-name new-note))))
    (when-let* ((result (gethash note tiles--archive-results)))
      (remhash note tiles--archive-results)
      (puthash (expand-file-name new-note) result tiles--archive-results))))

(defun tiles--archive-after-save ()
  "Archive the new links of the note saved in the current buffer."
  (when (and tiles-archive-urls
             buffer-file-name
             (tiles--tile-file-p buffer-file-name))
    (tiles--archive-note buffer-file-name)))

(defvar tiles--archive-external-delay 60
  "Seconds to wait before archiving the links of a note changed on disk.
The change may come from another device that archives the same links:
waiting lets its archives arrive first, so that pages are not saved
twice.  It also lets a file being written by sync be complete.")

(defvar tiles--archive-scan-timers (make-hash-table :test 'equal)
  "Timers of the notes changed on disk that wait to have their links archived.")

(defun tiles--archive-note-later (note)
  "Archive the new links of NOTE, changed on disk, after a while.
See `tiles--archive-external-delay'.  Each new change of NOTE starts
the wait again."
  (when tiles-archive-urls
    (let ((note (expand-file-name note)))
      (when-let* ((timer (gethash note tiles--archive-scan-timers)))
        (cancel-timer timer))
      (puthash note
               (run-with-timer tiles--archive-external-delay nil
                               (lambda ()
                                 (remhash note tiles--archive-scan-timers)
                                 (tiles--archive-note note)))
               tiles--archive-scan-timers))))

(add-hook 'after-save-hook #'tiles--archive-after-save)

;;;###autoload
(defun tiles-archive-links (&optional note)
  "Archive the links of NOTE that are not archived yet, now.
Saving a note does it already; this tries again the links that could
not be archived, without changing the note.  NOTE is the note visited
in the current buffer or, in the dashboard, the note on the current
line.  If its buffer has unsaved changes, offer to save it first.
Needs `tiles-archive-urls'.  Return the number of links of NOTE being
archived."
  (interactive)
  (let ((note (expand-file-name (or note (tiles--attach-target-note)))))
    (tiles--archive-check-enabled)
    (unless (tiles--note-archive-directory note)
      (user-error "The note is not in `tiles-directory': %s" note))
    (when-let* ((buffer (get-file-buffer note)))
      (when (and (buffer-modified-p buffer)
                 (y-or-n-p (format "Save note %s first? " (tiles--note-label note))))
        ;; Saving archives its new links.
        (with-current-buffer buffer
          (save-buffer))))
    (tiles--archive-note note)
    (let ((count (length (tiles--note-jobs note))))
      (message "Tiles: note %s: %s" (tiles--note-label note)
               (if (zerop count)
                   "no link left to archive"
                 (format "archiving %d link%s in the background"
                         count (if (= count 1) "" "s"))))
      count)))

;;; Attached files

;; Files attached to a note (PDFs, images, anything) are kept in their
;; own folder, attach/YYYY/MM/TYYYYMMDDHHMMSS/ when `tiles-year-subfolders'
;; is "%Y/%m", mirroring the note folders as warc/ does.  The note file
;; itself is never changed, so nothing about attachments reaches the
;; previews, the search, the dynamic blocks or any export.  They are
;; listed below the note (see the next section), follow it when its date
;; changes, and are deleted with it.

(defun tiles--attach-directory ()
  "Return the directory holding the files attached to notes."
  (expand-file-name "attach" tiles-directory))

(defun tiles--attach-path-p (path)
  "Return non-nil if PATH is `tiles--attach-directory' or inside it."
  (string-prefix-p (file-name-as-directory (tiles--attach-directory))
                   (file-name-as-directory (expand-file-name path))))

(defun tiles--note-attach-directory (note)
  "Return the folder of the files attached to NOTE, or nil.
It is named after the note, inside the folder mirroring, in
`tiles--attach-directory', the folder where NOTE belongs (see
`tiles--note-mirror-directory').  Return nil if NOTE is not in
`tiles-directory'."
  (when-let* ((dir (tiles--note-mirror-directory note (tiles--attach-directory))))
    (file-name-as-directory (expand-file-name (file-name-base note) dir))))

(defun tiles--note-attachments (note)
  "Return the files attached to NOTE, in name order.
Hidden files, such as .DS_Store, and folders are not attachments."
  (let ((dir (tiles--note-attach-directory note)))
    (when (and dir (file-directory-p dir))
      (seq-filter #'file-regular-p (directory-files dir t "\\`[^.]")))))

(defun tiles--attach-free-name (dir name)
  "Return the file in DIR for a file called NAME, under a name not taken.
That is NAME, or NAME with -2, -3... before its extension."
  (let ((base (file-name-sans-extension name))
        (extension (or (file-name-extension name t) ""))
        (candidate name)
        (n 1))
    (while (file-exists-p (expand-file-name candidate dir))
      (setq n (1+ n)
            candidate (format "%s-%d%s" base n extension)))
    (expand-file-name candidate dir)))

(defun tiles--attach-target-note ()
  "Return the note `tiles-attach' and the commands like it work on.
That is the note visited in the current buffer, or in the dashboard,
the note on the current line."
  (let ((note (cond
               ((derived-mode-p 'tiles-notes-view-mode)
                (or (tiles--notes-current-file) (user-error "No note on this line")))
               ((and buffer-file-name (tiles--tile-file-p buffer-file-name))
                buffer-file-name)
               (t (user-error "Not in a saved note or the TILES dashboard")))))
    (unless (file-exists-p note)
      (user-error "Save the note first"))
    note))

;;;###autoload
(defun tiles-attach (file &optional note)
  "Attach FILE to NOTE: copy it into the note's folder in attach/.
NOTE is the note visited in the current buffer or, in the dashboard,
the note on the current line.  FILE keeps its name, with -2, -3... added
if the note has a file of that name already.  The note's files are
listed below it; RET on one opens it.  Return the attached copy."
  (interactive
   (let ((note (tiles--attach-target-note)))
     (list (read-file-name
            (format "Attach to note %s: "
                    (tiles--filename-to-timestamp (file-name-nondirectory note)))
            nil nil t)
           note)))
  (let* ((note (expand-file-name (or note (tiles--attach-target-note))))
         (file (expand-file-name file))
         (dir (or (tiles--note-attach-directory note)
                  (user-error "The note is not in `tiles-directory': %s" note))))
    (unless (file-regular-p file)
      (user-error "Only files can be attached: %s" file))
    (make-directory dir t)
    (let ((target (tiles--attach-free-name dir (file-name-nondirectory file))))
      (tiles--publish-file target nil (lambda (tmp) (copy-file file tmp t t)))
      (when-let* ((buffer (get-file-buffer note)))
        (with-current-buffer buffer
          (tiles--archive-list-show)))
      (message "Attached %s to note %s" (file-name-nondirectory target)
               (tiles--filename-to-timestamp (file-name-nondirectory note)))
      target)))

;;;###autoload
(defun tiles-attach-url (url &optional note)
  "Archive the web page at URL with NOTE, without adding URL to the note.
The page is saved in the note's folder in warc/, as the pages the note
links to are, and listed below the note on a URL: line.  It is fetched
in the background, and the echo area says when it is done.  NOTE is the
note visited in the current buffer or, in the dashboard, the note on
the current line.  Interactively, offer the URL in the clipboard.

As URL is not in the note, a page that could not be fetched is not
tried again when the note is saved: run the command again for it.
Hosts and file types excluded from archiving are refused (see
`tiles-archive-exclude-hosts' and `tiles-archive-exclude-file-types').
Needs `tiles-archive-urls'.  Return URL in the form it is fetched, or
nil if the note has the page already."
  (interactive
   (let ((note (tiles--attach-target-note)))
     (tiles--archive-check-enabled)
     (list (let ((default (tiles--warc-clipboard-url)))
             (read-string (format-prompt "Archive URL with note %s" default
                                         (tiles--note-label note))
                          nil nil default))
           note)))
  (tiles--archive-check-enabled)
  (let ((note (expand-file-name (or note (tiles--attach-target-note))))
        (url (tiles--warc-capture-url url)))
    (unless (file-exists-p note)
      (user-error "No such note: %s" note))
    (unless (tiles--note-archive-directory note)
      (user-error "The note is not in `tiles-directory': %s" note))
    (when (tiles--archive-excluded-p url)
      (user-error "%s is excluded from archiving (see `tiles-archive-exclude-hosts' \
and `tiles-archive-exclude-file-types')" url))
    (when-let* ((type (gethash url tiles--archive-skipped)))
      (user-error "%s is %s, excluded by `tiles-archive-exclude-file-types'" url type))
    (if (member url (tiles--note-known-urls note))
        (progn
          (message "Tiles: note %s has %s already" (tiles--note-label note) url)
          nil)
      (setq tiles--archive-queue
            (append tiles--archive-queue (list (cons note url))))
      (tiles--archive-next)
      (message "Tiles: archiving %s with note %s in the background"
               url (tiles--note-label note))
      url)))

(defun tiles--attach-rename (note new-note move)
  "Use MOVE to move attachments from NOTE to NEW-NOTE."
  (let ((old (tiles--note-attach-directory note))
        (new (tiles--note-attach-directory new-note)))
    (when (and old new (not (equal old new)) (file-directory-p old))
      (if (file-exists-p new)
          ;; Include hidden files and never recursively delete leftovers.
          (progn
            (dolist (file (directory-files old t directory-files-no-dot-files-regexp))
              (funcall move file (tiles--attach-free-name new (file-name-nondirectory file))))
            (ignore-errors (delete-directory old)))
        (make-directory (file-name-directory (directory-file-name new)) t)
        (funcall move (directory-file-name old) (directory-file-name new))))))

(defun tiles--attach-delete (note)
  "Delete the files attached to NOTE, with their folder.
They go to the trash when `delete-by-moving-to-trash' is set."
  (let ((dir (tiles--note-attach-directory note)))
    (when (and dir (file-directory-p dir))
      (delete-directory dir t t))))

(defun tiles--attach-open (file)
  "Open the attached FILE, as Org opens a file link to it.
Images and text open in Emacs; PDFs and other files open in the
application the system has for them (see `org-file-apps')."
  (unless (file-exists-p file)
    (user-error "No such file any more: %s" file))
  (org-open-file file))

;;;; Lists below a note

;; A note visited in a buffer shows the pages archived from its links
;; (while `tiles-archive-urls' is on), then the files attached to it,
;; then any similar notes requested with m.  These lists are read-only
;; text so point can move onto them.  `tiles--archive-list-annotate'
;; leaves them out of every save and auto-save.

(defface tiles-archive-list
  '((t :inherit shadow))
  "Face for the list of web archives shown below a note."
  :group 'tiles)

(defvar-local tiles--archive-list nil
  "Markers (START . END) of the list of web archives below the note, or nil.")
;; The list stays in the buffer when its major mode is set again, so
;; this must stay too, or the list would be saved with the note.
(put 'tiles--archive-list 'permanent-local t)

(defvar-local tiles--similar-region nil
  "Markers (START . END) of the similar notes following the archive list.")
(put 'tiles--similar-region 'permanent-local t)

(defun tiles--note-end ()
  "Return the end of the actual note, before any lists shown below it."
  (if-let* ((first (or tiles--archive-list tiles--similar-region)))
      (marker-position (car first))
    (point-max)))

(defvar tiles-archive-list-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'tiles-open-archive)
    (define-key map [mouse-2] #'tiles-open-archive)
    (define-key map [follow-link] 'mouse-face)
    map)
  "Keymap of the list of web archives below a note.")

(defun tiles--archive-list-text (note)
  "Return the lines listed below NOTE, or nil if there are none.
They are the addresses of its archived pages, after \"URL: \", while
`tiles-archive-urls' is on, then the names of the files attached to it,
after \"FILE: \"."
  (let ((archives (and tiles-archive-urls (tiles--note-archives note)))
        (attachments (tiles--note-attachments note)))
    (when (or archives attachments)
      (concat
       (mapconcat
        (lambda (file)
          (let ((url (car (ignore-errors (tiles-warc-archived-urls file)))))
            (concat
             (propertize (concat "URL: "
                                 (if url
                                     ;; Without http://, which Org would make
                                     ;; into links of its own.
                                     (replace-regexp-in-string "https?://" "" url)
                                   (file-name-nondirectory file)))
                         'tiles-archive file
                         'help-echo (format "RET or mouse-1: open the archived page of %s"
                                            (or url (file-name-nondirectory file))))
             "\n")))
        archives "")
       (mapconcat
        (lambda (file)
          (concat
           (propertize (concat "FILE: " (file-name-nondirectory file))
                       'tiles-attachment file
                       'help-echo (format "RET or mouse-1: open the attached file %s"
                                          (file-name-nondirectory file)))
           "\n"))
        attachments "")))))

(defun tiles--archive-list-decorate (start end)
  "Give the list of web archives from START to END its face and keys.
They are overlays: Org removes faces and keymaps from the text itself
when it fontifies it."
  (let ((overlay (make-overlay start end nil t nil)))
    (overlay-put overlay 'face 'tiles-archive-list)
    (overlay-put overlay 'tiles-archive-list t)
    (overlay-put overlay 'evaporate t))
  (save-excursion
    (goto-char start)
    (while (< (point) end)
      (when (or (get-text-property (point) 'tiles-archive)
                (get-text-property (point) 'tiles-attachment))
        (let ((line (make-overlay (point) (min end (line-beginning-position 2))))
              (address (make-overlay (point) (line-end-position))))
          (overlay-put line 'keymap tiles-archive-list-map)
          (overlay-put line 'mouse-face 'highlight)
          (overlay-put line 'tiles-archive-list t)
          (overlay-put line 'evaporate t)
          ;; Shows the address cut to the window, see `tiles--archive-list-fit'.
          (overlay-put address 'tiles-archive-address t)
          (overlay-put address 'tiles-archive-list t)
          (overlay-put address 'evaporate t)))
      (forward-line 1))))

(defun tiles--archive-list-fit ()
  "Keep each address listed below the note on one line of its window.
An address longer than the window is shown cut, ending in an ellipsis;
the text itself stays whole, for `tiles-open-archive' and its tooltip.
Run again when the window changes size (`window-configuration-change-hook')."
  (when tiles--archive-list
    (save-restriction
      ;; The note may be narrowed to a part before the list.
      (widen)
      (let* ((window (get-buffer-window (current-buffer) t))
             (width (and window (window-max-chars-per-line window))))
        (dolist (overlay (overlays-in (car tiles--archive-list) (cdr tiles--archive-list)))
          (when (overlay-get overlay 'tiles-archive-address)
            (let ((address (buffer-substring-no-properties
                            (overlay-start overlay) (overlay-end overlay))))
              (overlay-put overlay 'display
                           (and width (> (string-width address) width)
                                (truncate-string-to-width address width nil nil "…"))))))))))

(defmacro tiles--without-visiting (&rest body)
  "Run BODY, which changes the lists below a note, as a silent change.
It leaves no undo entry, keeps the modified flag, and does not count as
editing the file: that would lock it, or ask what to do if the file
changed on disk.  The change hooks still run, so Org keeps track."
  (declare (indent 0) (debug t))
  `(let ((inhibit-read-only t)
         (buffer-undo-list t)
         (modified (buffer-modified-p)))
     (let ((buffer-file-name nil)
           (buffer-file-truename nil))
       ,@body)
     (restore-buffer-modified-p modified)))

(defun tiles--archive-list-remove ()
  "Remove the lists below the note before refreshing or reverting it."
  (tiles--similar-clear)
  (when tiles--archive-list
    ;; Widened, since the note may be narrowed to a part before the list.
    (save-restriction
      (widen)
      ;; The list's overlays, and the one hiding blank lines before it.
      (remove-overlays (point-min) (point-max) 'tiles-archive-list t)
      (tiles--without-visiting
        (delete-region (car tiles--archive-list) (cdr tiles--archive-list))))
    (set-marker (car tiles--archive-list) nil)
    (set-marker (cdr tiles--archive-list) nil)
    (setq tiles--archive-list nil)))

(defun tiles--archive-list-show ()
  "Show the web archives and attached files of the note below it.
Replace the list shown already, if any.  Shows nothing if the buffer
does not visit a note in `tiles-directory', or the note has nothing to
list (archives are listed only while `tiles-archive-urls' is on)."
  (if (not (tiles--note-in-directory-p buffer-file-name))
      (tiles--archive-list-remove)
    (save-excursion
      (tiles--archive-list-remove)
      (when-let* ((text (tiles--archive-list-text buffer-file-name)))
        (tiles--without-visiting
          (save-restriction
            (widen)
            ;; Exactly one empty line between the tag line and the list,
            ;; however many the note ends with: the list brings the line
            ;; breaks the note lacks, and blank lines it has beyond the
            ;; tag line's own line break are hidden while the list shows.
            (goto-char (point-max))
            (skip-chars-backward " \t\n")
            (let ((line-end (search-forward "\n" nil t)))
              (when (and line-end (< line-end (point-max)))
                (let ((blank (make-overlay line-end (point-max) nil t nil)))
                  (overlay-put blank 'invisible 'tiles-archive-list)
                  (overlay-put blank 'tiles-archive-list t)
                  (overlay-put blank 'evaporate t))
                (add-to-invisibility-spec 'tiles-archive-list))
              (goto-char (point-max))
              (let ((start (point)))
                (insert (propertize (concat (if line-end "\n" "\n\n") text)
                                    'read-only t 'tiles-note-list t))
                (tiles--archive-list-decorate start (point))
                ;; Text typed at the end of the note goes before the list.
                (setq tiles--archive-list (cons (copy-marker start t) (point-marker)))))))
        (tiles--archive-list-fit)
        (add-hook 'window-configuration-change-hook #'tiles--archive-list-fit nil t)
        (when font-lock-mode
          (font-lock-flush))))))

(defun tiles--archive-list-annotate (start end)
  "Leave the lists below a note out of what is written to the file.
The archive and attachment list and the similar notes are contiguous.
For `write-region-annotate-functions': when the text from START to END
includes the list, make a copy of it without the list current, which is
then written instead."
  (when (and (or tiles--archive-list tiles--similar-region) (not (stringp start)))
    (save-restriction
      (widen)
      (let* ((start (or start (point-min)))
             (end (or end (point-max)))
             (list-start (tiles--note-end))
             (list-end (marker-position (cdr (or tiles--similar-region tiles--archive-list)))))
        (when (and (< start list-end) (< list-start end))
          (let ((text (concat (if (< start list-start)
                                  (buffer-substring-no-properties start list-start)
                                "")
                              (if (< list-end end)
                                  (buffer-substring-no-properties list-end end)
                                "")))
                (coding buffer-file-coding-system))
            (set-buffer (generate-new-buffer " *tiles-note*" t))
            (insert text)
            (setq buffer-file-coding-system coding)
            ;; `write-region' calls this in the copy once it is written.
            (setq-local write-region-post-annotation-function #'kill-buffer))))))
  nil)

;; Global rather than buffer-local, so that no change of major mode
;; can remove it while the list is shown.
(add-hook 'write-region-annotate-functions #'tiles--archive-list-annotate)

(defun tiles--archive-list-maybe-show ()
  "Show the web archives of the note visited in the current buffer.
For `find-file-hook' and `after-revert-hook'."
  (when (and buffer-file-name (tiles--tile-file-p buffer-file-name))
    (tiles--archive-list-show)))

(defun tiles--prepare-export (_backend)
  "Remove generated lists and private paragraphs from Org's export copy."
  (when (tiles--note-in-directory-p buffer-file-name)
    ;; Even a region export can start inside a private paragraph.  Org
    ;; also serializes the whole buffer for an asynchronous export.
    (save-excursion
      (save-restriction
        (widen)
        (let ((inhibit-read-only t)
              (start (point-min)))
          (while (setq start (text-property-any start (point-max) 'tiles-note-list t))
            (delete-region start (or (next-single-property-change start 'tiles-note-list)
                                     (point-max))))
          (goto-char (point-min))
          (while (< (point) (point-max))
            (let ((beg (point)))
              (unless (re-search-forward tiles--paragraph-separator nil t)
                (goto-char (point-max)))
              (when (tiles--private-paragraph-p
                     (buffer-substring-no-properties beg (point)))
                (delete-region beg (point))))))))))

(add-hook 'org-export-before-processing-functions #'tiles--prepare-export)

(declare-function org-export-copy-buffer "ox")

(defun tiles--async-export (start &rest args)
  "Call START with ARGS after filtering the copy sent to an Org subprocess.
The child may not have TILES loaded, and Org drops text properties
when serializing the note, including those marking generated lists."
  (if (not (tiles--note-in-directory-p buffer-file-name))
      (apply start args)
    (let ((copy (org-export-copy-buffer))
          (root tiles-directory))
      (unwind-protect
          (with-current-buffer copy
            ;; Org only transfers a subset of buffer-local variables.
            (setq-local tiles-directory root)
            (tiles--prepare-export nil)
            (apply start args))
        (when (buffer-live-p copy)
          (with-current-buffer copy
            (set-buffer-modified-p nil)
            (kill-buffer copy)))))))

;; Advice can be added (and removed) before ox defines the function.
(advice-add 'org-export-async-start :around #'tiles--async-export)

(add-hook 'find-file-hook #'tiles--archive-list-maybe-show)
;; Reverting compares the buffer with the file, so the list is taken
;; out first and shown again afterwards.
(add-hook 'before-revert-hook #'tiles--archive-list-remove)
(add-hook 'after-revert-hook #'tiles--archive-list-maybe-show)

(defun tiles-open-archive (&optional event)
  "Open the web archive or attached file listed on this line below a note.
An archived page is shown by `tiles-warc-open' in a read-only buffer;
press q there to come back.  An attached file opens as `org-open-file'
opens it: images in Emacs, PDFs in the system's viewer.  EVENT is the
mouse event, when there is one."
  (interactive (list last-nonmenu-event))
  (when (mouse-event-p event)
    (posn-set-point (event-start event)))
  (let ((archive (get-text-property (point) 'tiles-archive))
        (attachment (get-text-property (point) 'tiles-attachment)))
    (cond
     (archive (tiles-warc-open archive))
     (attachment (tiles--attach-open attachment))
     (t (user-error "No web archive or attached file on this line")))))

;;; References from DOIs

;; `tiles-attach-doi' adds a DOI's reference to a note, as a private
;; paragraph: a doi: line, and the reference on the next line,
;;
;;   && doi:10.1038/nature12373
;;   Kucsko, G., ... (2013). Nanometre-scale thermometry in a living
;;   cell. Nature, 500(7460), 54-58.
;;
;; the format of tilesnet2 (the web dashboard for the same notes, see the
;; section on WARC files), whose editor has a DOI button that adds the
;; same paragraph, and whose saves complete a doi: line of an && paragraph
;; that has no reference yet.  The reference comes from doi.org, whose
;; registration agencies (Crossref, DataCite, mEDRA) format it on request
;; ("content negotiation": Accept: text/x-bibliography; style=apa).
;; tilesnet2 tells a reference by its year in parentheses, as in APA, so
;; the style is APA on both sides.  The lookup and the clean-up are
;; tilesnet2's (`doi_reference' in tilesnet2.py): change both alike.  The
;; request is made by the WARC code's fetcher, which link archiving uses.

(defvar tiles--doi-resolver "https://doi.org/"
  "URL that a DOI is appended to, to look it up.")

(defconst tiles--doi-accept "text/x-bibliography; style=apa; locale=en-US"
  "The Accept header that asks doi.org for a DOI's reference.")

(defconst tiles--doi-regexp "\\b10\\.[0-9]\\{4,9\\}/[^][ \t\n\r\f\v<>\"]+"
  "A DOI within a text, as tilesnet2's DOI_RE finds them.")

(defconst tiles--doi-whitespace
  "[ \t\n\r\f\v\u001c-\u001f\u0085\u00a0\u1680\u2000-\u200a\u2028\u2029\u202f\u205f\u3000]+"
  "Whitespace, as Python's `str.split' splits on it.")

(defun tiles--doi-normalize (text)
  "Return the DOI in TEXT, or nil if TEXT is not one.
TEXT may be a DOI, such as 10.1038/nature12373, a DOI written
doi:10.1038/nature12373, or a doi.org URL."
  (let ((case-fold-search t)
        (doi (string-trim (or text ""))))
    (cond
     ((string-match "\\`https?://\\(?:dx\\.\\|www\\.\\)?doi\\.org/" doi)
      (setq doi (decode-coding-string (url-unhex-string (substring doi (match-end 0)))
                                      'utf-8)))
     ((string-match "\\`doi:[ \t]*" doi)
      (setq doi (substring doi (match-end 0)))))
    (and (string-match-p "\\`10\\.[0-9]\\{4,9\\}/[^[:space:]]+\\'" doi)
         doi)))

(defun tiles--doi-at-hand ()
  "Return the DOI in the region, the clipboard or the kill ring, or nil."
  (seq-some (lambda (text)
              (and (stringp text)
                   (tiles--doi-normalize (substring-no-properties text))))
            (cons (and (use-region-p)
                       (buffer-substring (region-beginning) (region-end)))
                  (tiles--warc-clipboard-texts))))

(defun tiles--doi-unescape (text)
  "Return TEXT with its HTML character references decoded."
  (replace-regexp-in-string
   "&\\(#[0-9]+\\|#[xX][0-9a-fA-F]+\\|[a-zA-Z]+\\);"
   (lambda (match)
     (let* ((name (substring match 1 -1))
            (char (cond
                   ((string-prefix-p "#x" (downcase name))
                    (string-to-number (substring name 2) 16))
                   ((string-prefix-p "#" name)
                    (string-to-number (substring name 1)))
                   (t (cdr (assoc name '(("amp" . ?&) ("lt" . ?<) ("gt" . ?>)
                                         ("quot" . ?\") ("apos" . ?')
                                         ("nbsp" . ?\u00a0))))))))
       (if (and char (characterp char) (> char 0))
           (string char)
         match)))
   text t t))

(defun tiles--doi-reference-p (line)
  "Return non-nil if LINE is a DOI's reference, as tilesnet2 tells them.
That is a year (or n.d.) in parentheses, as APA writes them, and no DOI."
  (let ((case-fold-search nil))
    (and (not (string-match-p tiles--doi-regexp line))
         (string-match-p "(\\(?:[0-9]\\{4\\}\\|n\\.d\\.\\)" line))))

(defun tiles--doi-clean (text)
  "Return the reference TEXT, as doi.org gives it, on one line.
The inline HTML of some agencies (<i>Title</i>) is removed, character
references are decoded, and the DOI's address is removed, as the note
has the DOI on the line above.  As tilesnet2's `doi_reference'."
  (let* ((case-fold-search t)
         (text (replace-regexp-in-string
                "</?\\(?:i\\|b\\|em\\|strong\\|sub\\|sup\\|scp\\|span\\|u\\)\\b[^>]*>" "" text))
         (text (tiles--doi-unescape text))
         (text (replace-regexp-in-string
                (concat "\\(?:" tiles--doi-whitespace "\\)?https?://\\(?:dx\\.\\)?doi\\.org/"
                        "[^ \t\n\r\f\v\u00a0]+")
                "" text))
         (text (replace-regexp-in-string tiles--doi-regexp "" text)))
    (string-join (split-string text tiles--doi-whitespace t) " ")))

(defun tiles--doi-reference (doi)
  "Return the reference of DOI, in the APA style, on one line.
Signal a `user-error' if there is none."
  (let* ((exchanges (tiles--warc-wait
                     (lambda (callback)
                       (tiles--warc-fetch-page-start
                        (tiles--warc-capture-url
                         (concat tiles--doi-resolver
                                 (url-hexify-string doi url-path-allowed-chars)))
                        callback t tiles--doi-accept))))
         (last (car (last exchanges)))
         (status (plist-get last :status)))
    (pcase-let ((`(,_ ,headers ,body) (tiles--warc-split-http (plist-get last :response))))
      (let ((type (downcase (string-trim
                             (car (split-string
                                   (or (tiles--warc-field headers "Content-Type") "")
                                   ";"))))))
        (cond
         ((= status 404)
          (user-error "No such DOI: %s" doi))
         ((not (<= 200 status 299))
          (user-error "Could not look up DOI %s: the server answered %d" doi status))
         ;; Agencies that do not format references send the DOI's page.
         ((not (equal type "text/x-bibliography"))
          (user-error "No reference is available for DOI %s" doi)))
        (let* ((bytes (tiles--warc-http-payload headers body))
               (reference (tiles--doi-clean
                           (decode-coding-string
                            bytes (tiles--warc-charset
                                   (or (tiles--warc-field headers "Content-Type") "")
                                   bytes)))))
          ;; One tilesnet2 would not know for a reference: its next save
          ;; there would add another.
          (unless (tiles--doi-reference-p reference)
            (user-error "No reference is available for DOI %s" doi))
          reference)))))

(defun tiles--doi-paragraph (doi reference)
  "Return the private paragraph for DOI and its REFERENCE.
A doi: line, then REFERENCE, as tilesnet2 writes them."
  (format "&& doi:%s\n%s" doi reference))

(defun tiles--note-tag-line-start ()
  "Return the start of the tag line of the note in the current buffer, or nil.
The tag line is the last line of the note that is not blank; the lists
shown below the note (archives, attached files, similar notes) are not
part of the note.  Return nil if that line does not follow a blank
line, or is an && line."
  (save-excursion
    (goto-char (tiles--note-end))
    (skip-chars-backward " \t\n")
    (forward-line 0)
    (when (and (not (bobp))
               (not (looking-at-p "&&?[ \t]"))
               (save-excursion
                 (forward-line -1)
                 (looking-at-p "[ \t]*$")))
      (point))))

(defun tiles--note-content-end ()
  "Return the end of the text of the note in the current buffer, or nil.
That is the end of the last line before the blank line that precedes
the note's tag line (see `tiles--note-tag-line-start').  Return nil if
the note has no tag line after a blank line, or no text above it."
  (when-let* ((tags (tiles--note-tag-line-start)))
    (save-excursion
      (goto-char tags)
      (skip-chars-backward " \t\n")
      (unless (bobp)
        (pos-eol)))))

(defun tiles--private-paragraph-end (pos)
  "Return the end of the private paragraph POS would split, or nil."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char pos)
      (beginning-of-line)
      (unless (looking-at-p "[ \t\r]*$")
        (goto-char (if (re-search-backward tiles--paragraph-separator nil t)
                       (match-end 0)
                     (point-min)))
        (skip-chars-forward " \t\r\n")
        (when (and (> pos (point)) (looking-at-p "&&"))
          (if (re-search-forward tiles--paragraph-separator nil t)
              (match-beginning 0)
            (point-max)))))))

(defun tiles--insert-paragraph-at (pos paragraph)
  "Insert PARAGRAPH at POS, as a paragraph of its own; return its end.
Spaces and tabs around POS are removed, and line breaks added where
needed so that a blank line separates PARAGRAPH from the text before
and after it.  Split a public paragraph at POS, but insert after a
private one so its continuation stays private."
  (save-excursion
    (if-let* ((end (tiles--private-paragraph-end pos)))
        (goto-char end)
      (goto-char pos)
      (delete-horizontal-space))
    (let ((before (cond ((bobp) "")
                        ((not (bolp)) "\n\n")
                        ((save-excursion (forward-line -1) (looking-at-p "[ \t]*$")) "")
                        (t "\n")))
          (after (cond ((not (eolp)) "\n\n")
                       ((save-excursion (and (zerop (forward-line 1))
                                             (looking-at-p "[ \t]*$")))
                        "")
                       (t "\n"))))
      (insert before paragraph)
      (prog1 (point)
        (insert after)))))

(defun tiles--note-text (note)
  "Return the text of NOTE, as its buffer has it if one visits it."
  (if-let* ((buffer (get-file-buffer note)))
      (with-current-buffer buffer
        (buffer-substring-no-properties (point-min) (tiles--note-end)))
    (with-temp-buffer
      (insert-file-contents note)
      (buffer-string))))

(defun tiles--publish-file (file replace writer)
  "Have WRITER fill a temporary file, then publish it as FILE.
When REPLACE is nil, never overwrite a file created in the meantime."
  (when (or (file-directory-p file) (and replace (not (file-writable-p file))))
    (user-error "Cannot write %s" file))
  (let ((target (if replace (file-truename file) file))
        tmp)
    (unwind-protect
        (condition-case err
            (progn
              (setq tmp (make-nearby-temp-file
                         (expand-file-name ".tiles-" (file-name-directory target))))
              (funcall writer tmp)
              (when replace (set-file-modes tmp (file-modes target)))
              (rename-file tmp target replace)
              (setq tmp nil))
          (file-error
           (signal (car err) (list (format "Cannot write %s" file) (error-message-string err)))))
      (when tmp (ignore-errors (delete-file tmp))))))

(defun tiles--note-add-paragraph (note paragraph &optional pos)
  "Add PARAGRAPH to NOTE, at the end of its text, before its tag line.
In a buffer visiting NOTE, it is added to the buffer, which is then
saved, unless it had unsaved changes; otherwise NOTE's file is changed.
With POS, a position in that buffer before the tag line, PARAGRAPH goes
there instead (see `tiles--insert-paragraph-at'), and point after it.
Return non-nil if the note was saved."
  (let ((buffer (get-file-buffer note))
        (missing (lambda ()
                   (user-error "Note %s has no tag line after a blank line"
                               (tiles--note-label note)))))
    (if buffer
        (with-current-buffer buffer
          (let ((tags (or (tiles--note-tag-line-start) (funcall missing)))
                (saved (not (buffer-modified-p)))
                (inhibit-read-only t))
            (if (and pos (< pos tags))
                (goto-char (tiles--insert-paragraph-at pos paragraph))
              (save-excursion
                (goto-char (or (tiles--note-content-end) (funcall missing)))
                (insert "\n\n" paragraph)))
            (when saved
              (let ((file-precious-flag t)
                    (file-preserve-symlinks-on-save t))
                (save-buffer)))
            saved))
      (with-temp-buffer
        (insert-file-contents note)
        (let ((coding last-coding-system-used)
              (end (or (tiles--note-content-end) (funcall missing))))
          (goto-char end)
          (insert "\n\n" paragraph)
          (let ((coding-system-for-write
                 (if (memq (coding-system-base coding) '(undecided prefer-utf-8))
                     (coding-system-change-text-conversion coding 'utf-8)
                   coding)))
            (tiles--publish-file note t (lambda (tmp) (write-region nil nil tmp nil 'silent))))))
      ;; As saving a buffer would: the dashboard line, then new links.
      (tiles--refresh-note-line note)
      (tiles--archive-note note)
      t)))

;;;###autoload
(defun tiles-attach-doi (doi &optional note)
  "Add the reference of DOI to NOTE, as a private paragraph.
The reference is looked up through doi.org, in the APA style, and added
as a paragraph of two lines: \"&& doi:\" and the DOI, then the
reference, on one line, without the DOI's address.

In the buffer visiting NOTE, insert at point with a blank line before
and after the reference.  This splits a public paragraph.  Inside a
private paragraph, insert after the whole paragraph.  Point ends up
after the reference.  From the dashboard, or with point on the tag
line or below it, insert at the end of the note's text, before the
tag line.

The paragraph is part of the note, shown when the note is edited or
expanded with TAB in the dashboard, but not in previews, stitched views
or dynamic blocks.

DOI may be written 10.1038/nature12373, doi:10.1038/nature12373 or as
a doi.org URL; interactively, the DOI in the region, the clipboard or
the kill ring is offered.  NOTE is the note visited in the current
buffer or, in the dashboard, the note on the current line.  A buffer
visiting NOTE is saved after, unless it had unsaved changes.  Return
the paragraph."
  (interactive
   (let ((note (tiles--attach-target-note))
         (default (tiles--doi-at-hand)))
     (list (read-string (format-prompt "DOI for note %s" default (tiles--note-label note))
                        nil nil default)
           note)))
  (let* ((note (expand-file-name (or note (tiles--attach-target-note))))
         (doi (or (tiles--doi-normalize doi)
                  (user-error "Not a DOI: %s" doi))))
    (unless (file-exists-p note)
      (user-error "No such note: %s" note))
    (when (and (string-search (downcase doi) (downcase (tiles--note-text note)))
               (not (y-or-n-p (format "Note %s mentions %s already.  Add its reference anyway? "
                                      (tiles--note-label note) doi))))
      (user-error "Nothing added"))
    (let ((paragraph (tiles--doi-paragraph doi (tiles--doi-reference doi))))
      (message "%s %s: %s"
               (if (tiles--note-add-paragraph
                    note paragraph
                    ;; Point counts in the note's own buffer only.
                    (and (eq (current-buffer) (get-file-buffer note)) (point)))
                   "Added to note"
                 "Added (not saved yet) to note")
               (tiles--note-label note)
               (substring paragraph (1+ (string-search "\n" paragraph))))
      paragraph)))

;;; Tag-line fontification

(defun tiles--tag-line-matcher (limit)
  "Font-lock matcher for the tag line (last non-empty line) in a tiles note.
Only matches when preceded by a blank line, per the TILES note format.
Searches up to LIMIT.  Returns non-nil and sets match data if found."
  (let ((tag-line-pos nil)
        (search-end (tiles--note-end)))
    (save-excursion
      (goto-char search-end)
      (skip-chars-backward " \t\n")
      (beginning-of-line)
      (when (and (<= (point) limit)
                 (looking-at "^\\(.+\\)$")
                 (not (looking-at-p "^&&?[ \t]"))
                 (> (line-number-at-pos) 1)
                 (save-excursion
                   (forward-line -1)
                   (looking-at-p "^[ \t]*$")))
        (setq tag-line-pos (point))))
    (when (and tag-line-pos (>= tag-line-pos (point)))
      (goto-char tag-line-pos)
      (looking-at "^\\(.+\\)$"))))

(defconst tiles--tag-line-keywords '((tiles--tag-line-matcher 1 'tiles-tags t))
  "Font lock rules added to note buffers.")

(defun tiles--enable-tag-line-fontification ()
  "Enable red tag-line highlighting in the current buffer."
  (font-lock-add-keywords nil tiles--tag-line-keywords)
  (when font-lock-mode
    (font-lock-flush)))

;;; Tag mode helpers

(defun tiles--tags-inhibited-p ()
  "Return non-nil when tag usage is suppressed by `tiles-tag-mode'."
  (eq tiles-tag-mode 'inhibit))

(defun tiles--tags-restricted-p ()
  "Return non-nil when tags are restricted to the `tiles-tag-mode' list.
True only for the plain list-of-strings form, not `required-one-of'."
  (and (listp tiles-tag-mode)
       (or (null tiles-tag-mode) (stringp (car tiles-tag-mode)))))

(defun tiles--tags-required-one-of-p ()
  "Return non-nil when `tiles-tag-mode' is the (required-one-of ...) form."
  (and (consp tiles-tag-mode) (eq (car tiles-tag-mode) 'required-one-of)))

(defun tiles--tags-required-list ()
  "Return the entries at least one of which a note's tags must satisfy.
Each is a tag string or (regexp RE), see `tiles-tag-mode'.
Only meaningful when `tiles--tags-required-one-of-p' is non-nil."
  (cdr tiles-tag-mode))

(defun tiles--tag-required-p (tag)
  "Return non-nil when TAG satisfies an entry of `tiles--tags-required-list'.
A string entry is TAG itself; (regexp RE) matches when RE matches the
whole of TAG.  Tags are case-sensitive, so is the match."
  (let ((case-fold-search nil))
    (seq-some (lambda (entry)
                (if (stringp entry)
                    (string= entry tag)
                  (and (eq (car-safe entry) 'regexp)
                       (string-match-p (concat "\\`\\(?:" (cadr entry) "\\)\\'")
                                       tag))))
              (tiles--tags-required-list))))

(defun tiles--tags-required-description ()
  "Return the required tags of `tiles-tag-mode' as text for a prompt.
A (regexp RE) entry shows as RE."
  (mapconcat (lambda (entry) (if (stringp entry) entry (cadr entry)))
             (tiles--tags-required-list) ", "))

(defun tiles--tags-required-candidates ()
  "Return the required tags of `tiles-tag-mode' as completion candidates.
The tag strings of the list, then the tags in use that a (regexp RE)
entry matches: a pattern is never offered as a tag."
  (let* ((entries (tiles--tags-required-list))
         (strings (seq-filter #'stringp entries)))
    (if (seq-every-p #'stringp entries)
        strings
      (tiles--ensure-index)
      (append strings
              (sort (seq-filter (lambda (tag)
                                  (and (not (member tag strings))
                                       (tiles--tag-required-p tag)))
                                (hash-table-keys tiles--tag-index))
                    #'string<)))))

(defun tiles--prompt-for-tags (&optional prompt)
  "Prompt for tags according to `tiles-tag-mode'.
Returns a slash-separated tag string, or nil when tags are inhibited.
PROMPT overrides the default prompt string."
  (cond
   ((tiles--tags-inhibited-p) nil)
   ((tiles--tags-restricted-p)
    (let* ((allowed tiles-tag-mode)
           (default (car allowed))
           (pr (or prompt (format "Tag (default: %s): " default)))
           (input (completing-read pr allowed nil t nil nil default)))
      (if (string-empty-p (string-trim input)) default input)))
   ((tiles--tags-required-one-of-p)
    (let ((pr (or prompt (format "Tags (at least one of: %s): "
                                 (tiles--tags-required-description)))))
      (completing-read pr (tiles--tags-required-candidates) nil nil)))
   (t (read-string (or prompt "Tags (separated by /): ")))))

;;; Capture Mode

;;;###autoload
(defun tiles-insert-tag ()
  "Insert a tag at point using minibuffer completion.
In `inhibit' mode, displays a message instead.
In restricted mode, completes from the allowed list with `require-match'.
In `required-one-of' mode, suggests the required tags (free input allowed).
In unrestricted mode, suggests all tags found in existing notes (free input)."
  (interactive)
  (if (tiles--tags-inhibited-p)
      (message "Tags are inhibited (tiles-tag-mode is 'inhibit).  \
Set tiles-tag-mode to 'unrestricted or a tag list to enable them.")
    (let* ((candidates
            (cond
             ((tiles--tags-restricted-p) tiles-tag-mode)
             ((tiles--tags-required-one-of-p) (tiles--tags-required-candidates))
             (t (hash-table-keys (car (tiles--list-collect-data))))))
           (require-match (and (tiles--tags-restricted-p) t))
           (prompt
            (cond
             ((tiles--tags-required-one-of-p)
              (format "Tag (required: %s): " (tiles--tags-required-description)))
             (t "Tag: ")))
           (tag (completing-read prompt candidates nil require-match)))
      (unless (string-empty-p (string-trim tag))
        (insert tag)))))

(defvar tiles-capture-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'tiles-capture-save)
    (define-key map (kbd "C-c C-k") #'tiles-capture-cancel)
    (define-key map (kbd "C-c m t") #'tiles-insert-tag)
    map)
  "Keymap for `tiles-capture-mode'.")

(define-minor-mode tiles-capture-mode
  "Minor mode for capturing TILES notes."
  :lighter " Tiles-Capture"
  :keymap tiles-capture-mode-map
  (when tiles-capture-mode
    (tiles--enable-tag-line-fontification)
    (message "TILES: C-c C-c to save, C-c C-k to cancel, C-c m t to insert tag")))

;;;###autoload
(defun tiles-new ()
  "Create a new TILES note or resume the unfinished capture."
  (interactive)
  (tiles--ensure-directory)
  (let* ((name "*TILES New Note*")
         (draft (get-buffer name)))
    (switch-to-buffer (or draft name))
    (if draft
        (message "Resumed draft.  C-c C-c to save, C-c C-k to cancel")
      (org-mode)
      (tiles-capture-mode 1)
      (insert "\n\n")
      (goto-char (point-min))
      (when tiles-focus-default
        (tiles-focus-mode 1))
      (if (tiles--tags-inhibited-p)
          (message "TILES: Write your note, then C-c C-c to save (C-c C-k to cancel)")
        (message "Write your note, prefix private paragraphs with &&, put tags on the last line, then C-c C-c to save")))))

;;;###autoload
(defalias 'tiles-capture #'tiles-new
  "Alias for `tiles-new'.")

(defun tiles--write-new-note (text)
  "Validate complete note TEXT, save and index it, and return its path."
  (let ((valid (tiles--validate-note-format text)))
    (unless (eq valid t) (user-error "%s" valid)))
  (let* ((trimmed (string-trim-right text))
         (start (1+ (cl-position ?\n trimmed :from-end t)))
         (tags (split-string (substring trimmed start) "/" t "[ \t]+")))
    (when (string-blank-p (substring trimmed 0 start))
      (user-error "Note content cannot be empty"))
    (unless tags (user-error "Tags cannot be empty"))
    (cond
     ((tiles--tags-restricted-p)
      (let ((invalid (seq-remove (lambda (tag) (member tag tiles-tag-mode)) tags)))
        (when invalid
          (user-error "Tag(s) not in allowed list: %s.  Allowed: %s"
                      (string-join invalid ", ") (string-join tiles-tag-mode ", ")))))
     ((and (tiles--tags-required-one-of-p) (not (seq-some #'tiles--tag-required-p tags)))
      (user-error "At least one of these tags is required: %s"
                  (tiles--tags-required-description)))))
  (let ((file (tiles--new-note-filepath)))
    (tiles--publish-file
     file nil (lambda (tmp)
                (write-region text nil tmp nil 'silent)
                (set-file-modes tmp (logand #o666 (default-file-modes)))))
    (tiles--reindex-file file)
    (tiles--archive-note file)
    file))

(defun tiles--with-tags (content tags)
  "Append a separate line of TAGS to CONTENT without editing the draft."
  (when (or (null tags) (string-blank-p tags) (string-match-p "[\r\n]" tags))
    (user-error "Enter tags on a single nonempty line"))
  (concat (string-trim-right content "\n+") "\n\n" tags "\n"))

(defun tiles-capture-save ()
  "Save the current TILES capture buffer as a new note."
  (interactive)
  (let* ((content (buffer-string))
         (valid (tiles--validate-note-format content))
         (text (cond
                ;; With tags disabled every paragraph belongs to the user.
                ((tiles--tags-inhibited-p) (tiles--with-tags content "-"))
                ((eq valid t) content)
                (t (tiles--with-tags
                    content (tiles--prompt-for-tags (format "%s. Add tags: " valid))))))
         (file (tiles--write-new-note text)))
    (when (bound-and-true-p tiles-focus-mode) (tiles-focus-mode -1))
    (tiles-capture-mode -1)
    (kill-buffer)
    (tiles--refresh-open-dashboard)
    (message "Saved: %s" (file-name-nondirectory file))))

(defun tiles-capture-cancel ()
  "Cancel the current TILES capture."
  (interactive)
  (when (yes-or-no-p "Discard this note? ")
    (tiles-capture-mode -1)
    (kill-buffer)
    (message "Note discarded")))

(defvar-local tiles--focus-saved-margins nil
  "Saved window margins before `tiles-focus-mode' was activated.")
(defvar-local tiles--focus-saved-header nil
  "Saved `header-line-format' before `tiles-focus-mode' was activated.")
(defvar-local tiles--focus-header-remap nil
  "Face remap cookie for `header-line' in `tiles-focus-mode'.")
(defvar-local tiles--focus-margin-remap nil
  "Face remap cookie for `margin' in `tiles-focus-mode'.")

(defun tiles--frame-background-color ()
  "Return the effective background color of the selected frame.
Prefers the frame parameter over the `default' face's :background
attribute, since the latter can be the unresolved placeholder
\"unspecified-bg\" when the color comes from frame parameters or X
resources rather than face theming."
  (or (frame-parameter nil 'background-color)
      (face-attribute 'default :background)))

(defun tiles--focus-reapply ()
  "Re-apply focus mode margins to all windows currently displaying this buffer.
Used as a buffer-local `window-configuration-change-hook' to restore margins
after switching away and back to a focus-mode buffer."
  (when (bound-and-true-p tiles-focus-mode)
    (dolist (win (get-buffer-window-list (current-buffer) nil t))
      (let* ((body-width 80)
             (win-width (window-total-width win))
             (margin (max 0 (/ (- win-width body-width) 2))))
        (set-window-margins win margin margin)
        (set-window-fringes win 0 0)))))

;;;###autoload
(define-minor-mode tiles-focus-mode
  "Minor mode for distraction-free note editing.
Centers the buffer content with approximately 80-character line width
and adds visual breathing room at the top via the header line."
  :lighter " Focus"
  (if tiles-focus-mode
      (let* ((body-width 80)
             (win (selected-window))
             (win-width (window-total-width win))
             (margin (max 0 (/ (- win-width body-width) 2))))
        (setq tiles--focus-saved-margins (window-margins win))
        (set-window-margins win margin margin)
        (set-window-fringes win 0 0)
        ;; The `margin' face controls the empty margin areas used to center
        ;; the text; if a theme gives it a background other than `default'
        ;; (e.g. matching `fringe'), the margins show up as gray bars
        ;; flanking the centered text, so remap it to blend in.
        (setq tiles--focus-margin-remap
              (face-remap-add-relative 'margin
                :background (tiles--frame-background-color)))
        (setq-local word-wrap t)
        (setq-local truncate-lines nil)
        (visual-line-mode 1)
        ;; Add visual breathing room via header-line: it lives above the buffer
        ;; content area so cursor positioning in the buffer is unaffected.
        (setq tiles--focus-saved-header header-line-format)
        (setq tiles--focus-header-remap
              (face-remap-add-relative 'header-line
                :background (tiles--frame-background-color)
                :foreground (face-attribute 'default :foreground)
                :box nil :underline nil :overline nil))
        (setq-local header-line-format
                    (propertize " " 'display '(space :height 2.0)))
        ;; Re-apply margins whenever this buffer appears in a new window
        (add-hook 'window-configuration-change-hook #'tiles--focus-reapply nil t))
    ;; Deactivate: restore margins and header line
    (remove-hook 'window-configuration-change-hook #'tiles--focus-reapply t)
    (when tiles--focus-header-remap
      (face-remap-remove-relative tiles--focus-header-remap)
      (setq tiles--focus-header-remap nil))
    (when tiles--focus-margin-remap
      (face-remap-remove-relative tiles--focus-margin-remap)
      (setq tiles--focus-margin-remap nil))
    (setq-local header-line-format tiles--focus-saved-header)
    (setq tiles--focus-saved-header nil)
    (let ((win (selected-window)))
      (if tiles--focus-saved-margins
          (set-window-margins win (car tiles--focus-saved-margins)
                              (cdr tiles--focus-saved-margins))
        (set-window-margins win 0 0))
      (set-window-fringes win nil nil))
    (visual-line-mode -1)
    (kill-local-variable 'word-wrap)
    (kill-local-variable 'truncate-lines)))

(defun tiles--touch-rename (filepath)
  "Prompt to rename FILEPATH using the current date and time.
On confirmation, performs the rename and evicts the old path from the
cache.  Returns the new filepath, or nil if the user declined."
  (let* ((old-ts (tiles--filename-to-timestamp (file-name-nondirectory filepath)))
         (new-name (tiles--generate-filename))
         (new-filepath (tiles--note-filepath new-name filepath))
         (new-ts (tiles--filename-to-timestamp new-name)))
    (when (yes-or-no-p (format "Update timestamp from %s to %s? " old-ts new-ts))
      (tiles--rename-note filepath new-filepath)
      new-filepath)))

;;;###autoload
(defun tiles-touch ()
  "Update the current note's timestamp to now and rename the file accordingly.
Must be visiting a TILES note file.  Asks for confirmation."
  (interactive)
  (let ((filepath (buffer-file-name)))
    (unless (and filepath (tiles--tile-file-p filepath))
      (user-error "Not visiting a TILES note file"))
    (when (buffer-modified-p)
      (save-buffer))
    (let* ((old-name (file-name-nondirectory filepath))
           (new-filepath (tiles--touch-rename filepath)))
      (when new-filepath
        (tiles--refresh-open-dashboard)
        (message "Renamed %s -> %s"
                 old-name (file-name-nondirectory new-filepath))))))

(defun tiles--quick-save (content tags)
  "Save a note with CONTENT and TAGS (slash-separated string)."
  (let ((file (tiles--write-new-note
               (tiles--with-tags content (if (tiles--tags-inhibited-p) "-" tags)))))
    (tiles--refresh-open-dashboard)
    (message "Saved: %s" (file-name-nondirectory file))))

;;;###autoload
(defun tiles-quick (&optional initial)
  "Quick capture a note via the minibuffer, starting with INITIAL text.
Prompts for content, then tags per `tiles-tag-mode'."
  (interactive)
  (let ((content (read-string "Note: " initial)))
    (when (string-blank-p content) (user-error "Note content cannot be empty"))
    (tiles--quick-save content (tiles--prompt-for-tags))))

;;;###autoload
(defun tiles-yank ()
  "Quick capture a note with content from clipboard.
Pre-fills content from the kill ring, then prompts for tags."
  (interactive)
  (tiles-quick (current-kill 0 t)))

;;; Search Functions

(defun tiles--matching-files (type query &optional files)
  "Match QUERY of TYPE against the index, validating it against FILES if given."
  (pcase type
    ('tag (tiles--files-matching-tag-query (tiles--parse-tag-query query) files))
    ('keyword (tiles--files-matching-keyword-query (tiles--parse-keyword-query query) files))
    ('exact-tag (tiles--ensure-index files) (gethash query tiles--tag-index))
    ('exact-keyword (tiles--ensure-index files) (gethash query tiles--keyword-index))))

(defun tiles--search (type query)
  "Display results of the tag or keyword QUERY of TYPE, newest first."
  (setq tiles--current-search-results (tiles--sort-newest-first (tiles--matching-files type query))
        tiles--current-search-type type)
  (if tiles--current-search-results
      (tiles--show-search-view tiles--current-search-results)
    (message "No matching notes found for %s: %s"
             (if (eq type 'tag) "tags" "keywords") query)))

;;;###autoload
(defun tiles-tag-search (query)
  "Search TILES notes by tags.
QUERY uses / for AND and space for OR.
\"b218/lx2026\" matches notes with both tags.
\"b218 misc\" matches notes with either tag.
\"b218/lx2026 misc\" matches (b218 AND lx2026) OR misc."
  (interactive (list (cond
                       ((tiles--tags-inhibited-p)
                        (user-error "Tag search is disabled (tiles-tag-mode is inhibit)"))
                       ((tiles--tags-restricted-p)
                        (completing-read "Search tag: " tiles-tag-mode nil t))
                       ((tiles--tags-required-one-of-p)
                        (completing-read
                         (format "Search tags (required: %s): "
                                 (tiles--tags-required-description))
                         (tiles--tags-required-candidates) nil nil))
                       (t (read-string "Search tags: ")))))
  (tiles--search 'tag query))

;;;###autoload
(defun tiles-keyword-search (query)
  "Search TILES notes by bold keywords.
QUERY uses space for OR, `/' for AND, and a `!' prefix for NOT.
\"foo bar\" matches notes containing either keyword.
\"foo/bar\" matches notes containing both.
\"foo/!bar\" matches notes containing foo but not bar.
\"foo/bar baz\" = (foo AND bar) OR baz."
  (interactive "sSearch keywords (space=OR, /=AND, !=NOT): ")
  (tiles--search 'keyword query))

(defvar tiles-list-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "n") #'tiles-list-next)
    (define-key map (kbd "p") #'tiles-list-prev)
    (define-key map (kbd "RET") #'tiles-list-select)
    (define-key map (kbd "o") #'tiles-list-sort-occurrence)
    (define-key map (kbd "a") #'tiles-list-sort-alpha)
    (define-key map (kbd "d") #'tiles-list-toggle-direction)
    (define-key map (kbd "R") #'tiles-list-rename)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `tiles-list-mode'.")

(define-derived-mode tiles-list-mode special-mode "Tiles-List"
  "Major mode for browsing TILES tags or keywords."
  (setq-local cursor-type 'box)
  (setq truncate-lines t)
  (face-remap-add-relative 'hl-line 'tiles-notes-hl-line)
  (hl-line-mode 1))

(defvar-local tiles--list-type nil "Type of list: `tag' or `keyword'.")
(defvar-local tiles--list-items nil "Hash table of items to counts.")
(defvar-local tiles--list-cross nil "Hash table of cross-reference items.")
(defvar-local tiles--list-sort 'alpha "Current sort: `alpha' or `occurrence'.")
(defvar-local tiles--list-descending nil "When non-nil, sort in descending order.")

(defun tiles--list-render ()
  "Re-render the current list buffer with current sort settings."
  (let* ((items tiles--list-items)
         (cross tiles--list-cross)
         (sort-type tiles--list-sort)
         (desc tiles--list-descending)
         (type tiles--list-type)
         (type-label (if (eq type 'tag) "tags" "keywords"))
         (keys (hash-table-keys items))
         (sorted (if (eq sort-type 'occurrence)
                     (sort keys (lambda (a b)
                                  (let ((ca (gethash a items))
                                        (cb (gethash b items)))
                                    (cond ((= ca cb) (string< a b))
                                          (desc (> ca cb))
                                          (t (< ca cb))))))
                   (sort keys (if desc #'string> #'string<))))
         (sort-label (format "%s %s"
                             (if (eq sort-type 'alpha) "alphabetical" "by occurrence")
                             (if desc "descending" "ascending")))
         (inhibit-read-only t))
    (erase-buffer)
    (insert (propertize (format "%d unique %s  [%s]  (RET:search  R:rename  o:sort occurrence  a:sort alpha  d:toggle direction  q:quit)\n\n"
                                (length sorted) type-label sort-label)
                        'face 'font-lock-comment-face
                        'tiles-header t))
    (dolist (item sorted)
      (let ((count (gethash item items))
            (is-cross (gethash item cross)))
        (insert (format "[%d] " count)
                (if is-cross
                    (propertize item 'face 'bold)
                  item)
                "\n")))
    (goto-char (point-min))
    (forward-line 2)))

(defun tiles-list-next ()
  "Move to the next item in the list."
  (interactive)
  (forward-line 1)
  (when (eobp) (forward-line -1)))

(defun tiles-list-prev ()
  "Move to the previous item in the list."
  (interactive)
  (forward-line -1)
  (when (get-text-property (point) 'tiles-header)
    (forward-line 1)))

(defun tiles--list-current-item ()
  "Return the tag or keyword on the current line, rejecting non-item rows."
  (save-excursion
    (beginning-of-line)
    (unless (looking-at "\\[[0-9]+\\] \\(.+\\)$")
      (user-error "No %s on this line" tiles--list-type))
    (match-string-no-properties 1)))

(defun tiles-list-select ()
  "Search the dashboard for the item on the current line."
  (interactive)
  (let ((item (tiles--list-current-item))
        (filter (if (eq tiles--list-type 'tag) 'exact-tag 'exact-keyword)))
    (quit-window)
    (setq tiles--notes-page 0
          tiles--notes-filter (cons filter item))
    (tiles-show-notes)))

(defun tiles-list-sort-occurrence ()
  "Sort the list by occurrence count (high to low by default)."
  (interactive)
  (setq tiles--list-sort 'occurrence)
  (setq tiles--list-descending t)
  (tiles--list-render))

(defun tiles-list-sort-alpha ()
  "Sort the list alphabetically (a-z by default)."
  (interactive)
  (setq tiles--list-sort 'alpha)
  (setq tiles--list-descending nil)
  (tiles--list-render))

(defun tiles-list-toggle-direction ()
  "Toggle between ascending and descending sort."
  (interactive)
  (setq tiles--list-descending (not tiles--list-descending))
  (tiles--list-render))

(defun tiles--rename-keyword (old new)
  "Replace bold OLD with NEW in the current note, returning whether it changed."
  (let (changed)
    (goto-char (point-min))
    (while (re-search-forward "\\*\\([^*\n]+\\)\\*" nil t)
      (when (equal (tiles--normalize-keyword (match-string 1)) old)
        (replace-match (format "*%s*" new) t t)
        (setq changed t)))
    changed))

(defun tiles--rename-tag (old new)
  "Replace OLD with NEW in the last nonempty line of the current note."
  (goto-char (point-max))
  (skip-chars-backward " \t\r\n")
  (let* ((tags (split-string (buffer-substring (line-beginning-position) (line-end-position))
                             "/" t "[ \t]+"))
         (renamed (mapcar (lambda (tag) (if (equal tag old) new tag)) tags)))
    (unless (equal tags renamed)
      (delete-region (line-beginning-position) (line-end-position))
      (insert (string-join renamed "/"))
      t)))

(defun tiles--check-rename-target (file)
  "Stop before changing FILE if it is unwritable, locked or edited."
  (when-let* ((buf (find-buffer-visiting file)))
    (when (buffer-modified-p buf)
      (user-error "Save or discard unsaved changes in %s before renaming" (buffer-name buf))))
  (when (stringp (file-locked-p file))
    (user-error "Another Emacs is editing %s" file))
  (unless (and (file-regular-p file) (file-writable-p file)
               (file-in-directory-p file tiles-directory)
               (file-writable-p (file-name-directory (file-truename file))))
    (user-error "Cannot replace note %s" file)))

(defun tiles--file-digest (file)
  "Return the SHA-256 digest of the bytes of FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun tiles--stage-rename (file prefix rename old new)
  "Stage a change to FILE under PREFIX using RENAME on OLD and NEW.
Return the journal entry, or nil if no change was needed."
  (let ((before (concat prefix ".before"))
        (after (concat prefix ".after")))
    (copy-file file before nil t)
    (with-temp-buffer
      (insert-file-contents before)
      (let ((coding-system-for-write last-coding-system-used))
        (when (funcall rename old new)
          (write-region nil nil after nil 'silent)
          (set-file-modes after (file-modes file))
          (list (file-relative-name file tiles-directory)
                (tiles--file-digest before) (tiles--file-digest after)))))))

(defun tiles--rename-directory ()
  "Return the directory reserved for an unfinished bulk rename."
  (expand-file-name ".tiles-rename" tiles-directory))

(defun tiles--finish-rename (dir)
  "Remove staging files from DIR once the rename or rollback is complete."
  (dolist (file (directory-files dir t (rx string-start (+ digit)
                                           (or ".before" ".after") string-end)))
    (delete-file file))
  (let ((marker (expand-file-name "staging" dir)))
    (when (file-exists-p marker) (delete-file marker)))
  (delete-directory dir))

(defun tiles--restore-rename (dir)
  "Restore an interrupted bulk rename in DIR without overwriting later edits.
Keep the journal if a note cannot safely be restored.  Retrying is safe."
  (let* ((journal (expand-file-name "pending" dir))
         (entries (tiles--read-record journal))
         (index 0)
         failures)
    (pcase-dolist (`(,relative ,before ,after) entries)
      (let ((file (expand-file-name relative tiles-directory))
            (backup (expand-file-name (format "%d.before" index) dir))
            (staged (expand-file-name (format "%d.after" index) dir)))
        ;; If the staged file still exists we never replaced the original.
        (unless (file-exists-p staged)
          (condition-case err
              (progn
                (unless (and (tiles--note-in-directory-p file)
                             (file-in-directory-p file tiles-directory))
                  (error "Invalid recovery path"))
                (let ((current (tiles--file-digest file)))
                  (unless (equal current before)
                    (tiles--check-rename-target file)
                    (unless (and (equal current after)
                                 (not (file-symlink-p backup))
                                 (equal before (tiles--file-digest backup)))
                      (error "Note or backup changed since the rename"))
                    (rename-file backup (file-truename file) t))))
            (error (push (format "%s (%s)" file (error-message-string err)) failures))))
        (cl-incf index)))
    (setq tiles--index-complete nil)
    (when failures
      (user-error "Backups kept in %s. Resolve and retry tiles-recover-rename: %s"
                  dir (string-join failures ", ")))
    (rename-file journal (expand-file-name "staging" dir))
    entries))

(defun tiles--refresh-renamed-notes (entries)
  "Reindex files in ENTRIES and reload clean buffers after a bulk rename."
  (dolist (entry entries)
    (let ((file (expand-file-name (car entry) tiles-directory)))
      (tiles--refresh-note-line file)
      (when-let* ((buf (find-buffer-visiting file)))
        (with-current-buffer buf
          (unless (buffer-modified-p)
            (revert-buffer t t t)))))))

;;;###autoload
(defun tiles-recover-rename ()
  "Undo a bulk tag or keyword rename interrupted by an Emacs shutdown.
Never replace a note edited after the interruption."
  (interactive)
  (let ((dir (tiles--rename-directory)) entries)
    (tiles--with-writer-lock
     dir
     (lambda ()
       (unless (and (file-directory-p dir) (not (file-symlink-p dir)))
         (user-error "No interrupted TILES rename"))
       (cond
        ((file-exists-p (expand-file-name "pending" dir))
         (setq entries (tiles--restore-rename dir)))
        ((and (not (file-exists-p (expand-file-name "staging" dir)))
              (not (directory-empty-p dir)))
         (user-error "No TILES rename journal found in %s" dir)))
       ;; A crash during staging or after commit only leaves scratch files.
       (tiles--finish-rename dir)))
    (tiles--refresh-renamed-notes entries)
    (message "TILES rename recovery complete")))

(defun tiles--bulk-rename (files type old new)
  "Change OLD to NEW in FILES for TYPE, recovering from errors and quits."
  (let* ((dir (tiles--rename-directory))
         (staging (expand-file-name "staging" dir))
         (journal (expand-file-name "pending" dir))
         (rename (if (eq type 'tag) #'tiles--rename-tag #'tiles--rename-keyword))
         (index 0)
         entries)
    (tiles--with-writer-lock
     dir
     (lambda ()
       (when (file-exists-p dir)
         (user-error "Run M-x tiles-recover-rename before another rename"))
       (mapc #'tiles--check-rename-target files)
       (make-directory dir)
       (unwind-protect
           (progn
             (set-file-modes dir #o700)
             (write-region "" nil staging nil 'silent nil 'excl)
             ;; Finish every potentially large write before replacing any note.
             (dolist (file files)
               (let ((prefix (expand-file-name (number-to-string index) dir)))
                 (if-let* ((entry (tiles--stage-rename file prefix rename old new)))
                     (progn (push entry entries) (cl-incf index))
                   (delete-file (concat prefix ".before")))))
             (setq entries (nreverse entries))
             (tiles--write-record staging entries)
             (rename-file staging journal)
             (setq index 0)
             (pcase-dolist (`(,relative ,before ,_) entries)
               (let ((file (expand-file-name relative tiles-directory)))
                 (tiles--check-rename-target file)
                 (unless (equal before (tiles--file-digest file))
                   (user-error "Note changed during rename: %s" file))
                 (rename-file (expand-file-name (format "%d.after" index) dir)
                              (file-truename file) t))
               (cl-incf index))
             ;; Once the pending marker is gone only cleanup remains.
             (rename-file journal staging))
         (let ((inhibit-quit t))
           (when (file-exists-p journal)
             (tiles--restore-rename dir))
           (tiles--finish-rename dir)))))
    ;; A quit or a failing revert hook after commit must not leave the
    ;; in-memory index claiming that it reflects every changed file.
    (let (refreshed)
      (unwind-protect
          (progn
            (tiles--refresh-renamed-notes entries)
            (setq refreshed t))
        (unless refreshed (setq tiles--index-complete nil))))
    (length entries)))

(defun tiles-list-rename ()
  "Rename the tag or keyword on the current line across all note files.
For keywords, replaces every `*old*' bold occurrence with `*new*'.
For tags, replaces the tag in the tag line of every file that has it.
Prompts for the new name and reports how many files were modified."
  (interactive)
  (let* ((type tiles--list-type)
         (label (if (eq type 'tag) "tag" "keyword"))
         (item (tiles--list-current-item)))
    (when (and (eq type 'tag) (tiles--tags-inhibited-p))
      (user-error "Tag rename is disabled (tiles-tag-mode is inhibit)"))
    (let ((new-name (string-trim
                     (read-string (format "Rename %s \"%s\" to: " label item)
                                  item))))
      (when (string-empty-p new-name)
        (user-error "New %s name cannot be empty" label))
      (when (if (eq type 'tag)
                (string= new-name item)
              (string= (tiles--normalize-keyword new-name)
                       (tiles--normalize-keyword item)))
        (user-error "New name is the same as the old name"))
      (when (eq type 'tag)
        (cond
         ((tiles--tags-restricted-p)
          (unless (member new-name tiles-tag-mode)
            (user-error "New tag not in allowed list: %s"
                        (mapconcat #'identity tiles-tag-mode ", "))))
         ((tiles--tags-required-one-of-p)
          (when (and (tiles--tag-required-p item)
                     (not (tiles--tag-required-p new-name)))
            (unless (yes-or-no-p
                     (format "\"%s\" is a required tag and \"%s\" is not.  Continue? "
                             item new-name))
              (user-error "Aborted"))))))
      (tiles--ensure-index)
      (let* ((index (if (eq type 'tag) tiles--tag-index tiles--keyword-index))
             (files (copy-sequence (gethash item index)))
             (count (tiles--bulk-rename files type item new-name)))
        (message "Renamed %s \"%s\" to \"%s\" in %d file%s"
                 label item new-name count (if (= count 1) "" "s"))
        (tiles--list-refresh)))))

(defun tiles--list-collect-data ()
  "Collect tag and keyword counts from all notes.
Returns (tags-hash . keywords-hash) where values are counts."
  (tiles--ensure-index)
  (let ((all-tags (make-hash-table :test 'equal))
        (all-keywords (make-hash-table :test 'equal)))
    (maphash (lambda (tag files)
               (puthash tag (length files) all-tags))
             tiles--tag-index)
    (maphash (lambda (kw files)
               (puthash kw (length files) all-keywords))
             tiles--keyword-index)
    (cons all-tags all-keywords)))

(defun tiles--list-refresh ()
  "Refresh the current list without changing its sort order."
  (pcase-let ((`(,tags . ,keywords) (tiles--list-collect-data)))
    (setq tiles--list-items (if (eq tiles--list-type 'tag) tags keywords)
          tiles--list-cross (if (eq tiles--list-type 'tag) keywords tags))
    (tiles--list-render)))

(defun tiles--show-list (type)
  "Show a fresh tag or keyword list according to TYPE."
  (let ((buf (get-buffer-create (if (eq type 'tag) "*Tiles Tags*" "*Tiles Keywords*"))))
    (with-current-buffer buf
      (tiles-list-mode)
      (setq tiles--list-type type)
      (tiles--list-refresh))
    (switch-to-buffer buf)))

;;;###autoload
(defun tiles-list-tags ()
  "Display all unique tags across all notes in a navigable buffer.
Tags that also appear as keywords are shown in bold.
Press RET to filter the dashboard by the selected tag."
  (interactive)
  (when (tiles--tags-inhibited-p)
    (user-error "Tag listing is disabled (tiles-tag-mode is inhibit)"))
  (tiles--show-list 'tag))

;;;###autoload
(defun tiles-list-keywords ()
  "Display all unique keywords across all notes in a navigable buffer.
Keywords that also appear as tags are shown in bold.
Press RET to filter the dashboard by the selected keyword."
  (interactive)
  (tiles--show-list 'keyword))

;;; Notes Viewer

(defconst tiles--dashboard-commands
  '(("n" tiles-notes-next "Next note")
    ("p" tiles-notes-prev "Previous note")
    ("<down>" tiles-notes-next "Next note")
    ("<up>" tiles-notes-prev "Previous note")
    ("RET" tiles-notes-open-read-only "Open read-only (e to edit)")
    ("M-RET" tiles-notes-open "Edit note")
    ("SPC" tiles-notes-preview "Preview below")
    ("TAB" tiles-notes-toggle-expand "Toggle details")
    ("l" tiles-new "New note or resume draft")
    ("a" tiles-attach "Attach file")
    ("w" tiles-notes-copy "Copy with markup")
    ("W" tiles-notes-copy-stripped "Copy plain text")
    ("d" tiles-notes-change-date "Change date")
    ("u" tiles-notes-touch "Update timestamp")
    ("D" tiles-notes-delete "Delete note")
    ("t" tiles-notes-filter-tag "Filter by tag" tags)
    ("k" tiles-notes-filter-keyword "Filter by keyword")
    ("c" tiles-notes-clear-filter "Clear filter")
    ("F" tiles-notes-exclude-tags "Exclude tags" tags)
    ("C" tiles-notes-clear-exclude "Clear exclusions" tags)
    ("T" tiles-list-tags "List tags" tags)
    ("K" tiles-list-keywords "List keywords")
    ("<M-up>" tiles-notes-move-up "Move up")
    ("<M-down>" tiles-notes-move-down "Move down")
    ("0" tiles-notes-stitch "Stitch displayed notes")
    ("f" tiles-notes-toggle-raw "Toggle formatting")
    ("+" tiles-notes-load-more "Load more notes")
    ("g" tiles-show-notes "Refresh")
    ("G" tiles-rescan "Rescan files")
    ("?" tiles-notes-help "Show this help")
    ("q" tiles-notes-quit "Quit"))
  "Dashboard keys, commands and descriptions.  TAGS marks tag-only actions.")

(defvar tiles-notes-view-mode-map
  (let ((map (make-sparse-keymap)))
    (dolist (entry tiles--dashboard-commands)
      (define-key map (kbd (car entry)) (cadr entry)))
    ;; Graphical Emacs can send a distinct event for Meta + Return.
    (define-key map [M-return] #'tiles-notes-open)
    map)
  "Keymap for `tiles-notes-view-mode'.")

(defun tiles-notes-help ()
  "Show all available dashboard commands in the current window."
  (interactive)
  (let ((buf (get-buffer-create "*Tiles Keys*"))
        (no-tags (tiles--tags-inhibited-p)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "TILES dashboard" 'face 'bold) "   q to return\n\n")
        (dolist (entry tiles--dashboard-commands)
          (unless (and no-tags (nth 3 entry))
            (insert (propertize (format "  %-12s" (car entry)) 'face 'help-key-binding)
                    (nth 2 entry) "\n")))
        (goto-char (point-min)))
      (special-mode))
    (pop-to-buffer-same-window buf)))

(defface tiles-timestamp-today
  '((((background dark)) :foreground "#7EE49B")
    (t :foreground "#146023"))
  "Face for today's note timestamps."
  :group 'tiles)

(defface tiles-timestamp-recent
  '((((background dark)) :foreground "#A6CB93")
    (t :foreground "#3a5a2a"))
  "Face for note timestamps less than 2 weeks old."
  :group 'tiles)

(defface tiles-timestamp-old
  '((((background dark)) :foreground "#ADB3BC")
    (t :foreground "#575757"))
  "Face for note timestamps older than 2 weeks."
  :group 'tiles)

(defface tiles-tags
  '((((background dark)) :foreground "#FFAB9C")
    (t :foreground "#a00000"))
  "Face for tags in the notes viewer."
  :group 'tiles)

(defface tiles-notes-hl-line
  '((((background dark)) :background "#544208")
    (t :background "#FFC700"))
  "Face for the selected line in the notes viewer."
  :group 'tiles)

(defface tiles-notes-expanded
  '((((background dark)) :background "#2E3039")
    (t :background "#FFF8DC"))
  "Face for expanded note lines in the notes viewer."
  :group 'tiles)

(defun tiles--hl-line-range ()
  "Return the range for hl-line: from line start to at most target-width chars."
  (let* ((bol (line-beginning-position))
         (eol (line-end-position))
         (end (min eol (+ bol tiles--line-target-width))))
    (cons bol end)))

(define-derived-mode tiles-notes-view-mode special-mode "Tiles-Notes"
  "Major mode for TILES chronological notes viewer."
  (setq-local line-move-visual nil)
  (setq-local cursor-type 'box)
  (setq truncate-lines t)
  (setq-local hl-line-range-function #'tiles--hl-line-range)
  (add-hook 'window-size-change-functions #'tiles--resize-dashboard nil t)
  (face-remap-add-relative 'hl-line 'tiles-notes-hl-line)
  (hl-line-mode 1))

(defun tiles--filename-to-timestamp (filename &optional seconds)
  "Extract a formatted timestamp from FILENAME.
FILENAME should match TYYYYMMDDHHMMSS.org.  Include seconds when
SECONDS is non-nil."
  (when (string-match "T\\([0-9]\\{4\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)" filename)
    (format "%s-%s-%s %s:%s%s"
            (match-string 1 filename)
            (match-string 2 filename)
            (match-string 3 filename)
            (match-string 4 filename)
            (match-string 5 filename)
            (if seconds (concat ":" (match-string 6 filename)) ""))))

(defface tiles-keywords
  '((((background dark)) :foreground "#97D5AD")
    (t :foreground "#006600"))
  "Face for keywords (bold words) in the notes viewer."
  :group 'tiles)

(defun tiles--render-inline (text formatted)
  "Render inline Org markup in TEXT, applying faces when FORMATTED.
Use Org's object boundaries so punctuation in dates, equations and
URLs stays intact.  Keep unrecognized objects and spacing verbatim."
  (cl-labels
      ((render (obj)
         (if (stringp obj)
             (substring-no-properties obj)
           (let* ((type (org-element-type obj))
                  (end (1- (org-element-property :end obj)))
                  (stop (- end (org-element-property :post-blank obj)))
                  (face (and formatted
                             (pcase type
                               ('bold 'bold) ('italic 'italic)
                               ('underline 'underline) ('strike-through '(:strike-through t))
                               ('code 'org-code) ('verbatim 'org-verbatim))))
                  (value
                   (cond
                    ((eq type 'footnote-reference) "")
                    ((memq type '(code verbatim)) (org-element-property :value obj))
                    ((or (memq type '(bold italic underline strike-through))
                         (and (eq type 'link) (eq (org-element-property :format obj) 'bracket)))
                     (mapconcat #'render (org-element-contents obj) ""))
                    (t (substring text (1- (org-element-property :begin obj)) stop)))))
             (concat (if face (propertize value 'face face) value)
                     (substring text stop end))))))
    ;; Org copies buffer-local state for each parse.  Plain prose cannot
    ;; contain any of the objects we render without an opening marker.
    (if (string-match-p (rx (any "*/_+~=[")) text)
        ;; Org replaces the scratch buffer's contents on every call.
        ;; Caching these edits can queue a separate idle timer per note.
        (let ((org-element-use-cache nil))
          (mapconcat #'render
                     (org-element-parse-secondary-string
                      text '(bold italic underline strike-through code verbatim
                                  link footnote-reference))
                     ""))
      (substring-no-properties text))))

(defun tiles--strip-org-markup (text)
  "Return TEXT without Org emphasis, footnotes or link targets."
  (tiles--render-inline text nil))

(defun tiles--render-org-preview (text)
  "Render TEXT with Org emphasis faces unless `tiles-preview-raw' is set."
  (tiles--render-inline text (not tiles-preview-raw)))

(defun tiles--note-oneline-preview (note-data)
  "Return a single-line preview of NOTE-DATA that fits the preview column."
  (let ((cached (gethash note-data tiles--preview-cache)))
    (unless (and cached (eq (car cached) tiles-preview-raw))
      (let* ((content (tiles--strip-private-paragraphs
                       (or (plist-get note-data :content) "")))
             (line (string-trim (or (car (split-string content "\n" t)) "")))
             (rendered (tiles--render-org-preview (subst-char-in-string ?\t ?\s line))))
        (setq cached (cons tiles-preview-raw rendered))
        (puthash note-data cached tiles--preview-cache)))
    (tiles--fit-line (cdr cached) (or tiles--preview-width tiles-preview-length))))

(defun tiles--align-to (column)
  "Return a space that stretches to COLUMN of the window when displayed."
  (propertize " " 'display `(space :align-to ,column)))

(defun tiles--timestamp-face (filename)
  "Return the appropriate face for FILENAME based on its age."
  (when (string-match "T\\([0-9]\\{4\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)" filename)
    (let* ((date-str (format "%s-%s-%s"
                             (match-string 1 filename)
                             (match-string 2 filename)
                             (match-string 3 filename)))
           (note-time (date-to-time (concat date-str " 00:00:00")))
           (age-days (/ (float-time (time-subtract (current-time) note-time)) 86400)))
      (cond
       ((< age-days 1) 'tiles-timestamp-today)
       ((< age-days 14) 'tiles-timestamp-recent)
       (t 'tiles-timestamp-old)))))

(defun tiles-notes-filter-tag (query)
  "Filter the dashboard to show only notes matching QUERY tags."
  (interactive (list (cond
                       ((tiles--tags-inhibited-p)
                        (user-error "Tag filtering is disabled (tiles-tag-mode is inhibit)"))
                       ((tiles--tags-restricted-p)
                        (completing-read "Filter by tag: " tiles-tag-mode nil t))
                       ((tiles--tags-required-one-of-p)
                        (completing-read
                         (format "Filter by tag (required: %s): "
                                 (tiles--tags-required-description))
                         (tiles--tags-required-candidates) nil nil))
                       (t (read-string "Filter by tag: ")))))
  (if (string-empty-p (string-trim query))
      (tiles-notes-clear-filter)
    (setq tiles--notes-page 0)
    (setq tiles--notes-filter (cons 'tag query))
    (tiles-show-notes)))

(defun tiles-notes-filter-keyword (query)
  "Filter the dashboard to show only notes matching QUERY keywords."
  (interactive "sFilter by keyword: ")
  (if (string-empty-p (string-trim query))
      (tiles-notes-clear-filter)
    (setq tiles--notes-page 0)
    (setq tiles--notes-filter (cons 'keyword query))
    (tiles-show-notes)))

(defun tiles-notes-exclude-tags (query)
  "Exclude notes with any of the specified tags from the dashboard.
QUERY is a space-separated list of tags to exclude."
  (interactive (list (cond
                       ((tiles--tags-inhibited-p)
                        (user-error "Tag exclusion is disabled (tiles-tag-mode is inhibit)"))
                       ((tiles--tags-restricted-p)
                        (completing-read "Exclude tag: " tiles-tag-mode nil t))
                       ((tiles--tags-required-one-of-p)
                        (completing-read
                         (format "Exclude tag (required: %s): "
                                 (tiles--tags-required-description))
                         (tiles--tags-required-candidates) nil nil))
                       (t (read-string "Exclude tags (space-separated): ")))))
  (if (string-empty-p (string-trim query))
      (message "No tags specified")
    (setq tiles--notes-page 0)
    (setq tiles--notes-exclude (split-string query " " t))
    (tiles-show-notes)))

(defun tiles-notes-clear-filter ()
  "Clear the dashboard search filter (keep exclusions)."
  (interactive)
  (setq tiles--notes-page 0)
  (setq tiles--notes-filter nil)
  (tiles-show-notes))

(defun tiles-notes-clear-exclude ()
  "Clear the tag exclusion filter."
  (interactive)
  (setq tiles--notes-page 0)
  (setq tiles--notes-exclude nil)
  (tiles-show-notes))

(defun tiles-notes-touch ()
  "Update the selected note's timestamp to now and rename the file."
  (interactive)
  (let ((filepath (tiles--notes-current-file)))
    (unless filepath
      (user-error "No note on this line"))
    (let* ((old-name (file-name-nondirectory filepath))
           (new-filepath (tiles--touch-rename filepath)))
      (when new-filepath
        (when (equal tiles--preview-file new-filepath)
          (tiles--close-preview))
        (tiles-show-notes)
        (message "Renamed %s -> %s"
                 old-name (file-name-nondirectory new-filepath))))))

(defun tiles--notes-copy-to-kill (strip-markup)
  "Copy the note at point's content to the kill ring.
Private (`&&') paragraphs are always excluded.  When STRIP-MARKUP is
non-nil, also strip all org formatting (bold, italic, underline,
strikethrough, code, verbatim, links, inline footnotes)."
  (let ((filepath (tiles--notes-current-file)))
    (unless filepath
      (user-error "No note on this line"))
    (let* ((note-data (tiles--parse-note-file filepath))
           (raw (when note-data
                  (tiles--strip-private-paragraphs
                   (or (plist-get note-data :content) ""))))
           (content (when raw
                      (string-trim
                       (if strip-markup
                           (tiles--strip-org-markup raw)
                         raw)))))
      (if (and content (not (string-empty-p content)))
          (progn
            (kill-new content)
            (message "Copied %d character%s (%s) to the kill ring"
                     (length content)
                     (if (= (length content) 1) "" "s")
                     (if strip-markup "plain text" "verbatim")))
        (message "Note is empty")))))

(defun tiles-notes-copy ()
  "Copy the note on the current line to the kill ring verbatim.
Private (`&&') paragraphs are stripped, matching what is shown in
previews and stitched views, but `org-mode' markup (bold, italic,
links, etc.) is preserved.  Use `tiles-notes-copy-stripped' (bound to
`W' in the dashboard) for a plain-text copy with markup removed."
  (interactive)
  (tiles--notes-copy-to-kill nil))

(defun tiles-notes-copy-stripped ()
  "Copy the note on the current line to the kill ring as plain text.
Strips both private (`&&') paragraphs and all `org-mode' formatting
\(bold, italic, underline, strikethrough, code, verbatim, links,
inline footnotes).  Bound to `W' in the dashboard; use `w' to copy
verbatim with markup preserved."
  (interactive)
  (tiles--notes-copy-to-kill t))

(defun tiles-notes-load-more ()
  "Load the next batch of notes in the dashboard."
  (interactive)
  (if (not tiles-dashboard-limit)
      (message "All notes already shown")
    (let ((current-file (tiles--notes-current-file)))
      (setq tiles--notes-page (1+ tiles--notes-page))
      (tiles-show-notes)
      (when current-file
        (goto-char (point-min))
        (while (and (not (eobp))
                    (not (equal (get-text-property (point) 'tiles-filepath) current-file)))
          (forward-line 1))))))

(defun tiles-notes-toggle-raw ()
  "Toggle raw (plain text) preview in the dashboard."
  (interactive)
  (setq tiles-preview-raw (not tiles-preview-raw))
  (tiles-show-notes)
  (message "Preview formatting %s" (if tiles-preview-raw "off" "on")))

(defun tiles--apply-exclude (files)
  "Remove from FILES any notes that have excluded tags.
Uses `tiles--notes-exclude' and the reverse index."
  (if (not tiles--notes-exclude)
      files
    (let ((excluded (make-hash-table :test 'equal)))
      (dolist (etag tiles--notes-exclude)
        (dolist (f (gethash etag tiles--tag-index))
          (puthash f t excluded)))
      (seq-remove (lambda (f) (gethash f excluded)) files))))

(defun tiles--apply-filter (files)
  "Filter FILES according to `tiles--notes-filter' and `tiles--notes-exclude'."
  (if (not tiles--notes-filter)
      (progn
        (when tiles--notes-exclude (tiles--ensure-index files))
        (tiles--apply-exclude files))
    (let ((matching (tiles--matching-files (car tiles--notes-filter)
                                           (cdr tiles--notes-filter) files))
          (match-set (make-hash-table :test 'equal)))
      (dolist (f matching) (puthash f t match-set))
      (tiles--apply-exclude (seq-filter (lambda (f) (gethash f match-set)) files)))))

(defun tiles--fit-line (text width &optional tooltip)
  "Fit TEXT to WIDTH columns.  With TOOLTIP, show clipped text on hover."
  (if (<= (string-width text) width) text
    (let ((short (truncate-string-to-width text (max 1 width) nil nil "…")))
      (if tooltip (propertize short 'help-echo text) short))))

(defun tiles--dashboard-indent ()
  "Return the preview column, shortening the timestamp on narrow windows."
  (cond ((>= tiles--line-target-width 60) 20)
        ((>= tiles--line-target-width 38) 14)
        (t 2)))

(defun tiles--dashboard-header (shown total filtered elapsed)
  "Build the header for SHOWN notes, TOTAL, FILTERED count and ELAPSED time."
  (let* ((width (if tiles--dashboard-width
                    (max 1 (1- tiles--dashboard-width))
                  tiles--line-target-width))
         (title (format "  *T*agged *I*nstant *L*ightweight *E*macs *S*nippets (TILES), v%s | %d notes | loaded in %.3fs"
                        tiles-version total elapsed))
         (keys "  [SPC] view, [RET] open, [M-RET] edit note, [TAB] expand, [f] format, [d] chng date, [u] touch, [w] copy, [0] stitch, [D] delete, [g] refresh")
         (actions (if (tiles--tags-inhibited-p)
                      "  [k] filter keyword, [K] list keywords, [c] clr search, [l] new tile, [q] quit"
                    "  [t] filter tag, [k] filter keyword, [F] exclude tags, [T] list tags, [K] list keywords, [c] clr search, [C] clr excl, [l] new tile, [q] quit"))
         (filter (when tiles--notes-filter
                   (format "filter %s: %s (%d/%d)"
                           (pcase (car tiles--notes-filter)
                             ('exact-tag "exact tag") ('exact-keyword "exact keyword")
                             (type type))
                           (cdr tiles--notes-filter) filtered total)))
         (exclude (when tiles--notes-exclude
                    (concat "excluding: " (string-join tiles--notes-exclude " "))))
         (page (when tiles-dashboard-limit (format "showing %d/%d" shown filtered)))
         (moon (ignore-errors (tiles--next-lunar-event)))
         (status (string-join (delq nil (list moon filter exclude page)) " > "))
         (rule (max 0 (- tiles--line-target-width 2))))
    (propertize
     (concat (tiles--fit-line title width t) "\n"
             (propertize
              (concat "  " (make-string rule (if tiles-fancy-separators ?═ ?=)) "\n"
                      (tiles--fit-line keys width t) "\n"
                      (tiles--fit-line actions width t) "\n"
                      (tiles--fit-line (concat "  " status) width t)
                      "\n  " (make-string rule (if tiles-fancy-separators ?─ ?-)) "\n\n")
              'face 'font-lock-comment-face))
     'tiles-header t)))

(defun tiles--render-dashboard (files width &optional expanded)
  "Render FILES in order at window WIDTH, retaining EXPANDED details."
  (let* ((inhibit-read-only t)
         (selected (tiles--notes-current-file))
         (start (float-time))
         (total (car tiles--dashboard-counts))
         (filtered (cdr tiles--dashboard-counts))
         (max-tags 0))
    (unless (tiles--tags-inhibited-p)
      (dolist (file files)
        (let ((tags (plist-get (tiles--parse-note-file file) :tags)))
          (when tags (setq max-tags (max max-tags (+ 2 (string-width (string-join tags "/")))))))))
    (setq tiles--dashboard-width width
          tiles--line-target-width
          (max 4 (min (1- width) (+ tiles-preview-length (max 22 tiles-line-padding) max-tags))))
    (let ((space (- tiles--line-target-width (tiles--dashboard-indent) 2)))
      (setq tiles--preview-width
            (max 1 (min tiles-preview-length (- space (min max-tags (/ space 3)))))))
    (erase-buffer)
    (dolist (file files)
      (insert (tiles--render-note-line file) "\n")
      (when (member file expanded)
        (insert (tiles--note-expanded-extra (tiles--parse-note-file file) file))))
    (when (> filtered (length files))
      (insert (propertize (tiles--fit-line (format "  [+] load more (%d remaining)"
                                                   (- filtered (length files)))
                                          tiles--line-target-width t)
                          'face 'font-lock-comment-face 'tiles-header t) "\n"))
    (goto-char (point-min))
    (insert (tiles--dashboard-header (length files) total filtered (- (float-time) start)))
    (let ((first (point)))
      (when (and selected (text-property-search-forward 'tiles-filepath selected #'equal))
        (setq first (line-beginning-position)))
      (goto-char first))
    (set-buffer-modified-p nil)))

(defun tiles--resize-dashboard (window)
  "Refit the visible rows to WINDOW without changing their order."
  (let ((width (window-body-width window)))
    (when (and tiles--dashboard-counts (not (equal width tiles--dashboard-width)))
      (let (expanded)
        (save-excursion
          (goto-char (point-min))
          (while (text-property-search-forward 'tiles-expanded)
            (cl-pushnew (tiles--notes-current-file) expanded :test #'equal)))
        (tiles--render-dashboard (tiles--notes-displayed-files) width expanded)))))

(defun tiles--refresh-open-dashboard ()
  "Refresh a visible dashboard without taking over the user's window."
  (when-let* ((win (get-buffer-window tiles--notes-buffer-name)))
    (with-selected-window win (tiles-show-notes))))

;;;###autoload
(defun tiles-show-notes ()
  "Display all notes chronologically, newest first, in the selected window."
  (interactive)
  (when tiles-debug
    (setq tiles--debug-cache-hits 0 tiles--debug-cache-misses 0))
  (let* ((start (float-time))
         (all (tiles--get-all-tile-files))
         (scanned (float-time))
         (filtered (tiles--apply-filter all))
         (matched (float-time))
         (files (if tiles-dashboard-limit
                    (seq-take filtered (* (1+ tiles--notes-page) tiles-dashboard-limit))
                  filtered))
         (buf (get-buffer tiles--notes-buffer-name)))
    (if (not (or all buf))
        (message "No tiles notes found in %s" tiles-directory)
      (let ((layout (current-window-configuration)))
        (switch-to-buffer (or buf (get-buffer-create tiles--notes-buffer-name)))
        (unless (derived-mode-p 'tiles-notes-view-mode)
          (tiles-notes-view-mode)
          (setq tiles--return-layout layout)))
      (setq tiles--dashboard-counts (cons (length all) (length filtered)))
      (tiles--render-dashboard files (window-body-width))
      (tiles--notes-update-preview-if-open)
      (when tiles-debug
        (message "[TILES debug] %d files total, %d displayed | scan %.1fms | filter %.1fms | render %.1fms | total %.1fms | cache: %d hits, %d misses"
                 (length all) (length files)
                 (* 1000 (- scanned start)) (* 1000 (- matched scanned))
                 (* 1000 (- (float-time) matched)) (* 1000 (- (float-time) start))
                 tiles--debug-cache-hits tiles--debug-cache-misses)))))

(defun tiles--notes-on-note-line-p ()
  "Return t if point is on a note line (not an expanded detail line)."
  (and (get-text-property (line-beginning-position) 'tiles-filepath)
       (not (get-text-property (line-beginning-position) 'tiles-expanded))))

(defun tiles--live-preview ()
  "Return the dashboard's split only while it still shows its preview."
  (and (window-live-p tiles--preview-window)
       (eq (window-frame tiles--preview-window) (selected-frame))
       tiles--preview-file
       (equal (buffer-file-name (window-buffer tiles--preview-window)) tiles--preview-file)
       tiles--preview-window))

(defun tiles--close-preview ()
  "Close just the dashboard preview split, leaving visited buffers alive."
  (when-let* ((win (tiles--live-preview)))
    (when (window-deletable-p win) (delete-window win)))
  (setq tiles--preview-window nil tiles--preview-file nil))

(defun tiles--notes-update-preview-if-open ()
  "Update the preview split if it is currently showing a note."
  (when (tiles--live-preview)
    (let ((file (tiles--notes-current-file)))
      (cond ((not file) (tiles--close-preview))
            ((not (equal file tiles--preview-file)) (tiles-notes-preview))))))

(defun tiles--notes-has-expansion-p ()
  "Return t if any note is currently expanded."
  (save-excursion
    (goto-char (point-min))
    (and (text-property-search-forward 'tiles-expanded) t)))

(defun tiles-notes-next ()
  "Move to next note."
  (interactive)
  (if (tiles--notes-has-expansion-p)
      (message "Collapse expanded note first (TAB)")
    (let ((start (point)))
      (forward-line 1)
      (while (and (not (eobp)) (not (tiles--notes-on-note-line-p)))
        (forward-line 1))
      (if (tiles--notes-on-note-line-p)
          (tiles--notes-update-preview-if-open)
        (goto-char start)))))

(defun tiles-notes-prev ()
  "Move to previous note."
  (interactive)
  (if (tiles--notes-has-expansion-p)
      (message "Collapse expanded note first (TAB)")
    (let ((start (point)))
      (forward-line -1)
      (while (and (not (bobp)) (not (tiles--notes-on-note-line-p)))
        (forward-line -1))
      (if (tiles--notes-on-note-line-p)
          (tiles--notes-update-preview-if-open)
        (goto-char start)))))

(defun tiles--notes-current-file ()
  "Get filepath of note on current line."
  (get-text-property (line-beginning-position) 'tiles-filepath))

(defvar-local tiles--reader-previous nil
  "State of a buffer reused for reading, `editable' or `read-only'.
Nil means the reader opened a new buffer.")

(defun tiles-readonly-edit ()
  "Edit the current read-only TILES note in place, keeping point and focus."
  (interactive nil tiles-readonly-mode)
  (when (bound-and-true-p tiles-readonly-mode)
    (tiles--similar-clear)
    (read-only-mode -1)
    (tiles-readonly-mode -1)))

(defun tiles--visit-note (filepath &optional read-only)
  "Open FILEPATH at the start of the note, optionally READ-ONLY."
  (if read-only
      ;; Use the TILES reader keys even when Emacs normally uses View mode.
      (let* ((view-read-only nil)
             (existing (get-file-buffer filepath))
             (previous (when existing
                         (if (buffer-local-value 'buffer-read-only existing)
                             'read-only 'editable))))
        (find-file-read-only filepath)
        (unless (bound-and-true-p tiles-readonly-mode)
          (setq tiles--reader-previous previous)
          (tiles-readonly-mode 1)))
    (find-file filepath)
    ;; Emacs may have reused a buffer opened by the reader.
    (tiles-readonly-edit))
  (goto-char (point-min))
  (tiles--enable-tag-line-fontification)
  (when (and tiles-focus-default (not tiles-focus-mode))
    (tiles-focus-mode 1)))

(defun tiles-notes-open ()
  "Open the note on the current line for editing."
  (interactive)
  (when-let* ((filepath (tiles--notes-current-file)))
    (tiles--visit-note filepath)))

(defun tiles-notes-open-read-only ()
  "Open the note on the current line for reading.  Press e to edit it."
  (interactive)
  (when-let* ((filepath (tiles--notes-current-file)))
    (tiles--visit-note filepath t)))

(defun tiles-notes-preview ()
  "Open the note on the current line in a split below for editing."
  (interactive)
  (when-let* ((file (tiles--notes-current-file))
              (buf (find-file-noselect file)))
    (with-current-buffer buf (tiles-readonly-edit))
    (setq tiles--preview-window (or (tiles--live-preview) (split-window-below))
          tiles--preview-file file)
    (set-window-buffer tiles--preview-window buf)))

(defun tiles--note-expanded-extra (note-data file)
  "Format the private paragraphs, keywords and stats of NOTE-DATA for FILE."
  (let* ((content (or (plist-get note-data :content) ""))
         (private (tiles--extract-private-paragraphs content))
         (keywords (plist-get note-data :keywords))
         (indent (make-string (tiles--dashboard-indent) ?\s))
         (space (max 1 (- tiles--line-target-width (length indent) 1)))
         (size (file-attribute-size (file-attributes file)))
         (human (when size (file-size-human-readable size))))
    (cl-labels ((line (text face)
                  (concat
                   (propertize (concat indent (tiles--fit-line text space)
                                       (tiles--align-to tiles--line-target-width))
                               'face (list face 'tiles-notes-expanded)
                               'tiles-filepath file 'tiles-expanded t)
                   "\n")))
      (concat
       (when private
         (line (replace-regexp-in-string "[\t\n]+" " " (string-join private " | "))
               'font-lock-doc-face))
       (line (if keywords (concat "[" (string-join keywords ", ") "]") "[no keywords]")
             'tiles-keywords)
       (line (format "%d chars, %d words, %s%s"
                     (length content) (length (split-string content "[ \t\n]+" t))
                     (cond ((null human) "?")
                           ((string-match-p "[A-Za-z]" human) human)
                           (t (concat human "B")))
                     (pcase (length (tiles--note-attachments file))
                       (0 "")
                       (1 ", 1 attached file")
                       (n (format ", %d attached files" n))))
             'font-lock-comment-face)))))

(defun tiles-notes-toggle-expand ()
  "Toggle expanded view for the note on the current line."
  (interactive)
  (let ((filepath (tiles--notes-current-file)))
    (unless filepath
      (user-error "No note on this line"))
    ;; TAB on any detail line acts on the whole note.
    (while (and (not (bobp)) (get-text-property (line-beginning-position) 'tiles-expanded))
      (forward-line -1))
    (let ((inhibit-read-only t))
      (save-excursion
        (forward-line 1)
        (if (get-text-property (point) 'tiles-expanded)
            ;; Collapse: remove expanded lines
            (let ((start (point)))
              (while (and (not (eobp))
                          (get-text-property (point) 'tiles-expanded))
                (forward-line 1))
              (delete-region start (point)))
          ;; Expand: insert continuation + keywords below current line
          (let* ((note-data (tiles--parse-note-file filepath))
                 (extra (when note-data
                          (tiles--note-expanded-extra note-data filepath))))
            (when (and extra (not (string-empty-p extra)))
              (insert extra))))))))

(defun tiles--notes-displayed-files ()
  "Return the list of filepaths in current display order from the dashboard buffer."
  (let ((files nil))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let ((fp (get-text-property (point) 'tiles-filepath)))
          (when (and fp
                     (not (get-text-property (point) 'tiles-expanded))
                     (not (get-text-property (point) 'tiles-header)))
            (push fp files)))
        (forward-line 1)))
    (nreverse files)))

(defun tiles-notes-move-up ()
  "Move the selected note up one position in the dashboard."
  (interactive)
  (when (tiles--notes-has-expansion-p)
    (user-error "Collapse expanded note first (TAB)"))
  (let ((filepath (tiles--notes-current-file)))
    (unless filepath
      (user-error "No note on this line"))
    (let ((inhibit-read-only t)
          (cur-start (line-beginning-position))
          (cur-end (1+ (line-end-position))))
      ;; Find previous note line
      (save-excursion
        (forward-line -1)
        (while (and (not (bobp)) (not (tiles--notes-on-note-line-p)))
          (forward-line -1))
        (when (tiles--notes-on-note-line-p)
          (let* ((prev-start (line-beginning-position))
                 (cur-line (buffer-substring cur-start cur-end)))
            (delete-region cur-start cur-end)
            (goto-char prev-start)
            (insert cur-line))))
      ;; Re-position cursor on the moved line
      (goto-char (point-min))
      (while (and (not (eobp))
                  (not (equal (get-text-property (point) 'tiles-filepath) filepath)))
        (forward-line 1)))))

(defun tiles-notes-move-down ()
  "Move the selected note down one position in the dashboard."
  (interactive)
  (when (tiles--notes-has-expansion-p)
    (user-error "Collapse expanded note first (TAB)"))
  (let ((filepath (tiles--notes-current-file)))
    (unless filepath
      (user-error "No note on this line"))
    (let ((inhibit-read-only t)
          (cur-start (line-beginning-position))
          (cur-end (1+ (line-end-position))))
      ;; Find next note line
      (save-excursion
        (goto-char cur-end)
        (while (and (not (eobp)) (not (tiles--notes-on-note-line-p)))
          (forward-line 1))
        (when (tiles--notes-on-note-line-p)
          (let* ((next-end (1+ (line-end-position)))
                 (cur-line (buffer-substring cur-start cur-end)))
            (goto-char next-end)
            (insert cur-line)
            (delete-region cur-start cur-end))))
      ;; Re-position cursor on the moved line
      (goto-char (point-min))
      (while (and (not (eobp))
                  (not (equal (get-text-property (point) 'tiles-filepath) filepath)))
        (forward-line 1)))))

(defun tiles-notes-stitch ()
  "Stitch the currently displayed notes into a flowing view.
Respects manual display order set by M-up/M-down."
  (interactive)
  (let ((files (tiles--notes-displayed-files)))
    (if (not files)
        (message "No notes to stitch")
      (if (or tiles--notes-filter
              (yes-or-no-p "You should perform a search before stitching notes.  Are you sure you want to stitch ALL the notes? "))
          (progn
            (tiles-notes-quit)
            (setq tiles--current-search-results files)
            (tiles--show-stitched-view files))
        (message nil)))))

(defun tiles--date-filename (date)
  "Convert a local DATE to a note filename, rejecting invalid dates."
  (unless (string-match-p
           (rx string-start (= 4 digit) "-" (= 2 digit) "-" (= 2 digit)
               " " (= 2 digit) ":" (= 2 digit) (optional ":" (= 2 digit))
               string-end)
           date)
    (user-error "Invalid date format, use YYYY-MM-DD HH:MM or YYYY-MM-DD HH:MM:SS"))
  (let* ((name (concat "T" (replace-regexp-in-string "[- :]" "" date)
                       (if (= (length date) 16) "00" "") ".org"))
         (time (tiles--filename-to-time name)))
    ;; encode-time normalizes impossible dates such as February 30.
    (unless (and time (not (string-prefix-p "0000" date))
                 (equal name (format-time-string "T%Y%m%d%H%M%S.org" time)))
      (user-error "Invalid date or time: %s" date))
    name))

(defun tiles-notes-change-date ()
  "Change the date/time of the note on the current line.
Prompts for a new date in YYYY-MM-DD HH:MM or YYYY-MM-DD HH:MM:SS format."
  (interactive)
  (let ((filepath (tiles--notes-current-file)))
    (unless filepath
      (user-error "No note on this line"))
    (let* ((fname (file-name-nondirectory filepath))
           (current-ts (tiles--filename-to-timestamp fname t))
           (new-ts (read-string "New date (YYYY-MM-DD HH:MM[:SS]): " current-ts))
           (new-fname (tiles--date-filename new-ts))
           (new-filepath (tiles--note-filepath new-fname filepath)))
      (unless (equal filepath new-filepath)
        (when (file-exists-p new-filepath)
          (user-error "A note with that timestamp already exists"))
        (tiles--rename-note filepath new-filepath)
        (when (equal tiles--preview-file new-filepath)
          (tiles--close-preview))
        (tiles-show-notes)))))

(defun tiles-notes-delete ()
  "Delete the note on the current line after confirmation.
Its attached files are deleted with it (to the trash when
`delete-by-moving-to-trash' is set); its web archives are kept."
  (interactive)
  (let ((filepath (tiles--notes-current-file)))
    (unless filepath
      (user-error "No note on this line"))
    (let ((fname (file-name-nondirectory filepath))
          (attached (length (tiles--note-attachments filepath))))
      (when (yes-or-no-p (format "Delete note %s%s? " fname
                                 (pcase attached
                                   (0 "")
                                   (1 " and its attached file")
                                   (n (format " and its %d attached files" n)))))
        (when (equal tiles--preview-file filepath)
          (tiles--close-preview))
        (delete-file filepath)
        (tiles--attach-delete filepath)
        (tiles--evict-file filepath)
        (tiles-show-notes)))))

(defun tiles--render-note-line (file)
  "Return a propertized string for FILE's line in the notes viewer."
  (let* ((fname (file-name-nondirectory file))
         (timestamp (tiles--filename-to-timestamp fname))
         (indent (tiles--dashboard-indent))
         (prefix (pcase indent
                   (20 (concat "  " timestamp))
                   (14 (concat "  " (substring timestamp 0 10)))
                   (_ "")))
         (data (tiles--parse-note-file file))
         (preview (tiles--note-oneline-preview data))
         (tags (unless (tiles--tags-inhibited-p) (plist-get data :tags)))
         (column (+ indent (or tiles--preview-width tiles-preview-length)))
         (room (- tiles--line-target-width column 2))
         (private (and (not tiles-preview-raw)
                       (seq-some #'tiles--private-paragraph-p
                                 (split-string (or (plist-get data :content) "")
                                               tiles--paragraph-separator t)))))
    (propertize
     (concat (propertize prefix 'face (tiles--timestamp-face fname))
             (if private (propertize " &" 'face 'tiles-tags) "  ")
             preview
             (when (and tags (> room 2))
               (concat (tiles--align-to column)
                       (propertize (concat "  " (tiles--fit-line (string-join tags "/") (- room 2)))
                                   'face 'tiles-tags)))
             (tiles--align-to tiles--line-target-width))
     'tiles-filepath file)))

(defun tiles--replace-note-row (file data)
  "Replace the dashboard row at point for FILE, including details from DATA."
  (let ((start (line-beginning-position))
        (expanded (get-text-property (line-beginning-position 2) 'tiles-expanded))
        (inhibit-read-only t))
    (forward-line 1)
    (while (and (not (eobp)) (get-text-property (point) 'tiles-expanded))
      (forward-line 1))
    ;; Keep the last newline so a cursor on the next note stays there.
    (delete-region start (1- (point)))
    (goto-char start)
    (insert (tiles--render-note-line file))
    (when expanded
      (insert "\n" (string-remove-suffix "\n" (tiles--note-expanded-extra data file))))))

(defun tiles--refresh-note-line (filepath)
  "Reindex FILEPATH and refresh its row if it is displayed."
  (when-let* ((data (tiles--reindex-file filepath))
              (notes-buf (get-buffer tiles--notes-buffer-name)))
    (with-current-buffer notes-buf
      (save-excursion
        (goto-char (point-min))
        (when (text-property-search-forward 'tiles-filepath filepath #'equal)
          (tiles--replace-note-row filepath data))))))

(defun tiles--after-save-hook ()
  "Keep saved notes searchable even without a dashboard or file watches."
  (when (tiles--note-in-directory-p buffer-file-name)
    (tiles--refresh-note-line buffer-file-name)))

(add-hook 'after-save-hook #'tiles--after-save-hook)

(defun tiles--restore-layout (layout)
  "Restore LAYOUT in its original frame if still selected."
  (when (and layout (eq (window-configuration-frame layout) (selected-frame)))
    (set-window-configuration layout)))

(defun tiles-notes-quit ()
  "Quit the notes viewer and restore the previous window layout."
  (interactive)
  (setq tiles--notes-filter nil tiles--notes-page 0)
  (when-let* ((buf (get-buffer tiles--notes-buffer-name)))
    (let ((layout (buffer-local-value 'tiles--return-layout buf)))
      ;; Keep visited notes alive, including unsaved edits in the preview.
      (setq tiles--preview-file nil tiles--preview-window nil)
      (kill-buffer buf)
      (tiles--restore-layout layout))))

;;; Similar Notes

(defcustom tiles-similar-count 5
  "Number of similar notes shown by `tiles-show-similar'."
  :type 'integer
  :group 'tiles)

(defcustom tiles-similar-keyword-weight 3.0
  "Score multiplier for shared tokens that are also `*bold*' in the target."
  :type 'number
  :group 'tiles)

(defcustom tiles-similar-min-token-length 3
  "Minimum length of a content token considered for similarity scoring."
  :type 'integer
  :group 'tiles)

(defun tiles--tokenize-content (content)
  "Return a deduplicated list of lowercase tokens from CONTENT.
Strips org markup, splits on non-alphanumerics, and drops tokens
shorter than `tiles-similar-min-token-length'."
  (let ((text (downcase (tiles--strip-org-markup (or content ""))))
        tokens)
    (dolist (w (split-string text "[^[:alnum:]]+" t))
      (when (>= (length w) tiles-similar-min-token-length)
        (push w tokens)))
    (delete-dups tokens)))

(defun tiles--file-content-tokens (filepath)
  "Return content tokens for FILEPATH, cached by mtime."
  (let* ((mtime (file-attribute-modification-time
                 (file-attributes filepath)))
         (cached (gethash filepath tiles--content-token-cache)))
    (if (and cached (equal (car cached) mtime))
        (cdr cached)
      (let* ((data (tiles--parse-note-file filepath))
             (content (tiles--strip-private-paragraphs
                       (or (plist-get data :content) "")))
             (tokens (tiles--tokenize-content content)))
        (puthash filepath (cons mtime tokens) tiles--content-token-cache)
        tokens))))

(defun tiles--similar-notes (filepath)
  "Return up to `tiles-similar-count' files most similar to FILEPATH.
Scoring is TF-IDF over content tokens; tokens that are bold keywords
in the target get a `tiles-similar-keyword-weight' boost.
Each element is (SCORE . OTHER-FILEPATH), highest score first."
  (tiles--ensure-index)
  (let* ((target-tokens (tiles--file-content-tokens filepath))
         (target-kw-set (make-hash-table :test 'equal))
         (df (make-hash-table :test 'equal))
         (n (max 1 (hash-table-count tiles--file-index-record)))
         scored)
    (dolist (kw (plist-get (tiles--parse-note-file filepath) :keywords))
      (dolist (w (split-string (downcase kw) "[^[:alnum:]]+" t))
        (when (>= (length w) tiles-similar-min-token-length)
          (puthash w t target-kw-set))))
    (maphash
     (lambda (f _)
       (dolist (tok (tiles--file-content-tokens f))
         (when (member tok target-tokens)
           (puthash tok (1+ (gethash tok df 0)) df))))
     tiles--file-index-record)
    (maphash
     (lambda (f _)
       (unless (equal f filepath)
         (let ((score 0.0))
           (dolist (tok (tiles--file-content-tokens f))
             (when (member tok target-tokens)
               (let* ((d (gethash tok df 0))
                      (idf (log (/ (+ n 1.0) (+ d 1.0))))
                      (boost (if (gethash tok target-kw-set)
                                 tiles-similar-keyword-weight
                               1.0)))
                 (setq score (+ score (* boost idf))))))
           (when (> score 0)
             (push (cons score f) scored)))))
     tiles--file-index-record)
    (setq scored (sort scored (lambda (a b) (> (car a) (car b)))))
    (seq-take scored tiles-similar-count)))

(defun tiles--similar-clear ()
  "Remove the inserted similar-notes block from the current buffer."
  (when tiles--similar-region
    (save-restriction
      (widen)
      (tiles--without-visiting
        (delete-region (car tiles--similar-region) (cdr tiles--similar-region))))
    (set-marker (car tiles--similar-region) nil)
    (set-marker (cdr tiles--similar-region) nil)
    (setq tiles--similar-region nil)
    (when font-lock-mode (font-lock-flush))))

(defun tiles--similar-insert (filepath)
  "Append the top similar notes for FILEPATH to the current buffer.
Returns the number of notes inserted, or nil when none were found."
  (let ((matches (tiles--similar-notes filepath)))
    (when matches
      ;; Prepare the entire block before touching the note.  Its markers
      ;; include the separator, even when the file has no final newline.
      (let ((text (mapconcat
                   (lambda (match)
                     (let ((data (tiles--parse-note-file (cdr match))))
                       (string-trim (tiles--strip-private-paragraphs
                                     (or (plist-get data :content) "")))))
                   matches "\n\n")))
        (save-excursion
          (save-restriction
            (widen)
            (goto-char (point-max))
            (let ((start (point)))
              (tiles--without-visiting
                (insert (propertize (concat (if (bolp) "\n" "\n\n") text "\n\n")
                                    'read-only t 'tiles-note-list t))
                (setq tiles--similar-region (cons (copy-marker start t) (point-marker)))))))
        (when font-lock-mode (font-lock-flush))
        (length matches)))))

;;;###autoload
(defun tiles-show-similar ()
  "Toggle a block of notes similar to the current tile at end of buffer.
Scores notes by TF-IDF over shared content tokens; tokens that are
`*bold*' in the current note get a `tiles-similar-keyword-weight'
boost.  Press \\[tiles-show-similar] again to remove the block."
  (interactive)
  (let ((filepath (buffer-file-name)))
    (unless (and filepath (tiles--tile-file-p filepath))
      (user-error "Not visiting a tile file"))
    (if tiles--similar-region
        (progn (tiles--similar-clear)
               (message "Similar notes hidden."))
      (let ((n (tiles--similar-insert filepath)))
        (if n
            (message "Showing %d similar %s."
                     n (if (= 1 n) "note" "notes"))
          (message "No similar notes found."))))))

(defun tiles-readonly-quit ()
  "Leave the reader, preserving notes that were already open."
  (interactive)
  (if (not tiles--reader-previous)
      (quit-window t)
    (if (eq tiles--reader-previous 'editable)
        (tiles-readonly-edit)
      (tiles--similar-clear)
      (tiles-readonly-mode -1))
    (quit-window)))

(defvar tiles-readonly-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "e") #'tiles-readonly-edit)
    (define-key map (kbd "m") #'tiles-show-similar)
    (define-key map (kbd "q") #'tiles-readonly-quit)
    map)
  "Keymap for `tiles-readonly-mode'.")

;;;###autoload
(define-minor-mode tiles-readonly-mode
  "Minor mode for read-only TILES note buffers.
Press \\<tiles-readonly-mode-map>\\[tiles-readonly-edit] to edit in place,
\\[tiles-show-similar] to toggle similar notes, or \\[tiles-readonly-quit] to quit."
  :lighter " Tile-RO"
  :keymap tiles-readonly-mode-map)

;;; Search View Mode (Two-Panel)

(defvar tiles-search-view-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "n") #'tiles-search-next)
    (define-key map (kbd "p") #'tiles-search-prev)
    (define-key map (kbd "<down>") #'tiles-search-next)
    (define-key map (kbd "<up>") #'tiles-search-prev)
    (define-key map (kbd "RET") #'tiles-search-open)
    (define-key map (kbd "SPC") #'tiles-toggle-view)
    (define-key map (kbd "r") #'tiles-refine-search)
    (define-key map (kbd "t") #'tiles-switch-to-tag-search)
    (define-key map (kbd "k") #'tiles-switch-to-keyword-search)
    (define-key map (kbd "q") #'tiles-quit)
    map)
  "Keymap for `tiles-search-view-mode'.")

(define-derived-mode tiles-search-view-mode special-mode "Tiles-Search"
  "Major mode for TILES search results."
  (setq-local line-move-visual nil)
  (setq-local cursor-type 'box)
  (hl-line-mode 1))

(defun tiles--search-layout ()
  "Keep the original layout across search and stitched view switches."
  (or (and (derived-mode-p 'tiles-search-view-mode 'tiles-stitched-view-mode)
           tiles--return-layout)
      (current-window-configuration)))

(defun tiles--show-search-view (results)
  "Display RESULTS in two-panel search view."
  (let ((search-buf (get-buffer-create tiles--search-buffer-name))
        (layout (tiles--search-layout)))
    (switch-to-buffer search-buf)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (dolist (file results)
        (insert (propertize (file-name-nondirectory file)
                            'tiles-filepath file)
                "\n"))
      (goto-char (point-min)))
    (tiles-search-view-mode)
    (setq tiles--return-layout layout)
    (let ((preview (get-buffer-create tiles--preview-buffer-name)))
      (with-current-buffer preview
        (org-mode)
        (setq buffer-read-only t))
      (unless (get-buffer-window preview)
        (set-window-buffer (split-window-below) preview)))
    ;; Update preview for first result
    (tiles--update-preview)))

(defun tiles--current-result-file ()
  "Get the filepath of the currently selected result."
  (get-text-property (line-beginning-position) 'tiles-filepath))

(defun tiles--update-preview ()
  "Update the preview buffer with the current selection."
  (let ((filepath (tiles--current-result-file)))
    (when filepath
      (let ((note-data (tiles--parse-note-file filepath))
            (preview-buf (get-buffer tiles--preview-buffer-name)))
        (when (and note-data preview-buf)
          (with-current-buffer preview-buf
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert (tiles--strip-private-paragraphs
                       (plist-get note-data :content)))
              (goto-char (point-min)))))))))

(defun tiles-search-next ()
  "Move to next search result."
  (interactive)
  (forward-line 1)
  (when (eobp)
    (forward-line -1))
  (tiles--update-preview))

(defun tiles-search-prev ()
  "Move to previous search result."
  (interactive)
  (forward-line -1)
  (tiles--update-preview))

(defun tiles-search-open ()
  "Open the selected note for editing."
  (interactive)
  (let ((filepath (tiles--current-result-file)))
    (when filepath
      (tiles-quit)
      (find-file filepath)
      (tiles-readonly-edit)
      (tiles--enable-tag-line-fontification))))

(defun tiles-toggle-view ()
  "Toggle between search view and stitched view."
  (interactive)
  (if tiles--current-search-results
      (tiles--show-stitched-view tiles--current-search-results)
    (message "No search results to display")))

(defun tiles-refine-search ()
  "Start a new search."
  (interactive)
  (let ((type tiles--current-search-type))
    (tiles-quit)
    (if (eq type 'keyword)
        (call-interactively #'tiles-keyword-search)
      (call-interactively #'tiles-tag-search))))

(defun tiles-switch-to-tag-search ()
  "Switch to tag search."
  (interactive)
  (tiles-quit)
  (call-interactively #'tiles-tag-search))

(defun tiles-switch-to-keyword-search ()
  "Switch to keyword search."
  (interactive)
  (tiles-quit)
  (call-interactively #'tiles-keyword-search))

(defun tiles-quit ()
  "Quit TILES view and clean up buffers."
  (interactive)
  (let ((layout tiles--return-layout)
        (search-buf (get-buffer tiles--search-buffer-name))
        (preview-buf (get-buffer tiles--preview-buffer-name))
        (stitched-buf (get-buffer tiles--stitched-buffer-name)))
    (when search-buf (kill-buffer search-buf))
    (when preview-buf (kill-buffer preview-buf))
    (when stitched-buf (kill-buffer stitched-buf))
    (tiles--restore-layout layout)))

;;; Stitched View Mode

(defvar tiles-stitched-view-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "n") #'tiles-stitched-next)
    (define-key map (kbd "p") #'tiles-stitched-prev)
    (define-key map (kbd "RET") #'tiles-stitched-open)
    (define-key map (kbd "e") #'tiles-stitched-open)
    (define-key map (kbd "SPC") #'tiles-stitched-toggle-view)
    (define-key map (kbd "r") #'tiles-refine-search)
    (define-key map (kbd "q") #'tiles-quit)
    map)
  "Keymap for `tiles-stitched-view-mode'.")

(define-derived-mode tiles-stitched-view-mode org-mode "Tiles-Stitched"
  "Major mode for TILES stitched view."
  (setq buffer-read-only t))

(defvar-local tiles--stitched-boundaries nil
  "List of (start-pos . filepath) for each note in stitched view.")

(defun tiles--show-stitched-view (results)
  "Display RESULTS in stitched view."
  (let ((buf (get-buffer-create tiles--stitched-buffer-name))
        (layout (tiles--search-layout))
        (boundaries nil))
    (when-let* ((preview (get-buffer-window tiles--preview-buffer-name)))
      (when (window-deletable-p preview) (delete-window preview)))
    (switch-to-buffer buf)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (dolist (file results)
        (let ((note-data (tiles--parse-note-file file)))
          (when note-data
            (push (cons (point) file) boundaries)
            (insert (tiles--strip-private-paragraphs
                     (plist-get note-data :content)))
            (insert "\n\n"))))
      (goto-char (point-min)))
    (tiles-stitched-view-mode)
    (setq tiles--return-layout layout
          tiles--stitched-boundaries (nreverse boundaries))
    ;; Kill other tiles buffers
    (let ((search-buf (get-buffer tiles--search-buffer-name))
          (preview-buf (get-buffer tiles--preview-buffer-name)))
      (when search-buf (kill-buffer search-buf))
      (when preview-buf (kill-buffer preview-buf)))))

(defun tiles--stitched-current-file ()
  "Get the filepath of the note at point in stitched view."
  (let ((pos (point))
        (result nil))
    (dolist (boundary tiles--stitched-boundaries)
      (when (<= (car boundary) pos)
        (setq result (cdr boundary))))
    result))

(defun tiles-stitched-next ()
  "Jump to next note boundary in stitched view."
  (interactive)
  (let ((pos (point))
        (next-pos nil))
    (dolist (boundary tiles--stitched-boundaries)
      (when (and (> (car boundary) pos) (not next-pos))
        (setq next-pos (car boundary))))
    (if next-pos
        (goto-char next-pos)
      (message "No more notes"))))

(defun tiles-stitched-prev ()
  "Jump to previous note boundary in stitched view."
  (interactive)
  (let ((pos (point))
        (prev-pos nil))
    ;; Boundaries are sorted ascending; stop at the first one >= pos.
    (catch 'done
      (dolist (boundary tiles--stitched-boundaries)
        (if (< (car boundary) pos)
            (setq prev-pos (car boundary))
          (throw 'done nil))))
    (if prev-pos
        (goto-char prev-pos)
      (message "At first note"))))

(defun tiles-stitched-open ()
  "Open the source file of the note at point."
  (interactive)
  (let ((filepath (tiles--stitched-current-file)))
    (if filepath
        (progn
          (tiles-quit)
          (tiles--visit-note filepath))
      (message "No note at point"))))

(defun tiles-stitched-toggle-view ()
  "Toggle back to search view from stitched view."
  (interactive)
  (if tiles--current-search-results
      (tiles--show-search-view tiles--current-search-results)
    (message "No search results to display")))

;;; Dynamic Blocks

(defun tiles--dblock-get-files (params)
  "Get filtered and sorted tile files based on PARAMS plist.
Supports :tags, :keywords, :sort (\"newest\" or \"oldest\"), and :limit."
  (let* ((tags (plist-get params :tags))
         (keywords (plist-get params :keywords))
         (tag-query (when tags (tiles--parse-tag-query tags)))
         (keyword-query (when keywords (tiles--parse-keyword-query keywords)))
         (sort-order (or (plist-get params :sort) "newest"))
         (limit (plist-get params :limit))
         (files (tiles--get-all-tile-files))
         (filtered
          (seq-filter
           (lambda (file)
             (let ((note-data (tiles--parse-note-file file)))
               (and note-data
                    (or (not tags)
                        (tiles--note-matches-tag-p note-data tag-query))
                    (or (not keywords)
                        (tiles--note-matches-keyword-p note-data keyword-query)))))
           files)))
    (when (equal sort-order "oldest")
      (setq filtered (nreverse filtered)))
    (if (and limit (> limit 0))
        (seq-take filtered limit)
      filtered)))

;;;###autoload
(defun org-dblock-write:tiles-notes (params)
  "Dynamic block: insert a list of matching TILES notes as org links.
PARAMS supports :tags, :keywords, :sort (\"newest\"/\"oldest\"), :limit."
  (let ((files (tiles--dblock-get-files params)))
    (if (not files)
        (insert "  N/A\n")
      (dolist (file files)
        (let* ((fname (file-name-nondirectory file))
               (timestamp (tiles--filename-to-timestamp fname))
               (note-data (tiles--parse-note-file file))
               (preview (if note-data
                            (let* ((content (tiles--strip-private-paragraphs
                                            (or (plist-get note-data :content) "")))
                                   (line (string-trim
                                          (or (car (split-string content "\n" t)) ""))))
                              (if (> (length line) 80)
                                  (concat (substring line 0 77) "...")
                                line))
                          ""))
               (tags (when note-data (plist-get note-data :tags)))
               (tag-str (if tags
                            (concat "  " (mapconcat #'identity tags "/"))
                          "")))
          (insert (format "- [[file:%s][%s]] %s%s\n" file timestamp preview tag-str)))))))

(defun tiles--launch-id-from-content (content)
  "Return the COSPAR launch ID if CONTENT starts with *YYYY-ID*, else nil.
Matches patterns like *2026-146* or *2026-F01* at the start of the string."
  (when (string-match "\\`\\*\\([0-9]\\{4\\}-[A-Za-z0-9]+\\)\\*" content)
    (match-string 1 content)))

;;;###autoload
(defun org-dblock-write:tiles-files (params)
  "Dynamic block: embed the contents of matching TILES notes.
PARAMS supports :tags, :keywords, :sort (\"newest\"/\"oldest\"), :limit,
:separator (string between notes, default blank line), and :link-from-btag.
When `tiles-dblock-html-anchor' is non-nil, each note is preceded by an
`@@html:<a id=\"...\">@@' Org export snippet, unless the note has a tag
listed in `tiles-dblock-no-anchor-tags'.
When :link-from-btag is non-nil, the anchor href is resolved as follows:
- If the note content starts with *YYYY-ID* (a COSPAR launch ID), the href
  is \"l/YYYY-ID.html\" pointing to the individual launch page.
- Otherwise the href is built from the note's bulletin tag (a tag matching
  \"^b[0-9]+$\", e.g. \"b227\"), producing \"bul/227.html#ANCHOR\".
- Falls back to the self-link \"#ANCHOR\" when no btag is found."
  (let ((files (tiles--dblock-get-files params))
        (separator (or (plist-get params :separator) "\n"))
        (link-from-btag (plist-get params :link-from-btag)))
    (if (not files)
        (insert "N/A\n")
      (let ((first t))
        (dolist (file files)
          (let ((note-data (tiles--parse-note-file file)))
            (when note-data
              (if first
                  (setq first nil)
                (insert separator))
              (let ((anchor (file-name-sans-extension
                             (file-name-nondirectory file)))
                    (tags (plist-get note-data :tags))
                    ;; What is published: `&&' paragraphs left out.
                    (content (tiles--strip-private-paragraphs
                              (plist-get note-data :content))))
                (when (and tiles-dblock-html-anchor
                           (not (seq-some (lambda (tag)
                                            (member tag tiles-dblock-no-anchor-tags))
                                          tags)))
                  (let* ((href (if link-from-btag
                                   (let ((launch-id (tiles--launch-id-from-content content)))
                                     (if launch-id
                                         (format "l/%s.html" launch-id)
                                       (let* ((btag (seq-find
                                                      (lambda (tag)
                                                        (string-match-p "^b[0-9]+$" tag))
                                                      tags))
                                              (bnum (when btag (substring btag 1))))
                                         (if bnum
                                             (format "bul/%s.html#%s" bnum anchor)
                                           (format "#%s" anchor)))))
                                 (format "#%s" anchor))))
                    (insert (format "@@html:<a id=\"%s\" href=\"%s\" class=\"paragraph-link\">&rarr;</a>@@\n"
                                    anchor href))))
                (insert content)
                (insert "\n")))))))))

;; Org calls a creator with no arguments when inserting a block.  The
;; writers above receive parameters only when Org updates that block.
;;;###autoload
(with-eval-after-load 'org
  (org-dynamic-block-define "tiles-notes"
    (lambda () (org-create-dblock '(:name "tiles-notes"))))
  (org-dynamic-block-define "tiles-files"
    (lambda () (org-create-dblock '(:name "tiles-files")))))

;;; Web archives (WARC)

;; Reading, showing and writing WARC (Web ARChive) files, used by link
;; archiving (`tiles-archive-urls') and the archive list below a note.
;; This was warcel, a separate package, until it was folded into TILES:
;; `tiles-warc-' is its prefix, and the User-Agent and warcinfo records
;; it writes still say warcel.  tilesnet2, the web dashboard for the same
;; notes, writes the same records under its own name, so that each reads
;; the other's archives.
;;
;; `tiles-warc-open' lists the records of an archive and shows archived
;; pages either as Org documents or rendered by EWW.  Scripts, styles,
;; images, video, audio, frames and form controls are removed before a
;; page is shown, so viewing never runs code or fetches anything from
;; the network.  Links to pages that are in the archive open the
;; archived copy; other links are handled according to
;; `tiles-warc-follow-live-links'.  `tiles-warc-capture' saves a web
;; page in a new archive, and `tiles-warc-capture-in-background' does
;; it without waiting, as link archiving does.
;;
;; Everything is done by Emacs itself: plain and gzip-compressed WARC
;; files are read with the built-in zlib support, HTML is parsed with
;; the built-in libxml2 support, and archives are compressed by a small
;; DEFLATE compressor below.  EWW is only loaded for the EWW view.

(declare-function dired-find-file "dired" ())
(declare-function dired-get-file-for-visit "dired" ())
(declare-function dired-get-filename "dired" (&optional localp no-error-if-not-filep))
(declare-function org-link-make-string "ol" (link &optional description))
(declare-function org-open-at-point "org" (&optional arg))
(declare-function org-table-align "org-table" ())
(declare-function org-table-map-tables "org-table")
;; EWW is loaded only for the EWW view (`tiles--warc-require-eww').
(declare-function eww-mode "eww" ())
(declare-function eww-save-history "eww" ())
(declare-function eww--before-browse "eww" ())
(declare-function eww-display-document "eww" (document &optional point buffer))
(declare-function eww-update-header-line-format "eww" ())
(declare-function eww-browse-with-external-browser "eww" (&optional url))
(declare-function shr-insert-document "shr" (dom))
(declare-function shr-parse-base "shr" (url))

(defconst tiles--warc-version "0.1.0"
  "Version of the WARC code, written in the archives it makes.
It is warcel's version: archives say they were made by warcel.")

(defvar desktop-save-buffer)
(defvar dired-mode-map)
(defvar eww-data)
(defvar eww-history-position)
(defvar jka-compr-really-do-compress)
(defvar org-startup-folded)
(defvar org-startup-with-inline-images)
(defvar org-startup-with-latex-preview)
(defvar shr-base)
(defvar shr-inhibit-images)
(defvar shr-target-id)

;;;; Customization

(defgroup tiles-warc nil
  "Web archives of TILES: viewing and capturing WARC files."
  :group 'tiles
  :prefix "tiles-warc-")

(defcustom tiles-warc-default-view 'org
  "How \\<tiles-warc-mode-map>\\[tiles-warc-open-record] shows an archived HTML page."
  :type '(choice (const :tag "Org document" org)
                 (const :tag "EWW" eww))
  :group 'tiles-warc)

(defcustom tiles-warc-readable t
  "Non-nil means the Org view shows only the title and main content of pages.
The menus, headers, footers, sidebars, sharing buttons, lists of
related pages and comments around an article are then left out.
\\<tiles-warc-view-mode-map>\\[tiles-warc-toggle-readable] switches a page between that and the whole page."
  :type 'boolean
  :group 'tiles-warc)

(defcustom tiles-warc-record-types '("response" "resource" "revisit" "conversion")
  "WARC record types listed by default.
\\<tiles-warc-mode-map>\\[tiles-warc-toggle-all-records] toggles between these and all records."
  :type '(repeat string)
  :group 'tiles-warc)

(defcustom tiles-warc-follow-live-links 'ask
  "What to do when following a link to a page that is not in the archive.
When `ask', ask before opening the live page with `browse-url'.
When t, open it without asking.  When nil, only report it."
  :type '(choice (const :tag "Ask first" ask)
                 (const :tag "Open with `browse-url'" t)
                 (const :tag "Do not open" nil))
  :group 'tiles-warc)

(defcustom tiles-warc-capture-directory nil
  "Directory where \\[tiles-warc-capture] saves new archives.
When nil, save them in the `default-directory' of the current buffer."
  :type '(choice (const :tag "Current directory" nil)
                 directory)
  :group 'tiles-warc)

(defcustom tiles-warc-capture-compress t
  "Non-nil means \\[tiles-warc-capture] saves new archives compressed.
They are then .warc.gz files, with each record compressed on its own
as other tools do.  Otherwise they are .warc files.  It applies to
link archiving (`tiles-archive-urls') too."
  :type 'boolean
  :group 'tiles-warc)

(defcustom tiles-warc-capture-timeout 30
  "Seconds to wait for a server that stopped sending data."
  :type 'natnum
  :group 'tiles-warc)

(defcustom tiles-warc-capture-user-agent
  (format "Mozilla/5.0 (compatible; warcel/%s; GNU Emacs %s)"
          tiles--warc-version emacs-version)
  "User-Agent header sent when capturing pages."
  :type 'string
  :group 'tiles-warc)

;;;; Reading bytes

(defconst tiles--warc-chunk-size (* 4 1024 1024)
  "Number of bytes read from a WARC file at a time.")

(defconst tiles--warc-head-size 65536
  "Number of bytes examined to parse the head of a record.")

(defconst tiles--warc-gzip-peek-size 16384
  "Number of compressed bytes inflated to read the head of a gzip member.")

(cl-defstruct (tiles--warc-reader (:constructor tiles--warc-reader-create)
                              (:copier nil))
  "Random access to bytes of a file, or of a whole buffer.
BUFFER holds the bytes from offset BEG up to offset END."
  file size buffer (beg 0) (end 0))

(defvar tiles--warc-scratch nil
  "Unibyte buffer used to inflate the heads of gzip members.")

(defvar tiles--warc-progress nil
  "Progress reporter of the WARC file being read.")

(defun tiles--warc-unibyte-buffer (name)
  "Return a new unibyte buffer named after NAME."
  (let ((buffer (generate-new-buffer name t)))
    (with-current-buffer buffer
      (set-buffer-multibyte nil)
      (setq buffer-undo-list t))
    buffer))

(defun tiles--warc-file-reader (file)
  "Return a reader over the bytes of FILE."
  (tiles--warc-reader-create :file file
                         :size (file-attribute-size (file-attributes file))
                         :buffer (tiles--warc-unibyte-buffer " *tiles-warc-reader*")))

(defun tiles--warc-buffer-reader (buffer)
  "Return a reader over the contents of the unibyte BUFFER."
  (let ((size (buffer-size buffer)))
    (tiles--warc-reader-create :buffer buffer :size size :end size)))

(defun tiles--warc-reader-at (reader offset length)
  "Make READER hold the LENGTH bytes starting at OFFSET.
Fewer bytes are held near the end of the data.  Return the position
of OFFSET in the reader's buffer."
  (let ((want (min (tiles--warc-reader-size reader) (+ offset length))))
    (unless (and (<= (tiles--warc-reader-beg reader) offset)
                 (<= want (tiles--warc-reader-end reader)))
      (let ((end (min (tiles--warc-reader-size reader)
                      (+ offset (max length tiles--warc-chunk-size)))))
        (with-current-buffer (tiles--warc-reader-buffer reader)
          (erase-buffer)
          (insert-file-contents-literally (tiles--warc-reader-file reader)
                                          nil offset end))
        (setf (tiles--warc-reader-beg reader) offset
              (tiles--warc-reader-end reader) end)))
    (- offset (tiles--warc-reader-beg reader) -1)))

(defun tiles--warc-reader-u32 (reader offset)
  "Return the little-endian 32-bit number at OFFSET in READER, or nil."
  (when (and (>= offset 0) (<= (+ offset 4) (tiles--warc-reader-size reader)))
    (let ((pos (tiles--warc-reader-at reader offset 4)))
      (with-current-buffer (tiles--warc-reader-buffer reader)
        (logior (char-after pos)
                (ash (char-after (+ pos 1)) 8)
                (ash (char-after (+ pos 2)) 16)
                (ash (char-after (+ pos 3)) 24))))))

(defun tiles--warc-progress (offset)
  "Report that reading the WARC file reached OFFSET."
  (when tiles--warc-progress
    (progress-reporter-update tiles--warc-progress offset)))

;;;; Gzip members

;; A compressed WARC file is a series of gzip members, usually one per
;; record.  `zlib-decompress-region' stops at the end of the first
;; member without telling where it ended, so members are found by
;; looking for gzip headers that are followed by valid gzip data.

(defun tiles--warc-gzip-candidate (reader from)
  "Return the offset of the first plausible gzip header at or after FROM.
READER holds the compressed data."
  (let ((size (tiles--warc-reader-size reader))
        (magic (unibyte-string #x1f #x8b #x08))
        (case-fold-search nil)
        found)
    (while (and (not found) (<= (+ from 10) size))
      (let* ((pos (tiles--warc-reader-at reader from 10))
             (base (- from pos))
             (end (tiles--warc-reader-end reader)))
        (with-current-buffer (tiles--warc-reader-buffer reader)
          (goto-char pos)
          (while (and (not found) (search-forward magic nil t))
            (let ((start (match-beginning 0)))
              ;; The header is 10 bytes long and its flag byte has
              ;; three reserved bits that must be zero.
              (when (and (<= (+ base start 10) end)
                         (zerop (logand (char-after (+ start 3)) #xe0)))
                (setq found (+ base start))))))
        (unless found
          (setq from (if (>= end size) size (max (1+ from) (- end 9)))))))
    found))

(defun tiles--warc-warc-start (data)
  "Return where the WARC record at the start of DATA begins, or nil.
Newlines before the record are skipped."
  (let ((case-fold-search nil))
    (and (string-match "\\`[\r\n]*WARC/" data)
         (- (match-end 0) 5))))

(defun tiles--warc-gunzip-peek (reader offset)
  "Inflate the start of the gzip member at OFFSET in READER.
Return (DATA . STATUS).  STATUS is t if the whole member was
inflated, 0 if the member goes on after DATA, and nil if OFFSET
does not start a gzip member."
  (let* ((pos (tiles--warc-reader-at reader offset tiles--warc-gzip-peek-size))
         (source (tiles--warc-reader-buffer reader))
         (end (min (+ pos tiles--warc-gzip-peek-size)
                   (with-current-buffer source (point-max))))
         (full (= (- end pos) tiles--warc-gzip-peek-size)))
    (unless (buffer-live-p tiles--warc-scratch)
      (setq tiles--warc-scratch (tiles--warc-unibyte-buffer " *tiles-warc-scratch*")))
    (with-current-buffer tiles--warc-scratch
      (erase-buffer)
      (insert-buffer-substring source pos end)
      (let ((status (condition-case nil
                        (zlib-decompress-region (point-min) (point-max) t)
                      (error nil)))
            (data (buffer-string)))
        (cons data
              (cond
               ((string-empty-p data) nil)
               ((eq status t) t)
               ;; Invalid data makes inflating stop before the end of
               ;; the input; only the end of the file can cut short a
               ;; member that is not followed by more data.
               ((and (eql status 0) (or full (tiles--warc-warc-start data))) 0)))))))

(defun tiles--warc-inflate-member (file beg end buffer)
  "Append the inflated gzip member of FILE between BEG and END to BUFFER.
Return non-nil if the member was inflated completely."
  (with-current-buffer buffer
    (goto-char (point-max))
    (let ((start (point)))
      (insert-file-contents-literally file nil beg end)
      (condition-case nil
          (eq t (zlib-decompress-region start (point-max) t))
        (error (delete-region start (point-max))
               nil)))))

(defun tiles--warc-gzip-member-end (reader offset expected)
  "Find where the gzip member starting at OFFSET in READER ends.
EXPECTED is the inflated size of the member if it holds just the
record at its start, or nil.  Return a list (END NEXT ALIGNED DATA).
END is the offset where the member ends and NEXT the inflated start
of the member there, nil at the end of the file.  ALIGNED is non-nil
if the inflated size of the member is EXPECTED.  DATA is nil or a
buffer holding the inflated member, for the caller to kill."
  (let ((size (tiles--warc-reader-size reader))
        (expected (and expected (logand expected #xffffffff)))
        (from (+ offset 20))
        result)
    (while (not result)
      (let ((candidate (tiles--warc-gzip-candidate reader from)))
        (if (not candidate)
            (setq result (list size nil
                               (and expected
                                    (eql expected
                                         (tiles--warc-reader-u32 reader (- size 4))))
                               nil))
          (let ((peek (tiles--warc-gunzip-peek reader candidate))
                ;; A gzip member ends with the size of its inflated data.
                (isize (tiles--warc-reader-u32 reader (- candidate 4))))
            (cond
             ((not (cdr peek)))
             ((and expected (eql isize expected))
              (setq result (list candidate (car peek) t nil)))
             (t
              ;; Compressed files stored in the archive look like
              ;; members too: only inflating up to the candidate tells
              ;; whether the member really ends there.
              (let ((data (tiles--warc-unibyte-buffer " *tiles-warc-member*")))
                (if (and (tiles--warc-inflate-member (tiles--warc-reader-file reader)
                                                 offset candidate data)
                         (eql isize (logand (buffer-size data) #xffffffff)))
                    (setq result (list candidate (car peek) nil data))
                  (kill-buffer data)))))
            (setq from (1+ candidate))))))
    result))

(defun tiles--warc-append-member (buffer file beg end data)
  "Append the inflated gzip member of FILE between BEG and END to BUFFER.
DATA is nil or a buffer already holding the inflated member; it is killed."
  (if (not data)
      (tiles--warc-inflate-member file beg end buffer)
    (with-current-buffer buffer
      (goto-char (point-max))
      (insert-buffer-substring data))
    (kill-buffer data)))

;;;; Records

(cl-defstruct (tiles-warc-record (:constructor tiles-warc-record--create)
                             (:copier nil))
  "A record of a WARC file.
MEMBER is the (BEG . END) byte range of the gzip member holding the
record, a list of such ranges when the record spans several members,
or nil for an uncompressed file.  OFFSET is where the record
starts in the member's inflated data, or in the file.  HEADER-LEN is
the size of the WARC head and LENGTH the size of the block after it.
For HTTP messages, HTTP-STATUS, HTTP-HEADERS and HTTP-HEADER-LEN
describe the message head at the start of the block."
  index member offset header-len length headers
  http-status http-headers http-header-len)

(cl-defstruct (tiles-warc-archive (:constructor tiles-warc-archive--create)
                              (:copier nil))
  "The records of a WARC file and indexes over them."
  file records by-uri by-id by-digest)

(defun tiles--warc-field (fields name)
  "Return the value of the header field NAME in the alist FIELDS."
  (cdr (assoc-string name fields t)))

(defun tiles--warc-parse-fields (lines)
  "Parse the header field LINES into an alist of (NAME . VALUE)."
  (let (fields)
    (dolist (line lines)
      (cond
       ((and fields (string-match-p "\\`[ \t]" line))
        (setcdr (car fields) (concat (cdar fields) " " (string-trim line))))
       ((string-match "\\`\\([^:]+\\):[ \t]*\\(.*?\\)[ \t\r]*\\'" line)
        (push (cons (match-string 1 line)
                    (decode-coding-string (match-string 2 line) 'utf-8))
              fields))))
    (nreverse fields)))

(defun tiles--warc-http-block-p (headers)
  "Return non-nil if a record with WARC HEADERS holds an HTTP response."
  (and (member (downcase (or (tiles--warc-field headers "WARC-Type") ""))
               '("response" "revisit"))
       (string-prefix-p "application/http"
                        (downcase (or (tiles--warc-field headers "Content-Type")
                                      "")))))

(defun tiles--warc-parse-head (pos limit)
  "Parse the head of the WARC record at POS, looking no further than LIMIT.
Return a plist with :headers, :header-len and :length, plus
:http-status, :http-headers and :http-header-len for HTTP responses.
Return nil if there is no complete record head before LIMIT."
  (goto-char pos)
  (let ((case-fold-search nil))
    (when (and (looking-at "WARC/[0-9.]+\r?\n")
               (re-search-forward "\n\r?\n" limit t))
      (let* ((fields-beg (min (save-excursion (goto-char pos)
                                              (line-beginning-position 2))
                              (match-beginning 0)))
             (headers (tiles--warc-parse-fields
                       (split-string (buffer-substring-no-properties
                                      fields-beg (match-beginning 0))
                                     "\r?\n" t)))
             (block (point))
             (length (max 0 (string-to-number
                             (or (tiles--warc-field headers "Content-Length") "0"))))
             (head (list :headers headers :header-len (- block pos)
                         :length length)))
        (when (and (tiles--warc-http-block-p headers)
                   (looking-at "HTTP/[0-9.]+[ \t]+\\([0-9][0-9][0-9]\\)"))
          (let ((status (string-to-number (match-string 1)))
                (status-end (line-beginning-position 2)))
            (setq head (plist-put head :http-status status))
            (when (re-search-forward "\n\r?\n" (min limit (+ block length)) t)
              (setq head (plist-put head :http-header-len (- (point) block)))
              (setq head (plist-put
                          head :http-headers
                          (tiles--warc-parse-fields
                           (split-string (buffer-substring-no-properties
                                          (min status-end (match-beginning 0))
                                          (match-beginning 0))
                                         "\r?\n" t)))))))
        head))))

(defun tiles--warc-make-record (head member offset)
  "Return a record described by HEAD, starting at OFFSET of MEMBER."
  (tiles-warc-record--create :member member
                         :offset offset
                         :header-len (plist-get head :header-len)
                         :length (plist-get head :length)
                         :headers (plist-get head :headers)
                         :http-status (plist-get head :http-status)
                         :http-headers (plist-get head :http-headers)
                         :http-header-len (plist-get head :http-header-len)))

(defun tiles--warc-read-head (reader offset)
  "Parse the head of the record at OFFSET in READER, or return nil."
  (let ((size (tiles--warc-reader-size reader))
        (length tiles--warc-head-size)
        head)
    (while (and (not head) length)
      (let ((pos (tiles--warc-reader-at reader offset length)))
        (with-current-buffer (tiles--warc-reader-buffer reader)
          (setq head (tiles--warc-parse-head pos (point-max)))))
      (unless head
        ;; Unusually large head: look further before giving up.
        (setq length (and (< (+ offset length) size)
                          (< length (* 16 tiles--warc-head-size))
                          (* 4 length)))))
    head))

(defun tiles--warc-skip-newlines (reader offset)
  "Return the offset of the first byte at or after OFFSET that is not a newline.
READER holds the data."
  (let ((size (tiles--warc-reader-size reader))
        done)
    (while (and (not done) (< offset size))
      (let ((pos (tiles--warc-reader-at reader offset 1)))
        (with-current-buffer (tiles--warc-reader-buffer reader)
          (goto-char pos)
          (skip-chars-forward "\r\n")
          (setq offset (+ offset (- (point) pos))
                done (< (point) (point-max))))))
    offset))

(defun tiles--warc-resync (reader from)
  "Return the offset of the first record head at or after FROM in READER."
  (let ((size (tiles--warc-reader-size reader))
        (case-fold-search nil)
        found)
    (while (and (not found) from (< from size))
      (let* ((pos (tiles--warc-reader-at reader from tiles--warc-head-size))
             (candidate (with-current-buffer (tiles--warc-reader-buffer reader)
                          (goto-char pos)
                          (and (re-search-forward "^WARC/1\\.[0-9]+\r?\n" nil t)
                               (+ (- from pos) (match-beginning 0))))))
        (cond
         ((not candidate)
          (let ((end (tiles--warc-reader-end reader)))
            (setq from (and (< end size) (max (1+ from) (- end 12))))))
         ((tiles--warc-read-head reader candidate)
          (setq found candidate))
         (t (setq from (1+ candidate))))))
    found))

(defun tiles--warc-scan-plain (reader member emit)
  "Call EMIT with each record of the uncompressed WARC data in READER.
MEMBER is the gzip member the data was inflated from, or nil."
  (let ((size (tiles--warc-reader-size reader))
        (offset 0)
        last)
    (while (< (setq offset (tiles--warc-skip-newlines reader offset)) size)
      (let ((head (tiles--warc-read-head reader offset)))
        (unless head
          ;; The previous record may be shorter than it claims, or be
          ;; followed by garbage: go on with the next record head.
          (let* ((block (and last (+ (tiles-warc-record-offset last)
                                     (tiles-warc-record-header-len last))))
                 (next (tiles--warc-resync reader (or block offset))))
            (unless next
              (error "No WARC record at offset %d" offset))
            (when (and block (< next offset))
              (setf (tiles-warc-record-length last) (- next block)))
            (setq offset next
                  head (tiles--warc-read-head reader next))))
        (setq last (tiles--warc-make-record head member offset))
        (funcall emit last)
        (setq offset (+ offset (plist-get head :header-len)
                        (plist-get head :length)))
        (unless member
          (tiles--warc-progress offset))))))

(defun tiles--warc-complete-end (reader offset)
  "Return the offset after the complete records from OFFSET in READER."
  (let ((size (tiles--warc-reader-size reader))
        done)
    (while (not done)
      (let* ((start (tiles--warc-skip-newlines reader offset))
             (head (and (< start size) (tiles--warc-read-head reader start)))
             (end (and head (+ start (plist-get head :header-len)
                               (plist-get head :length)))))
        (if (and end (<= end size))
            (setq offset end)
          (setq done t))))
    offset))

(defun tiles--warc-scan-gzip-segment (reader offset end next data emit)
  "Call EMIT with each record of the gzip members from OFFSET in READER.
The first member ends at END, where NEXT is the inflated start of the
following member.  DATA is nil or a buffer holding the inflated first
member.  Members are taken until their records are complete.  Return
\(END . NEXT) for the end of the last member taken."
  (let ((file (tiles--warc-reader-file reader))
        (size (tiles--warc-reader-size reader))
        (buffer (tiles--warc-unibyte-buffer " *tiles-warc-segment*"))
        (members (list (cons offset end)))
        (complete 0))
    (unwind-protect
        (progn
          (tiles--warc-append-member buffer file offset end data)
          (while (and (< end size)
                      (let ((inflated (tiles--warc-buffer-reader buffer)))
                        (setq complete (tiles--warc-complete-end inflated complete))
                        (< (tiles--warc-skip-newlines inflated complete)
                           (tiles--warc-reader-size inflated))))
            (pcase-let ((`(,member-end ,member-next ,_ ,member-data)
                         (tiles--warc-gzip-member-end reader end nil)))
              (tiles--warc-append-member buffer file end member-end member-data)
              (push (cons end member-end) members)
              (setq end member-end
                    next member-next)))
          (setq members (nreverse members))
          (tiles--warc-scan-plain (tiles--warc-buffer-reader buffer)
                              (if (cdr members) members (car members))
                              emit))
      (kill-buffer buffer))
    (cons end next)))

(defun tiles--warc-scan-gzip (reader emit)
  "Call EMIT with each record of the gzip-compressed WARC data in READER."
  (let ((size (tiles--warc-reader-size reader))
        (offset 0)
        (peek (car (tiles--warc-gunzip-peek reader 0))))
    (while (< offset size)
      (let* ((start (tiles--warc-warc-start peek))
             (head (and start
                        (with-temp-buffer
                          (set-buffer-multibyte nil)
                          (insert peek)
                          (tiles--warc-parse-head (1+ start) (point-max))))))
        (pcase-let ((`(,end ,next ,aligned ,data)
                     (tiles--warc-gzip-member-end
                      reader offset
                      (and head (+ start (plist-get head :header-len)
                                   (plist-get head :length) 4)))))
          (if (and head aligned)
              (funcall emit (tiles--warc-make-record head (cons offset end) start))
            (let ((segment (tiles--warc-scan-gzip-segment reader offset end next
                                                      data emit)))
              (setq end (car segment)
                    next (cdr segment))))
          (tiles--warc-progress end)
          (setq offset end
                peek next))))))

(defun tiles--warc-file-format (reader)
  "Return the format of the file read by READER: gzip, zstd, warc or nil."
  (let* ((pos (tiles--warc-reader-at reader 0 8))
         (magic (with-current-buffer (tiles--warc-reader-buffer reader)
                  (buffer-substring-no-properties pos (point-max)))))
    (cond
     ((string-prefix-p (unibyte-string #x1f #x8b) magic) 'gzip)
     ((string-prefix-p (unibyte-string #x28 #xb5 #x2f #xfd) magic) 'zstd)
     ((string-match-p "\\`[\r\n]*WARC/" magic) 'warc))))

(defun tiles-warc-read-archive (file)
  "Read the records of the WARC FILE and return a `tiles-warc-archive'."
  (unless (file-readable-p file)
    (user-error "Cannot read %s" file))
  (let* ((file (expand-file-name file))
         (reader (tiles--warc-file-reader file))
         (records nil)
         (count 0)
         (emit (lambda (record)
                 (setf (tiles-warc-record-index record) (cl-incf count))
                 (push record records)))
         (tiles--warc-progress (make-progress-reporter
                            (format "Reading %s..." (file-name-nondirectory file))
                            0 (max 1 (tiles--warc-reader-size reader))))
         problem)
    (unwind-protect
        (condition-case err
            (pcase (tiles--warc-file-format reader)
              ('gzip (tiles--warc-scan-gzip reader emit))
              ('warc (tiles--warc-scan-plain reader nil emit))
              ('zstd (user-error "Zstandard-compressed WARC files are not supported"))
              (_ (user-error "Not a WARC file: %s" file)))
          (error
           ;; Keep what was read from a truncated or damaged file.
           (if records
               (setq problem (error-message-string err))
             (signal (car err) (cdr err)))))
      (kill-buffer (tiles--warc-reader-buffer reader)))
    (progress-reporter-done tiles--warc-progress)
    (when problem
      (message "Stopped reading %s after %d records: %s"
               (file-name-nondirectory file) count problem))
    (tiles--warc-make-archive file (vconcat (nreverse records)))))

;;;; Archive indexes

(defun tiles-warc-record-header (record name)
  "Return the value of the WARC header field NAME of RECORD."
  (tiles--warc-field (tiles-warc-record-headers record) name))

(defun tiles-warc-record-type (record)
  "Return the WARC type of RECORD, such as \"response\"."
  (downcase (or (tiles-warc-record-header record "WARC-Type") "")))

(defun tiles-warc-record-uri (record)
  "Return the target URI of RECORD, or nil."
  (let ((uri (tiles-warc-record-header record "WARC-Target-URI")))
    (and uri (string-trim uri "[< \t]+" "[> \t]+"))))

(defun tiles-warc-record-content-type (record)
  "Return the content type of RECORD's payload, with its parameters."
  (or (if (tiles-warc-record-http-status record)
          (tiles--warc-field (tiles-warc-record-http-headers record) "Content-Type")
        (tiles-warc-record-header record "Content-Type"))
      ""))

(defun tiles-warc-record-mime (record)
  "Return the media type of RECORD's payload, such as \"text/html\"."
  (downcase (string-trim (car (split-string (tiles-warc-record-content-type record)
                                            ";")))))

(defun tiles--warc-payload-size (record)
  "Return the size of RECORD's payload as stored in the archive."
  (max 0 (- (tiles-warc-record-length record)
            (or (tiles-warc-record-http-header-len record) 0))))

(defun tiles--warc-normalize-uri (uri)
  "Return URI in the form used to index and look up records."
  (let ((uri (replace-regexp-in-string
              "#.*\\'" "" (string-trim uri "[< \t]+" "[> \t]+"))))
    (if (string-match "\\`\\([a-zA-Z][a-zA-Z0-9+.-]*\\)://\\([^/?#]*\\)\\(.*\\)\\'"
                      uri)
        (let ((scheme (downcase (match-string 1 uri)))
              (host (downcase (match-string 2 uri)))
              (rest (match-string 3 uri)))
          (setq host (pcase scheme
                       ("http" (string-remove-suffix ":80" host))
                       ("https" (string-remove-suffix ":443" host))
                       (_ host)))
          (concat scheme "://" host (if (string-empty-p rest) "/" rest)))
      uri)))

(defun tiles--warc-uri-variants (uri)
  "Return the forms of URI to look up, most specific first."
  (let* ((uri (tiles--warc-normalize-uri uri))
         (other (cond
                 ((string-match-p "\\`[^:/]+://[^/]*/\\'" uri) nil)
                 ((string-suffix-p "/" uri) (substring uri 0 -1))
                 ((not (string-search "?" uri)) (concat uri "/"))))
         (forms (delq nil (list uri other))))
    (append forms
            (delq nil (mapcar (lambda (form)
                                (cond
                                 ((string-prefix-p "http://" form)
                                  (concat "https://" (substring form 7)))
                                 ((string-prefix-p "https://" form)
                                  (concat "http://" (substring form 8)))))
                              forms)))))

(defun tiles--warc-make-archive (file records)
  "Return an archive of the vector RECORDS read from FILE."
  (let ((by-uri (make-hash-table :test #'equal))
        (by-id (make-hash-table :test #'equal))
        (by-digest (make-hash-table :test #'equal)))
    (seq-doseq (record records)
      (let ((type (tiles-warc-record-type record))
            (id (tiles-warc-record-header record "WARC-Record-ID"))
            (uri (tiles-warc-record-uri record))
            (digest (tiles-warc-record-header record "WARC-Payload-Digest")))
        (when id
          (puthash id record by-id))
        (when (and uri (member type '("response" "resource" "revisit" "conversion")))
          (push record (gethash (tiles--warc-normalize-uri uri) by-uri)))
        (when (and digest (member type '("response" "resource"))
                   (not (gethash digest by-digest)))
          (puthash digest record by-digest))))
    (maphash (lambda (key value) (puthash key (nreverse value) by-uri)) by-uri)
    (tiles-warc-archive--create :file file :records records :by-uri by-uri
                            :by-id by-id :by-digest by-digest)))

(defun tiles--warc-lookup (archive url)
  "Return the record of ARCHIVE that best represents URL, or nil."
  (when-let* ((records (seq-some (lambda (form)
                                   (gethash form (tiles-warc-archive-by-uri archive)))
                                 (tiles--warc-uri-variants url))))
    (or (seq-find (lambda (record)
                    (let ((status (tiles-warc-record-http-status record)))
                      (and status (<= 200 status 299))))
                  records)
        (seq-find (lambda (record)
                    (equal (tiles-warc-record-type record) "resource"))
                  records)
        (car records))))

(defun tiles--warc-revisit-target (archive record)
  "Return the record of ARCHIVE holding the payload of the revisit RECORD."
  (or (when-let* ((id (tiles-warc-record-header record "WARC-Refers-To")))
        (gethash id (tiles-warc-archive-by-id archive)))
      (when-let* ((digest (tiles-warc-record-header record "WARC-Payload-Digest")))
        (gethash digest (tiles-warc-archive-by-digest archive)))
      (when-let* ((uri (or (tiles-warc-record-header record "WARC-Refers-To-Target-URI")
                           (tiles-warc-record-uri record))))
        (seq-find (lambda (other)
                    (member (tiles-warc-record-type other) '("response" "resource")))
                  (gethash (tiles--warc-normalize-uri uri)
                           (tiles-warc-archive-by-uri archive))))))

(defun tiles--warc-redirect-location (record)
  "Return the Location of RECORD if it is an HTTP redirect."
  (let ((status (tiles-warc-record-http-status record)))
    (and status (<= 300 status 399)
         (tiles--warc-field (tiles-warc-record-http-headers record) "Location"))))

(defun tiles--warc-resolve (archive record &optional keep-redirects)
  "Return the record of ARCHIVE whose payload should be shown for RECORD.
Revisit records are replaced by the record they refer to, and
redirects by their archived target unless KEEP-REDIRECTS is non-nil."
  (let (seen next)
    (while (and (not (memq record seen))
                (setq next
                      (if (equal (tiles-warc-record-type record) "revisit")
                          (tiles--warc-revisit-target archive record)
                        (when-let* (((not keep-redirects))
                                    (location (tiles--warc-redirect-location record)))
                          (tiles--warc-lookup archive
                                          (tiles--warc-expand-url
                                           location
                                           (tiles-warc-record-uri record)))))))
      (push record seen)
      (setq record next))
    record))

;;;; Payloads

(defvar tiles--warc-member-cache nil
  "The last inflated gzip member, as (KEY . BUFFER).")

(defun tiles--warc-member-data (file member)
  "Return a buffer holding the inflated gzip MEMBER of FILE.
MEMBER is (BEG . END), or a list of them to inflate one after the other."
  (let ((key (list file member
                   (file-attribute-modification-time (file-attributes file))))
        (buffer (cdr tiles--warc-member-cache)))
    (unless (and (buffer-live-p buffer)
                 (equal key (car tiles--warc-member-cache)))
      (if (buffer-live-p buffer)
          (with-current-buffer buffer (erase-buffer))
        (setq buffer (tiles--warc-unibyte-buffer " *tiles-warc-member*")))
      (dolist (range (if (consp (car member)) member (list member)))
        (tiles--warc-inflate-member file (car range) (cdr range) buffer))
      (setq tiles--warc-member-cache (cons key buffer)))
    buffer))

(defun tiles--warc-record-block (archive record)
  "Return the block of RECORD in ARCHIVE as a unibyte string."
  (let* ((file (tiles-warc-archive-file archive))
         (start (+ (tiles-warc-record-offset record)
                   (tiles-warc-record-header-len record)))
         (end (+ start (tiles-warc-record-length record)))
         (member (tiles-warc-record-member record)))
    (if member
        (with-current-buffer (tiles--warc-member-data file member)
          (buffer-substring-no-properties (min (1+ start) (point-max))
                                          (min (1+ end) (point-max))))
      (let ((size (file-attribute-size (file-attributes file))))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally file nil (min start size)
                                          (min end size))
          (buffer-string))))))

(defun tiles--warc-split-http (block)
  "Split the HTTP message BLOCK into a list (START-LINE HEADERS BODY)."
  (if (string-match "\n\r?\n" block)
      (let* ((body (substring block (match-end 0)))
             (lines (split-string (substring block 0 (match-beginning 0))
                                  "\r?\n")))
        (list (car lines) (tiles--warc-parse-fields (cdr lines)) body))
    (list block nil "")))

(defun tiles--warc-dechunk (body)
  "Remove the chunked transfer coding from BODY.
Return BODY unchanged if it is not chunked."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert body)
    (goto-char (point-min))
    (let ((case-fold-search t)
          (ok t)
          done)
      (while (and ok (not done))
        (cond
         ((looking-at "\\([0-9a-f]+\\)[^\r\n]*\r?\n")
          (let ((size (string-to-number (match-string 1) 16)))
            (delete-region (match-beginning 0) (match-end 0))
            (cond
             ((zerop size)
              (delete-region (point) (point-max))
              (setq done t))
             ((> (+ (point) size) (point-max))
              (setq done t))
             (t
              (forward-char size)
              (if (looking-at "\r?\n")
                  (delete-region (match-beginning 0) (match-end 0))
                (setq ok nil))))))
         ((eobp) (setq done t))
         (t (setq ok nil))))
      (if ok (buffer-string) body))))

(defun tiles--warc-inflate (data)
  "Inflate gzip, zlib or raw deflate DATA; return nil if it is none of them."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert data)
    (ignore-errors (zlib-decompress-region (point-min) (point-max) t))
    (when (zerop (buffer-size))
      ;; Some servers send raw deflate data: give it a zlib header and
      ;; accept the output despite the missing checksum.
      (insert (unibyte-string #x78 #x9c) data)
      (unless (ignore-errors (zlib-decompress-region (point-min) (point-max) t))
        (erase-buffer)))
    (and (> (buffer-size) 0) (buffer-string))))

(defun tiles--warc-http-payload (headers body)
  "Return BODY, the body of an HTTP message with HEADERS, as sent.
That is without its transfer and content codings, as a unibyte string."
  (let ((transfer (downcase (or (tiles--warc-field headers "Transfer-Encoding") "")))
        (content (downcase (string-trim
                            (or (tiles--warc-field headers "Content-Encoding") "")))))
    (when (string-search "chunked" transfer)
      (setq body (tiles--warc-dechunk body)))
    (cond
     ((or (string-empty-p body)
          (member content '("" "identity" "none")))
      body)
     ((member content '("gzip" "x-gzip" "deflate"))
      ;; Some crawlers store the payload already decoded.
      (or (tiles--warc-inflate body) body))
     (t (user-error "Unsupported content encoding: %s" content)))))

(defun tiles--warc-record-payload (archive record)
  "Return the payload of RECORD in ARCHIVE as a unibyte string.
Transfer and content codings of HTTP responses are removed."
  (let ((block (tiles--warc-record-block archive record)))
    (if (not (tiles-warc-record-http-status record))
        block
      (pcase-let ((`(,_ ,headers ,body) (tiles--warc-split-http block)))
        (tiles--warc-http-payload headers body)))))

(defconst tiles--warc-charset-aliases
  '(("iso-8859-1" . windows-1252) ("latin1" . windows-1252)
    ("us-ascii" . windows-1252) ("ascii" . windows-1252)
    ("utf8" . utf-8) ("x-sjis" . shift_jis) ("shift-jis" . shift_jis)
    ("gb2312" . gbk) ("x-gbk" . gbk) ("ks_c_5601-1987" . euc-kr))
  "Charset names that differ from the Emacs coding system to use.")

(defun tiles--warc-coding-system (charset)
  "Return the coding system for the MIME CHARSET name, or nil."
  (let* ((name (downcase (string-trim charset "[\"' \t]+" "[\"' \t]+")))
         (coding (or (cdr (assoc name tiles--warc-charset-aliases)) (intern name))))
    (and (coding-system-p coding) coding)))

(defun tiles--warc-charset (content-type bytes)
  "Return the coding system of the text BYTES with CONTENT-TYPE."
  (let ((case-fold-search t)
        (head (substring bytes 0 (min 4096 (length bytes)))))
    (or (and (string-match "charset=\\([^;]+\\)" content-type)
             (tiles--warc-coding-system (match-string 1 content-type)))
        (and (string-match "<meta[^>]*charset=[\"']?\\([-_.:a-z0-9]+\\)" head)
             (tiles--warc-coding-system (match-string 1 head)))
        'prefer-utf-8)))

(defun tiles--warc-payload-text (archive record)
  "Return the payload of RECORD in ARCHIVE decoded as text."
  (let ((bytes (tiles--warc-record-payload archive record)))
    (decode-coding-string
     bytes (tiles--warc-charset (tiles-warc-record-content-type record) bytes))))

;;;; HTML

(defconst tiles--warc-dropped-tags
  '(script noscript style template link meta base
    img image picture source track video audio canvas svg math map area
    iframe object embed applet param
    input button select option optgroup textarea datalist output
    progress meter comment)
  "HTML elements removed from pages before they are shown.")

(defconst tiles--warc-kept-attributes
  '(href id name title start value colspan rowspan dir lang)
  "HTML attributes kept on elements of pages that are shown.")

(defun tiles--warc-expand-url (url base)
  "Return URL made absolute with respect to BASE."
  (let ((url (string-trim url)))
    (if (or (not base) (string-empty-p base)
            (string-match-p "\\`[a-zA-Z][a-zA-Z0-9+.-]*:" url))
        url
      (condition-case nil
          (url-expand-file-name url base)
        (error url)))))

(defun tiles--warc-link-url-p (url &optional absolute)
  "Return non-nil if URL may be followed from a page that is shown.
That is an http, https or mailto URL or, unless ABSOLUTE is non-nil,
a relative one.  Pages come from anywhere: other schemes, such as
javascript:, or elisp:, shell: and file+sys: for Org, could run code
or open local files."
  (let ((case-fold-search t)
        (url (string-trim url)))
    (if (string-match-p "\\`[a-z][a-z0-9+.-]*:" url)
        (string-match-p "\\`\\(?:https?\\|mailto\\):" url)
      (not absolute))))

(defun tiles--warc-hidden-p (node)
  "Return non-nil if the HTML element NODE is not meant to be shown."
  (let ((attributes (dom-attributes node))
        (case-fold-search t))
    (or (assq 'hidden attributes)
        (equal (cdr (assq 'aria-hidden attributes)) "true")
        (when-let* ((style (cdr (assq 'style attributes))))
          (string-match-p "display[ \t]*:[ \t]*none\\|visibility[ \t]*:[ \t]*hidden"
                          style)))))

(defun tiles--warc-dom-text (node)
  "Return all the text in the DOM NODE."
  (if (fboundp 'dom-inner-text)
      (dom-inner-text node)
    (with-no-warnings (dom-texts node ""))))

(defun tiles--warc-has-text-p (nodes)
  "Return non-nil if the DOM NODES contain visible text."
  (seq-some (lambda (node)
              (if (stringp node)
                  (string-match-p "[^ \t\n\r]" node)
                (tiles--warc-has-text-p (dom-children node))))
            nodes))

(defun tiles--warc-image-alt (node)
  "Return the first non-empty alternative text of an image in NODE."
  (seq-some (lambda (image)
              (let ((alt (dom-attr image 'alt)))
                (and alt (string-match-p "[^ \t\n\r]" alt) (string-trim alt))))
            (dom-by-tag node 'img)))

(defun tiles--warc-sanitize (node)
  "Return a copy of the DOM NODE fit to be shown, or nil to drop it.
Scripts, styles, media, embedded frames and form controls are removed,
and so are all attributes but `tiles--warc-kept-attributes'."
  (cond
   ((stringp node) node)
   ((or (not (consp node))
        (memq (dom-tag node) tiles--warc-dropped-tags)
        (tiles--warc-hidden-p node))
    nil)
   ((eq (dom-tag node) 'head)
    (when-let* ((title (car (dom-by-tag node 'title))))
      `(head nil (title nil ,(tiles--warc-dom-text title)))))
   ((eq (dom-tag node) 'frame)
    ;; Framesets would be empty without their frames: link to them.
    (when-let* ((src (dom-attr node 'src))
                ((tiles--warc-link-url-p src)))
      `(p nil (a ((href . ,src)) ,(format "Frame: %s" (or (dom-attr node 'name) src))))))
   (t
    (let ((children (delq nil (mapcar #'tiles--warc-sanitize (dom-children node))))
          (attributes (seq-filter
                       (lambda (attribute)
                         (and (memq (car attribute) tiles--warc-kept-attributes)
                              (or (not (eq (car attribute) 'href))
                                  (tiles--warc-link-url-p (cdr attribute)))))
                       (dom-attributes node))))
      ;; Keep links whose only content was an image.
      (when (and (eq (dom-tag node) 'a) (not (tiles--warc-has-text-p children)))
        (when-let* ((alt (tiles--warc-image-alt node)))
          (setq children (list alt))))
      `(,(if (eq (dom-tag node) 'frameset) 'div (dom-tag node))
        ,attributes ,@children)))))

(defun tiles--warc-meta-refresh (dom)
  "Return the URL that a meta refresh element of DOM redirects to."
  (let ((case-fold-search t))
    (seq-some (lambda (meta)
                (when (string-equal-ignore-case (or (dom-attr meta 'http-equiv) "")
                                                "refresh")
                  (let ((content (or (dom-attr meta 'content) "")))
                    (when (string-match "url[ \t]*=[ \t]*[\"']?\\([^\"']+\\)" content)
                      (string-trim (match-string 1 content))))))
              (dom-by-tag dom 'meta))))

(defun tiles--warc-in-tag-p (pos)
  "Return non-nil if POS is between the attributes of an HTML tag."
  (save-excursion
    (goto-char pos)
    (when (and (search-backward "<" nil t) (looking-at "<[a-zA-Z]"))
      (let (quote outside)
        (while (and (< (point) pos) (not outside))
          (let ((char (char-after)))
            (cond
             (quote (when (eq char quote) (setq quote nil)))
             ((memq char '(?\" ?')) (setq quote char))
             ((eq char ?>) (setq outside t))))
          (forward-char 1))
        (not (or quote outside))))))

(defun tiles--warc-mark-hidden (html)
  "Return HTML with a value given to its bare `hidden' attributes.
The HTML parser drops attributes it does not know that have no value."
  (let ((case-fold-search t)
        (regexp "[ \t\n\r]\\(hidden\\)[ \t\n\r/>]"))
    (if (not (string-match-p regexp html))
        html
      (with-temp-buffer
        (insert html)
        (goto-char (point-min))
        (while (re-search-forward regexp nil t)
          (let ((end (match-end 1)))
            (when (tiles--warc-in-tag-p (match-beginning 1))
              (goto-char end)
              (insert "=\"\""))))
        (buffer-string)))))

(defun tiles--warc-parse-html (text)
  "Parse the HTML TEXT into a DOM."
  (with-temp-buffer
    (insert (tiles--warc-mark-hidden text))
    (libxml-parse-html-region (point-min) (point-max))))

;;;; Main content of a page

;; Finding the article of a page, as reading views in browsers do: the
;; element holding most of its paragraphs is the content, widened to
;; the article or main element around it; within it, what is around
;; the text of an article is left out.  This works on the page as
;; parsed, before `tiles--warc-sanitize' removes the classes, ids and roles
;; it relies on.

;; Word boundaries are spelled out: \\b and \\_< depend on the syntax
;; table of the current buffer.
(defconst tiles--warc-unlikely-regexp
  (concat "-ad-\\|\\(?:^\\|[^a-z]\\)ads?\\(?:[^a-z]\\|$\\)\\|advert\\|agegate"
          "\\|banner\\|breadcrumb\\|combx\\|comment\\|community\\|consent\\|cookie"
          "\\|disqus\\|footer\\|gdpr\\|header\\|legends\\|masthead\\|menu"
          "\\|modal\\|\\(?:^\\|[^a-z]\\)nav\\|newsletter\\|outbrain\\|pager"
          "\\|pagination\\|popup\\|promo\\|related\\|remark\\|replies\\|rss\\|share"
          "\\|sharing\\|shoutbox\\|sidebar\\|skip\\|skyscraper\\|social\\|sponsor"
          "\\|subscribe\\|supplemental\\|taboola\\|toolbar\\|widget")
  "Regexp matching the classes and ids of what is around the content of a page.")

(defconst tiles--warc-maybe-regexp
  (concat "article\\|\\(?:^\\|[^a-z]\\)body\\(?:[^a-z]\\|$\\)\\|column\\|content"
          "\\|\\(?:^\\|[^a-z]\\)main\\(?:[^a-z]\\|$\\)\\|story\\|entry"
          "\\|\\(?:^\\|[^a-z]\\)post")
  "Regexp matching classes and ids that may be the content of a page.
An element whose classes or ids match it is kept even when they also
match `tiles--warc-unlikely-regexp'.")

(defconst tiles--warc-boilerplate-roles
  '("navigation" "banner" "contentinfo" "complementary" "search" "menu"
    "menubar" "dialog" "alertdialog" "alert" "tooltip")
  "ARIA roles of what is around the content of a page.")

(defun tiles--warc-long-paragraphs (node)
  "Return how many paragraphs in NODE are long ones."
  (seq-count (lambda (paragraph) (>= (tiles--warc-text-length paragraph) 150))
             (dom-by-tag node 'p)))

(defun tiles--warc-holds-article-p (node &optional paragraphs)
  "Return non-nil if NODE holds the article of the page.
It does when it contains the main element, or an article element with
a few long paragraphs: not one that is a comment or a link to another
page.  With PARAGRAPHS non-nil, it also does when it has a few long
paragraphs anywhere, as when broken markup puts a page in its header."
  (or (dom-search node (lambda (child)
                         (or (eq (dom-tag child) 'main)
                             (equal (dom-attr child 'role) "main")
                             (and (eq (dom-tag child) 'article)
                                  (>= (tiles--warc-long-paragraphs child) 3)))))
      (and paragraphs (>= (tiles--warc-long-paragraphs node) 3))))

(defun tiles--warc-boilerplate-p (node)
  "Return non-nil if the element NODE is around the content of a page.
That is navigation, a header without the title, a footer, a sidebar,
sharing buttons, related pages, comments and the like."
  (let ((tag (dom-tag node))
        (names (downcase (concat (or (dom-attr node 'class) "") " "
                                 (or (dom-attr node 'id) ""))))
        (case-fold-search t))
    ;; Markup says little for sure: what holds the article stays.
    (or (and (or (memq tag '(nav aside footer menu dialog)) ; not form: some
                 (and (eq tag 'header) (not (dom-by-tag node 'h1))) ; pages are one
                 (member (downcase (or (dom-attr node 'role) ""))
                         tiles--warc-boilerplate-roles))
             (not (tiles--warc-holds-article-p node t)))
        (and (not (memq tag '(html body article main a)))
             (string-match-p tiles--warc-unlikely-regexp names)
             (not (string-match-p tiles--warc-maybe-regexp names))
             (not (tiles--warc-holds-article-p node))))))

(defun tiles--warc-text-length (node)
  "Return the length of the text in NODE, without surrounding whitespace."
  (length (string-trim (tiles--warc-dom-text node))))

(defun tiles--warc-link-density (node)
  "Return the share of the text of NODE that is in links, from 0 to 1."
  (let ((length (tiles--warc-text-length node)))
    (if (zerop length)
        0
      (/ (float (apply #'+ (mapcar #'tiles--warc-text-length (dom-by-tag node 'a))))
         length))))

(defun tiles--warc-link-list-p (node)
  "Return non-nil if NODE is a block of little more than links.
Menus and lists of related pages are such blocks.  Tables are not
looked at: tables of data often have a link on each row."
  (and (memq (dom-tag node) '(ul ol div section))
       (> (tiles--warc-link-density node) 0.5)
       (not (tiles--warc-holds-article-p node))))

(defun tiles--warc-readable-clean (node)
  "Return a copy of NODE without what is around the content of a page."
  (cond
   ((stringp node) node)
   ;; What is never shown goes first, so that the text of styles and
   ;; scripts does not count as text of the page.
   ((or (memq (dom-tag node) tiles--warc-dropped-tags) (tiles--warc-hidden-p node)) nil)
   ((or (tiles--warc-boilerplate-p node) (tiles--warc-link-list-p node)) nil)
   (t `(,(dom-tag node) ,(dom-attributes node)
        ,@(delq nil (mapcar #'tiles--warc-readable-clean (dom-children node)))))))

(defconst tiles--warc-block-tags
  '(address article aside blockquote details dialog dd div dl dt fieldset
    figcaption figure footer form h1 h2 h3 h4 h5 h6 header hr li main nav ol
    p pre section table ul)
  "HTML elements that start a block of their own.")

(defun tiles--warc-div-paragraph-p (node)
  "Return non-nil if NODE is a div used as a paragraph: text without blocks."
  (and (eq (dom-tag node) 'div)
       (not (seq-some (lambda (child) (memq (dom-tag child) tiles--warc-block-tags))
                      (dom-non-text-children node)))))

(defun tiles--warc-dom-parents (dom)
  "Return a hash table mapping each element of DOM to its parent."
  (let ((parents (make-hash-table :test #'eq)))
    (cl-labels ((walk (node)
                  (dolist (child (dom-non-text-children node))
                    (puthash child node parents)
                    (walk child))))
      (walk dom))
    parents))

(defun tiles--warc-main-element (body)
  "Return the element of BODY that holds the main content, or nil.
Each paragraph scores for its parent, and half as much for its
grandparent; the best element, its links discounted, wins.  It is
widened to the article or main element around it, if any."
  (let ((parents (tiles--warc-dom-parents body))
        (scores (make-hash-table :test #'eq))
        best best-score)
    (dolist (paragraph (append (dom-by-tag body 'p) (dom-by-tag body 'pre)
                               ;; Pages also write paragraphs as divs.
                               (dom-search body #'tiles--warc-div-paragraph-p)))
      (let* ((text (string-trim (tiles--warc-dom-text paragraph)))
             (score (+ 1 (cl-count ?, text) (min 3 (/ (length text) 100)))))
        (when (>= (length text) 25)
          (when-let* ((parent (gethash paragraph parents)))
            (puthash parent (+ score (gethash parent scores 0)) scores)
            (when-let* ((grandparent (gethash parent parents)))
              (puthash grandparent (+ (/ score 2.0) (gethash grandparent scores 0))
                       scores))))))
    (maphash (lambda (node score)
               (let ((score (* score (- 1 (tiles--warc-link-density node)))))
                 (when (or (not best) (> score best-score))
                   (setq best node best-score score))))
             scores)
    ;; Less than a few paragraphs: there is no article to find.
    (when (and best (>= best-score 5))
      (let ((node best))
        (while (and node
                    (not (memq (dom-tag node) '(article main body html)))
                    (not (equal (dom-attr node 'role) "main")))
          (setq node (gethash node parents)))
        (if (and node (not (memq (dom-tag node) '(body html))))
            node
          (tiles--warc-with-content-siblings best (gethash best parents) scores
                                         (max 10 (* 0.2 best-score))))))))

(defun tiles--warc-with-content-siblings (best parent scores threshold)
  "Return BEST with the siblings that are content too, in their order.
An article is often split into several elements under PARENT: those
scoring at least THRESHOLD in SCORES are content, and so are the
paragraphs, headings, lists and quotes around them with few links."
  (let ((kept (seq-filter
               (lambda (sibling)
                 (and (consp sibling)
                      (or (eq sibling best)
                          (>= (* (gethash sibling scores 0)
                                 (- 1 (tiles--warc-link-density sibling)))
                              threshold)
                          (and (memq (dom-tag sibling)
                                     '(p h1 h2 h3 h4 h5 h6 ul ol dl blockquote pre figure table))
                               (tiles--warc-has-text-p (list sibling))
                               (< (tiles--warc-link-density sibling) 0.25)))))
               (and parent (dom-children parent)))))
    (if (cdr kept) `(div nil ,@kept) best)))

(defun tiles--warc-dom-title-text (node)
  "Return the text of NODE on one line, or nil if it has none."
  (let ((text (string-trim (replace-regexp-in-string
                            "[ \t\n\r]+" " " (tiles--warc-dom-text node)))))
    (and (not (string-empty-p text)) text)))

(defun tiles--warc-readable-dom (dom)
  "Return the title and main content of the page DOM, as (TITLE . DOM).
The DOM returned holds only the main content, without the title when
it opened it.  When no article is found, as on pages behind a paywall,
it is the whole page without what is around content: menus, headers,
footers, sidebars, dialogs.  Return nil if nothing is left."
  ;; What is around the content goes first, so that a long comment
  ;; section, say, can't be taken for the article.
  (when-let* ((body (tiles--warc-readable-clean (or (car (dom-by-tag dom 'body)) dom)))
              ((tiles--warc-has-text-p (list body)))
              (content (or (tiles--warc-main-element body) body)))
    (let* ((heading (car (dom-by-tag content 'h1)))
           (title (or (and heading (tiles--warc-dom-title-text heading))
                      (seq-some (lambda (meta)
                                  (and (equal (dom-attr meta 'property) "og:title")
                                       (dom-attr meta 'content)))
                                (dom-by-tag dom 'meta)))))
      ;; The title is shown as such: not again as the first heading.
      (when (and heading (equal title (tiles--warc-dom-title-text heading)))
        (dom-remove-node content heading))
      (cons title `(html nil (body nil ,content))))))

(defun tiles--warc-html-p (archive record)
  "Return non-nil if the payload of RECORD in ARCHIVE is an HTML page."
  (let ((mime (tiles-warc-record-mime record)))
    (or (member mime '("text/html" "application/xhtml+xml"))
        (tiles--warc-redirect-location record)
        (and (member mime '("" "application/octet-stream"))
             (let ((case-fold-search t)
                   (payload (tiles--warc-record-payload archive record)))
               (string-match-p "\\`\\(?:\357\273\277\\)?[ \t\r\n]*<\\(?:!doctype html\\|html\\|head\\|body\\)"
                               (substring payload 0 (min 512 (length payload)))))))))

(defun tiles--warc-page (archive record &optional readable)
  "Return the HTML page stored in RECORD of ARCHIVE, ready to be shown.
The result is a plist with :record, :uri, :date, :title, :base and
:dom, the sanitized DOM of the page.  With READABLE non-nil, the DOM
is only the main content of the page when it has one (see
`tiles--warc-readable-dom'), and :readable is then non-nil."
  (let* ((max-lisp-eval-depth (max max-lisp-eval-depth 4000))
         (payload (tiles--warc-record-payload archive record))
         (dom (if (string-blank-p payload)
                  (list 'html nil (list 'body nil))
                (tiles--warc-parse-html
                 (decode-coding-string
                  payload (tiles--warc-charset (tiles-warc-record-content-type record)
                                           payload)))))
         (uri (or (tiles-warc-record-uri record) ""))
         (base-href (dom-attr (car (dom-by-tag dom 'base)) 'href))
         (base (if base-href (tiles--warc-expand-url base-href uri) uri))
         (title (when-let* ((node (car (dom-by-tag dom 'title))))
                  (string-trim (replace-regexp-in-string
                                "[ \t\n\r]+" " " (tiles--warc-dom-text node)))))
         (redirect (or (tiles--warc-redirect-location record)
                       (tiles--warc-meta-refresh dom)))
         (main (and readable (not redirect) (tiles--warc-readable-dom dom)))
         (title (or (car main) title))
         (clean (or (tiles--warc-sanitize (if main (cdr main) dom)) (list 'html nil))))
    (when redirect
      (let ((target (tiles--warc-expand-url redirect base)))
        (dom-add-child-before (or (car (dom-by-tag clean 'body)) clean)
                              `(p nil "Redirects to " (a ((href . ,target)) ,target)))))
    (list :record record
          :uri uri
          :date (tiles-warc-record-header record "WARC-Date")
          :title (if (or (not title) (string-empty-p title)) uri title)
          :base base
          :readable (and main t)
          :dom clean)))

;;;; HTML to Org

(defconst tiles--warc-zwsp "\u200b"
  "Zero-width space, used where Org markup must be separated from text.")

(defvar tiles--warc-org-base nil
  "URL that relative links of the page being converted are relative to.")

(defvar tiles--warc-org-inline nil
  "Non-nil when converting inside a link, heading or table cell.
Block structure is then flattened into running text.")

(defvar tiles--warc-org-in-block nil
  "Non-nil inside list items, quotes and tables, where headings cannot go.")

(defvar tiles--warc-org-in-quote nil
  "Non-nil inside a quote block.")

(defvar tiles--warc-org-in-link nil
  "Non-nil inside a link.")

(defvar tiles--warc-org-markers nil
  "Emphasis markers of the enclosing emphasized text.")

(defun tiles--warc-org-after-space-p ()
  "Return non-nil if the Org text so far ends with a space or nothing."
  (goto-char (point-max))
  (or (bobp) (memq (char-before) '(?\s ?\t ?\n #x200b))))

(defun tiles--warc-org-text (string)
  "Insert the text of a DOM text node STRING."
  (let ((text (replace-regexp-in-string "[ \t\n\r\f\u00a0]+" " " string)))
    (when (and (string-prefix-p " " text) (tiles--warc-org-after-space-p))
      (setq text (substring text 1)))
    (unless (string-empty-p text)
      (goto-char (point-max))
      (when (or (and (bolp) (string-match-p "\\`[*#|:]" text))
                (and (> (point) (point-min))
                     (get-text-property (1- (point)) 'tiles-warc-closing)
                     (string-match-p "\\`[[:alnum:]]" text)))
        ;; Keep Org from reading the text as markup, or from missing
        ;; the end of the emphasis just before it.
        (insert tiles--warc-zwsp))
      (insert text))))

(defun tiles--warc-org-newlines (n)
  "End the Org text with at least N newlines, unless it is empty."
  (goto-char (point-max))
  (if tiles--warc-org-inline
      (unless (tiles--warc-org-after-space-p)
        (insert " "))
    (let ((end (point)))
      (skip-chars-backward " \t\n")
      (if (bobp)
          (delete-region (point) end)
        (let ((have (cl-count ?\n (buffer-substring-no-properties (point) end))))
          (delete-region (point) end)
          (insert (make-string (max n have) ?\n)))))))

(defun tiles--warc-org-children (node)
  "Insert the Org text of the children of NODE."
  (dolist (child (dom-children node))
    (tiles--warc-org-node child)))

(defun tiles--warc-org-block (node n)
  "Insert NODE as a block separated from its surroundings by N newlines."
  (tiles--warc-org-newlines n)
  (tiles--warc-org-children node)
  (tiles--warc-org-newlines n))

(defun tiles--warc-org-flat (text)
  "Return TEXT on a single line."
  (string-trim (replace-regexp-in-string "[ \t\n]+" " " text)))

(defun tiles--warc-org-render (nodes &optional inline)
  "Return the Org text of the DOM NODES, converted on their own.
If INLINE is non-nil, flatten block structure."
  (let ((tiles--warc-org-in-block t)
        (tiles--warc-org-inline (or inline tiles--warc-org-inline))
        (tiles--warc-org-markers nil))
    (with-temp-buffer
      (dolist (node nodes)
        (tiles--warc-org-node node))
      (tiles--warc-org-tidy)
      (buffer-string))))

(defun tiles--warc-org-tidy ()
  "Remove trailing spaces and extra blank lines from the Org text."
  (goto-char (point-min))
  (while (re-search-forward "[ \t]+$" nil t)
    (replace-match ""))
  (goto-char (point-min))
  (while (re-search-forward "\n\n\n+" nil t)
    (replace-match "\n\n"))
  (goto-char (point-min))
  (skip-chars-forward "\n")
  (delete-region (point-min) (point))
  (goto-char (point-max))
  (skip-chars-backward " \t\n")
  (delete-region (point) (point-max)))

(defun tiles--warc-org-indent (text width)
  "Return TEXT with all lines but the first indented by WIDTH spaces."
  (replace-regexp-in-string "\n\\([^\n]\\)"
                            (concat "\n" (make-string width ?\s) "\\1")
                            text t))

(defun tiles--warc-org-wrap (start marker)
  "Put the emphasis MARKER around the text inserted since START.
Do nothing if the text is empty or spans lines."
  (let ((beg (save-excursion (goto-char start)
                             (skip-chars-forward " \t\n")
                             (point)))
        (end (save-excursion (goto-char (point-max))
                             (skip-chars-backward " \t\n")
                             (point))))
    (when (and (< beg end)
               (not (string-search "\n" (buffer-substring-no-properties beg end))))
      (goto-char end)
      (insert (propertize marker 'tiles-warc-closing t))
      (goto-char beg)
      (unless (or (= beg (point-min))
                  (memq (char-before) '(?\s ?\t ?\n ?- ?\( ?\" ?' ?{ #x200b)))
        (insert tiles--warc-zwsp))
      (insert marker))
    (goto-char (point-max))))

(defun tiles--warc-org-emphasis (node marker)
  "Insert the children of NODE emphasized with MARKER."
  (if (member marker tiles--warc-org-markers)
      (tiles--warc-org-children node)
    (goto-char (point-max))
    (let ((start (copy-marker (point)))
          (tiles--warc-org-markers (cons marker tiles--warc-org-markers)))
      (tiles--warc-org-children node)
      (tiles--warc-org-wrap start marker)
      (set-marker start nil))))

(defun tiles--warc-org-verbatim (node)
  "Insert the children of NODE as verbatim text."
  (goto-char (point-max))
  (let ((start (copy-marker (point))))
    (tiles--warc-org-children node)
    (let* ((text (buffer-substring-no-properties start (point-max)))
           (marker (cond ((string-search "[[" text) nil)
                         ((not (string-search "~" text)) "~")
                         ((not (string-search "=" text)) "="))))
      (when marker
        (tiles--warc-org-wrap start marker)))
    (set-marker start nil)))

(defun tiles--warc-org-link (node)
  "Insert the link NODE."
  (let* ((href (string-trim (or (dom-attr node 'href) "")))
         (url (unless (or tiles--warc-org-in-link
                          (string-empty-p href)
                          (string-prefix-p "#" href))
                (tiles--warc-expand-url href tiles--warc-org-base))))
    ;; Checked again once made absolute: the page's base or redirect
    ;; could give it another scheme, and Org would take a path that is
    ;; still relative for a local file.
    (if (not (and url (tiles--warc-link-url-p url t)))
        (tiles--warc-org-children node)
      (goto-char (point-max))
      (let ((start (copy-marker (point))))
        (let ((tiles--warc-org-in-link t)
              (tiles--warc-org-inline t))
          (tiles--warc-org-children node))
        (let* ((raw (buffer-substring-no-properties start (point-max)))
               (description (tiles--warc-org-flat raw)))
          (delete-region start (point-max))
          (unless (string-empty-p description)
            (when (and (string-match-p "\\`[ \t\n]" raw)
                       (not (tiles--warc-org-after-space-p)))
              (insert " "))
            (insert (org-link-make-string url description))
            (when (string-match-p "[ \t\n]\\'" raw)
              (insert " "))))
        (set-marker start nil)))))

(defun tiles--warc-org-break ()
  "Insert a line break."
  (goto-char (point-max))
  (if tiles--warc-org-inline
      (unless (tiles--warc-org-after-space-p)
        (insert " "))
    (delete-region (progn (skip-chars-backward " \t") (point)) (point-max))
    (insert "\n")))

(defun tiles--warc-org-rule ()
  "Insert a horizontal rule."
  (unless tiles--warc-org-inline
    (tiles--warc-org-newlines 2)
    (insert "-----")
    (tiles--warc-org-newlines 2)))

(defun tiles--warc-org-heading (node level)
  "Insert the heading NODE of LEVEL."
  (cond
   (tiles--warc-org-inline
    (tiles--warc-org-children node))
   (tiles--warc-org-in-block
    (tiles--warc-org-newlines 2)
    (tiles--warc-org-emphasis node "*")
    (tiles--warc-org-newlines 2))
   (t
    (tiles--warc-org-newlines 2)
    (let ((start (copy-marker (point))))
      (let ((tiles--warc-org-inline t))
        (tiles--warc-org-children node))
      (let ((title (tiles--warc-org-flat (buffer-substring start (point-max)))))
        (delete-region start (point-max))
        (unless (string-empty-p title)
          (insert (make-string level ?*) " " title)
          (tiles--warc-org-newlines 2)))
      (set-marker start nil)))))

(defun tiles--warc-dom-raw-text (node)
  "Return the text of NODE with its white space preserved."
  (mapconcat (lambda (child)
               (cond ((stringp child) child)
                     ((eq (dom-tag child) 'br) "\n")
                     (t (tiles--warc-dom-raw-text child))))
             (dom-children node)
             ""))

(defun tiles--warc-org-pre (node)
  "Insert the preformatted NODE as an example block."
  (if tiles--warc-org-inline
      (tiles--warc-org-children node)
    (let ((text (string-trim-right
                 (string-remove-prefix
                  "\n" (string-replace "\r" "" (tiles--warc-dom-raw-text node))))))
      (unless (string-blank-p text)
        (tiles--warc-org-newlines 2)
        (insert "#+begin_example\n"
                (replace-regexp-in-string "^[ \t]*\\(,*\\(?:\\*\\|#\\+\\)\\)"
                                          ",\\1" text nil nil 1)
                "\n#+end_example")
        (tiles--warc-org-newlines 2)))))

(defun tiles--warc-org-quote (node)
  "Insert the block quote NODE."
  (if (or tiles--warc-org-inline tiles--warc-org-in-quote)
      (tiles--warc-org-block node 2)
    (let ((text (let ((tiles--warc-org-in-quote t))
                  (tiles--warc-org-render (dom-children node)))))
      (unless (string-empty-p text)
        (tiles--warc-org-newlines 2)
        (insert "#+begin_quote\n" text "\n#+end_quote")
        (tiles--warc-org-newlines 2)))))

(defun tiles--warc-attribute-number (node attribute)
  "Return the number in ATTRIBUTE of NODE, or nil."
  (let ((value (dom-attr node attribute)))
    (and value
         (string-match "\\`[ \t]*\\(-?[0-9]+\\)" value)
         (string-to-number (match-string 1 value)))))

(defun tiles--warc-org-list (node)
  "Insert the list NODE."
  (if tiles--warc-org-inline
      (tiles--warc-org-children node)
    (let ((ordered (eq (dom-tag node) 'ol))
          (number (or (tiles--warc-attribute-number node 'start) 1))
          (space (if tiles--warc-org-in-block 1 2)))
      (tiles--warc-org-newlines space)
      (dolist (child (dom-children node))
        (let ((text (cond
                     ((stringp child)
                      (and (string-match-p "[^ \t\n\r]" child)
                           (tiles--warc-org-render (list child))))
                     ((eq (dom-tag child) 'li)
                      (when-let* ((value (tiles--warc-attribute-number child 'value)))
                        (setq number value))
                      (tiles--warc-org-render (dom-children child)))
                     (t (tiles--warc-org-render (list child))))))
          (when (and text (not (string-empty-p text)))
            (let ((bullet (if ordered (format "%d. " number) "- ")))
              (tiles--warc-org-newlines 1)
              (insert bullet (tiles--warc-org-indent text (length bullet))))
            (setq number (1+ number)))))
      (tiles--warc-org-newlines space))))

(defun tiles--warc-description-items (node)
  "Return the term and description elements of the list NODE."
  (let (items)
    (dolist (child (dom-children node))
      (when (consp child)
        (if (eq (dom-tag child) 'div)
            (dolist (item (tiles--warc-description-items child))
              (push item items))
          (push child items))))
    (nreverse items)))

(defun tiles--warc-org-description-item (terms text)
  "Insert a description list item for TERMS described by TEXT."
  (let ((terms (seq-remove #'string-empty-p terms)))
    (when (or terms (not (string-empty-p text)))
      (tiles--warc-org-newlines 1)
      (insert "- "
              (if terms (concat (string-join terms ", ") " :: ") "")
              (tiles--warc-org-indent text 2)))))

(defun tiles--warc-org-description-list (node)
  "Insert the description list NODE."
  (if tiles--warc-org-inline
      (tiles--warc-org-children node)
    (let ((space (if tiles--warc-org-in-block 1 2))
          terms)
      (tiles--warc-org-newlines space)
      (dolist (item (tiles--warc-description-items node))
        (pcase (dom-tag item)
          ('dt (push (tiles--warc-org-flat (tiles--warc-org-render (dom-children item) t))
                     terms))
          ('dd (tiles--warc-org-description-item
                (reverse terms) (tiles--warc-org-render (dom-children item)))
               (setq terms nil))))
      (when terms
        (tiles--warc-org-description-item (reverse terms) ""))
      (tiles--warc-org-newlines space))))

(defun tiles--warc-table-row (row header)
  "Return (HEADER-P . CELLS) for the table ROW.
HEADER non-nil means the row is in the table head."
  (let ((cells (seq-filter (lambda (child)
                             (and (consp child) (memq (dom-tag child) '(td th))))
                           (dom-children row))))
    (cons (or header
              (and cells (seq-every-p (lambda (cell) (eq (dom-tag cell) 'th))
                                      cells)))
          cells)))

(defun tiles--warc-table-rows (table)
  "Return the rows of TABLE as a list of (HEADER-P . CELLS)."
  (let (rows)
    (dolist (child (dom-children table))
      (when (consp child)
        (pcase (dom-tag child)
          ((or 'thead 'tbody 'tfoot)
           (dolist (row (dom-children child))
             (when (and (consp row) (eq (dom-tag row) 'tr))
               (push (tiles--warc-table-row row (eq (dom-tag child) 'thead)) rows))))
          ('tr (push (tiles--warc-table-row child nil) rows)))))
    (nreverse rows)))

(defun tiles--warc-layout-table-p (rows)
  "Return non-nil if the table with ROWS is used for layout, not data."
  (or (< (apply #'max 0 (mapcar (lambda (row) (length (cdr row))) rows)) 2)
      (seq-some
       (lambda (row)
         (seq-some
          (lambda (cell)
            (or (dom-search cell (lambda (node)
                                   (memq (dom-tag node)
                                         '(table ul ol dl pre blockquote hr
                                                 h1 h2 h3 h4 h5 h6))))
                (> (length (tiles--warc-dom-text cell)) 300)))
          (cdr row)))
       rows)))

(defun tiles--warc-org-table (node)
  "Insert the table NODE."
  (let ((rows (tiles--warc-table-rows node)))
    (cond
     (tiles--warc-org-inline
      (tiles--warc-org-children node))
     ((tiles--warc-layout-table-p rows)
      ;; Show the cells of layout tables one after the other.
      (tiles--warc-org-newlines 1)
      (if rows
          (dolist (row rows)
            (dolist (cell (cdr row))
              (tiles--warc-org-block cell 1)))
        (tiles--warc-org-children node))
      (tiles--warc-org-newlines 1))
     (t
      (let ((caption (seq-find (lambda (child)
                                 (and (consp child) (eq (dom-tag child) 'caption)))
                               (dom-children node)))
            (in-head t)
            (head-rows 0)
            (content nil)
            lines)
        (dolist (row rows)
          (when (cdr row)
            (let ((cells (mapcar (lambda (cell)
                                   (string-replace
                                    "|" "¦"
                                    (tiles--warc-org-flat
                                     (tiles--warc-org-render (dom-children cell) t))))
                                 (cdr row))))
              (when (and in-head (not (car row)))
                (setq in-head nil)
                (when (> head-rows 0)
                  (push "|-" lines)))
              (when in-head
                (cl-incf head-rows))
              (when (seq-some (lambda (cell) (not (string-empty-p cell))) cells)
                (setq content t))
              (push (concat "| " (string-join cells " | ") " |") lines))))
        (when content
          (when caption
            (tiles--warc-org-block caption 2))
          (tiles--warc-org-newlines 2)
          (insert (string-join (nreverse lines) "\n"))
          (tiles--warc-org-newlines 2)))))))

(defun tiles--warc-org-node (node)
  "Insert the Org text of the DOM NODE."
  (cond
   ((stringp node)
    (tiles--warc-org-text node))
   ((consp node)
    (pcase (dom-tag node)
      ((or 'p 'address 'figure 'figcaption 'details 'summary 'center
           'fieldset 'legend 'caption)
       (tiles--warc-org-block node 2))
      ((or 'div 'section 'article 'main 'header 'footer 'nav 'aside 'form
           'hgroup 'dialog 'body 'html 'li 'dt 'dd 'tr 'td 'th 'thead 'tbody
           'tfoot)
       (tiles--warc-org-block node 1))
      ((or 'h1 'h2 'h3 'h4 'h5 'h6)
       (tiles--warc-org-heading
        node (string-to-number (substring (symbol-name (dom-tag node)) 1))))
      ((or 'b 'strong) (tiles--warc-org-emphasis node "*"))
      ((or 'i 'em 'cite 'dfn 'var) (tiles--warc-org-emphasis node "/"))
      ((or 'u 'ins) (tiles--warc-org-emphasis node "_"))
      ((or 's 'strike 'del) (tiles--warc-org-emphasis node "+"))
      ((or 'code 'kbd 'samp 'tt) (tiles--warc-org-verbatim node))
      ('a (tiles--warc-org-link node))
      ('br (tiles--warc-org-break))
      ('hr (tiles--warc-org-rule))
      ('pre (tiles--warc-org-pre node))
      ('blockquote (tiles--warc-org-quote node))
      ((or 'ul 'ol 'menu 'dir) (tiles--warc-org-list node))
      ('dl (tiles--warc-org-description-list node))
      ('table (tiles--warc-org-table node))
      ('q (tiles--warc-org-text "“")
          (tiles--warc-org-children node)
          (tiles--warc-org-text "”"))
      ((or 'head 'title) nil)
      (_ (tiles--warc-org-children node))))))

(defun tiles--warc-page-org (page)
  "Return the Org document for PAGE, as returned by `tiles--warc-page'."
  (require 'ol)
  (let* ((max-lisp-eval-depth (max max-lisp-eval-depth 4000))
         (dom (plist-get page :dom))
         (text (let ((tiles--warc-org-base (plist-get page :base))
                     (tiles--warc-org-inline nil)
                     (tiles--warc-org-in-block nil)
                     (tiles--warc-org-in-quote nil)
                     (tiles--warc-org-in-link nil)
                     (tiles--warc-org-markers nil))
                 (with-temp-buffer
                   (tiles--warc-org-node (or (car (dom-by-tag dom 'body)) dom))
                   (tiles--warc-org-tidy)
                   (buffer-string))))
         (date (plist-get page :date)))
    (concat ":PROPERTIES:\n"
            ":WARC-Target-URI: " (plist-get page :uri) "\n"
            (if date (concat ":WARC-Date: " date "\n") "")
            ":END:\n"
            "#+title: " (tiles--warc-org-flat (plist-get page :title)) "\n\n"
            text "\n")))

;;;; Showing records

(defvar-local tiles--warc-archive nil
  "The archive shown in this buffer.")

(defvar-local tiles--warc-record nil
  "The record shown in this buffer.")

(defun tiles--warc-current-archive ()
  "Return the archive of the current buffer."
  (or (and (derived-mode-p 'tiles-warc-eww-mode)
           (plist-get eww-data :tiles-warc-archive))
      tiles--warc-archive
      (user-error "No WARC archive here")))

(defun tiles--warc-current-record ()
  "Return the record at point or shown in the current buffer."
  (or (cond
       ((derived-mode-p 'tiles-warc-mode) (tabulated-list-get-id))
       ((derived-mode-p 'tiles-warc-eww-mode) (plist-get eww-data :tiles-warc-record))
       (t tiles--warc-record))
      (user-error "No WARC record here")))

(defun tiles--warc-short-uri (uri)
  "Return URI without its scheme, for use in buffer names."
  (truncate-string-to-width (replace-regexp-in-string "\\`[a-z]+://" "" uri)
                            60 nil nil "…"))

(defun tiles--warc-web-url-p (url &rest _)
  "Return non-nil if URL is an HTTP or HTTPS URL."
  (string-match-p "\\`https?:" url))

(defun tiles--warc-browse-url (url &rest _)
  "Follow URL from a buffer showing an archive; for `browse-url-handlers'."
  (tiles--warc-follow-url url))

(defun tiles--warc-browse-live (url)
  "Open URL, which is not in the archive, as `tiles-warc-follow-live-links' says."
  (if (if (eq tiles-warc-follow-live-links 'ask)
          (y-or-n-p (format "%s is not in the archive; open it live? " url))
        tiles-warc-follow-live-links)
      (let ((browse-url-handlers (default-value 'browse-url-handlers))
            (browse-url-browser-function
             (default-value 'browse-url-browser-function)))
        (browse-url url))
    (message "Not in the archive: %s" url)))

(defun tiles--warc-follow-url (url)
  "Show the archived copy of URL, or handle it as a live link."
  (let* ((archive (tiles--warc-current-archive))
         (found (tiles--warc-lookup archive url))
         (target (and found (tiles--warc-resolve archive found)))
         (fragment (url-target (url-generic-parse-url url))))
    (cond
     ((not target)
      (tiles--warc-browse-live url))
     ((derived-mode-p 'tiles-warc-eww-mode)
      (if (and fragment (eq target (plist-get eww-data :tiles-warc-record)))
          (tiles--warc-eww-jump fragment)
        (tiles--warc-show-eww archive target fragment)))
     ((eq target tiles--warc-record)
      (message "The link points to this page"))
     (t (tiles--warc-display archive target 'org)))))

(defun tiles-warc-follow-link ()
  "Follow the link at point, preferring pages in the archive."
  (interactive)
  (cond
   ((derived-mode-p 'org-mode) (org-open-at-point))
   ((thing-at-point 'url) (tiles--warc-follow-url (thing-at-point 'url)))
   (t (user-error "No link at point"))))

(defvar-keymap tiles-warc-view-mode-map
  :doc "Keymap of `tiles-warc-view-mode'."
  "q" #'quit-window
  "^" #'tiles-warc-list-records
  "R" #'tiles-warc-toggle-readable
  "RET" #'tiles-warc-follow-link
  "o" #'tiles-warc-show-org
  "e" #'tiles-warc-show-eww
  "v" #'tiles-warc-view-source
  "s" #'tiles-warc-save-payload)

(define-minor-mode tiles-warc-view-mode
  "Minor mode of buffers showing a record of a WARC archive.

\\{tiles-warc-view-mode-map}"
  :lighter " WARC"
  :keymap tiles-warc-view-mode-map)

(defun tiles--warc-setup-view (archive record)
  "Set up the current buffer to show RECORD of ARCHIVE."
  (setq tiles--warc-archive archive
        tiles--warc-record record
        buffer-read-only t
        buffer-undo-list t)
  (setq-local browse-url-handlers
              (cons (cons #'tiles--warc-web-url-p #'tiles--warc-browse-url)
                    browse-url-handlers))
  (tiles-warc-view-mode 1)
  (set-buffer-modified-p nil)
  (goto-char (point-min)))

(defun tiles--warc-record-buffer (record)
  "Return the buffer for showing RECORD."
  (get-buffer-create
   (format "*tiles-warc: %s*" (tiles--warc-short-uri (or (tiles-warc-record-uri record) "")))))

(defvar-local tiles--warc-readable 'default
  "Whether the Org view in this buffer shows only the main content of pages.
`default' means as `tiles-warc-readable' says, until the view is toggled.")
;; Rendering sets `org-mode' again, which must not reset it.
(put 'tiles--warc-readable 'permanent-local t)

(defvar-local tiles--warc-main-content-shown nil
  "Non-nil when the Org view in this buffer shows only the main content.")

(defun tiles--warc-readable-p ()
  "Return non-nil if the Org view in this buffer shows main content only."
  (if (eq tiles--warc-readable 'default) tiles-warc-readable tiles--warc-readable))

(defun tiles-warc-toggle-readable ()
  "Switch the page shown between its main content and the whole page.
The main content is the title and text of the article, without the
menus, headers, footers and sidebars around it (see `tiles-warc-readable')."
  (interactive)
  (unless (and tiles--warc-record (derived-mode-p 'org-mode))
    (user-error "Only pages shown as Org have a main content view"))
  (setq tiles--warc-readable (not (tiles--warc-readable-p)))
  (tiles--warc-render-org (tiles--warc-current-archive) tiles--warc-record)
  (message (cond (tiles--warc-main-content-shown "Showing the main content of the page")
                 (tiles--warc-readable "No main content found: showing the whole page")
                 (t "Showing the whole page"))))

(defun tiles--warc-render-org (archive record)
  "Show the HTML page in RECORD of ARCHIVE as Org in the current buffer."
  (require 'org)
  (require 'org-table)
  (let* ((page (tiles--warc-page archive record (tiles--warc-readable-p)))
         (text (tiles--warc-page-org page))
         (inhibit-read-only t))
    (erase-buffer)
    (insert text)
    (let ((org-startup-folded 'showeverything)
          (org-startup-with-inline-images nil)
          (org-startup-with-latex-preview nil))
      (org-mode))
    (setq tiles--warc-main-content-shown (plist-get page :readable))
    (with-demoted-errors "Aligning tables: %S"
      (org-table-map-tables #'org-table-align t)))
  (visual-line-mode 1)
  (tiles--warc-setup-view archive record))

(defun tiles--warc-show-org (archive record)
  "Show the HTML page in RECORD of ARCHIVE as an Org document."
  (let ((buffer (tiles--warc-record-buffer record)))
    (with-current-buffer buffer
      (tiles--warc-render-org archive record))
    (pop-to-buffer-same-window buffer)))

(defun tiles--warc-text-mode (mime)
  "Return the major mode for showing text of the media type MIME."
  (cond
   ((string-match-p "css" mime) #'css-mode)
   ((string-match-p "json" mime)
    (if (fboundp 'js-json-mode) #'js-json-mode #'js-mode))
   ((string-match-p "javascript\\|ecmascript" mime) #'js-mode)
   ((string-match-p "xml" mime) #'nxml-mode)
   ((string-prefix-p "text/plain" mime) #'text-mode)
   (t #'fundamental-mode)))

(defun tiles--warc-render-text (archive record)
  "Show the text payload of RECORD in ARCHIVE in the current buffer."
  (let ((text (tiles--warc-payload-text archive record))
        (inhibit-read-only t))
    (erase-buffer)
    (insert text)
    (funcall (tiles--warc-text-mode (tiles-warc-record-mime record))))
  (tiles--warc-setup-view archive record))

(defun tiles--warc-show-text (archive record)
  "Show the text payload of RECORD in ARCHIVE."
  (let ((buffer (tiles--warc-record-buffer record)))
    (with-current-buffer buffer
      (tiles--warc-render-text archive record))
    (pop-to-buffer-same-window buffer)))

(defun tiles--warc-text-mime-p (mime)
  "Return non-nil if the media type MIME is text."
  (or (string-prefix-p "text/" mime)
      (string-match-p "json\\|xml\\|javascript\\|ecmascript\\|warc-fields\\|application/http\\|x-www-form-urlencoded"
                      mime)))

(defun tiles--warc-media-mime-p (mime)
  "Return non-nil if the media type MIME is an image, audio or video."
  (string-match-p "\\`\\(?:image\\|audio\\|video\\)/" mime))

(defun tiles--warc-showable-p (archive record)
  "Return non-nil if RECORD of ARCHIVE can be shown as a page or as text."
  (and (member (tiles-warc-record-type record) '("response" "resource" "conversion"))
       (ignore-errors
         (or (tiles--warc-html-p archive record)
             (let ((mime (tiles-warc-record-mime record)))
               (and (tiles--warc-text-mime-p mime)
                    (not (tiles--warc-media-mime-p mime))))))))

(defun tiles--warc-page-kind (record)
  "Return what RECORD is when looking for the page of an archive.
Return `page' for successful HTML pages, `error' for HTML error pages,
`text' for other text and nil for anything else.  Only the content
type is looked at."
  (let ((mime (tiles-warc-record-mime record))
        (status (tiles-warc-record-http-status record)))
    (cond
     ((not (member (tiles-warc-record-type record) '("response" "resource" "conversion")))
      nil)
     ((or (member mime '("text/html" "application/xhtml+xml"))
          (tiles--warc-redirect-location record))
      (if (and status (>= status 400)) 'error 'page))
     ((and (tiles--warc-text-mime-p mime) (not (tiles--warc-media-mime-p mime)))
      'text))))

(defun tiles--warc-single-page (archive)
  "Return the record of the only page in ARCHIVE, or nil.
The pages are the HTML pages that listed records lead to: redirects
and revisits count as the page they lead to, while the images,
styles and scripts that come with a page do not count.  Error pages
count when the archive has no other page, and other text when it has
no page at all.  Return nil if the page found cannot be shown."
  (let ((found (list (cons 'page nil) (cons 'error nil) (cons 'text nil))))
    ;; FOUND maps each kind to nil, a record, or `several'.
    (catch 'several
      (seq-doseq (record (tiles-warc-archive-records archive))
        (when (member (tiles-warc-record-type record) tiles-warc-record-types)
          (let* ((target (tiles--warc-resolve archive record))
                 (slot (assq (tiles--warc-page-kind target) found)))
            (when slot
              (cond
               ((not (cdr slot)) (setcdr slot target))
               ((not (eq (cdr slot) target))
                (setcdr slot 'several)
                (when (eq (car slot) 'page)
                  (throw 'several nil)))))))))
    (let ((page (seq-some (lambda (slot) (cdr slot)) found)))
      (and (tiles-warc-record-p page)
           (tiles--warc-showable-p archive page)
           page))))

(defun tiles--warc-render (archive record view)
  "Show RECORD of ARCHIVE in the current buffer, HTML pages as VIEW.
RECORD must satisfy `tiles--warc-showable-p'."
  (cond
   ((not (tiles--warc-html-p archive record))
    (tiles--warc-render-text archive record))
   ((eq view 'eww)
    (tiles--warc-require-eww)
    (tiles-warc-eww-mode)
    (tiles--warc-eww-render archive record nil))
   (t (tiles--warc-render-org archive record))))

(defun tiles--warc-display (archive record view)
  "Show RECORD of ARCHIVE; HTML pages are shown as VIEW, org or eww."
  (let* ((target (tiles--warc-resolve archive record))
         (type (tiles-warc-record-type target))
         (mime (tiles-warc-record-mime target)))
    (cond
     ((not (member type '("response" "resource" "revisit" "conversion")))
      (tiles-warc-view-source archive target))
     ((equal type "revisit")
      (user-error "The record this revisit refers to is not in the archive"))
     ((tiles--warc-html-p archive target)
      (if (eq view 'eww)
          (tiles--warc-show-eww archive target)
        (tiles--warc-show-org archive target)))
     ((tiles--warc-media-mime-p mime)
      (user-error "Not showing %s content; press `s' to save it" mime))
     ((tiles--warc-text-mime-p mime)
      (tiles--warc-show-text archive target))
     (t
      (user-error "Not a text payload (%s); press `s' to save it"
                  (if (string-empty-p mime) "unknown type" mime))))
    (unless (eq target record)
      (message "Showing %s" (or (tiles-warc-record-uri target) "the original record")))))

(defun tiles-warc-open-record ()
  "Show the record at point, with `tiles-warc-default-view' for HTML pages."
  (interactive)
  (tiles--warc-display (tiles--warc-current-archive) (tiles--warc-current-record)
                   tiles-warc-default-view))

(defun tiles-warc-show-org ()
  "Show the record at point, or of this buffer, as an Org document."
  (interactive)
  (tiles--warc-display (tiles--warc-current-archive) (tiles--warc-current-record) 'org))

(defun tiles-warc-show-eww ()
  "Show the record at point, or of this buffer, with EWW."
  (interactive)
  (tiles--warc-display (tiles--warc-current-archive) (tiles--warc-current-record) 'eww))

(defun tiles-warc-view-source (&optional archive record)
  "Show the headers and payload of RECORD of ARCHIVE as stored.
Interactively, show the record at point or of the current buffer."
  (interactive)
  (let* ((archive (or archive (tiles--warc-current-archive)))
         (record (or record (tiles--warc-current-record)))
         (mime (tiles-warc-record-mime record))
         (buffer (get-buffer-create
                  (format "*tiles-warc source: %s*"
                          (tiles--warc-short-uri
                           (or (tiles-warc-record-uri record)
                               (format "record %d" (tiles-warc-record-index record))))))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (fundamental-mode)
        (dolist (field (tiles-warc-record-headers record))
          (insert (propertize (car field) 'face 'bold) ": " (cdr field) "\n"))
        (insert "\n")
        (if (tiles-warc-record-http-status record)
            (pcase-let ((`(,start ,headers ,_)
                         (tiles--warc-split-http (tiles--warc-record-block archive record))))
              (insert (propertize start 'face 'bold) "\n")
              (dolist (field headers)
                (insert (propertize (car field) 'face 'bold) ": " (cdr field) "\n"))
              (insert "\n")
              (if (and (tiles--warc-text-mime-p mime)
                       (not (string-match-p "\\`\\(?:image\\|audio\\|video\\)/" mime)))
                  (insert (condition-case err
                              (tiles--warc-payload-text archive record)
                            (user-error (format "[%s]" (error-message-string err)))))
                (insert (format "[%s of %s data]"
                                (file-size-human-readable (tiles--warc-payload-size record))
                                (if (string-empty-p mime) "unknown" mime)))))
          (if (or (tiles--warc-text-mime-p mime) (string-empty-p mime))
              (insert (decode-coding-string (tiles--warc-record-block archive record)
                                            (tiles--warc-charset
                                             (tiles-warc-record-content-type record) "")))
            (insert (format "[%s of %s data]"
                            (file-size-human-readable (tiles-warc-record-length record))
                            mime)))))
      (tiles--warc-setup-view archive record))
    (pop-to-buffer-same-window buffer)))

(defun tiles--warc-payload-file-name (record)
  "Return a file name for saving the payload of RECORD."
  (let* ((uri (or (tiles-warc-record-uri record) ""))
         (path (car (url-path-and-query (url-generic-parse-url uri))))
         (name (and path (file-name-nondirectory (url-unhex-string path)))))
    (if (or (not name) (string-empty-p name))
        (if (equal (tiles-warc-record-mime record) "text/html") "index.html" "payload")
      (string-replace "/" "_" name))))

(defun tiles-warc-save-payload (archive record file)
  "Save the payload of RECORD in ARCHIVE to FILE.
Interactively, save the record at point or of the current buffer."
  (interactive
   (let ((archive (tiles--warc-current-archive))
         (record (tiles--warc-current-record)))
     (list archive record
           (read-file-name "Save payload to: " nil nil nil
                           (tiles--warc-payload-file-name record)))))
  (setq file (expand-file-name file))
  (when (file-directory-p file)
    (setq file (expand-file-name (tiles--warc-payload-file-name record) file)))
  (let ((replace (file-exists-p file)))
    (when (and replace (not (y-or-n-p (format "Overwrite %s? " file))))
      (user-error "Payload not saved"))
    (let ((payload (tiles--warc-record-payload archive
                                               (tiles--warc-resolve archive record t)))
          (coding-system-for-write 'no-conversion))
      (tiles--publish-file file replace
                           (lambda (tmp) (write-region payload nil tmp nil 'silent)))
      (message "Saved %s (%s)" file (file-size-human-readable (length payload))))))

;;;; EWW

(defun tiles--warc-require-eww ()
  "Load EWW, before `tiles-warc-eww-mode' is first used.
TILES does not load it otherwise: the Org view does not need it."
  (require 'eww))

(defvar-keymap tiles-warc-eww-mode-map
  :doc "Keymap of `tiles-warc-eww-mode'."
  "<remap> <eww-follow-link>" #'tiles-warc-eww-follow-link
  "<remap> <eww-reload>" #'tiles-warc-eww-reload
  "<remap> <eww-view-source>" #'tiles-warc-view-source
  "^" #'tiles-warc-list-records
  "o" #'tiles-warc-show-org)

(define-derived-mode tiles-warc-eww-mode eww-mode "WARC"
  "Major mode for archived pages rendered by EWW.
Links to pages in the archive show the archived page; reloading
shows the page from the archive again.

\\{tiles-warc-eww-mode-map}"
  :interactive nil
  (setq-local desktop-save-buffer nil))

(defun tiles--warc-eww-render (archive record fragment)
  "Render the HTML page in RECORD of ARCHIVE in the current buffer.
Move to the element named FRAGMENT, if any."
  (let ((page (tiles--warc-page archive record)))
    (setq eww-data (list :title (plist-get page :title)
                         :url (plist-get page :uri)
                         ;; `eww-readable' parses this again.
                         :source (with-temp-buffer
                                   (dom-print (plist-get page :dom))
                                   (buffer-string))
                         :tiles-warc-archive archive
                         :tiles-warc-record record))
    (let ((shr-inhibit-images t)
          (shr-target-id fragment))
      (if (fboundp 'eww-display-document)
          (eww-display-document
           (list 'base (list (cons 'href (plist-get page :base)))
                 (plist-get page :dom)))
        (let ((inhibit-read-only t)
              (shr-base (shr-parse-base (plist-get page :base))))
          (erase-buffer)
          (shr-insert-document (plist-get page :dom))
          (goto-char (point-min)))))
    (eww-update-header-line-format)))

(defun tiles--warc-show-eww (archive record &optional fragment)
  "Show the HTML page in RECORD of ARCHIVE with EWW.
Move to the element named FRAGMENT, if any.  Pages shown from an EWW
buffer replace its page, so that they are in its history."
  (tiles--warc-require-eww)
  (let ((buffer (if (derived-mode-p 'tiles-warc-eww-mode)
                    (current-buffer)
                  (get-buffer-create "*tiles-warc-eww*"))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'tiles-warc-eww-mode)
        (tiles-warc-eww-mode))
      (when (plist-get eww-data :url)
        (eww-save-history))
      (when (fboundp 'eww--before-browse)
        (eww--before-browse))
      (setq eww-history-position 0)
      (tiles--warc-eww-render archive record fragment))
    (pop-to-buffer-same-window buffer)))

(defun tiles--warc-eww-jump (target)
  "Move to the element named TARGET on the current EWW page."
  (let ((match (save-excursion
                 (goto-char (point-min))
                 (text-property-search-forward 'shr-target-id target #'member))))
    (if match
        (goto-char (prop-match-beginning match))
      (message "No element named %s on this page" target))))

(defun tiles-warc-eww-follow-link (&optional external mouse-event)
  "Follow the link at point, or at MOUSE-EVENT, preferring the archive.
With a \\[universal-argument] prefix EXTERNAL, open the live page with
an external browser."
  (interactive (list current-prefix-arg last-nonmenu-event) tiles-warc-eww-mode)
  (when (mouse-event-p mouse-event)
    (mouse-set-point mouse-event))
  (let ((url (get-text-property (point) 'shr-url)))
    (cond
     ((not url) (message "No link under point"))
     (external (eww-browse-with-external-browser url))
     (t (tiles--warc-follow-url url)))))

(defun tiles-warc-eww-reload ()
  "Show the current page from the archive again."
  (interactive nil tiles-warc-eww-mode)
  (let ((point (point)))
    (tiles--warc-eww-render (plist-get eww-data :tiles-warc-archive)
                        (plist-get eww-data :tiles-warc-record)
                        nil)
    (goto-char (min point (point-max)))))

;;;; Record list

(defvar-local tiles--warc-show-all nil
  "Non-nil means list records of all types.")

(defvar-local tiles--warc-filter nil
  "Regexp that listed URIs or content types must match, or nil.")

(defvar-keymap tiles-warc-mode-map
  :doc "Keymap of `tiles-warc-mode'."
  :parent tabulated-list-mode-map
  "RET" #'tiles-warc-open-record
  "o" #'tiles-warc-show-org
  "e" #'tiles-warc-show-eww
  "v" #'tiles-warc-view-source
  "s" #'tiles-warc-save-payload
  "a" #'tiles-warc-toggle-all-records
  "/" #'tiles-warc-filter)

(defun tiles--warc-sort-by-index (a b)
  "Return non-nil if the record of entry A comes before that of entry B."
  (< (tiles-warc-record-index (car a)) (tiles-warc-record-index (car b))))

(defun tiles--warc-sort-by-size (a b)
  "Return non-nil if the payload of entry A is smaller than that of entry B."
  (< (tiles--warc-payload-size (car a)) (tiles--warc-payload-size (car b))))

(define-derived-mode tiles-warc-mode tabulated-list-mode "WARC"
  "Major mode for listing the records of a WARC file.

\\{tiles-warc-mode-map}"
  (setq tabulated-list-format
        [("#" 5 tiles--warc-sort-by-index :right-align t)
         ("Type" 8 t)
         ("Status" 6 t :right-align t)
         ("Content type" 24 t)
         ("Size" 7 tiles--warc-sort-by-size :right-align t)
         ("Date" 19 t)
         ("URI" 40 t)])
  (setq tabulated-list-padding 1)
  (setq-local revert-buffer-function #'tiles--warc-revert)
  (tabulated-list-init-header)
  (when buffer-file-name
    (tiles--warc-take-over-visited-buffer)))

(defun tiles--warc-forget-visited-file ()
  "Empty the current buffer and stop it from visiting its WARC file.
The buffer then shows what was read from the file, which must never
be saved over it.  Return the file name."
  (let ((file buffer-file-name)
        (inhibit-read-only t))
    (erase-buffer)
    (set-buffer-multibyte t)
    (set-buffer-modified-p nil)
    (setq buffer-file-name nil
          buffer-file-truename nil
          buffer-undo-list t
          default-directory (file-name-directory file))
    file))

(defun tiles--warc-take-over-visited-buffer ()
  "Replace the contents of the WARC file visited here with its records."
  (let* ((archive (tiles-warc-read-archive buffer-file-name))
         (file (tiles--warc-forget-visited-file)))
    (setq-local list-buffers-directory file)
    (setq tiles--warc-archive archive)
    (tiles--warc-refresh)))

(defun tiles--warc-list-archive (archive)
  "List the records of ARCHIVE in the current buffer."
  (tiles-warc-mode)
  (setq tiles--warc-archive archive)
  (tiles--warc-refresh))

(defun tiles-warc-visit ()
  "Show the WARC file visited in the current buffer.
If the archive holds a single page, show it as `tiles-warc-default-view'
says; otherwise list the records of the archive.  This function is
meant for `auto-mode-alist', where it is while `tiles-archive-urls' is
on.  New and empty files are left alone."
  (if (or (not (file-exists-p buffer-file-name))
          (zerop (file-attribute-size (file-attributes buffer-file-name))))
      (fundamental-mode)
    (tiles--warc-visit-archive)))

(defun tiles--warc-visit-archive ()
  "Show the WARC file visited in the current buffer, as `tiles-warc-visit' does."
  (let* ((archive (tiles-warc-read-archive buffer-file-name))
         (page (tiles--warc-single-page archive))
         (file (tiles--warc-forget-visited-file)))
    (if (not page)
        (tiles--warc-list-archive archive)
      (condition-case err
          (tiles--warc-render archive page tiles-warc-default-view)
        (error
         (message "Cannot show %s: %s" (tiles-warc-record-uri page)
                  (error-message-string err))
         (tiles--warc-list-archive archive))))
    ;; The buffer shows archived web content: local variables in it
    ;; must not take effect.
    (setq-local local-enable-local-variables nil)
    (setq-local list-buffers-directory file)))

(defun tiles--warc-status-face (status)
  "Return the face for the HTTP STATUS."
  (cond ((>= status 400) 'error)
        ((>= status 300) 'shadow)))

(defun tiles--warc-listed-p (record)
  "Return non-nil if RECORD belongs in the list."
  (and (or tiles--warc-show-all
           (member (tiles-warc-record-type record) tiles-warc-record-types))
       (or (not tiles--warc-filter)
           (let ((case-fold-search t))
             (or (string-match-p tiles--warc-filter (or (tiles-warc-record-uri record) ""))
                 (string-match-p tiles--warc-filter (tiles-warc-record-mime record)))))))

(defun tiles--warc-entry (record)
  "Return the list entry of RECORD."
  (let ((status (tiles-warc-record-http-status record))
        (date (or (tiles-warc-record-header record "WARC-Date") "")))
    (list record
          (vector (number-to-string (tiles-warc-record-index record))
                  (tiles-warc-record-type record)
                  (if status
                      (propertize (number-to-string status)
                                  'face (tiles--warc-status-face status))
                    "")
                  (tiles-warc-record-mime record)
                  (file-size-human-readable (tiles--warc-payload-size record))
                  (if (>= (length date) 19)
                      (concat (substring date 0 10) " " (substring date 11 19))
                    date)
                  (or (tiles-warc-record-uri record)
                      (tiles-warc-record-header record "WARC-Filename")
                      "")))))

(defun tiles--warc-refresh ()
  "List the records of the archive of the current buffer."
  (let ((records (tiles-warc-archive-records tiles--warc-archive))
        entries)
    (seq-doseq (record records)
      (when (tiles--warc-listed-p record)
        (push (tiles--warc-entry record) entries)))
    (setq tabulated-list-entries (nreverse entries))
    (setq mode-line-process
          (concat (format " %d/%d" (length tabulated-list-entries) (length records))
                  (and tiles--warc-filter (format " /%s/" tiles--warc-filter))))
    (tabulated-list-print t)
    (when (and (null tabulated-list-entries) (> (length records) 0))
      (message (substitute-command-keys
                "\\<tiles-warc-mode-map>No records to list; \\[tiles-warc-toggle-all-records] lists all records")))))

(defun tiles--warc-revert (&rest _)
  "Read the archive of the current buffer again and list its records."
  (setq tiles--warc-archive (tiles-warc-read-archive (tiles-warc-archive-file tiles--warc-archive)))
  (tiles--warc-refresh))

(defun tiles-warc-toggle-all-records ()
  "Toggle between listing all records and those in `tiles-warc-record-types'."
  (interactive nil tiles-warc-mode)
  (setq tiles--warc-show-all (not tiles--warc-show-all))
  (tiles--warc-refresh))

(defun tiles-warc-filter (regexp)
  "Only list records whose URI or content type matches REGEXP.
An empty REGEXP lists all records again."
  (interactive (list (read-regexp "List records matching (empty for all)"))
               tiles-warc-mode)
  (setq tiles--warc-filter (and regexp (not (string-empty-p regexp)) regexp))
  (tiles--warc-refresh))

(defun tiles--warc-listing-buffer (file)
  "Return the buffer that lists the records of FILE, or nil."
  (seq-find (lambda (buffer)
              (with-current-buffer buffer
                (and (derived-mode-p 'tiles-warc-mode)
                     tiles--warc-archive
                     (equal (tiles-warc-archive-file tiles--warc-archive) file))))
            (buffer-list)))

(defun tiles--warc-list-buffer (archive)
  "Return the buffer that lists the records of ARCHIVE, creating it if needed."
  (let ((file (tiles-warc-archive-file archive)))
    (or (tiles--warc-listing-buffer file)
        (let ((buffer (generate-new-buffer
                       (format "*tiles-warc %s*" (file-name-nondirectory file)))))
          (with-current-buffer buffer
            (tiles--warc-list-archive archive)
            (setq default-directory (file-name-directory file)))
          buffer))))

(defun tiles--warc-goto-uri (uri)
  "Move to the last listed page of URI, or to the first record."
  (let ((target (tiles--warc-normalize-uri uri))
        found)
    (goto-char (point-max))
    (while (and (not found) (zerop (forward-line -1)))
      (let ((record (tabulated-list-get-id)))
        (setq found (and record
                         (member (tiles-warc-record-type record)
                                 '("response" "resource" "conversion"))
                         (equal (tiles--warc-normalize-uri (or (tiles-warc-record-uri record) ""))
                                target)))))
    (unless found
      (goto-char (point-min)))))

(defun tiles--warc-goto-record (record)
  "Move to the listed RECORD, or to the last listed page of its URI."
  (goto-char (point-min))
  (while (and (not (eobp)) (not (eq (tabulated-list-get-id) record)))
    (forward-line 1))
  (when (eobp)
    (tiles--warc-goto-uri (or (tiles-warc-record-uri record) ""))))

(defun tiles-warc-list-records ()
  "List the records of the archive shown in the current buffer."
  (interactive)
  (let ((archive (tiles--warc-current-archive))
        (record (if (derived-mode-p 'tiles-warc-eww-mode)
                    (plist-get eww-data :tiles-warc-record)
                  tiles--warc-record)))
    (pop-to-buffer-same-window (tiles--warc-list-buffer archive))
    (when record
      (tiles--warc-goto-record record))))

;;;###autoload
(defun tiles-warc-open (file &optional list)
  "Show the WARC FILE.
If the archive holds a single page, show it as `tiles-warc-default-view'
says.  Otherwise, or if LIST is non-nil, list the records of the
archive.  Interactively, LIST is the prefix argument."
  (interactive
   (list (read-file-name "WARC file: " nil nil t
                         (and (derived-mode-p 'dired-mode)
                              (dired-get-filename 'no-dir t)))
         current-prefix-arg))
  (let* ((file (expand-file-name file))
         (listing (tiles--warc-listing-buffer file))
         (archive (if listing
                      (buffer-local-value 'tiles--warc-archive listing)
                    (tiles-warc-read-archive file)))
         (page (and (not list) (tiles--warc-single-page archive))))
    (if (not page)
        (pop-to-buffer-same-window (tiles--warc-list-buffer archive))
      (tiles--warc-display archive page tiles-warc-default-view)
      (message (substitute-command-keys
                (if tiles--warc-main-content-shown
                    "\\<tiles-warc-view-mode-map>Main content of the page: \\[tiles-warc-toggle-readable] shows the whole page, \\[tiles-warc-list-records] lists the records"
                  "\\<tiles-warc-view-mode-map>Single page archive: \\[tiles-warc-list-records] lists its records"))))))

;;;; Compressing

;; Emacs can inflate gzip data but has no way to deflate it, so this is
;; a small DEFLATE encoder (RFC 1951).  Repeated strings are found with
;; hash chains, and each block of the result is written with fixed or
;; dynamic Huffman codes, or stored, whichever is smallest.

(defconst tiles--warc-length-bases
  [3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131
   163 195 227 258]
  "Smallest match length of each length code, from code 257.")

(defconst tiles--warc-length-extra
  [0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0]
  "Number of extra bits of each length code, from code 257.")

(defconst tiles--warc-distance-bases
  [1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537
   2049 3073 4097 6145 8193 12289 16385 24577]
  "Smallest distance of each distance code.")

(defconst tiles--warc-distance-extra
  [0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13]
  "Number of extra bits of each distance code.")

(defconst tiles--warc-code-length-order
  [16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15]
  "Order in which the lengths of the code length code are written.")

(defconst tiles--warc-lz-chain 32
  "Number of earlier occurrences examined to find a match.")

(defconst tiles--warc-lz-nice 128
  "Length of a match good enough to stop looking for a longer one.")

(defconst tiles--warc-lz-insert 32
  "Length of the longest match whose positions are all remembered.")

(defconst tiles--warc-block-symbols 16384
  "Number of symbols in a compressed block.")

(defvar tiles--warc-length-codes nil
  "Vector of the length code (from 0 for 257) of each match length.")

(defvar tiles--warc-distance-codes nil
  "Vector of the distance code of each distance.")

(defvar tiles--warc-fixed-codes nil
  "Fixed Huffman codes, as (LENGTHS CODES DISTANCE-LENGTHS DISTANCE-CODES).")

(defvar tiles--warc-crc-table nil
  "Table used to compute CRC-32 checksums.")

(defvar tiles--warc-bits 0
  "Bits not yet written, the first ones lowest.")

(defvar tiles--warc-bit-count 0
  "Number of bits in `tiles--warc-bits'.")

(defun tiles--warc-reverse-bits (code length)
  "Return the LENGTH lowest bits of CODE in reverse order."
  (let ((result 0))
    (dotimes (_ length)
      (setq result (logior (ash result 1) (logand code 1))
            code (ash code -1)))
    result))

(defun tiles--warc-huffman-codes (lengths)
  "Return the canonical Huffman codes for the code LENGTHS.
The codes are bit-reversed, as they are written lowest bit first."
  (let* ((max (seq-max lengths))
         (counts (make-vector (1+ max) 0))
         (next (make-vector (1+ max) 0))
         (codes (make-vector (length lengths) 0))
         (code 0))
    (seq-doseq (length lengths)
      (when (> length 0)
        (cl-incf (aref counts length))))
    (cl-loop for bits from 1 to max
             do (setq code (ash (+ code (aref counts (1- bits))) 1))
             (aset next bits code))
    (dotimes (symbol (length lengths))
      (let ((length (aref lengths symbol)))
        (when (> length 0)
          (aset codes symbol (tiles--warc-reverse-bits (aref next length) length))
          (cl-incf (aref next length)))))
    codes))

(defun tiles--warc-tree-depths (freqs symbols)
  "Return the depths of SYMBOLS in a Huffman tree for the frequencies FREQS."
  (let ((depths (make-vector (length freqs) 0))
        ;; Each node is (WEIGHT . SYMBOLS-BELOW), lightest first.
        (queue (sort (mapcar (lambda (symbol)
                               (list (aref freqs symbol) symbol))
                             symbols)
                     #'car-less-than-car)))
    (while (cdr queue)
      (let* ((a (pop queue))
             (b (pop queue))
             (node (cons (+ (car a) (car b)) (append (cdr a) (cdr b)))))
        (dolist (symbol (cdr node))
          (cl-incf (aref depths symbol)))
        (if (or (not queue) (< (car node) (caar queue)))
            (push node queue)
          (let ((tail queue))
            (while (and (cdr tail) (<= (caadr tail) (car node)))
              (setq tail (cdr tail)))
            (setcdr tail (cons node (cdr tail)))))))
    depths))

(defun tiles--warc-huffman-lengths (freqs limit)
  "Return Huffman code lengths of at most LIMIT bits for the frequencies FREQS.
At least two symbols get a code, so that the code is complete."
  (let ((freqs (copy-sequence freqs))
        (symbols nil)
        lengths)
    (dotimes (symbol (length freqs))
      (when (> (aref freqs symbol) 0)
        (push symbol symbols)))
    (let ((symbol 0))
      (while (< (length symbols) 2)
        (unless (memq symbol symbols)
          (aset freqs symbol 1)
          (push symbol symbols))
        (setq symbol (1+ symbol))))
    (while (> (seq-max (setq lengths (tiles--warc-tree-depths freqs symbols))) limit)
      ;; Flatten the tree by making rare symbols less rare.
      (dolist (symbol symbols)
        (aset freqs symbol (max 1 (ash (aref freqs symbol) -1)))))
    lengths))

(defun tiles--warc-deflate-tables ()
  "Make the tables used to compress data, unless they exist."
  (unless tiles--warc-crc-table
    (let ((length-codes (make-vector 259 0))
          (distance-codes (make-vector 32769 0))
          (fixed (make-vector 288 8))
          (crc-table (make-vector 256 0)))
      (dotimes (code 29)
        (let ((base (aref tiles--warc-length-bases code)))
          (dotimes (i (ash 1 (aref tiles--warc-length-extra code)))
            (when (<= (+ base i) 258)
              (aset length-codes (+ base i) code)))))
      ;; 258 has a code of its own, though it is also 227 plus 31.
      (aset length-codes 258 28)
      (dotimes (code 30)
        (let ((base (aref tiles--warc-distance-bases code)))
          (dotimes (i (ash 1 (aref tiles--warc-distance-extra code)))
            (aset distance-codes (+ base i) code))))
      (cl-loop for symbol from 144 to 255 do (aset fixed symbol 9))
      (cl-loop for symbol from 256 to 279 do (aset fixed symbol 7))
      (dotimes (n 256)
        (let ((c n))
          (dotimes (_ 8)
            (setq c (if (= 1 (logand c 1))
                        (logxor #xedb88320 (ash c -1))
                      (ash c -1))))
          (aset crc-table n c)))
      (setq tiles--warc-length-codes length-codes
            tiles--warc-distance-codes distance-codes
            tiles--warc-fixed-codes (let ((distances (make-vector 30 5)))
                                  (list fixed (tiles--warc-huffman-codes fixed)
                                        distances (tiles--warc-huffman-codes distances)))
            tiles--warc-crc-table crc-table))))

(defun tiles--warc-crc32 (data &optional crc)
  "Return the CRC-32 of the unibyte string DATA.
CRC is the CRC-32 of data that came before DATA, if any."
  (let ((table tiles--warc-crc-table)
        (crc (logxor (or crc 0) #xffffffff)))
    (dotimes (i (length data))
      (setq crc (logxor (aref table (logand (logxor crc (aref data i)) 255))
                        (ash crc -8))))
    (logxor crc #xffffffff)))

(defsubst tiles--warc-lz-hash (data i)
  "Return the hash of the three bytes at I in DATA."
  (logand (logxor (ash (aref data i) 10) (ash (aref data (1+ i)) 5)
                  (aref data (+ i 2)))
          32767))

(defun tiles--warc-lz77 (data)
  "Return DATA, a unibyte string, as LZ77 symbols.
The result is (SYMBOLS . COUNT), where the first COUNT elements of
the vector SYMBOLS are bytes for literals, or LENGTH << 16 | DISTANCE
for matches."
  (let* ((size (length data))
         (head (make-vector 32768 -1))
         (prev (make-vector (min 32768 (max size 1)) -1))
         (symbols (make-vector (max size 1) 0))
         (count 0)
         (i 0))
    (while (< i size)
      (let ((best 0)
            (distance 0))
        (when (< (+ i 2) size)
          (let* ((hash (tiles--warc-lz-hash data i))
                 (candidate (aref head hash))
                 (oldest (- i 32768))
                 (longest (min 258 (- size i)))
                 (chain tiles--warc-lz-chain))
            (while (and (> candidate oldest) (>= candidate 0) (> chain 0))
              ;; Check the byte that would make the match longer first.
              (when (= (aref data (+ candidate best)) (aref data (+ i best)))
                (let ((length 0))
                  (while (and (< length longest)
                              (= (aref data (+ candidate length))
                                 (aref data (+ i length))))
                    (setq length (1+ length)))
                  (when (> length best)
                    (setq best length
                          distance (- i candidate)))))
              (if (>= best (min longest tiles--warc-lz-nice))
                  (setq chain 0)
                (let ((next (aref prev (logand candidate 32767))))
                  (setq candidate (if (< next candidate) next -1)
                        chain (1- chain)))))
            (aset prev (logand i 32767) (aref head hash))
            (aset head hash i)))
        ;; Distant short matches take more room than their bytes.
        (when (and (= best 3) (> distance 4096))
          (setq best 0))
        (if (< best 3)
            (progn
              (aset symbols count (aref data i))
              (setq i (1+ i)))
          (aset symbols count (logior (ash best 16) distance))
          (when (<= best tiles--warc-lz-insert)
            (let ((j (1+ i))
                  (end (min (+ i best) (- size 2))))
              (while (< j end)
                (let ((hash (tiles--warc-lz-hash data j)))
                  (aset prev (logand j 32767) (aref head hash))
                  (aset head hash j))
                (setq j (1+ j)))))
          (setq i (+ i best))))
      (setq count (1+ count)))
    (cons symbols count)))

(defsubst tiles--warc-put-bits (value count)
  "Write the COUNT lowest bits of VALUE at point, lowest first."
  (setq tiles--warc-bits (logior tiles--warc-bits (ash value tiles--warc-bit-count))
        tiles--warc-bit-count (+ tiles--warc-bit-count count))
  (while (>= tiles--warc-bit-count 8)
    (insert (logand tiles--warc-bits 255))
    (setq tiles--warc-bits (ash tiles--warc-bits -8)
          tiles--warc-bit-count (- tiles--warc-bit-count 8))))

(defun tiles--warc-align-bits ()
  "Write the bits not yet written, padded to a whole byte."
  (when (> tiles--warc-bit-count 0)
    (insert (logand tiles--warc-bits 255)))
  (setq tiles--warc-bits 0
        tiles--warc-bit-count 0))

(defun tiles--warc-write-stored (data start end final)
  "Write the bytes of DATA from START to END as stored blocks.
FINAL non-nil means the last of these blocks ends the data."
  (while (progn
           (let* ((stop (min end (+ start 65535)))
                  (size (- stop start)))
             (tiles--warc-put-bits (if (and final (= stop end)) 1 0) 1)
             (tiles--warc-put-bits 0 2)
             (tiles--warc-align-bits)
             (insert (logand size 255) (ash size -8)
                     (logand (lognot size) 255) (logand (ash (lognot size) -8) 255))
             (insert (substring data start stop))
             (setq start stop))
           (< start end))))

(defun tiles--warc-length-runs (lengths)
  "Return the code lengths LENGTHS as code length code symbols.
Each element is (SYMBOL . EXTRA), EXTRA being the value of the extra
bits of SYMBOL."
  (let ((i 0)
        (size (length lengths))
        runs)
    (while (< i size)
      (let* ((length (aref lengths i))
             (run 1))
        (while (and (< (+ i run) size) (= (aref lengths (+ i run)) length))
          (setq run (1+ run)))
        (setq i (+ i run))
        (if (= length 0)
            (while (> run 0)
              (cond
               ((>= run 11) (let ((n (min run 138)))
                              (push (cons 18 (- n 11)) runs)
                              (setq run (- run n))))
               ((>= run 3) (push (cons 17 (- run 3)) runs)
                (setq run 0))
               (t (push (cons 0 0) runs)
                  (setq run (1- run)))))
          (push (cons length 0) runs)
          (setq run (1- run))
          (while (> run 0)
            (if (>= run 3)
                (let ((n (min run 6)))
                  (push (cons 16 (- n 3)) runs)
                  (setq run (- run n)))
              (push (cons length 0) runs)
              (setq run (1- run)))))))
    (nreverse runs)))

(defun tiles--warc-write-huffman (data symbols from to start end final)
  "Write SYMBOLS FROM to TO, standing for DATA from START to END.
Write them as a block with fixed or dynamic Huffman codes, or as
stored blocks, whichever is smallest.  FINAL non-nil means the block
ends the data."
  (let ((freqs (make-vector 286 0))
        (distance-freqs (make-vector 30 0))
        (extra 0))
    (cl-loop for k from from below to
             for symbol = (aref symbols k)
             do (if (< symbol 256)
                    (cl-incf (aref freqs symbol))
                  (let ((length-code (aref tiles--warc-length-codes (ash symbol -16)))
                        (distance-code (aref tiles--warc-distance-codes
                                             (logand symbol #xffff))))
                    (cl-incf (aref freqs (+ 257 length-code)))
                    (cl-incf (aref distance-freqs distance-code))
                    (setq extra (+ extra (aref tiles--warc-length-extra length-code)
                                   (aref tiles--warc-distance-extra distance-code))))))
    (aset freqs 256 1)
    (let* ((lengths (tiles--warc-huffman-lengths freqs 15))
           (distance-lengths (tiles--warc-huffman-lengths distance-freqs 15))
           (lit-count (max 257 (1+ (cl-position-if #'cl-plusp lengths :from-end t))))
           (distance-count (1+ (cl-position-if #'cl-plusp distance-lengths :from-end t)))
           (runs (tiles--warc-length-runs
                  (vconcat (seq-take lengths lit-count)
                           (seq-take distance-lengths distance-count))))
           (run-freqs (make-vector 19 0))
           (run-lengths (progn
                          (dolist (run runs)
                            (cl-incf (aref run-freqs (car run))))
                          (tiles--warc-huffman-lengths run-freqs 7)))
           (run-count (max 4 (1+ (cl-position-if
                                  (lambda (symbol) (> (aref run-lengths symbol) 0))
                                  tiles--warc-code-length-order :from-end t))))
           (fixed (nth 0 tiles--warc-fixed-codes))
           (cost (lambda (lengths distance-lengths)
                   (+ extra
                      (cl-loop for f across freqs for l across lengths sum (* f l))
                      (cl-loop for f across distance-freqs for l across distance-lengths
                               sum (* f l)))))
           (dynamic-cost (+ 17 (* 3 run-count)
                            (cl-loop for (symbol . _) in runs
                                     sum (+ (aref run-lengths symbol)
                                            (pcase symbol (16 2) (17 3) (18 7) (_ 0))))
                            (funcall cost lengths distance-lengths)))
           (fixed-cost (+ 3 (funcall cost fixed (nth 2 tiles--warc-fixed-codes))))
           (stored-cost (+ (* 8 (- end start))
                           (* 42 (max 1 (ceiling (- end start) 65535.0))))))
      (cond
       ((and (<= stored-cost fixed-cost) (<= stored-cost dynamic-cost))
        (tiles--warc-write-stored data start end final))
       ((<= fixed-cost dynamic-cost)
        (tiles--warc-put-bits (if final 1 0) 1)
        (tiles--warc-put-bits 1 2)
        (tiles--warc-write-symbols symbols from to fixed (nth 1 tiles--warc-fixed-codes)
                               (nth 2 tiles--warc-fixed-codes) (nth 3 tiles--warc-fixed-codes)))
       (t
        (let ((run-codes (tiles--warc-huffman-codes run-lengths)))
          (tiles--warc-put-bits (if final 1 0) 1)
          (tiles--warc-put-bits 2 2)
          (tiles--warc-put-bits (- lit-count 257) 5)
          (tiles--warc-put-bits (1- distance-count) 5)
          (tiles--warc-put-bits (- run-count 4) 4)
          (dotimes (i run-count)
            (tiles--warc-put-bits (aref run-lengths (aref tiles--warc-code-length-order i)) 3))
          (dolist (run runs)
            (let ((symbol (car run)))
              (tiles--warc-put-bits (aref run-codes symbol) (aref run-lengths symbol))
              (pcase symbol
                (16 (tiles--warc-put-bits (cdr run) 2))
                (17 (tiles--warc-put-bits (cdr run) 3))
                (18 (tiles--warc-put-bits (cdr run) 7)))))
          (tiles--warc-write-symbols symbols from to
                                 lengths (tiles--warc-huffman-codes lengths)
                                 distance-lengths
                                 (tiles--warc-huffman-codes distance-lengths))))))))

(defun tiles--warc-write-symbols (symbols from to lengths codes distance-lengths
                                      distance-codes)
  "Write SYMBOLS FROM to TO and an end of block with the given codes.
LENGTHS and CODES are the literal and length codes, DISTANCE-LENGTHS
and DISTANCE-CODES the distance codes."
  (let ((length-codes tiles--warc-length-codes)
        (distance-table tiles--warc-distance-codes))
    (cl-loop for k from from below to
             for symbol = (aref symbols k)
             do (if (< symbol 256)
                    (tiles--warc-put-bits (aref codes symbol) (aref lengths symbol))
                  (let* ((length (ash symbol -16))
                         (distance (logand symbol #xffff))
                         (code (aref length-codes length))
                         (distance-code (aref distance-table distance)))
                    (tiles--warc-put-bits (aref codes (+ 257 code)) (aref lengths (+ 257 code)))
                    (tiles--warc-put-bits (- length (aref tiles--warc-length-bases code))
                                      (aref tiles--warc-length-extra code))
                    (tiles--warc-put-bits (aref distance-codes distance-code)
                                      (aref distance-lengths distance-code))
                    (tiles--warc-put-bits (- distance (aref tiles--warc-distance-bases distance-code))
                                      (aref tiles--warc-distance-extra distance-code)))))
    (tiles--warc-put-bits (aref codes 256) (aref lengths 256))))

(defun tiles--warc-deflate (parts)
  "Insert at point the DEFLATE data of PARTS.
PARTS is a list of (DATA . COMPRESS), where DATA is a unibyte string
and COMPRESS is nil for data that would not get smaller, which is
stored as it is."
  (tiles--warc-deflate-tables)
  (let ((tiles--warc-bits 0)
        (tiles--warc-bit-count 0)
        (blocks nil))
    ;; Plan the blocks first, to know which one is the last.
    (dolist (part parts)
      (let* ((data (car part))
             (size (length data)))
        (cond
         ((zerop size))
         ((not (cdr part))
          (push (list 'stored data 0 size) blocks))
         (t
          (pcase-let ((`(,symbols . ,count) (tiles--warc-lz77 data))
                      (from 0)
                      (start 0))
            (while (< from count)
              (let ((to (min count (+ from tiles--warc-block-symbols)))
                    (end start))
                (cl-loop for k from from below to
                         for symbol = (aref symbols k)
                         do (setq end (+ end (if (< symbol 256) 1 (ash symbol -16)))))
                (push (list 'huffman data start end symbols from to) blocks)
                (setq from to
                      start end))))))))
    (if (not blocks)
        ;; An empty final block with fixed codes: only the end of block.
        (progn
          (tiles--warc-put-bits 1 1)
          (tiles--warc-put-bits 1 2)
          (tiles--warc-put-bits 0 7))
      (let ((last (car blocks)))
        (dolist (block (nreverse blocks))
          (pcase block
            (`(stored ,data ,start ,end)
             (tiles--warc-write-stored data start end (eq block last)))
            (`(huffman ,data ,start ,end ,symbols ,from ,to)
             (tiles--warc-write-huffman data symbols from to start end
                                    (eq block last)))))))
    (tiles--warc-align-bits)))

(defun tiles--warc-u32 (n)
  "Return N as four bytes, lowest first."
  (unibyte-string (logand n 255) (logand (ash n -8) 255)
                  (logand (ash n -16) 255) (logand (ash n -24) 255)))

(defun tiles--warc-gzip (parts)
  "Return PARTS compressed as one gzip member, as a unibyte string.
PARTS is a list of (DATA . COMPRESS), as for `tiles--warc-deflate'."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (unibyte-string #x1f #x8b 8 0 0 0 0 0 0 255))
    (tiles--warc-deflate parts)
    (let ((crc 0)
          (size 0))
      (dolist (part parts)
        (setq crc (tiles--warc-crc32 (car part) crc)
              size (+ size (length (car part)))))
      (insert (tiles--warc-u32 crc) (tiles--warc-u32 (logand size #xffffffff))))
    (buffer-string)))

;;;; Capturing

(defconst tiles--warc-max-redirects 10
  "Number of redirects followed when capturing a page.")

(defun tiles--warc-base32 (bytes)
  "Return the unibyte string BYTES in unpadded base32 (RFC 4648)."
  (let ((alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZ234567")
        (bits 0)
        (count 0)
        chars)
    (dotimes (i (length bytes))
      (setq bits (logior (ash bits 8) (aref bytes i))
            count (+ count 8))
      (while (>= count 5)
        (setq count (- count 5))
        (push (aref alphabet (logand (ash bits (- count)) 31)) chars))
      (setq bits (logand bits (1- (ash 1 count)))))
    (when (> count 0)
      (push (aref alphabet (logand (ash bits (- 5 count)) 31)) chars))
    (concat (nreverse chars))))

(defun tiles--warc-digest (data)
  "Return the digest of the unibyte string DATA, as written in WARC headers."
  (concat "sha1:" (tiles--warc-base32 (secure-hash 'sha1 data nil nil t))))

(defun tiles--warc-record-id ()
  "Return a new WARC record ID, made of a random UUID."
  (let ((bytes (append (secure-hash 'sha1 (format "%S %S %S" (random) (current-time)
                                                  (emacs-pid))
                                    nil nil t)
                       nil)))
    ;; Mark the UUID as a random one (version 4, RFC 4122 variant).
    (setf (nth 6 bytes) (logior #x40 (logand (nth 6 bytes) #x0f))
          (nth 8 bytes) (logior #x80 (logand (nth 8 bytes) #x3f)))
    (apply #'format
           "<urn:uuid:%02x%02x%02x%02x-%02x%02x-%02x%02x-%02x%02x-%02x%02x%02x%02x%02x%02x>"
           (take 16 bytes))))

(defun tiles--warc-capture-url (url)
  "Return URL in the form that is fetched and archived.
A URL without scheme is taken to be https.  The fragment is dropped,
the host name is IDNA-encoded and the rest percent-encoded.  Signal
a `user-error' if URL cannot be captured."
  (let ((url (string-trim url)))
    (when (string-empty-p url)
      (user-error "No URL given"))
    (unless (string-match-p "\\`[a-zA-Z][a-zA-Z0-9+.-]*:" url)
      (setq url (concat "https://" url)))
    (let ((parsed (url-generic-parse-url url)))
      (unless (member (url-type parsed) '("http" "https"))
        (user-error "Only http and https URLs can be captured: %s" url))
      (when (member (url-host parsed) '(nil ""))
        (user-error "No host name in %s" url))
      (setf (url-host parsed) (puny-encode-domain (url-host parsed))
            (url-target parsed) nil)
      (unless (string-prefix-p "/" (url-filename parsed))
        (setf (url-filename parsed) (concat "/" (url-filename parsed))))
      (url-encode-url (url-recreate-url parsed)))))

(defun tiles--warc-clipboard-texts ()
  "Return the text in the clipboard and the text at the head of the kill ring.
Either may be nil."
  (list (seq-some (lambda (type)
                    (ignore-errors (gui-get-selection 'CLIPBOARD type)))
                  '(UTF8_STRING STRING))
        (car kill-ring)))

(defun tiles--warc-clipboard-url ()
  "Return the URL in the clipboard, or at the head of the kill ring.
Return nil if neither holds a URL."
  (seq-some (lambda (text)
              (when (stringp text)
                (let ((text (string-trim (substring-no-properties text)))
                      (case-fold-search t))
                  (and (string-match-p "\\`https?://[^[:space:]]+\\'" text)
                       text))))
            (tiles--warc-clipboard-texts)))

(defun tiles--warc-read-capture-url ()
  "Read the URL of a page to capture, offering the one in the clipboard."
  (let ((default (tiles--warc-clipboard-url)))
    (read-string (format-prompt "Capture URL" default) nil nil default)))

(defun tiles--warc-capture-directory ()
  "Return the directory where new archives are saved."
  (file-name-as-directory
   (expand-file-name (or tiles-warc-capture-directory default-directory))))

(defun tiles--warc-capture-file-name (url)
  "Return the name of a new archive for the page at URL."
  (let* ((host (replace-regexp-in-string
                "[^[:alnum:].-]" "_" (url-host (url-generic-parse-url url))))
         (base (expand-file-name (concat host (format-time-string "-%Y%m%d-%H%M%S"))
                                 (tiles--warc-capture-directory)))
         (extension (if tiles-warc-capture-compress ".warc.gz" ".warc"))
         (file (concat base extension))
         (count 1))
    (while (file-exists-p file)
      (setq file (format "%s-%d%s" base (cl-incf count) extension)))
    file))

(defun tiles--warc-archive-format (file)
  "Return the format of the WARC FILE, `warc' or `gzip', or nil if not WARC."
  (let ((reader (tiles--warc-file-reader file)))
    (unwind-protect
        (pcase (tiles--warc-file-format reader)
          ('warc 'warc)
          ('gzip (and (tiles--warc-warc-start (car (tiles--warc-gunzip-peek reader 0)))
                      'gzip)))
      (kill-buffer (tiles--warc-reader-buffer reader)))))

(defun tiles--warc-check-capture-file (file url)
  "Return the file to save the page at URL in, when FILE was chosen.
Signal a `user-error' if FILE is not a WARC file, and ask before
adding to an existing archive."
  (let ((file (expand-file-name file)))
    (when (file-directory-p file)
      (setq file (expand-file-name
                  (file-name-nondirectory (tiles--warc-capture-file-name url)) file)))
    (when (and (file-exists-p file)
               (> (file-attribute-size (file-attributes file)) 0))
      (unless (tiles--warc-archive-format file)
        (user-error "%s is not a WARC file" (abbreviate-file-name file)))
      (unless (y-or-n-p (format "Add the page to %s? " (abbreviate-file-name file)))
        (user-error "Nothing captured")))
    file))

(defun tiles--warc-http-request (url &optional accept)
  "Return the HTTP request that fetches URL.
ACCEPT is the value of its Accept header, by default one asking for web
pages."
  (let ((parsed (url-generic-parse-url url)))
    (concat "GET " (url-filename parsed) " HTTP/1.1\r\n"
            "Host: " (url-host parsed)
            (if (url-portspec parsed) (format ":%d" (url-port parsed)) "") "\r\n"
            "User-Agent: " tiles-warc-capture-user-agent "\r\n"
            "Accept: " (or accept "text/html,application/xhtml+xml,*/*;q=0.8") "\r\n"
            ;; Compressed pages are smaller to fetch and to store.
            "Accept-Encoding: gzip\r\n"
            "Connection: close\r\n"
            "\r\n")))

(defun tiles--warc-chunks-complete-p ()
  "Check HTTP chunks from point through the terminating trailer line."
  (catch 'complete
    (while (looking-at "\\([0-9a-fA-F]+\\)\\(?:;[^\r\n]*\\)?\r?\n")
      (let ((size (string-to-number (match-string 1) 16)))
        (goto-char (match-end 0))
        (when (zerop size)
          (while (looking-at "[^\r\n]+\r?\n")
            (goto-char (match-end 0)))
          (throw 'complete (looking-at-p "\r?\n")))
        (when (> size (- (point-max) (point)))
          (throw 'complete nil))
        (forward-char size)
        (unless (looking-at "\r?\n") (throw 'complete nil))
        (goto-char (match-end 0))))))

(defun tiles--warc-response-complete-p (buffer &optional closed)
  "Return non-nil if BUFFER holds a complete HTTP response.
CLOSED means the connection ended.  Only unframed bodies may rely
on connection close alone to indicate completion."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (when (re-search-forward "\r?\n\r?\n" nil t)
        (let ((head (buffer-substring-no-properties (point-min) (point)))
              (body (- (point-max) (point)))
              (case-fold-search t))
          (cond
           ((string-match-p "\\`HTTP/[0-9.]+[ \t]+\\(?:204\\|304\\)" head) t)
           ((string-match-p "^transfer-encoding:.*chunked" head)
            ;; Scan the chunks only on close or a possible final blank line.
            (and (or closed
                     (save-excursion
                       (goto-char (point-max))
                       (looking-back "\n\r?\n" (max (point-min) (- (point) 3)))))
                 (tiles--warc-chunks-complete-p)))
           ((string-match "^content-length:[ \t]*\\([0-9]+\\)" head)
            (>= body (string-to-number (match-string 1 head))))
           (t closed)))))))

(defun tiles--warc-fetch-start (url callback &optional progress accept)
  "Start fetching URL in the background and return a function that stops it.
When the whole response has arrived, call CALLBACK with the exchange
with the server: a plist with :url, :date, :ip, :status, :location,
and :request and :response, the bytes sent and received.  If URL
cannot be fetched, call CALLBACK with an error message instead.  With
PROGRESS non-nil, report progress in the echo area.  ACCEPT is the
value of the request's Accept header (see `tiles--warc-http-request')."
  (let* ((parsed (url-generic-parse-url url))
         (https (equal (url-type parsed) "https"))
         (host (string-trim (url-host parsed) "\\[" "]"))
         (request (tiles--warc-http-request url accept))
         (buffer (tiles--warc-unibyte-buffer " *tiles-warc-capture*"))
         (date (current-time))
         (active (float-time))
         process timer ip done)
    (cl-labels
        ((stop ()
           ;; Stop fetching and return the bytes received.
           (setq done t)
           (when timer
             (cancel-timer timer))
           (when process
             (delete-process process))
           (prog1 (with-current-buffer buffer (buffer-string))
             (kill-buffer buffer)))
         (finish (&optional problem)
           ;; Call CALLBACK with the exchange, or with PROBLEM.
           (unless done
             (let ((response (stop)))
               (funcall
                callback
                (cond
                 (problem)
                 ((string-match "\\`HTTP/[0-9.]+[ \t]+\\([0-9][0-9][0-9]\\)" response)
                  (let ((status (string-to-number (match-string 1 response))))
                    (list :url url :date date :ip ip :status status
                          :location (and (<= 300 status 399)
                                         (tiles--warc-field (nth 1 (tiles--warc-split-http response))
                                                        "Location"))
                          :request request :response response)))
                 (t (format "No HTTP response from %s" host)))))))
         (receive (_process string)
           (with-current-buffer buffer
             (goto-char (point-max))
             (insert string))
           (setq active (float-time))
           (when progress
             (message "Fetching %s... %s" url (file-size-human-readable (buffer-size buffer))))
           (when (tiles--warc-response-complete-p buffer)
             (finish)))
         (sentinel (process event)
           (cond
            ((string-prefix-p "open" event)
             (let ((address (process-contact process :remote)))
               (when (vectorp address)
                 (setq ip (format-network-address address t))))
             (process-send-string process request))
            ((string-prefix-p "failed" event)
             (finish (format "Cannot connect to %s: %s" host (string-trim event))))
            ((and (not done) (not (process-live-p process)))
             (finish (unless (tiles--warc-response-complete-p buffer t)
                       (format "Incomplete HTTP response from %s" host))))))
         (check-activity ()
           (when (> (- (float-time) active) tiles-warc-capture-timeout)
             (finish (format "No data from %s for %d seconds"
                             url tiles-warc-capture-timeout)))))
      (let ((problem
             (if (and https (not (gnutls-available-p)))
                 "This Emacs has no GnuTLS support, so it cannot fetch https URLs"
               (when progress
                 (message "Connecting to %s..." host))
               (condition-case err
                   (progn
                     (setq process (open-network-stream "tiles-warc-capture" buffer host
                                                        (url-port parsed)
                                                        :type (if https 'tls 'plain)
                                                        :coding 'binary
                                                        :nowait t))
                     (set-process-query-on-exit-flag process nil)
                     (set-process-filter process #'receive)
                     (set-process-sentinel process #'sentinel)
                     (setq timer (run-at-time 0.25 0.25 #'check-activity))
                     nil)
                 (error (format "Cannot connect to %s: %s"
                                host (error-message-string err)))))))
        (when problem
          ;; Report it once the caller has the function that stops fetching.
          (run-at-time 0 nil #'finish problem)))
      (lambda ()
        (unless done
          (stop))))))

(defun tiles--warc-fetch-page-start (url callback &optional progress accept)
  "Start fetching URL in the background, following redirects.
Return a function that stops fetching.  Call CALLBACK with the list of
exchanges with the servers, as described in `tiles--warc-fetch-start', or
with an error message if the page cannot be fetched.  With PROGRESS
non-nil, report progress in the echo area.  Every request is sent with
ACCEPT as its Accept header (see `tiles--warc-http-request')."
  (let (seen exchanges stop)
    (cl-labels
        ((fetch (url)
           (cond
            ((member url seen)
             (funcall callback (format "Redirect loop at %s" url)))
            ((> (length seen) tiles--warc-max-redirects)
             (funcall callback (format "More than %d redirects from %s"
                                       tiles--warc-max-redirects (car (last seen)))))
            (t
             (push url seen)
             (setq stop (tiles--warc-fetch-start url #'fetched progress accept)))))
         (fetched (result)
           (if (stringp result)
               (funcall callback result)
             (push result exchanges)
             (let* ((location (plist-get result :location))
                    (next (and location
                               (tiles--warc-expand-url location (plist-get result :url)))))
               (cond
                ((not (and next (string-match-p "\\`https?://" next)))
                 (funcall callback (reverse exchanges)))
                ((setq next (ignore-error user-error (tiles--warc-capture-url next)))
                 (fetch next))
                (t
                 (funcall callback (format "Cannot follow the redirect to %s"
                                           location))))))))
      (fetch url)
      (lambda ()
        (funcall stop)))))

(defun tiles--warc-wait (start)
  "Call START with a callback, and return what the callback gets.
START starts a job in the background, which calls the callback with its
result, or with an error message, and returns a function that stops the
job.  Signal a `user-error' with the message if there is one.  The job
is stopped if waiting is interrupted."
  (let* ((result nil)
         (stop (funcall start (lambda (value) (setq result (list value))))))
    (unwind-protect
        (while (not result)
          (accept-process-output nil 0.1))
      (unless result
        (funcall stop)))
    (if (stringp (car result))
        (user-error "%s" (car result))
      (car result))))

(defun tiles--warc-fetch-page (url)
  "Fetch URL, following redirects, and return the list of exchanges.
Signal a `user-error' if the page cannot be fetched."
  (tiles--warc-wait (lambda (callback)
                  (tiles--warc-fetch-page-start url callback t))))

(defun tiles--warc-warc-record (fields block)
  "Return a WARC record with the header FIELDS and BLOCK.
FIELDS is an alist of header field names and values.  BLOCK is a
list of (DATA . COMPRESS), DATA being unibyte strings, and COMPRESS
nil for data that would not get smaller if compressed.  The record is
returned in the same form."
  `((,(encode-coding-string
       (concat "WARC/1.1\r\n"
               (mapconcat (lambda (field)
                            (concat (car field) ": " (cdr field) "\r\n"))
                          fields "")
               (format "Content-Length: %d\r\n\r\n"
                       (apply #'+ (mapcar (lambda (part) (length (car part))) block))))
       'utf-8)
     . t)
    ,@block
    ("\r\n\r\n" . t)))

(defun tiles--warc-compressible-p (headers)
  "Return non-nil if the body of an HTTP message with HEADERS may compress.
Bodies that are compressed already do not."
  (let ((encoding (downcase (string-trim (or (tiles--warc-field headers "Content-Encoding")
                                             ""))))
        (type (downcase (or (tiles--warc-field headers "Content-Type") ""))))
    (and (member encoding '("" "identity"))
         (not (and (tiles--warc-media-mime-p type)
                   (not (string-search "svg" type))))
         (not (string-match-p
               "\\`application/\\(?:zip\\|gzip\\|x-gzip\\|zstd\\|x-xz\\|x-bzip2\\|x-7z\\|pdf\\)"
               type)))))

(defun tiles--warc-http-parts (message)
  "Return the HTTP MESSAGE as a list of (DATA . COMPRESS).
The head is compressed, and the body when `tiles--warc-compressible-p'."
  (if (string-match "\r?\n\r?\n" message)
      (let ((body-start (match-end 0)))
        `((,(substring message 0 body-start) . t)
          (,(substring message body-start)
           . ,(tiles--warc-compressible-p
               (nth 1 (tiles--warc-split-http message))))))
    `((,message . t))))

(defun tiles--warc-warcinfo-record (file)
  "Return the record that describes the new archive FILE."
  (tiles--warc-warc-record
   `(("WARC-Type" . "warcinfo")
     ("WARC-Record-ID" . ,(tiles--warc-record-id))
     ("WARC-Date" . ,(format-time-string "%FT%TZ" nil t))
     ("WARC-Filename" . ,(file-name-nondirectory file))
     ("Content-Type" . "application/warc-fields"))
   `((,(encode-coding-string
        (format "software: warcel/%s (GNU Emacs %s)\r\nformat: WARC File Format 1.1\r\n"
                tiles--warc-version emacs-version)
        'utf-8)
      . t))))

(defun tiles--warc-exchange-records (exchange)
  "Return the response and request records of EXCHANGE."
  (let* ((date (format-time-string "%FT%TZ" (plist-get exchange :date) t))
         (url (plist-get exchange :url))
         (ip (plist-get exchange :ip))
         (request (plist-get exchange :request))
         (response (plist-get exchange :response))
         (response-id (tiles--warc-record-id))
         (payload (pcase-let ((`(,_ ,headers ,body) (tiles--warc-split-http response)))
                    ;; The payload is the body without its transfer coding.
                    (if (string-search "chunked"
                                       (downcase (or (tiles--warc-field headers
                                                                    "Transfer-Encoding")
                                                     "")))
                        (tiles--warc-dechunk body)
                      body))))
    (list (tiles--warc-warc-record
           `(("WARC-Type" . "response")
             ("WARC-Record-ID" . ,response-id)
             ("WARC-Date" . ,date)
             ("WARC-Target-URI" . ,url)
             ,@(and ip `(("WARC-IP-Address" . ,ip)))
             ("WARC-Block-Digest" . ,(tiles--warc-digest response))
             ("WARC-Payload-Digest" . ,(tiles--warc-digest payload))
             ("Content-Type" . "application/http; msgtype=response"))
           (tiles--warc-http-parts response))
          (tiles--warc-warc-record
           `(("WARC-Type" . "request")
             ("WARC-Record-ID" . ,(tiles--warc-record-id))
             ("WARC-Date" . ,date)
             ("WARC-Target-URI" . ,url)
             ("WARC-Concurrent-To" . ,response-id)
             ("WARC-Block-Digest" . ,(tiles--warc-digest request))
             ("Content-Type" . "application/http; msgtype=request"))
           (tiles--warc-http-parts request)))))

(defun tiles--warc-write-capture (file exchanges)
  "Add the records of EXCHANGES to the archive FILE, creating it if needed.
A new archive is compressed if FILE ends in .gz; records are added to
an existing archive in its own format."
  (make-directory (file-name-directory file) t)
  (tiles--with-writer-lock
   file (lambda () (tiles--warc-stage-capture file exchanges))))

(defun tiles--warc-stage-capture (file exchanges)
  "Stage EXCHANGES before replacing FILE so a failed append leaves it intact."
  (let* ((exists (file-exists-p file))
         (new (or (not exists) (zerop (file-attribute-size (file-attributes file)))))
         (compress (if new
                       (string-match-p "\\.gz\\'" file)
                     (eq (tiles--warc-archive-format file) 'gzip)))
         (records (append (and new (list (tiles--warc-warcinfo-record file)))
                          (mapcan #'tiles--warc-exchange-records exchanges))))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (dolist (record records)
        (if compress
            ;; One gzip member per record, as other tools write them.
            (insert (tiles--warc-gzip record))
          (dolist (part record)
            (insert (car part)))))
      (let ((coding-system-for-write 'no-conversion))
        (tiles--publish-file
         file exists
         (lambda (tmp)
           (unless new (copy-file file tmp t))
           (write-region nil nil tmp (not new) 'silent)))))))

;;;###autoload
(defun tiles-warc-capture (url &optional file)
  "Save the web page at URL in a WARC archive and show it.
Interactively, ask for URL, offering the URL in the clipboard.

The page goes to a new archive in `tiles-warc-capture-directory', named
after the host and the time, and is shown.  With a prefix argument,
ask for the archive FILE; the page is added to it if it already
exists, and the records of the archive are listed.

The page is saved with the redirects that lead to it, but without
its images, styles and scripts, which TILES does not show.  New
archives are compressed when `tiles-warc-capture-compress' is non-nil,
or when FILE ends in .gz."
  (interactive
   (let ((url (tiles--warc-capture-url (tiles--warc-read-capture-url))))
     (list url
           (and current-prefix-arg
                (let ((name (file-name-nondirectory (tiles--warc-capture-file-name url))))
                  (read-file-name "Save in archive: " (tiles--warc-capture-directory)
                                  nil nil name))))))
  (let* ((url (tiles--warc-capture-url url))
         (file (if file
                   (tiles--warc-check-capture-file file url)
                 (tiles--warc-capture-file-name url)))
         (exchanges (tiles--warc-fetch-page url))
         (last (car (last exchanges)))
         (status (plist-get last :status)))
    (tiles--warc-write-capture file exchanges)
    (when-let* ((buffer (tiles--warc-listing-buffer file)))
      (with-current-buffer buffer
        (revert-buffer)))
    (tiles-warc-open file)
    (when (derived-mode-p 'tiles-warc-mode)
      (tiles--warc-goto-uri (plist-get last :url)))
    (message "Saved %s in %s%s"
             (plist-get last :url) (abbreviate-file-name file)
             (if (<= 200 status 299) "" (format " (the server answered %d)" status)))
    file))

(defun tiles-warc-capture-in-background (url file &optional callback)
  "Save the web page at URL in a WARC archive, without waiting for it.
The page is fetched in the background and saved as `tiles-warc-capture'
saves it, with the redirects that lead to it.  FILE is the archive, or
a function that returns it: the function is called once the page has
been fetched, with its HTTP status code and its media type, such as
\"text/html\" (\"\" if the server gives none), and may return nil not to
save it.  A new archive is compressed if its name ends in .gz; pages
added to an existing archive keep its format.

When done, call CALLBACK, if non-nil, with three arguments: the archive
the page was saved in (nil if it was not saved), the status code, and
nil; or, if the page could not be fetched or saved, nil, the status
code if known, and an error message.  Nothing is shown.

Signal a `user-error' if URL is not an http or https URL.  Return a
function that stops the capture."
  (tiles--warc-fetch-page-start
   (tiles--warc-capture-url url)
   (lambda (result)
     (let (archive status problem)
       (if (stringp result)
           (setq problem result)
         (let* ((response (plist-get (car (last result)) :response))
                (type (downcase (string-trim
                                 (car (split-string
                                       (or (tiles--warc-field (nth 1 (tiles--warc-split-http response))
                                                          "Content-Type")
                                           "")
                                       ";"))))))
           (setq status (plist-get (car (last result)) :status))
           (condition-case err
               (when (setq archive (if (functionp file) (funcall file status type) file))
                 (tiles--warc-write-capture archive result))
             (error (setq archive nil
                          problem (error-message-string err))))))
       (when callback
         (funcall callback archive status problem))))))

(defun tiles-warc-canonical-url (url)
  "Return URL in the form that `tiles-warc-capture' fetches and archives.
The fragment is dropped, the host name IDNA-encoded and the rest
percent-encoded.  Return nil if URL is not an http or https URL."
  (ignore-error user-error
    (tiles--warc-capture-url url)))

(defun tiles-warc-archived-urls (file)
  "Return the URLs of the pages archived in the WARC FILE.
They are the target URIs of its response and resource records, so they
include the redirects that led to a page, in the form given by
`tiles-warc-canonical-url' for pages saved by TILES."
  (let ((inhibit-message t)
        (message-log-max nil))
    (delete-dups
     (delq nil (mapcar (lambda (record)
                         (and (member (tiles-warc-record-type record) '("response" "resource"))
                              (tiles-warc-record-uri record)))
                       (tiles-warc-archive-records (tiles-warc-read-archive file)))))))

;;;; Visiting compressed archives

;; Emacs visits compressed files with `jka-compr', which runs the gzip
;; program, and would stop after the first gzip member if it used zlib
;; instead.  This file name handler reads .warc.gz files with zlib,
;; member after member.  It only handles the insertion of .warc.gz
;; files, and is only installed while `tiles-archive-urls' is on.

(defun tiles--warc-gunzip-file (file)
  "Return a unibyte buffer holding all the decompressed gzip members of FILE.
Return nil if FILE does not start with a gzip member."
  (let ((reader (tiles--warc-file-reader file))
        (offset 0)
        data)
    (unwind-protect
        (when (eq (tiles--warc-file-format reader) 'gzip)
          (setq data (tiles--warc-unibyte-buffer " *tiles-warc-gunzip*"))
          (while (< offset (tiles--warc-reader-size reader))
            (pcase-let ((`(,end ,_ ,_ ,member) (tiles--warc-gzip-member-end reader offset nil)))
              (tiles--warc-append-member data file offset end member)
              (setq offset end)))
          data)
      (kill-buffer (tiles--warc-reader-buffer reader)))))

(defun tiles--warc-insert-gzip-file (file &optional visit beg end replace)
  "Insert the decompressed contents of the gzip FILE.
VISIT, BEG, END and REPLACE are as for `insert-file-contents'."
  (barf-if-buffer-read-only)
  (when (and visit (or beg end))
    (error "Attempt to visit less than an entire file"))
  (let* ((filename (expand-file-name file))
         (data (tiles--warc-gunzip-file filename))
         size)
    (if (not data)
        ;; Not gzip data after all: let the other handlers try.
        (let ((inhibit-file-name-handlers
               (cons 'tiles-warc-file-handler
                     (and (eq inhibit-file-name-operation 'insert-file-contents)
                          inhibit-file-name-handlers)))
              (inhibit-file-name-operation 'insert-file-contents))
          (insert-file-contents file visit beg end replace))
      (unwind-protect
          (with-current-buffer data
            (when end
              (delete-region (min (1+ end) (point-max)) (point-max)))
            (when beg
              (delete-region (point-min) (min (1+ beg) (point-max))))
            (setq size (buffer-size)))
        (when replace
          (delete-region (point-min) (point-max)))
        (let ((start (point))
              ;; Inserting into a visited buffer would lock the file.
              (buffer-file-name (if visit nil buffer-file-name)))
          (insert-buffer-substring data)
          (goto-char start))
        (kill-buffer data))
      (decode-coding-inserted-region (point) (+ (point) size) filename
                                     visit beg end replace)
      (when visit
        (unlock-buffer)
        (setq buffer-file-name filename)
        ;; Saving compresses the file again, as `jka-compr' does.
        (when (boundp 'jka-compr-really-do-compress)
          (setq jka-compr-really-do-compress t))
        (set-visited-file-modtime))
      (list filename size))))


;;;; Opening WARC files

;; Installed while `tiles-archive-urls' is on, and removed when it is
;; turned off: see `tiles--warc-setup'.

(defun tiles-warc-file-handler (operation &rest args)
  "Read .warc.gz files with the zlib built into Emacs.
This file name handler takes over from `jka-compr', which runs the
gzip program, when a .warc.gz file is inserted.  It applies OPERATION
to ARGS as usual in all other cases."
  (if (and (eq operation 'insert-file-contents)
           (string-match-p "\\.warc\\.gz\\'" (car args))
           ;; `insert-file-contents-literally' does not decompress.
           (not (and (eq inhibit-file-name-operation 'insert-file-contents)
                     (memq 'jka-compr-handler inhibit-file-name-handlers)))
           (fboundp 'zlib-available-p)
           (zlib-available-p))
      (apply #'tiles--warc-insert-gzip-file args)
    (let ((inhibit-file-name-handlers
           (cons 'tiles-warc-file-handler
                 (and (eq inhibit-file-name-operation operation)
                      inhibit-file-name-handlers)))
          (inhibit-file-name-operation operation))
      (apply operation args))))
(put 'tiles-warc-file-handler 'operations '(insert-file-contents))

(defun tiles-warc-dired-find-file ()
  "In Dired, show the WARC file at point with `tiles-warc-open'.
Visit other files with `dired-find-file'.  While `tiles-archive-urls'
is on, this command replaces `dired-find-file' in Dired, so that RET
opens WARC files this way."
  (interactive nil dired-mode)
  (let ((file (dired-get-file-for-visit)))
    (if (and (string-match-p "\\.warc\\(?:\\.gz\\)?\\'" file)
             (file-regular-p file))
        (tiles-warc-open file)
      (dired-find-file))))

(defconst tiles--warc-file-handler-entry '("gz\\'" . tiles-warc-file-handler)
  "The entry of `file-name-handler-alist' that reads .warc.gz files.
The handler whose match starts last wins: this one matches after the
dot that the `jka-compr' handler matches.")

(defconst tiles--warc-auto-mode-entry '("\\.warc\\'" . tiles-warc-visit)
  "The entry of `auto-mode-alist' that shows the WARC files visited.")

(defvar tiles--warc-dired-previous nil
  "Remapping of `dired-find-file' in effect before archiving was enabled.")

(defun tiles--warc-dired-setup (on)
  "Install the WARC opener in Dired if ON, or restore the previous remap."
  (let* ((key "<remap> <dired-find-file>")
         (binding (keymap-lookup dired-mode-map key)))
    (cond
     ((and on (not (eq binding #'tiles-warc-dired-find-file)))
      (setq tiles--warc-dired-previous binding)
      (keymap-set dired-mode-map key #'tiles-warc-dired-find-file))
     ((not on)
      (when (eq binding #'tiles-warc-dired-find-file)
        (if tiles--warc-dired-previous
            (keymap-set dired-mode-map key tiles--warc-dired-previous)
          (keymap-unset dired-mode-map key t)))
      (setq tiles--warc-dired-previous nil)))))

(defun tiles--warc-setup (on)
  "Set up how Emacs opens WARC files if ON, otherwise undo it.
That is: visiting a .warc file shows it with `tiles-warc-visit',
.warc.gz files are read with the zlib built into Emacs, and RET in
Dired opens WARC files with `tiles-warc-open'.  It follows
`tiles-archive-urls', see `tiles--archive-urls-watcher'."
  (if on
      (progn
        (add-to-list 'file-name-handler-alist tiles--warc-file-handler-entry)
        (add-to-list 'auto-mode-alist tiles--warc-auto-mode-entry))
    (setq file-name-handler-alist (delete tiles--warc-file-handler-entry
                                          file-name-handler-alist)
          auto-mode-alist (delete tiles--warc-auto-mode-entry auto-mode-alist)))
  (when (featurep 'dired)
    (tiles--warc-dired-setup on)))

;; Dired loaded later is set up as `tiles-archive-urls' says by then.
(with-eval-after-load 'dired
  (when (fboundp 'tiles--warc-dired-setup)
    (tiles--warc-dired-setup tiles-archive-urls)))

(defun tiles--archive-urls-watcher (_symbol newval operation _where)
  "Follow a new value of `tiles-archive-urls' with `tiles--warc-setup'.
For `add-variable-watcher': NEWVAL is the new value and OPERATION the
kind of change.  It runs for `setq' as well as for Customize, so a
plain (setq tiles-archive-urls t) is enough to turn archiving on."
  (unless (eq operation 'defvaralias)
    (tiles--warc-setup newval)))

(add-variable-watcher 'tiles-archive-urls #'tiles--archive-urls-watcher)
;; Also when it was set before TILES was loaded.
(when tiles-archive-urls
  (tiles--warc-setup t))

;; Read the notes in the background once Emacs is idle (`tiles-preload'),
;; after the init file when TILES is loaded from it, so that settings
;; made after loading TILES apply.
(if after-init-time
    (tiles--preload-schedule)
  (add-hook 'after-init-hook #'tiles--preload-schedule))

(defun tiles-unload-function ()
  "Undo TILES integrations before Emacs unloads the package."
  (when tiles--archive-current
    (user-error "A TILES archive is in progress.  Wait for it to finish before unloading"))
  ;; Remove generated text before removing the hook that excludes it
  ;; from saves.  Keep the note buffers and any unsaved edits alive.
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (or tiles--archive-list tiles--similar-region)
        (tiles--archive-list-remove))
      (when (and (local-variable-p 'font-lock-keywords)
                 (assq 'tiles--tag-line-matcher font-lock-keywords))
        (font-lock-remove-keywords nil tiles--tag-line-keywords))))
  (tiles--preload-cancel)
  (tiles--stop-file-watch)
  (tiles--save-disk-cache)
  (maphash (lambda (_file timer) (cancel-timer timer)) tiles--archive-scan-timers)
  (remove-variable-watcher 'tiles-archive-urls #'tiles--archive-urls-watcher)
  (tiles--warc-setup nil)
  (remove-hook 'write-region-annotate-functions #'tiles--archive-list-annotate)
  (remove-hook 'org-export-before-processing-functions #'tiles--prepare-export)
  (advice-remove 'org-export-async-start #'tiles--async-export)
  ;; Installed packages retain the menu and autoloadable block writers.
  (unless (featurep 'tiles-autoloads)
    (dolist (type '("tiles-notes" "tiles-files"))
      (setq org-dynamic-block-alist (assoc-delete-all type org-dynamic-block-alist))))
  nil)

;;; Keybindings

;;;###autoload
(defvar tiles-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "m") #'tiles-show-notes)
    (define-key map (kbd "n") #'tiles-new)
    (define-key map (kbd "q") #'tiles-quick)
    (define-key map (kbd "y") #'tiles-yank)
    (define-key map (kbd "t") #'tiles-tag-search)
    (define-key map (kbd "k") #'tiles-keyword-search)
    map)
  "Prefix map for TILES commands, suitable for binding to `C-c m'.")

;; To bind the command map, add to your init.el:
;; (global-set-key (kbd "C-c m") tiles-command-map)

(provide 'tiles)
;;; tiles.el ends here
