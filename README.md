# Tagged Instant Lightweight Emacs Snippets (TILES)

TILES is an Emacs package for taking quick, title-less notes. 

Each note (or *tile*, if you will) is a single paragraph stored in its own org file, organized through tags and bold keywords rather than hierarchies. TILES tries to keep it simple: there are no dependencies (except for Emacs, version 29.1 at least), no links between notes (except the [Org Mode](https://orgmode.org/org.html) syntax), no backlinks, no graphs, no database; every note is a paragraph in its own text file.

I created this package because I wanted a note taking system with the following features:

- focus on one paragraph (like [Logseq](https://logseq.com)): one paragraph = one note;
- offers a bird's-eye view (quick preview) of recent notes (similar to [Howm](https://kaorahi.github.io/howm));
- quick note preview, quick note edit;
- color coding depending on the note's age (sort of like [Howm](https://kaorahi.github.io/howm), but not really);
- title-less, to reduce friction (why having to stop the thought process to create a title that's never used afterwards?);
- can use the Dynamic Block features in Org Mode (like [Denote](https://protesilaos.com/emacs/denote) and [Denote Org](https://protesilaos.com/emacs/denote-org), ideal if you want to use your notes to create other documents;
- can stitch notes together, after applying a search filter (like [Howm](https://kaorahi.github.io/howm), ideal if you want to use your notes to create other documents;
- uses tags for hierarchy but also uses bold keywords (extracted automatically from words that are marked as bold);
- can have follow-up text inside a note (and *undertile*, if you will), a kind of a meta-content (a private content inside a note), which is a paragraph prefixed with '&&' hidden everywhere (not exported with Dynamic Blocks actions) except expanded view in the dashboard and, of course, in note editing buffer;
- search after tags and/or keywords only (who really wants to search for anything else?);
- no external dependencies needed except at least version 29.1 of Emacs and Org Mode (built-in);
- uses [Org Mode](https://orgmode.org/org.html) format for bold, italic, links, in-line footnotes;

## Screenshots

Dashboard for TILES, default view:
<img width="1440" height="900" alt="Dashboard for TILES, default view" src="https://github.com/user-attachments/assets/fd944044-9d47-48e7-87af-d273bfe05a8f" />

Dashboard with Org Mode markup toggled on (notice the red `&` character in front of a note, meaning there's some meta content there
<img width="1440" height="900" alt="Dashboard with Org Mode markup toggled on" src="https://github.com/user-attachments/assets/7930165f-0b0c-47ce-b2a7-eb27c4801455" />

A regular note, expanded to reveal the keywoards:
<img width="1440" height="900" alt="Screenshot 2026-02-09 at 14 14 41" src="https://github.com/user-attachments/assets/438a2cca-7e8f-48df-a686-39df4b2841f5" />

A note with meta-content, expanded to reveal the meta-content (meta-content is not exported, nor visible with stitching):
<img width="1440" height="900" alt="Screenshot 2026-02-09 at 14 14 56" src="https://github.com/user-attachments/assets/1bf187fe-dfec-4ca8-b44a-8b3082c5a05e" />

An example of a regular note, no title, Org Mode markup, tags on the last line (mandatory by default but can be disabled, see `tiles-tag-mode` below):
<img width="1440" height="900" alt="A regular note" src="docs/regular-note.png" />

An example of a note with meta-content, added after main content, prefixed with `&&`:
<img width="1440" height="900" alt="A note with meta-content" src="docs/regular-note-meta.png" />

The result of stitching all notes sharing the same keyword ("Falcon 9" in this case):
<img width="1440" height="900" alt="Screenshot 2026-02-09 at 14 25 23" src="https://github.com/user-attachments/assets/4e7c94d7-a6f8-4c23-ad79-298cf0a3717c" />

If you're wondering about the font I'm using inside my Emacs, it's [TX-02 Berkeley Mono 18 Medium Condensed](https://usgraphics.com/products/berkeley-mono).  

## Note format

Each note is a file named `TYYYYMMDDHHMMSS.org` (T followed by a timestamp up to seconds) and stored in a predefined folder:

```
The Mars Sample Return (*MSR*) mission involved
a collaboration between *NASA* and *ESA* to 
retrieve samples collected by the *Perseverance* 
rover[fn:: Launched in July 2020].

space/mars
```

- Content: paragraph(s) with full org-mode formatting (`*bold*`, `/italic/`, `[[links]]`, inline footnotes);
- Optional private paragraphs prefixed with `&&` (see [Private paragraphs](#private-paragraphs) below);
- Blank line separator after the content;
- Last non-empty line: tags separated by `/` (always parsed as the tag line); tags are mandatory by default, but can be disabled;
- Bold words (`*word*`) double as searchable keywords (optional);
- Multi-paragraph notes are supported but discouraged; the parser always takes the last non-empty line as tags.

## Installation

### From GitHub (Emacs 29+)

Emacs 29 introduced `package-vc-install`, which can install packages directly from GitHub:

```elisp
(package-vc-install "https://github.com/ctanas/tiles")
```

Then add to your config:

```elisp
(require 'tiles)
```

### Manual

Clone the repository and add to your load path:

```elisp
(add-to-list 'load-path "/path/to/tiles")
(require 'tiles)
```

Set your notes directory (default `~/notes/tiles/`):

```elisp
(setq tiles-directory "~/notes/tiles/")
```

## Usage

### Global keybindings

All commands are under the `C-c m` prefix:

| Key       | Command                | Description                    |
|-----------|------------------------|--------------------------------|
| `C-c m m` | `tiles-show-notes`     | Open dashboard                 |
| `C-c m n` | `tiles-new`            | Create a new note (buffer)     |
| `C-c m q` | `tiles-quick`          | Quick capture via minibuffer   |
| `C-c m y` | `tiles-yank`           | Quick capture from clipboard   |
| `C-c m t` | `tiles-tag-search`     | Search by tags                 |
| `C-c m k` | `tiles-keyword-search` | Search by keywords             |

### Dashboard

`C-c m m` launches the dashboard, which displays a chronological list of all notes. Each entry shows color-coded timestamps (showing hours and minutes to save space), inline previews, tags, and keywords. Timestamps are color-coded: green for today, darker green for recent (< 2 weeks), faded grey for older notes. The selection highlight is Lufthansa yellow. While the dashboard displays truncated timestamps for brevity, the actual filenames include timestamps down to the second level, allowing you to create multiple notes within the same minute without conflicts.

```
  *T*agged *I*nstant *L*ightweight *E*macs *S*nippets (TILES), v0.7 | 42 notes | loaded in 0.023s
  ════════════════════════════════════════════════════════════════════════
  [SPC] view, [RET] open, [TAB] expand, [f] format, [d] chg date, [u] touch, [0] stitch, [D] delete, [g] refresh, [+] more, [q] quit
  [t] filter tag, [k] filter keyword, [F] exclude tags, [T] list tags, [K] list keywords, [c] clr search, [C] clr excl, [l] new tile
  7 days until New Moon: Mon, 17 February 2026
  ──────────────────────────────────────────────────────────────────────

  2026-02-06 08:12  Hello world, I'm the first tile!  meta/test
  2026-02-06 08:12  This note is ready for production  meta/prod
```

Dashboard keybindings:

| Key       | Action                                        |
|-----------|-----------------------------------------------|
| `n/p`     | Navigate notes                                |
| `SPC`     | Open editable preview split (follows cursor)  |
| `RET`     | Open note file                                |
| `M-RET`   | Open note file read-only                      |
| `TAB`     | Toggle expanded view (private &&, keywords, stats) |
| `M-up`    | Move selected note up                         |
| `M-down`  | Move selected note down                       |
| `d`       | Change note date/timestamp (renames file)     |
| `u`       | Touch (update timestamp to now)               |
| `w`       | Copy note content to the kill ring (verbatim, markup preserved) |
| `W`       | Copy note content to the kill ring as plain text (markup stripped) |
| `a`       | Attach a file to the note (`tiles-attach`)    |
| `D`       | Delete note (with confirmation)               |
| `t`       | Filter displayed notes by tag                 |
| `k`       | Filter displayed notes by keyword             |
| `T`       | List all tags                                 |
| `K`       | List all keywords                             |
| `F`       | Exclude tags (hide notes with these tags)     |
| `c`       | Clear search filter (keeps exclusion)         |
| `C`       | Clear tag exclusion (keeps search filter)     |
| `f`       | Toggle raw preview (strip org formatting)     |
| `+`       | Load next batch of notes                      |
| `0`       | Stitch displayed notes into flowing view      |
| `l`       | New note (same as `C-c m n`)                  |
| `g`       | Refresh                                       |
| `G`       | Rescan all notes from disk (`tiles-rescan`)   |
| `q`       | Quit                                          |

### Listing all tags and keywords

`M-x tiles-list-tags` (or `T` in the dashboard) displays all unique tags with occurrence counts, sorted alphabetically. `M-x tiles-list-keywords` (or `K`) does the same for bold keywords. In both buffers, items that appear in both sets are shown in **bold**. Press `RET` to filter the dashboard by the selected item.

Sorting: `a` sorts alphabetically (a-z), `o` sorts by occurrence (high to low), `d` toggles ascending/descending.

In either list, press `R` to rename the tag or keyword on the current line across all notes. You'll be prompted for a new name; for keywords every bold occurrence (`*old*`) is replaced, and for tags the entry is updated in every tag line that contains it. Hyphen normalization is respected on the keyword side, so `*Falcon-9*` is found when renaming "Falcon 9". Tag rename also respects `tiles-tag-mode`: in restricted mode the new name must be in the allowed list, and in `required-one-of` mode renaming a required tag away from the required list prompts for confirmation.

### Tag exclusion

Press `F` in the dashboard to exclude notes by tag. Enter one or more space-separated tags and any note carrying those tags will be hidden. The exclusion filter works independently from the search filter (`t`/`k`): you can exclude some tags, then search within the remaining notes. `c` clears only the search filter (keeping the exclusion), while `C` clears only the exclusion (keeping the search filter). The dashboard title shows the active exclusion (e.g., `| excluding: journal draft`).

### Tag search syntax

Tag queries use `/` for **AND** and SPC for **OR**:

| Query              | Meaning                                    |
|--------------------|--------------------------------------------|
| `b218/lx2026`      | Notes with **both** `b218` and `lx2026`    |
| `b218 misc`        | Notes with **either** `b218` or `misc`     |
| `b218/lx2026 misc` | (`b218` AND `lx2026`) OR `misc`            |

This syntax applies everywhere: `tiles-tag-search`, dashboard filter (`t`), and dynamic block `:tags` parameter.

### Keyword search syntax

Keyword queries use the same AND/OR grammar as tag search, plus `!` for negation:

| Operator           | Meaning                                            |
|--------------------|----------------------------------------------------|
| space              | OR (any group matches)                             |
| `/`                | AND (all terms in the group must match)            |
| `!` (prefix)       | NOT (the keyword must not be present)              |

| Query              | Meaning                                            |
|--------------------|----------------------------------------------------|
| `emacs`            | Notes with `emacs` as a bold keyword               |
| `emacs lisp`       | Notes with **either** `emacs` or `lisp`            |
| `emacs/lisp`       | Notes with **both** `emacs` and `lisp`             |
| `emacs/!lisp`      | Notes with `emacs` but **not** `lisp`              |
| `emacs/lisp misc`  | (`emacs` AND `lisp`) OR `misc`                     |

Keywords are the `*bold*` words extracted from note content. Hyphens in keywords are normalized to spaces for matching and display — `*Falcon-9*` and `*Falcon 9*` are treated as the same keyword ("Falcon 9") — but the note content itself is never modified. This syntax applies to `tiles-keyword-search`, dashboard filter (`k`), and dynamic block `:keywords` parameter.

### Search views

Tag and keyword searches (`C-c m t` / `C-c m k`) open a **two-panel view**: results list on top, live preview below.

| Key   | Action                          |
|-------|---------------------------------|
| `n/p` | Navigate results                |
| `RET` | Open note file                  |
| `SPC` | Toggle to stitched view         |
| `r`   | Refine search (new query)       |
| `t/k` | Switch to tag/keyword search    |
| `q`   | Quit                            |

### Stitched view

Press `SPC` from the search view to enter the **stitched view**: all matching notes concatenated into a single flowing org buffer, stripped of tag lines and private (`&&`) paragraphs, in inverse chronological order. This is useful for reading related notes as continuous prose or if you want to include multiple related notes into another document, like a newsletter.

| Key     | Action                            |
|---------|-----------------------------------|
| `n/p`   | Jump between note boundaries      |
| `RET/e` | Open the source file at point (with focus mode) |
| `SPC`   | Toggle back to two-panel view     |
| `r`     | Refine search                     |
| `q`     | Quit                              |

### Capturing notes

`C-c m n` opens a capture buffer. Write your paragraph, add a blank line, then your tags. Press `C-c C-c` to save, `C-c C-k` to cancel. While keywords are not mandatory, tags are (by default), so if the user forgets to add tags, it will be asked to do so. The tag line (last line) is displayed in red using the `tiles-tags` face, matching the tag color in the dashboard.

Inside the capture buffer, `C-c m t` (`tiles-insert-tag`) inserts a tag at point using minibuffer completion:
- **Unrestricted mode**: suggests all tags found in existing notes (free input allowed).
- **Restricted mode**: completes from the allowed list with `require-match` enforced.
- **Required-one-of mode**: suggests the required tags (free input still allowed).
- **Inhibit mode**: displays a message explaining that tags are disabled and how to re-enable them.

Outside a capture buffer, `C-c m t` continues to run `tiles-tag-search` as usual.

For faster capture, `C-c m q` prompts for content and tags directly in the minibuffer. `C-c m y` does the same but pre-fills the content from the clipboard (kill ring), which you can edit before confirming.

### Private paragraphs

Any paragraph in a note that starts with `&&` is treated as private. Private paragraphs are hidden from dashboard previews, stitched views, search panels, and dynamic blocks. They are only visible in two places: when expanding a note with `TAB` in the dashboard, and when editing the file directly.

This is useful for keeping personal annotations, reminders, or context that you don't want surfacing in exports or shared views. `M-x tiles-attach-doi` adds a DOI's reference to a note this way (see [Adding a reference from a DOI](#adding-a-reference-from-a-doi)).

```
The Mars Sample Return (*MSR*) mission involved
a collaboration between *NASA* and *ESA*.

&& Personal note: double-check the timeline
with the ESA press release from January.

space/mars
```

In the example above, the `&&` paragraph will not appear in previews or stitched output, but pressing `TAB` on this note in the dashboard will reveal it in the expanded area.

When formatted preview is on (i.e., `tiles-preview-raw` is nil), notes containing private paragraphs display a red `&` indicator right before the preview text in the dashboard, so you can tell at a glance which notes have hidden content.

### Focus mode

Focus mode centers the buffer content with approximately 80-character line width (using window margins, similar to olivetti-mode) and adds visual padding at the top. No hyphens or hard wraps — just soft word wrap via `visual-line-mode`. The padding is purely visual and is never saved to the file.

Focus mode is enabled by default when creating new notes. You can also toggle it manually with `M-x tiles-focus-mode` in any capture buffer.

To disable focus mode by default:

```elisp
(setq tiles-focus-default nil)
```

### Similar notes (read-only view)

Open a note read-only with `M-RET` from the dashboard. In a read-only tile buffer:

| Key | Action                                                  |
|-----|---------------------------------------------------------|
| `m` | Toggle a list of the most similar notes at end of buffer |
| `q` | Close the read-only buffer                              |

Similarity is scored with TF-IDF over shared content tokens. Tokens that are `*bold*` in the current note (i.e. its keywords) get a `tiles-similar-keyword-weight` boost (default `3.0`), so they dominate ranking — but plain content overlap is enough to surface a match on its own. Common words self-downweight via IDF; no stopword list is needed.

The number of results shown is controlled by `tiles-similar-count` (default `5`). Press `m` again to hide the block. Each result is rendered as its content followed by a blank line; the original note's tag line keeps its red color, the appended candidates do not.

### Updating a note's timestamp

While editing a note, `M-x tiles-touch` updates the file's timestamp to the current time and renames the file accordingly. Asks for confirmation before proceeding. Useful for bumping a note to the top of the chronological list after editing.

### Archiving linked pages (optional)

TILES can keep a copy of every web page a note links to, so the note still makes sense when the page changes or disappears. This is **off by default**: until you turn it on, nothing is downloaded, no archive list is shown under your notes, and Emacs opens WARC files as it opens any other file.

**Turning it on.** Add this line to your init file, before or after `(require 'tiles)`:

```elisp
(setq tiles-archive-urls t)
```

and, optionally, the sites and the kinds of files you never want archived (both explained below):

```elisp
(setq tiles-archive-exclude-hosts '("example.com"))
(setq tiles-archive-exclude-file-types '("pdf"))
```

You can also turn it on in a running Emacs, with `M-x customize-variable RET tiles-archive-urls` or by evaluating the `setq` line above. To turn it off, set it back to `nil`: no more pages are downloaded and the lists are no longer shown, but the archives already made stay in `warc/` and come back if you turn it on again.

Nothing else needs installing: TILES reads and writes WARC archives itself, with the zlib and libxml2 support built into most Emacs builds (check with `(zlib-available-p)` and `(libxml-available-p)`).

**How it works.** Each time a note is saved (from capture, quick capture, or by editing it), the `http` and `https` links in it that are not archived yet are downloaded in the background, one WARC file per link, and saved next to your notes:

```
tiles/
├── 2026/09/T20260924101500.org
└── warc/2026/09/
    ├── T20260924101500a.warc.gz
    └── T20260924101500b.warc.gz
```

The `warc/` folder mirrors the note folders, and each archive is named after its note with a letter added (`a`, `b`, … `z`, then `aa`, `ab`, …), in the order the links appear. When you add a link to a note later, only the new link is downloaded. Notes changed outside Emacs, for example on another device and brought over by sync, are checked for new links too, a minute after the change; this uses the file watches of `tiles-watch-files`, which start a few seconds after Emacs starts (see `tiles-preload`), or, with `tiles-preload` set to `nil`, once you open the dashboard or search in a session. Pages that could not be downloaded, or that the server answered with an error, are tried again the next time the note is saved; to try them again without changing the note, run `M-x tiles-archive-links` in the note's buffer or on its line in the dashboard (if the note has unsaved changes, it offers to save them first). When a note's date changes (`u`, `d`, `M-x tiles-touch`), its archives are renamed with it; deleting a note keeps its archives.

Only links to web pages count: local links such as `[[/r/rachete]]` are left alone, and so are links to the hosts in `tiles-archive-exclude-hosts` and their subdomains, e.g. `(setq tiles-archive-exclude-hosts '("example.com"))`. Links in `&&` private paragraphs are archived too.

To leave out some kinds of files, such as large PDFs, list their extensions: `(setq tiles-archive-exclude-file-types '("pdf"))`. Links whose URL ends in `.pdf` are then not downloaded at all, and a link that turns out to lead to a PDF anyway is not saved, nor downloaded again during the Emacs session.

Downloads start once Emacs has been idle for a second and run one at a time. When the links of a note are done, the echo area sums them up in one line, with the reason for each link that could not be archived (the HTTP status, `PDF`, `cannot connect`, `timed out`…):

```
Tiles: note 2026-09-24 10:15: 3 of 4 links archived; not archived: www.science.org (403)
```

The details of each link are in the `*Messages*` buffer.

When you open a note that has archives, they are listed below its tag line:

```
misc/luna

URL: www.nasa.gov/news-release/nasa-to-cover-progress-96-spacecraft-launch-docking
URL: arstechnica.com/space/2026/09/europe-will-go-it-alone-on-venus-mission
```

Each address stays on one line: a longer one is cut to the width of the window, ending in `…` (hover over it to see it whole). Move to a line and press `RET` (or click it) to see the archived page, in a read-only buffer: only its title and text, without the menus, headers, footers and sidebars around them (`R` switches to the whole page and back); `q` closes it and brings the note back. The list cannot be edited, is never saved into the note, and is updated when a new archive is made. Nothing about archives ends up in exports: dynamic blocks read the note files, and an Org export of a note's buffer leaves the list out.

**Archiving a page without linking to it.** `M-x tiles-attach-url`, in a note's buffer or on a note in the dashboard, asks for a URL (offering the one in the clipboard) and archives that page with the note, without adding the URL to the note's text. The page is saved in `warc/` as the note's linked pages are, named after the note with the next letter, and listed below the note on a `URL:` line like them; the download runs in the background, and the echo area says when it is done. Since the URL is not in the note, a page that could not be downloaded is not tried again when the note is saved: run the command again. A page the note already has is not downloaded twice, and the sites and file types excluded from archiving are refused. Like the rest of archiving, it needs `tiles-archive-urls` on.

Notes you already have are archived the next time you save them. To archive all of them at once, run the script in `scripts/` from a terminal, with the same exclusions; `--dry-run` lists the links first without downloading anything:

```sh
scripts/tiles-archive-existing.el --notes ~/notes/tiles --exclude example.com --exclude-type pdf --dry-run
scripts/tiles-archive-existing.el --notes ~/notes/tiles --exclude example.com --exclude-type pdf
```

It skips the links archived already, so it can be stopped and run again, and it lists at the end the links it could not archive. It turns archiving on by itself, so it works whatever your init file says.

### Viewing and capturing web archives

The archives are standard WARC files, which other WARC tools read as well, and TILES has its own viewer for them. `RET` on an address below a note opens it; `M-x tiles-warc-open` asks for any `.warc` or `.warc.gz` file. While archiving is on, visiting a WARC file with `C-x C-f`, or `RET` on one in Dired, opens it in the viewer too, and `.warc.gz` files are read with Emacs's own zlib (otherwise Emacs runs the `gzip` program to read them, as it does for other compressed files).

Scripts, styles, images, video, audio, frames and form controls are removed before a page is shown, so viewing a page never runs code or fetches anything from the network.

An archive that holds a single page, as those of your notes do, opens on that page; other archives open on the list of their records. In a page, `^` lists the records of the archive, and `C-u M-x tiles-warc-open` lists them straight away. For large archives, `tiles-warc-open` is the better way in: it reads only the parts of the file it needs, while `C-x C-f` first reads the whole file, decompressed, into a buffer.

**Org view (the default).** Pages become Org documents: headings, paragraphs, emphasis, code, links, lists, tables, quotes and preformatted text keep their meaning, and the page's address and capture date are in the property drawer. Only the main content is shown, as a browser's reading view shows it: the title of the article and its text, without the menus, headers, footers, sidebars, sharing buttons, related links, comments and cookie notices around it. `R` switches between that and the whole page (set `tiles-warc-readable` to `nil` to show whole pages by default). `RET` or a click on a link opens the archived copy of the linked page when the archive has one; `q` goes back, `e` shows the same page with EWW and `v` shows its source.

**EWW view.** Pages are rendered by EWW, which keeps its usual commands (`l`/`r` back and forward, `R` readable view, `w` copy the URL). Following a link opens the archived copy of the linked page, `g` shows the page from the archive again, `^` lists the records and `o` shows the page as an Org document. Set `tiles-warc-default-view` to `eww` to open pages this way.

**Links to pages that are not in the archive** follow `tiles-warc-follow-live-links`: `ask` (the default) asks before opening the live page with `browse-url`, `t` opens it without asking, `nil` only reports it.

**The record list:**

| Key   | Command                        |                                                                |
|-------|--------------------------------|----------------------------------------------------------------|
| `RET` | `tiles-warc-open-record`       | Show the record, as set by `tiles-warc-default-view`           |
| `o`   | `tiles-warc-show-org`          | Show the page as an Org document                               |
| `e`   | `tiles-warc-show-eww`          | Show the page with EWW                                         |
| `v`   | `tiles-warc-view-source`       | Show the record as stored: WARC and HTTP headers, then payload |
| `s`   | `tiles-warc-save-payload`      | Save the payload (decompressed) to a file                      |
| `a`   | `tiles-warc-toggle-all-records`| List all records, or only the types in `tiles-warc-record-types` |
| `/`   | `tiles-warc-filter`            | Only list records whose URI or content type match a regexp     |
| `S`   | `tabulated-list-sort`          | Sort by the column at point                                    |
| `g`   | `revert-buffer`                | Read the file again                                            |

**Capturing a page by hand.** `M-x tiles-warc-capture` saves any web page in a new archive and shows it. It offers the URL in the clipboard, so copying a URL and pressing `RET` is enough. The archive goes in `tiles-warc-capture-directory` (the current directory when `nil`), named after the host and the time, such as `en.wikipedia.org-20260923-224650.warc.gz`; with `C-u`, it asks for the archive, and choosing an existing one adds the page to it. Pages are fetched by Emacs itself, without cookies, logins or JavaScript, and saved exactly as received, with the redirects that led to them, but without their images, styles and scripts. This works whether archiving is on or not.

**Options** (`M-x customize-group RET tiles-warc`): `tiles-warc-readable`, `tiles-warc-default-view`, `tiles-warc-record-types`, `tiles-warc-follow-live-links`, `tiles-warc-capture-directory`, `tiles-warc-capture-compress` (`.warc.gz`, the default, or plain `.warc` files, for link archiving too), `tiles-warc-capture-timeout` (seconds to wait for a server that stopped sending data, 30) and `tiles-warc-capture-user-agent`.

Supported: plain and gzip-compressed WARC files (one gzip member per record, the usual way, or several records per member, or one stream for the whole file), chunked and gzip/deflate-encoded HTTP payloads, and truncated files as far as they can be read. Not supported: Zstandard-compressed `.warc.zst` files, the older ARC format, and Brotli-encoded payloads.

### Attaching files

A note can have files attached to it: PDFs, images, anything. `M-x tiles-attach` in a note's buffer, or `a` on a note in the dashboard, asks for a file and copies it into the note's own folder in `attach/`, next to your notes:

```
tiles/
├── 2026/09/T20260924101500.org
└── attach/2026/09/T20260924101500/
    ├── launch-schedule.pdf
    └── pad-39A.jpg
```

The `attach/` folder mirrors the note folders, as `warc/` does, with one folder per note, named after it. Files keep their names; one whose name the note already has gets `-2`, `-3`… added. You can also put files in a note's folder yourself (from Finder or Explorer): they are listed the next time the note is opened (or reverted, `M-x revert-buffer`).

The note file itself is never changed: nothing about attachments shows in previews, searches, stitched views, dynamic blocks or exports. The files are listed below the note's tag line when you open it, after its archived pages if it has any, and whether archiving is on or not:

```
misc/luna

URL: www.nasa.gov/news-release/nasa-to-cover-progress-96-spacecraft-launch-docking
FILE: launch-schedule.pdf
FILE: pad-39A.jpg
```

`RET` (or a click) on a file opens it as an Org file link would: images and text in Emacs, PDFs and other files in the application your system has for them (see `org-file-apps`). In the dashboard, `TAB` shows how many files a note has on its stats line.

Attachments follow their note: when its date changes (`u`, `d`, `M-x tiles-touch`), its folder is renamed and moved with it. Deleting a note (`D`) deletes its attached files too, so that no file is left without its note; the confirmation says how many there are, and they go to the trash when `delete-by-moving-to-trash` is set.

To keep a web page with a note without linking to it, see `tiles-attach-url` in [Archiving linked pages](#archiving-linked-pages-optional).

### Adding a reference from a DOI

`M-x tiles-attach-doi`, in a note's buffer or on a note in the dashboard, asks for a DOI (offering the one in the region, the clipboard or the kill ring) and adds its reference to the note, as a [private paragraph](#private-paragraphs): a `doi:` line, and the reference on the next line. In the note's buffer, the paragraph goes at point, with a blank line before and after it (with point in the middle of a paragraph, that splits it), and point ends up after it; from the dashboard, or with point on the tag line or below it, the paragraph goes at the end of the note's text, just before the tag line:

```
Quantum sensors measured temperature inside a
*living cell* with nanodiamonds.

&& doi:10.1038/nature12373
Kucsko, G., Maurer, P. C., Yao, N. Y., Kubo, M., Noh, H. J., Lo, P. K., Park, H., & Lukin, M. D. (2013). Nanometre-scale thermometry in a living cell. Nature, 500(7460), 54–58.

science/biology
```

The DOI can be given as `10.1038/nature12373`, `doi:10.1038/nature12373` or `https://doi.org/10.1038/nature12373`. The reference is asked of doi.org, whose registration agencies (Crossref, DataCite, mEDRA) format it in the APA style, and is added as plain text on one line, without the DOI's address, since the line above has the DOI (Org opens `doi:` as a link). A DOI that doi.org doesn't know, or has no reference for, is reported and nothing is added.

Unlike attachments, the reference is part of the note file. Being private, it shows when you edit the note or expand it with `TAB` in the dashboard, but not in previews, stitched views, dynamic blocks or exports. If the note is open in a buffer, the paragraph goes into the buffer, which is then saved, unless it already had unsaved changes: then it is left for you to save (and `C-/` undoes it). If the note already mentions the DOI, the command asks before adding it again.

### Org dynamic blocks

TILES provides two dynamic block types for embedding note data in org files:

**`tiles-notes`** - Insert a linked list of matching notes:

```org
#+BEGIN: tiles-notes :tags "space mars" :sort "newest" :limit 10
- [[file:~/notes/tiles/T20260206081250.org][2026-02-06 08:12:50]] The Mars Sample Return...  space/mars
- [[file:~/notes/tiles/T20260206081227.org][2026-02-06 08:12:27]] NASA announced today...  space/nasa
#+END:
```

**`tiles-files`** - Embed note contents directly:

```org
#+BEGIN: tiles-files :tags "journal" :keywords "review" :separator "\n-----\n"
First matching note content...

-----
Second matching note content...
#+END:
```

**Parameters** (all optional):

| Parameter    | Description                                | Default     |
|--------------|--------------------------------------------|-------------|
| `:tags`      | Tag query (space=OR, `/`=AND)              | —           |
| `:keywords`  | Keyword query (space=OR, `/`=AND, `!`=NOT) | —           |
| `:sort`      | `"newest"` or `"oldest"`                   | `"newest"`  |
| `:limit`     | Maximum number of notes                    | unlimited   |
| `:separator` | String between notes (`tiles-files` only)  | blank line  |
| `:link-from-btag` | Where each note's HTML anchor links to (`tiles-files` only, see below) | `nil` |

With `(setq tiles-dblock-html-anchor t)`, `tiles-files` puts an HTML anchor before each note (an `@@html:<a id="T…" …>→</a>@@` export snippet), so an exported page can link to a single note; notes with a tag listed in `tiles-dblock-no-anchor-tags` get none. The arrow links to the note itself (`#T…`). With `:link-from-btag t` it links elsewhere: to `l/YYYY-ID.html` when the note starts with a bold launch ID such as `*2026-146*`, otherwise to `bul/N.html#T…` when the note has a bulletin tag `bN` (e.g. `b227`), and only then to the note itself.

- `C-c C-x x` to insert a dynamic block from a menu
- `C-c C-x C-u` to update the block under cursor

## Performance

TILES uses an in-memory cache that stores parsed note data keyed by filepath. Files are only re-read from disk when their modification time changes. The cache is persisted to `tiles-cache-file` (default: `~/.emacs.d/tiles-cache.el`) between sessions, so warmup is a one-time cost; entries are still revalidated against file mtime on access, so a stale cache file is always safe. It is loaded before the first note is read, and saved when Emacs exits and after half a minute of idle time once something changed, so a crash loses little; it is written whole under a temporary name and then renamed, so the file is never left half-written. Set `tiles-cache-file` to `nil` to disable persistence.

A few seconds after Emacs starts (`tiles-preload`, default 5 seconds of idle time), TILES reads the notes in the background: it loads the saved cache, reads the notes that are new or changed since, builds the indices, starts the file watches, and prepares the words that similar notes (`m`) compare. It works in slices of about 50 ms, only while Emacs is idle, and stops as soon as you type, so the first dashboard, search or tag list of a session finds everything ready. For a few thousand notes it is about a second of work, spread over idle moments, and the prepared words take a few MB of memory. Set `tiles-preload` to `nil` to read the notes only when a command first needs them.

A reverse index (tag → files, keyword → files) is populated alongside the parsed-note cache, so tag/keyword search, dashboard filtering, and the tag/keyword lists run in O(matching files) rather than O(all files).

When `tiles-watch-files` is non-nil (default), TILES uses Emacs' built-in `file-notify` to watch `tiles-directory` for external changes (another Emacs instance, mobile sync, `git pull`, etc.) and invalidates affected cache and index entries automatically.

Use `M-x tiles-rescan` (or `G` in the dashboard) to re-read every note, rebuild the indices, and re-install the file watches, e.g. after moving many notes around outside Emacs. Use `M-x tiles-clear-cache` to drop everything including the persistent cache file; the next access then reloads from scratch.

### Subfolders

Notes are loaded recursively, so any folder layout works for reading. `tiles-year-subfolders` controls where new notes are saved: `nil` (the default) keeps them flat in `tiles-directory`, `t` uses `YYYY/`, and a string is a `format-time-string` template applied to the note's timestamp, e.g. `(setq tiles-year-subfolders "%Y/%m")` for `YYYY/MM/`. When it is set, changing a note's date (`u`, `d`, `M-x tiles-touch`) also moves the note to the matching subfolder.

## Customization

All settings are available via `M-x customize-group RET tiles`.

### Variables

| Variable               | Description                              | Default              |
|------------------------|------------------------------------------|----------------------|
| `tiles-directory`      | Root directory for notes (recursive)     | `~/notes/tiles/`     |
| `tiles-preview-length` | Max characters for inline preview        | `105`                |
| `tiles-line-padding`   | Extra padding beyond preview and tags    | `22`                 |
| `tiles-preview-raw`    | Strip all org formatting from previews   | `t`                  |
| `tiles-dashboard-limit`| Max notes per page (`nil` = unlimited)   | `50`                 |
| `tiles-focus-default`  | Enable focus mode for new notes          | `t`                  |
| `tiles-fancy-separators` | Use Unicode box-drawing separators (═/─) | `t`                |
| `tiles-year-subfolders`| Subfolder for new notes: `t` = `YYYY/`, or a format like `"%Y/%m"` | `nil` |
| `tiles-cache-file`     | Path for the persistent cache (`nil` to disable) | `~/.emacs.d/tiles-cache.el` |
| `tiles-watch-files`    | Watch `tiles-directory` via `file-notify` | `t`                 |
| `tiles-preload`        | Idle seconds after startup before the notes are read in the background (`nil` = never) | `5` |
| `tiles-tag-mode`       | Controls tag behavior (see below)        | `'unrestricted`      |
| `tiles-similar-count`  | Number of notes shown by `tiles-show-similar` | `5`              |
| `tiles-similar-keyword-weight` | TF-IDF boost for shared bold keywords | `3.0`              |
| `tiles-similar-min-token-length` | Min token length for similarity scoring | `3`            |
| `tiles-dblock-html-anchor` | Emit `@@html:<a id="...">@@` anchor before each note in `tiles-files` dblocks | `nil` |
| `tiles-dblock-no-anchor-tags` | Tags that suppress the HTML anchor when it is enabled | `nil` |
| `tiles-archive-urls`   | Archive the web pages notes link to, in `warc/` (off by default, see [Archiving linked pages](#archiving-linked-pages-optional)) | `nil` |
| `tiles-archive-exclude-hosts` | Hosts (and their subdomains) whose pages are not archived | `nil` |
| `tiles-archive-exclude-file-types` | File extensions, such as `"pdf"`, whose files are not archived | `nil` |
| `tiles-warc-…`         | Web archive viewer and capture (see [Viewing and capturing web archives](#viewing-and-capturing-web-archives)) | |

### Tag mode

`tiles-tag-mode` controls how tags work across the entire package. It accepts four kinds of values:

**`'unrestricted`** (default) — tags work as described throughout this document: any string is accepted, search and filter are fully available.

**`'inhibit`** — tags are completely disabled. Capture (both buffer and quick) does not prompt for tags; notes are saved with an internal placeholder. Tag-based search (`C-c m t`), dashboard tag filter (`t`), tag exclusion (`F`), and tag listing (`T`) are all disabled and will show an error if invoked. Tags are not displayed in the dashboard, and the second keybinding help line is simplified to omit tag-related keys.

**A list of strings** — only those tags are accepted. Tag prompts use `completing-read` with the list as candidates and `require-match` enforced, so any completion framework (Vertico, Ivy, Helm, etc.) will show the candidates automatically. The first element of the list is used as the default when the user provides no input. Tags entered manually in the capture buffer are validated against the list at save time, and the save is rejected if any tag is not in the list. Dashboard tag filter (`t`), exclusion (`F`), and search (`C-c m t`) also use completion-based prompts restricted to the allowed list.

**`(required-one-of TAG...)`** — any tag is accepted, but at least one from the list must be present. Prompts suggest the required tags via `completing-read` with free input still allowed, so completion frameworks will surface the candidates without enforcing them. If the saved note contains no tag from the required list, the save is rejected with a clear error message. Dashboard filter, exclusion, and search prompts also suggest the required tags but accept free input.

---

**Case 1 — Unrestricted (default).** No configuration needed; this is the default. To restore it explicitly:

```elisp
(setq tiles-tag-mode 'unrestricted)
```

**Case 2 — Inhibit tags.** Use this if you prefer a pure keyword-based workflow with no tagging at all:

```elisp
(setq tiles-tag-mode 'inhibit)
```

With this setting: capture never asks for tags, the dashboard hides tag columns and tag-related keybindings, and `t`, `F`, `T`, and `C-c m t` all report an error.

**Case 3 — Restricted tag list.** Define an explicit vocabulary; the first element becomes the default when the user confirms without typing:

```elisp
(setq tiles-tag-mode '("work" "personal" "journal" "idea" "reference"))
```

With this setting: `C-c m n` and `C-c m q`/`C-c m y` prompt for a tag using completion restricted to the list (`work` is offered as the default); `t`, `F`, and `C-c m t` in the dashboard also use completion. Any tag typed manually in the capture buffer that is not in the list will be rejected at save time with a clear error message.

**Case 4 — At least one required tag.** Allow any tags, but enforce that at least one comes from a required set:

```elisp
(setq tiles-tag-mode '(required-one-of "work" "personal" "journal"))
```

With this setting: `C-c m n` and `C-c m q`/`C-c m y` prompt for tags with the required tags suggested via completion (free input still allowed); `t`, `F`, and `C-c m t` in the dashboard also suggest the required tags but accept any string. If the saved note contains none of the required tags, the save is rejected with a clear error message.

A required tag can also be a pattern, `(regexp RE)`: any tag the regular expression matches as a whole (case-sensitively) counts. For example, to require a topic tag or any year tag such as `y2026` or `y2027`:

```elisp
(setq tiles-tag-mode '(required-one-of "work" "personal" (regexp "y20[0-9][0-9]")))
```

Prompts and error messages show the pattern as written; completion offers the tags already in use that it matches (`y2025`, `y2026`, ...), never the pattern itself.

Example configuration:

```elisp
(setq tiles-directory "~/Documents/tiles/")
(setq tiles-preview-length 120)
```

### Faces (colors)

All faces can be customized via `M-x customize-face` or in your config:

| Face                     | Description                          | Default       |
|--------------------------|--------------------------------------|---------------|
| `tiles-timestamp-today`  | Today's timestamps                   | `#228b22`     |
| `tiles-timestamp-recent` | Recent timestamps (< 2 weeks)        | `#3a5a2a`     |
| `tiles-timestamp-old`    | Older timestamps (> 2 weeks)         | `#999999`     |
| `tiles-tags`             | Tag display                          | `#a00000`     |
| `tiles-keywords`         | Keyword display in expanded view     | `#006600`     |
| `tiles-notes-hl-line`    | Selection highlight                  | `#FFC700`     |
| `tiles-notes-expanded`   | Background of expanded lines         | `#FFF8DC`     |

Example:

```elisp
(set-face-attribute 'tiles-timestamp-today nil :foreground "#008800")
(set-face-attribute 'tiles-notes-hl-line nil :background "#FFD700")
```

## Changelog

- **0.7** — Attached files: `M-x tiles-attach` (`a` in the dashboard) copies a file (a PDF, an image, anything) into the note's own folder in `attach/`, next to the notes; the files are listed below the note's tag line and open with `RET`, follow the note when its date changes, and are deleted with it. The note file itself is never changed. See [Attaching files](#attaching-files). References from DOIs: `M-x tiles-attach-doi` asks doi.org for a DOI's reference (APA style) and adds it to the note as a private `&&` paragraph, under a `doi:` line. See [Adding a reference from a DOI](#adding-a-reference-from-a-doi). With archiving on, `M-x tiles-attach-url` archives a web page with a note without linking to it, and `M-x tiles-archive-links` tries a note's links that could not be archived again, without editing the note. The lines listed below a note now say what they are (`URL:`, `FILE:`). New option `tiles-preload` (default 5): a few idle seconds after Emacs starts, the notes are read in the background, in short slices that stop as soon as you type, so the first dashboard, search or tag list finds everything ready; the file watches start then too, so with archiving on, notes changed by sync are archived in every session. See [Performance](#performance). Fix: the saved cache (`tiles-cache-file`) no longer loses most of its notes after a session that only opened the dashboard; it is loaded before any note is read, saved after half a minute of idle time as well as on exit, and written under a temporary name, then renamed.
- **0.6** — Optional archiving of linked web pages: with `(setq tiles-archive-urls t)`, saving a note downloads the `http`/`https` pages it links to into WARC files in `warc/`, next to the notes, and lists them below the note's tag line; `RET` on one opens it in a built-in viewer (Org or EWW view, main-content reading mode, record list). It is off by default, and while it is off nothing changes. `tiles-archive-exclude-hosts` and `tiles-archive-exclude-file-types` leave out sites and kinds of files, `M-x tiles-warc-capture` saves any page by hand, and `scripts/tiles-archive-existing.el` archives the notes you already have. See [Archiving linked pages](#archiving-linked-pages-optional). The WARC code, formerly the separate warcel package, is part of `tiles.el`, so TILES is still a single file; **it now requires Emacs 29.1**. `tiles-year-subfolders` accepts a `format-time-string` template such as `"%Y/%m"` (`YYYY/MM/`), and changing a note's date moves it to the matching subfolder. `M-x tiles-rescan` (`G` in the dashboard) re-reads every note and rebuilds the indices. `W` in the dashboard copies a note as plain text. `required-one-of` tag mode accepts patterns, `(regexp RE)`. The `tiles-files` dynamic block takes `:link-from-btag`. Fixes: dashboard columns line up by display width, so wide characters (e.g. CJK) no longer break the alignment; focus-mode margins take the frame's background instead of showing as gray bars with some themes.
- **0.5.2** — Keyword search now supports AND (`/`) and NOT (`!`) alongside the existing space-as-OR (`emacs/!lisp` = `emacs` AND NOT `lisp`). Tag rename: `R` in the tag list renames a tag across every note's tag line, parallel to keyword rename. New dashboard key `w` copies the selected note (private `&&` paragraphs stripped) to the kill ring. The HTML anchor that `tiles-files` dynamic blocks used to emit unconditionally is now opt-in via `tiles-dblock-html-anchor`, with per-tag suppression via `tiles-dblock-no-anchor-tags`. Polish: `g` refresh in the dashboard preserves the previously selected note's position; `tiles--strip-org-markup` also handles underline/strikethrough/code/verbatim; touch logic deduplicated; `tiles-stitched-prev` early-breaks; `tiles-clear-cache` also resets the persistent-cache load flag.
- **0.5.1** — Similar notes: press `m` in a read-only tile buffer (`M-RET` from the dashboard) to list the top `tiles-similar-count` notes most similar to it. Scoring is TF-IDF over shared content tokens, with bold `*keywords*` boosted by `tiles-similar-keyword-weight`. `q` closes the read-only buffer.
- **0.5** — Persistent on-disk cache (`tiles-cache-file`, mtime-validated, disable by setting to `nil`) so warmup is a one-time cost across sessions. Reverse index (tag → files, keyword → files) speeds up tag/keyword search, dashboard filter, and the tag/keyword lists from O(all files) to O(matching files). `file-notify` watches (`tiles-watch-files`, default `t`) catch external edits (other Emacs instances, mobile sync, `git pull`). New `tiles-year-subfolders` option to save new notes in a `YYYY/` subfolder (loading remains recursive, so existing notes in any layout are still found). Focus-mode fixes: cursor positioning now uses the header line for top padding (no more stray padding lines saved to file), and the focus-mode overlay no longer duplicates when revisiting a note.
- **0.4** — MELPA-compliance pass: removed load-time `global-set-key` (bindings now applied via a keymap), addressed `package-lint`, `checkdoc`, and byte-compile warnings. New `tiles-insert-tag` command (`C-c m t` inside a capture buffer) inserts a tag at point using completion driven by `tiles-tag-mode`. New `required-one-of` tag mode (`(required-one-of TAG...)`): any tags are accepted, but at least one from the list must be present. Fix: focus mode no longer leaves stale state on save.
- **0.3.5** — Tag mode control via `tiles-tag-mode`: `'unrestricted` (default), `'inhibit` (tags disabled, tag search/filter suppressed), a list of allowed tag strings (completion-based prompts, first element is the default), or `(required-one-of TAG...)` (any tags accepted, but at least one from the list must be present). Fix: deleting the last note now correctly refreshes the dashboard to an empty state instead of leaving the deleted note visible.
- **0.3.4** — Keyword rename: `R` in the keyword list renames a keyword across all note files.
- **0.3.3** — Unicode box-drawing dashboard separators (`tiles-fancy-separators`, set to `nil` for ASCII fallback). Tag line shown in red (`tiles-tags` face) when editing notes. Focus mode when opening notes from stitched view (`RET`).
- **0.3.2** — Tag exclusion filter (`F` to exclude, `C` to clear, independent from search filter). Focus mode for distraction-free editing (enabled by default, `tiles-focus-default`). Interactive tag/keyword lists with occurrence counts and sorting (`o`/`a`/`d`). Keyword hyphen normalization. Dashboard keybindings: `T` list tags, `K` list keywords, `u` touch. Stitch confirmation when no filter is active.
- **0.3.1** — Red `&` indicator in formatted preview for notes with private paragraphs. New `tiles-list-tags` and `tiles-list-keywords` commands to browse all unique tags/keywords (with bold cross-highlighting).
- **0.3** — Private paragraphs: paragraphs starting with `&&` are hidden from dashboard previews, stitched views, search panels, and dynamic blocks. Only visible via `TAB` expansion in the dashboard or direct file editing.
- **0.2** — Initial public release.

## Acknowledgements

Many thanks to Protesilaos Stavrou for [Denote](https://protesilaos.com/emacs/denote) and [Denote Org](https://protesilaos.com/emacs/denote-org), Kazuyuki Hiraoka for [Howm](https://kaorahi.github.io/howm/), Andrei Sukhovskii for [Howm Manual](https://emacs101.github.io/howm.html), Jethro Kuan for [Org-roam](https://www.orgroam.com/),  Jason Blevins for [Deft](https://github.com/jrblevin/deft), Zachary Schneirov for [Notational Velocity](https://notational.net/), and to all the developers of [Logseq](https://logseq.com/) and [Obsidian](https://obsidian.md/) for their inspiration into creating this package.

## Disclaimer

This package was developed with the assistance of Claude, an AI assistant created by Anthropic.

## License

GNU GPLv3
