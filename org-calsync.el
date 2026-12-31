;;; org-calsync.el --- Mirror external calendars into Org, non-destructively  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 yoshzucker

;; Author: yoshzucker
;; URL: https://github.com/yoshzucker/org-calsync
;; Version: 0.1
;; Package-Requires: ((emacs "29.1") (org "9.6"))
;; Keywords: calendar, outlines
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; External calendars, mirrored into one Org file you can clock and annotate.
;;
;; The problem this solves is not reading a calendar -- Emacs has done that for
;; decades -- but reading it *repeatedly* into a file somebody is also editing.
;; A meeting arrives from the source, you clock it, you write a note under it,
;; you refile it into a project.  The next sync must find that entry, update
;; only what the source owns, and leave the rest alone.  Anything less and the
;; file is either stale or hostile to work in.
;;
;; So three rules run through the whole package:
;;
;;   Identity is the UID.  An entry is matched by `:UID:' wherever it has been
;;   moved to, so a refiled meeting is updated in place rather than duplicated
;;   back into the calendar file.
;;
;;   Only machine-owned fields are written.  Title, event timestamp, and the
;;   `:UID:'/`:CATEGORY:'/`:LOCATION:' properties come from the source.  TODO
;;   state, tags, priority, LOGBOOK and clock, SCHEDULED/DEADLINE, body notes
;;   and sub-headings are yours and are never touched.
;;
;;   A mirror is pruned, but only where it is still a mirror.  A sync removes
;;   entries the source no longer has -- otherwise cancelled meetings linger
;;   forever -- but only those that carry no sign of your having touched them.
;;
;; Sources are pluggable.  The engine takes a list of event plists:
;;
;;   (:uid :title :category :location :timestamp)
;;
;; and `org-calsync-sources' names the functions that produce them.  Reading an
;; ics file is one such producer (org-calsync-ics.el); the two adapters that
;; ship with this package -- Outlook via COM on Windows, Calendar.app via
;; EventKit on macOS -- are two more, and are examples of the interface as
;; much as they are features.

;;; Code:

(require 'org)
(require 'org-element)
(require 'org-archive)
(require 'seq)
(require 'cl-lib)

(defgroup org-calsync nil
  "Mirror external calendars into Org."
  :group 'org
  :prefix "org-calsync-")

(defcustom org-calsync-file-name "calendar.org"
  "Basename of the aggregated calendar file, under `org-directory'."
  :type 'string
  :group 'org-calsync)

(defcustom org-calsync-feed-property "FEED"
  "Property naming which source owns an entry.

Kept apart from `:CATEGORY:' on purpose.  A category says what a thing is -- a
meeting, a fixture, somebody's birthday -- and it is what the agenda shows in
its narrow left column.  A feed says where it came from, which is bookkeeping:
it is how a sync knows what it may prune, and not something a reader should
have to look at.

Collapsing the two, as this package once did, has two consequences.  The
agenda ends up displaying the name of whatever product the calendar happens to
live in, which ages badly and says nothing about the day.  And a feed can only
ever carry one category, so a single source cannot import a family calendar
and a work calendar and have them read differently."
  :type 'string
  :group 'org-calsync)

(defcustom org-calsync-sources nil
  "Alist of (FEED . PLIST) naming where events come from.

FEED is a symbol identifying the source.  It is written to each imported entry
and is what a sync prunes by, so it must be stable: renaming a feed orphans
everything it ever imported.

PLIST understands:

  :fetch     a function of no arguments returning event plists.  Required.
  :category  the `:CATEGORY:' to give every event from this feed, when the
             fetcher does not set one itself.

Example:

  \\='((work    :fetch org-calsync-outlook-fetch :category \"meeting\")
     (private :fetch org-calsync-macos-fetch))"
  :type '(alist :key-type symbol :value-type plist)
  :group 'org-calsync)

(defun org-calsync--expand-file (name)
  "Return NAME expanded under `org-directory'.

Resolved on each call rather than at load: `org-directory' is often set by
configuration that runs after this package is loaded, and a path captured too
early is a path pointing at the wrong place for the rest of the session."
  (expand-file-name name (or (bound-and-true-p org-directory) "~/")))

(defun org-calsync-file ()
  "Absolute path of the aggregated calendar file."
  (org-calsync--expand-file org-calsync-file-name))

(defun org-calsync--script (name)
  "Return the path of bundled helper script NAME.

Looked for under `script/' beside the loaded library, then directly beside it:
a package manager's file directive may flatten the directory away, and the
adapters should still find their half of the contract.  When neither exists
the expected path is returned all the same, so the caller can say which file
is missing."
  (let* ((dir (file-name-directory (or (locate-library "org-calsync")
                                       (buffer-file-name)
                                       default-directory)))
         (candidates (list (expand-file-name (concat "script/" name) dir)
                           (expand-file-name name dir))))
    (or (seq-find #'file-exists-p candidates)
        (car candidates))))

(defun org-calsync--read-feed (prompt &optional require-match)
  "Read a feed name with PROMPT, offering those in `org-calsync-sources'.
With REQUIRE-MATCH, only a configured feed is accepted."
  (intern (completing-read
           prompt
           (mapcar (lambda (s) (symbol-name (car s))) org-calsync-sources)
           nil require-match)))

(defun org-calsync-default-directory ()
  "Where an interactive file prompt should start."
  (if (and (bound-and-true-p org-directory) (file-directory-p org-directory))
      org-directory
    default-directory))

;;;; Timestamps

(defun org-calsync--format-timestamp (start end all-day &optional repeater)
  "Return an Org active timestamp from START to END, both Lisp times.

END is inclusive and may be nil.  With ALL-DAY only the dates are written.
REPEATER, such as \" +1w\", goes on the start: Org has no way to repeat a
multi-day all-day range, so one of those is written without it."
  (let* ((rep (or repeater ""))
         (date (lambda (time) (format-time-string "%Y-%m-%d %a" time)))
         (stamp (lambda (time) (format-time-string "%Y-%m-%d %a %H:%M" time)))
         (same-day (or (null end)
                       (equal (format-time-string "%Y-%m-%d" start)
                              (format-time-string "%Y-%m-%d" end)))))
    (cond
     ((and all-day same-day)
      (format "<%s%s>" (funcall date start) rep))
     (all-day
      (format "<%s>--<%s>" (funcall date start) (funcall date end)))
     ((null end)
      (format "<%s%s>" (funcall stamp start) rep))
     (same-day
      (format "<%s-%s%s>" (funcall stamp start)
              (format-time-string "%H:%M" end) rep))
     (t
      (format "<%s%s>--<%s>" (funcall stamp start) rep (funcall stamp end))))))

(defun org-calsync--entry-body-bounds ()
  "Return (START . END) of the body of the entry at point.

START is after the planning line and drawers; END is the first child heading,
or the end of the subtree when there is none.  Stopping before the children
is the point: whatever is read or rewritten as this entry's time must be this
entry's, never that of a sub-heading somebody wrote under it."
  (save-excursion
    (org-back-to-heading t)
    (let ((subtree-end (save-excursion (org-end-of-subtree t t) (point))))
      (org-end-of-meta-data t)
      (let ((start (point)))
        (cons start
              (if (re-search-forward org-heading-regexp subtree-end t)
                  (line-beginning-position)
                subtree-end))))))

;;;; Writing an entry

(defun org-calsync--put-owned-properties (f)
  "Write the properties event plist F owns onto the entry at point.

`:CATEGORY:' and `:LOCATION:' are removed when F has none, so a place taken
off the invitation is taken off the entry too."
  (org-entry-put (point) "UID" (plist-get f :uid))
  ;; Written on every merge, not only on insert: that is what adopts entries
  ;; imported before feeds existed, so the first sync after an upgrade brings
  ;; the file under the new bookkeeping without anybody being asked.
  (when (plist-get f :feed)
    (org-entry-put (point) org-calsync-feed-property
                   (symbol-name (plist-get f :feed))))
  (if (plist-get f :category)
      (org-entry-put (point) "CATEGORY" (plist-get f :category))
    (org-entry-delete (point) "CATEGORY"))
  (if (plist-get f :location)
      (org-entry-put (point) "LOCATION" (plist-get f :location))
    (org-entry-delete (point) "LOCATION")))

(defun org-calsync--insert-entry (f)
  "Insert a brand-new entry for event plist F at point.

The properties are written with `org-entry-put\' rather than as text, which
matters more than it looks: Org aligns property values, so a hand-written
drawer is rewritten the first time anything touches the entry -- and a file
that reformats itself on the next sync produces a diff on every sync forever.
Both paths through this package now go through the same formatter, so a new
entry and a merged one are identical by construction."
  (insert (format "* %s\n%s\n" (plist-get f :title) (plist-get f :timestamp)))
  (save-excursion
    (forward-line -2)
    (org-back-to-heading t)
    (org-calsync--put-owned-properties f)))

(defun org-calsync--update-timestamp (ts)
  "Replace this entry's event timestamp with TS, preserving all other content.

Point must be at the heading.  Replaces the first active timestamp or range in
the entry's own body, as `org-calsync--entry-body-bounds' delimits it, or
inserts TS when none is left.  Rewriting a sub-heading's time instead is the
one kind of damage a calendar mirror must never do."
  (pcase-let ((`(,start . ,end) (org-calsync--entry-body-bounds)))
    (goto-char start)
    (if (re-search-forward org-tsr-regexp end t)
        (replace-match ts t t)
      (goto-char start)
      (insert ts "\n"))))

(defun org-calsync--merge (f)
  "Update the entry at point from event plist F, keeping what is yours.

Written: the heading text, the event timestamp, and the `:UID:',
`:CATEGORY:' and `:LOCATION:' properties.  Untouched: TODO state, tags,
priority, LOGBOOK and clock, SCHEDULED and DEADLINE, body notes, sub-headings."
  (org-back-to-heading t)
  (org-edit-headline (plist-get f :title))
  (org-back-to-heading t)
  (org-calsync--put-owned-properties f)
  (org-calsync--update-timestamp (plist-get f :timestamp)))

;;;; Finding and pruning

(defun org-calsync--find-uid (uid cal-buf files)
  "Return (BUFFER . POS) of the entry whose `:UID:' is UID, or nil.

CAL-BUF is searched first because its in-memory state is authoritative during
an import -- entries added moments ago are not on disk yet.  FILES are the
other agenda files and the calendar's archive, searched so that an event
refiled out of the calendar into a project, or archived, is updated where it
now lives instead of being cloned back."
  (catch 'found
    (dolist (place (cons cal-buf files))
      (with-current-buffer (if (bufferp place) place (find-file-noselect place))
        (org-with-wide-buffer
         (let ((pos (org-find-property "UID" uid)))
           (when pos (throw 'found (cons (current-buffer) pos)))))))
    nil))

(defun org-calsync--pristine-p ()
  "Non-nil when the entry at point is still an untouched mirror.

Pristine means: no TODO keyword, no tags of its own, no child heading, no
LOGBOOK, and a body that is exactly the one event timestamp.  Any of those is
a sign somebody invested something in the entry, and investment outranks the
source: a meeting you clocked is a record of your day even after the meeting
is cancelled."
  (save-excursion
    (org-back-to-heading t)
    (pcase-let ((`(,start . ,end) (org-calsync--entry-body-bounds)))
      (and (not (org-get-todo-state))
           (not (org-get-tags nil t))
           (not (save-excursion (org-goto-first-child)))
           (not (save-excursion (re-search-forward "^[ \t]*:LOGBOOK:" end t)))
           (string-match-p
            (concat "\\`" org-tsr-regexp "\\'")
            (string-trim (buffer-substring-no-properties start end)))))))

(defun org-calsync--own-property (name)
  "Return NAME as the entry\='s own property drawer writes it, or nil.

Read from the drawer rather than with `org-entry-get\=', which treats CATEGORY
as a special property and answers with the file\='s name when no entry claims
one -- so an entry that never had a category would appear to have whichever
one somebody happened to ask about."
  (save-excursion
    (org-back-to-heading t)
    (let ((range (org-get-property-block)))
      (when range
        (goto-char (car range))
        (when (re-search-forward
               (format "^[ \t]*:%s:[ \t]*\\(.*?\\)[ \t]*$" (regexp-quote name))
               (cdr range) t)
          (let ((value (match-string-no-properties 1)))
            (unless (string-empty-p value) value)))))))

(defun org-calsync--prune (feed keep-uids)
  "Delete pristine FEED entries here whose UID is not in KEEP-UIDS.

Keyed on the feed rather than the category, so one source may import several
kinds of thing and still own all of them.  An entry with no feed is never
pruned: it predates this bookkeeping or was written by hand, and either way
nothing here can claim to know it should be gone.

The entries are remembered by position, not by UID: when two share one, a
second lookup would find the first, which need not be the one judged pristine.

Returns how many were removed."
  (let ((feed-name (symbol-name feed))
        stale)
    (goto-char (point-min))
    ;; Scope nil = this (widened) buffer only.  The `file' scope would ask
    ;; about agenda files while a brand-new calendar file is still unsaved.
    (org-map-entries
     (lambda ()
       (let ((uid (org-entry-get nil "UID")))
         (when (and uid
                    (equal (org-entry-get nil org-calsync-feed-property)
                           feed-name)
                    (not (member uid keep-uids))
                    (org-calsync--pristine-p))
           (push (point-marker) stale))))
     nil)
    (org-calsync--delete-entries stale)))

(defun org-calsync--delete-entries (markers)
  "Delete the entry at each of MARKERS, and return how many there were.

Every entry is one `org-calsync--pristine-p' passed, so none has a child
and none of them contains another."
  (dolist (m markers)
    (goto-char m)
    (delete-region (point) (save-excursion (org-end-of-subtree t t) (point)))
    (set-marker m nil))
  (length markers))

;;;###autoload
(defun org-calsync-adopt (feed &optional category)
  "Give FEED to the calendar file's entries that have a UID but no feed.

A sync adopts an entry the moment the source still has it, so this is only
for the remainder: entries imported before feeds existed, or by an older
version of this package, whose source has already forgotten them.  Without a
feed nothing may prune them, and they would sit in the file forever under
whatever category they were imported with.

With CATEGORY, only entries carrying that `:CATEGORY:' are claimed, which is
how one feed can be given its own share of a file that several once wrote to.
Interactively, a prefix argument asks for it.

Adoption only says who owns them; the next sync still refuses to remove any
entry you have clocked, tagged, or written under."
  (interactive
   (list (org-calsync--read-feed "Adopt into feed: ")
         (when current-prefix-arg
           (read-string "Only entries whose CATEGORY is: "))))
  (let ((buf (find-file-noselect (org-calsync-file)))
        (adopted 0))
    (with-current-buffer buf
      (org-with-wide-buffer
       (goto-char (point-min))
       (org-map-entries
        (lambda ()
          (when (and (org-entry-get nil "UID")
                     (not (org-entry-get nil org-calsync-feed-property))
                     (or (null category)
                         (equal category
                                (org-calsync--own-property "CATEGORY"))))
            (org-entry-put nil org-calsync-feed-property (symbol-name feed))
            (cl-incf adopted)))
        nil))
      (when (buffer-modified-p) (save-buffer)))
    (when (called-interactively-p 'interactive)
      (message "org-calsync: %d entr%s now owned by %s"
               adopted (if (= adopted 1) "y" "ies") feed))
    adopted))

;;;; Archiving

(defun org-calsync--archive-file (cal-buf)
  "Return the file CAL-BUF's entries are archived into, or nil.

The file-level `org-archive-location' decides, as it does for
`org-archive-subtree'; an `:ARCHIVE:' property on a single entry is not
consulted.  Nil when the location is the calendar file itself, which a
search of CAL-BUF already covers."
  (with-current-buffer cal-buf
    (let ((file (car (org-archive--compute-location org-archive-location))))
      (unless (or (null file)
                  (equal (expand-file-name file)
                         (expand-file-name (buffer-file-name cal-buf))))
        (expand-file-name file)))))

(defcustom org-calsync-archive-after-days 7
  "Days an event stays in the calendar file after the day it ended.

`org-calsync-archive' moves an event only once this many whole days have
passed since its last day, so whatever a review looks back over is still in
the agenda, its clock report included.  Set it to the longest such look
back.  0 archives everything that ended before today."
  :type 'natnum
  :group 'org-calsync)

(defun org-calsync--timestamp-ended-p (ts &optional days)
  "Non-nil when timestamp string TS ended more than DAYS days before today.

DAYS defaults to 0, which is ended before today.  A repeating timestamp never
has ended: it is next week's meeting as much as last week's.  Today is
`org-today', so a day that `org-extend-today-until' has not yet closed is
still today here too."
  (let ((parsed (ignore-errors (org-timestamp-from-string ts))))
    (and parsed
         (not (org-element-property :repeater-type parsed))
         (< (+ (time-to-days (org-timestamp-to-time parsed t)) (or days 0))
            (org-today)))))

(defun org-calsync--event-timestamp ()
  "Return the event timestamp of the entry at point, or nil.

It is the first active timestamp or range in the entry's own body, the one
`org-calsync--update-timestamp' writes, whatever notes follow it.  A
sub-heading's time is never taken for the entry's."
  (save-excursion
    (pcase-let ((`(,start . ,end) (org-calsync--entry-body-bounds)))
      (goto-char start)
      (and (re-search-forward org-tsr-regexp end t)
           (match-string-no-properties 0)))))

(defun org-calsync--archivable-p ()
  "Non-nil when the entry at point is an imported event that is long enough over.

Long enough is `org-calsync-archive-after-days'.  Notes, a clock and
sub-headings go with it, but not a TODO still open; see
`org-calsync--open-p'."
  (and (org-entry-get nil "UID")
       (org-calsync--timestamp-ended-p (org-calsync--event-timestamp)
                                       org-calsync-archive-after-days)
       (not (org-calsync--open-p))))

(defun org-calsync--open-p ()
  "Non-nil when the entry at point, or any heading under it, is not done.

Not done is a TODO keyword outside the done ones.  What is still to be
done belongs in the agenda however long ago the meeting that gave rise to
it was, and archiving the meeting would take it out."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (org-end-of-subtree t t) (point)))
          (open nil))
      (while (and (not open) (< (point) end))
        (setq open (org-entry-is-todo-p))
        (unless (outline-next-heading)
          (goto-char end)))
      open)))

(defun org-calsync--unarchive (archive-buf pos cal-buf)
  "Move the archived entry at POS in ARCHIVE-BUF to the end of CAL-BUF.

The entry goes back whole, clock and notes included, as a top-level heading,
without the `:ARCHIVE_...:' properties archiving gave it.  Returns its new
position in CAL-BUF."
  (let ((text (with-current-buffer archive-buf
                (org-with-wide-buffer
                 (goto-char pos)
                 (let* ((end (save-excursion (org-end-of-subtree t t) (point)))
                        (s (buffer-substring pos end)))
                   (delete-region pos end)
                   s)))))
    (with-current-buffer cal-buf
      (org-with-wide-buffer
       (goto-char (point-max))
       (unless (bolp) (insert "\n"))
       (let ((start (point)))
         (org-paste-subtree 1 text)
         (goto-char start)
         (dolist (p (org-entry-properties nil 'standard))
           (when (string-prefix-p "ARCHIVE_" (car p))
             (org-entry-delete nil (car p))))
         (point))))))

;;;###autoload
(defun org-calsync-archive ()
  "Move events that are long over out of the calendar file into its archive.

An event is moved once `org-calsync-archive-after-days' have passed since its
last day, unless it repeats.  Everything under it goes with it: notes, a
clock, a done TODO state, tags and sub-headings.  An event that is itself
not done, or has a heading under it that is not, stays.  An event nobody
wrote anything under is usually gone long before; see
`org-calsync-delete-after-days'.

Nothing is moved while the calendar file or the archive has changes not
yet saved: both are saved once the entries are moved.

The move is `org-archive-subtree', so `org-archive-location' decides where
they go.  A later sync searches that file too: an archived event the source
still reports is updated there, not imported a second time, and one moved
back inside the kept days comes back to the calendar file whole.

Returns how many entries were archived."
  (interactive)
  (let* ((cal-file (org-calsync-file))
         (buf (if (org-calsync--unsaved-buffer cal-file)
                  (user-error "%s has unsaved changes; save it and archive again"
                              (abbreviate-file-name cal-file))
                (find-file-noselect cal-file)))
         (archive-file (org-calsync--archive-file buf))
         (marks '()))
    (when (org-calsync--unsaved-buffer archive-file)
      (user-error "%s has unsaved changes; save it and archive again"
                  (abbreviate-file-name archive-file)))
    (with-current-buffer buf
      (org-with-wide-buffer
       (goto-char (point-min))
       ;; An archived entry takes its sub-headings along, so they are not
       ;; looked at on their own: one of them moved again would be moved
       ;; out of the archive copy's place, not out of this file.
       (org-map-entries
        (lambda ()
          (when (org-calsync--archivable-p)
            (push (point-marker) marks)
            (setq org-map-continue-from
                  (save-excursion (org-end-of-subtree t t) (point)))))
        nil)
       (setq marks (nreverse marks))
       ;; One save at the end rather than one per entry, and the moved text
       ;; kept out of the kill ring and the clipboard: a hundred meetings
       ;; nobody copied should not be what the next yank offers.  The
       ;; clipboard is not read either: `org-archive-subtree' pastes back
       ;; with `current-kill', which would otherwise take whatever the system
       ;; clipboard holds in place of the subtree just cut.
       (let ((org-archive-subtree-save-file-p nil)
             (kill-ring kill-ring)
             (kill-ring-yank-pointer kill-ring-yank-pointer)
             (interprogram-cut-function nil)
             (interprogram-paste-function nil)
             (inhibit-message t)
             (message-log-max nil))
         (dolist (m marks)
           (goto-char m)
           (org-archive-subtree)
           (set-marker m nil))))
      (when marks
        (let ((archive (and archive-file (find-buffer-visiting archive-file))))
          (when (and archive (buffer-modified-p archive))
            (with-current-buffer archive (save-buffer))))
        (when (buffer-modified-p) (save-buffer))))
    (when (called-interactively-p 'interactive)
      (message "org-calsync: %d entr%s archived"
               (length marks) (if (= (length marks) 1) "y" "ies")))
    (length marks)))

;;;; Deleting what is over

(defcustom org-calsync-delete-after-days nil
  "Days an untouched event stays in the calendar file after its last day.

A sync deletes an imported event once this many whole days have passed
since it ended, if nobody has touched it: no note, no clock, no TODO
state, no tag and no sub-heading, as `org-calsync--pristine-p' judges.
Such an entry only repeats what the source said, and once the event is
over the source has nothing more to say.  An entry somebody did touch
stays, until `org-calsync-archive' moves it.  A repeating event is never
over.

An event already this far over is not imported either: sources report a
day or two back, and what is deleted would otherwise come back with every
sync.

0 deletes what ended before today.  nil deletes nothing."
  :type '(choice (const :tag "Never" nil) natnum)
  :group 'org-calsync)

(defun org-calsync--over-p (ts)
  "Non-nil when timestamp string TS is past `org-calsync-delete-after-days'."
  (and org-calsync-delete-after-days
       (org-calsync--timestamp-ended-p ts org-calsync-delete-after-days)))

(defun org-calsync--delete-over ()
  "Delete untouched imported events here that are over; return how many.

Over and untouched are `org-calsync-delete-after-days'."
  (let (over)
    (when org-calsync-delete-after-days
      (goto-char (point-min))
      (org-map-entries
       (lambda ()
         (when (and (org-entry-get nil "UID")
                    (org-calsync--pristine-p)
                    (org-calsync--over-p (org-calsync--event-timestamp)))
           (push (point-marker) over)))
       nil))
    (org-calsync--delete-entries over)))

;;;; Applying a fetch

(defun org-calsync--unsaved-buffer (file)
  "Return the buffer visiting FILE when it has changes not yet saved."
  (let ((buffer (and file (find-buffer-visiting file))))
    (and buffer (buffer-modified-p buffer) buffer)))

(defun org-calsync-apply (events &optional feed sync)
  "Merge EVENTS -- a list of event plists -- into the calendar file.

Each event is upserted by its `:UID:': found anywhere in the agenda files or
the calendar's archive it is updated in place, otherwise it is appended to the
calendar file.  Only
machine-owned fields are written; see `org-calsync--merge'.

FEED, a symbol, is recorded on every entry written.  With SYNC non-nil the
result is a full mirror of it: entries of that feed whose UID is absent from
EVENTS are pruned, but only where they are still untouched mirrors.  A sync
also deletes untouched events that are over, and does not import new ones
that already are; see `org-calsync-delete-after-days'.  Without
SYNC nothing is ever removed, which is what makes importing a one-off ics file
safe -- a file that arrived by mail is a fragment of somebody's calendar, not
a statement about what no longer exists.

A sync saves every file it writes, so it writes none whose buffer already
had unsaved changes: they would be saved with it, before their author
chose to.  With the calendar file in that state nothing is merged at all;
an event found in another such buffer is counted as skipped and left as it
was there, to be brought up to date by a later sync.

Returns (ADDED UPDATED SKIPPED REMOVED)."
  (let* ((cal-file (org-calsync-file))
         (cal-buf (if (org-calsync--unsaved-buffer cal-file)
                      (user-error "%s has unsaved changes; save it and sync again"
                                  (abbreviate-file-name cal-file))
                    (find-file-noselect cal-file)))
         ;; The calendar file is excluded here and searched through CAL-BUF,
         ;; whose unsaved state is the truth during this run.
         (archive-file (org-calsync--archive-file cal-buf))
         (archive-buf (and archive-file (file-exists-p archive-file)
                           (find-file-noselect archive-file)))
         (other-files (seq-filter #'file-exists-p
                                  (seq-difference
                                   (and (fboundp 'org-agenda-files)
                                        (org-agenda-files))
                                   (list cal-file archive-file))))
         (held (delq nil (mapcar #'org-calsync--unsaved-buffer
                                 (cons archive-file other-files))))
         (touched (list cal-buf))
         (added 0) (updated 0) (skipped 0) (removed 0)
         (seen '()))
    ;; The header goes into an empty file only, so it is never duplicated.
    (with-current-buffer cal-buf
      (org-with-wide-buffer
       (when (= (buffer-size) 0)
         (insert "#+title: Calendar (imported events; safe to clock/annotate/refile)\n"
                 "# Managed by org-calsync: a sync writes only title, time and place.\n\n"))))
    (dolist (f events)
      (if (null f)
          (cl-incf skipped)
        (setq f (if feed (plist-put (copy-sequence f) :feed feed) f))
        (push (plist-get f :uid) seen)
        (let ((loc (org-calsync--find-uid
                    (plist-get f :uid) cal-buf
                    (append other-files (and archive-buf (list archive-buf))))))
          (when (and loc (memq (car loc) held))
            (cl-incf skipped)
            (setq loc 'held))
          ;; An archived event the source has moved to where archiving would
          ;; not have taken it is not long over after all.  Left in the
          ;; archive it would be updated where no agenda looks, so it goes
          ;; back, with whatever was written under it.
          (when (and (consp loc)
                     (eq (car loc) archive-buf)
                     (not (org-calsync--timestamp-ended-p
                           (plist-get f :timestamp)
                           org-calsync-archive-after-days)))
            (cl-pushnew archive-buf touched)
            (setq loc (cons cal-buf (org-calsync--unarchive
                                     archive-buf (cdr loc) cal-buf))))
          (cond
           ((eq loc 'held))
           ((and (null loc) sync
                 (org-calsync--over-p (plist-get f :timestamp))))
           (loc
            (with-current-buffer (car loc)
              (cl-pushnew (current-buffer) touched)
              (org-with-wide-buffer
               (goto-char (cdr loc))
               (org-calsync--merge f))
              (cl-incf updated)))
           (t
            (with-current-buffer cal-buf
              (org-with-wide-buffer
               (goto-char (point-max))
               (unless (bolp) (insert "\n"))
               (org-calsync--insert-entry f))
              (cl-incf added)))))))
    (when sync
      (with-current-buffer cal-buf
        (org-with-wide-buffer
         (when feed
           (setq removed (org-calsync--prune feed seen)))
         (cl-incf removed (org-calsync--delete-over)))))
    (dolist (b touched)
      (when (buffer-live-p b)
        (with-current-buffer b
          (when (buffer-modified-p) (save-buffer)))))
    (list added updated skipped removed)))

;;;; Syncing a source

(defvar org-calsync-after-sync-hook nil
  "Hook run after a feed has been synced into the calendar file.

A sync can create the calendar file where there was none, which a
configuration that builds `org-agenda-files' by hand has to be told
about.  What that costs -- a rescan of a directory, a cache rebuilt --
belongs to the configuration, not here.")

;;;###autoload
(defun org-calsync (&optional feed)
  "Sync FEED from `org-calsync-sources' into the calendar file.

A full mirror: what the source no longer has is pruned, so cancelled meetings
do not linger.  Interactively, prompts for the feed when there is more than
one."
  (interactive)
  (let* ((feed (or feed
                   (if (= 1 (length org-calsync-sources))
                       (caar org-calsync-sources)
                     (org-calsync--read-feed "Feed: " t))))
         (spec (cdr (assq feed org-calsync-sources)))
         (fetch (plist-get spec :fetch)))
    (unless spec (user-error "No such feed: %s" feed))
    (unless (functionp fetch) (user-error "Feed %s has no :fetch" feed))
    (let* ((category (plist-get spec :category))
           (events (mapcar (lambda (f)
                             (if (and category (null (plist-get f :category)))
                                 (plist-put (copy-sequence f) :category category)
                               f))
                           (funcall fetch))))
      (pcase-let ((`(,a ,u ,s ,r) (org-calsync-apply events feed t)))
        (run-hooks 'org-calsync-after-sync-hook)
        (message "%s: +%d ~%d -%d skip %d" feed a u r s)
        (list a u s r)))))

(provide 'org-calsync)

;;; org-calsync.el ends here
