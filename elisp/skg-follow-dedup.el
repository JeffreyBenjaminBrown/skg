;;; skg-follow-dedup.el --- Cover what a followed-and-followers-folder member restates  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; A member of a followed-and-followers folder often says what the folder's note says:
;;; its title, its body, or both, are the note's. Where so, overlays
;;; say it in the member's title, b being the note's ancestor letter
;;; as counted from the member (its grandparent, past the folder):
;;; - both: the title reads "<b unchanged>", and the lines under it,
;;;   up to the member's next headline, are hidden; the newline hidden
;;;   with them is the headline's own, the last one being left to end
;;;   the line, which a fold of the folder leaves shown; where a fold
;;;   of the member hides those lines, the fold draws them, as Org's
;;;   ellipsis ('skg-follow-dedup--hide-under-title'); unfolded, no
;;;   ellipsis shows, since "<b unchanged>" says what is hidden;
;;; - the title alone: the title reads "<b with a different body>",
;;;   or "<b, body not shown>" where the view omits either body
;;;   ('omittedBody'), so that whether the bodies differ is unknown;
;;; - the body alone: the title is shown, and the body reads
;;;   "<b's body unchanged>".
;;; Two empty bodies are equal. A body the view does not draw (a
;;; write-protected node's 'omittedBody') equals none, nor differs
;;; from any.
;;; The buffer keeps the real text, which a save sends as it is; the
;;; overlays are drawing only. 'skg-follow-dedup-overlay', buffer-local,
;;; turns them on (the default) or off; 'skg-toggle-follow-dedup-overlay'
;;; (C-c v u) toggles it, so that the text can be read and edited.
;;; An edit that makes the two differ removes the overlay.
;;;
;;; The overlays are tagged (overlay-put ov 'skg-follow-dedup t) and found
;;; by that tag, as the herald overlays are ('heralds-minor-mode.el',
;;; PITFALL: ORPHANED OVERLAYS). This file draws only when called, and
;;; the herald machinery calls it: 'heralds-apply-to-buffer' draws them
;;; all ('skg-follow-dedup-refresh-buffer'), 'heralds-after-change'
;;; redraws those an edit can change ('skg-follow-dedup-refresh-region'),
;;; and so does the delta redraw ('skg-redraw-delta.el',
;;; 'skg-follow-dedup-refresh-lines'); turning 'heralds-minor-mode' off
;;; clears them.
;;;
;;; Code:

(require 'seq)
(require 'skg-metadata)
(require 'skg-overlays)

(defvar-local skg-follow-dedup-overlay t
  "Non-nil: in this buffer, overlays say what a followed-and-followers-folder member
restates of its note ('skg-follow-dedup.el').")

(defconst skg-follow-dedup--note-letter "b"
  "The ancestor letter of a followed-and-followers-folder member's note: its
grandparent, the folder its parent.")

(defun skg-toggle-follow-dedup-overlay ()
  "Toggle `skg-follow-dedup-overlay' in this buffer, and with it the
overlays that cover what a followed-and-followers-folder member restates of its note."
  (interactive)
  (setq skg-follow-dedup-overlay (not skg-follow-dedup-overlay))
  (skg-follow-dedup-refresh-buffer)
  (message "Restated titles and bodies are %s."
           (if skg-follow-dedup-overlay "covered" "shown")))

(defun skg-follow-dedup-refresh-buffer ()
  "Remove every restatement overlay, then, if `skg-follow-dedup-overlay',
draw those of each followed-and-followers folder."
  (skg-follow-dedup--clear (point-min) (point-max))
  (when skg-follow-dedup-overlay
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^\\*+[ \t]+(skg[ )].*followsFolder" nil t)
        (beginning-of-line)
        (when (skg-follow-dedup--followed-and-followers-folder-at-point-p)
          (skg-follow-dedup--draw-folder))
        (forward-line 1)))))

(defun skg-follow-dedup-refresh-region (start end)
  "Redraw the restatement overlays an edit of the lines from START to
END can change. Within one headline's lines, those are the followed-and-followers
folders around that headline (`skg-follow-dedup-refresh-lines'). Lines
holding more than one headline, which a paste or a redraw of the
whole view inserts, can hold any part of any followed-and-followers folder, so all of
them are redrawn (`skg-follow-dedup-refresh-buffer')."
  (when skg-follow-dedup-overlay
    (if (save-excursion
          (goto-char start)
          (forward-line 1)
          (and (<= (point) end)
               (re-search-forward "^\\*+[ \t]" end t)))
        (skg-follow-dedup-refresh-buffer)
      (skg-follow-dedup-refresh-lines (list start)))))

(defun skg-follow-dedup-refresh-lines (positions)
  "Redraw the restatement overlays an edit at each of POSITIONS can
change: those of the followed-and-followers folder holding the headline it falls in,
and of the followed-and-followers folder under that headline, whose note it is."
  (when skg-follow-dedup-overlay
    (let ((folders '()))
      (save-excursion
        (dolist (position positions)
          (goto-char position)
          (when (or (skg--headline-level-on-line)
                    (re-search-backward "^\\*+[ \t]" nil t))
            (beginning-of-line)
            (when (skg-follow-dedup--followed-and-followers-folder-at-point-p)
              (push (point) folders))
            (let ((parent (car (skg--ancestor-headline-starts-on-line 1))))
              (when (and parent
                         (save-excursion (goto-char parent)
                                         (skg-follow-dedup--followed-and-followers-folder-at-point-p)))
                (push parent folders)))
            (let ((child (skg-follow-dedup--followed-and-followers-folder-child)))
              (when child (push child folders)))))
        (dolist (folder (delete-dups folders))
          (goto-char folder)
          (skg-follow-dedup--draw-folder))))))

(defun skg-follow-dedup--clear (start end)
  "Delete the restatement overlays that overlap [START, END)."
  (skg-delete-overlays-tagged 'skg-follow-dedup start end))

(defun skg-follow-dedup--followed-and-followers-folder-at-point-p ()
  "Non-nil when the headline on the line at point is a followed-and-followers folder."
  (eq (skg--folder-atom (skg--metadata-sexp-at-point-or-nil)) 'followsFolder))

(defun skg-follow-dedup--followed-and-followers-folder-child ()
  "Where the followed-and-followers folder among the children of the headline at point
begins, or nil."
  (seq-find (lambda (child-start)
              (save-excursion
                (goto-char child-start)
                (skg-follow-dedup--followed-and-followers-folder-at-point-p)))
            (skg--descendant-headline-starts-on-line 1)))

(defun skg-follow-dedup--draw-folder ()
  "Redraw the restatement overlays of the members of the followed-and-followers folder
whose headline is on the line at point."
  (save-excursion
    (beginning-of-line)
    (let* ((note-start (car (skg--ancestor-headline-starts-on-line 1)))
           (note (and note-start
                      (save-excursion (goto-char note-start)
                                      (skg-follow-dedup--entry)))))
      (dolist (member-start (skg--descendant-headline-starts-on-line 1))
        (goto-char member-start)
        (let ((member (skg-follow-dedup--entry)))
          (skg-follow-dedup--clear (line-beginning-position)
                                 (if member (plist-get member :end)
                                   (line-end-position)))
          (when (and note member)
            (skg-follow-dedup--cover-member member note)))))))

(defun skg-follow-dedup--entry ()
  "For the node headline on the line at point, a plist: :title-start
and :title; :under-start, where the line after the headline begins;
:body, its body with trailing blanks dropped, \"\" when blank;
:body-known, nil when the view omits a body the node has
\('omittedBody'); and :end, where the next headline begins. Nil when
the headline is no node's."
  (let ((metadata (skg--metadata-on-line)))
    (when (and metadata (skg--occurrence-sexp-p (nth 2 metadata)))
      (save-excursion
        (goto-char (nth 1 metadata))
        (skip-chars-forward " \t")
        (let* ((title-start (point))
               (title (buffer-substring-no-properties title-start
                                                      (line-end-position)))
               (under-start (min (point-max) (1+ (line-end-position))))
               (end (progn (goto-char under-start)
                           (if (re-search-forward "^\\*+[ \t]" nil t)
                               (match-beginning 0)
                             (point-max))))
               (body (progn (goto-char end)
                            (skip-chars-backward " \t\n" under-start)
                            (buffer-substring-no-properties
                             under-start (point)))))
          (list :title-start title-start
                :title title
                :under-start under-start
                :body body
                :body-known (not (skg--omitted-body-p (nth 2 metadata)))
                :end end))))))

(defun skg-follow-dedup--cover-member (member note)
  "Draw what MEMBER restates of NOTE, each a `skg-follow-dedup--entry':
with its title and body, \"<b unchanged>\" over its title, and nothing
over the lines under it; with its title alone, \"<b with a different
body>\", or \"<b, body not shown>\" when the view omits either body;
with its nonblank body alone, \"<b's body unchanged>\" over the body.
A blank title restates nothing."
  (let* ((title (plist-get member :title))
         (title-start (plist-get member :title-start))
         (body (plist-get member :body))
         (under-start (plist-get member :under-start))
         (same-title (and (not (string-blank-p title))
                          (string= title (plist-get note :title))))
         (bodies-known (and (plist-get member :body-known)
                            (plist-get note :body-known)))
         (same-body (and bodies-known
                         (string= body (plist-get note :body)))))
    (cond ((and same-title same-body)
           (skg-follow-dedup--overlay title-start (+ title-start (length title))
                                    (format "<%s unchanged>"
                                            skg-follow-dedup--note-letter))
           (when (< under-start (plist-get member :end))
             (skg-follow-dedup--hide-under-title under-start
                                               (plist-get member :end))))
          (same-title
           (skg-follow-dedup--overlay title-start (+ title-start (length title))
                                    (format (if bodies-known
                                                "<%s with a different body>"
                                              "<%s, body not shown>")
                                            skg-follow-dedup--note-letter)))
          ((and same-body (not (string-empty-p body)))
           (skg-follow-dedup--overlay under-start (+ under-start (length body))
                                    (format "<%s's body unchanged>"
                                            skg-follow-dedup--note-letter))))))

(defun skg-follow-dedup--overlay (start end display &optional front-advance)
  "A restatement overlay over [START, END) drawn as DISPLAY: a string,
shown in the message face, or a `display' spec. FRONT-ADVANCE non-nil:
text inserted at START goes before the overlay."
  (let ((ov (make-overlay start end nil front-advance)))
    (overlay-put ov 'display
                 (if (stringp display)
                     (propertize display 'face 'heralds-message-face)
                   display))
    (overlay-put ov 'skg-follow-dedup t)
    (overlay-put ov 'evaporate t)))

(defconst skg-follow-dedup--hidden-unless-folded
  '(when (not (invisible-p position)) . "")
  "The `display' spec of the lines a member restates: nothing, unless a
fold hides them already. Redisplay draws a display string in place of
invisible text that begins where it does, so a plain \"\" would draw
nothing in place of the fold, and its ellipsis would be lost.")

(defun skg-follow-dedup--hide-under-title (under-start end)
  "Hide the lines of a member from UNDER-START, where the line after its
headline begins, to END, where the next headline begins, leaving one
newline to end the headline's line. The newline left is the last one,
before END, and the one hidden is the headline's own: a fold of the
followed-and-followers folder hides all of the folder but its last newline, which must
therefore be shown, or the next headline would be drawn on the
folder's line. Text typed at the end of the headline goes before the
overlay, not into it. Where a fold of the member hides these lines
\(its entry or its subtree), the fold, not the overlay, draws them, as
Org's ellipsis (`skg-follow-dedup--hidden-unless-folded')."
  (skg-follow-dedup--overlay (1- under-start)
                           (if (eq (char-before end) ?\n) (1- end) end)
                           skg-follow-dedup--hidden-unless-folded t))

(provide 'skg-follow-dedup)
