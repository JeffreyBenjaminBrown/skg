;;; skg-diff-view-motions.el --- Move between the diff view's changes  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; The motions of the diff view ('docs/diff-view.org'): C-c r n and
;;; C-c r p, then 'c' (any), 'u' (unprocessed) or 'p' (processed), move
;;; to the next or previous headline with change facts
;;; ('skg-diffView-goto-next-change' and its eleven siblings, all
;;; through 'skg--diffView-goto-change'); a capital last letter visits
;;; every one. Marking a change processed is 'skg-processed.el's, which
;;; also says whether a headline's change is processed
;;; ('skg--processed-p'). Its Neovim twin is
;;; 'nvim/lua/skg/diff_view_motions.lua'.
;;;
;;; A headline with change facts is one whose metadata carries a
;;; '(leaves ...)' fact. It is processed when its '(processed ...)' names every
;;; object that fact lists, and otherwise unprocessed. Outside the diff view no
;;; headline carries one, so these commands report no change there.
;;;
;;; The plain commands skip a write-protected occurrence (☮, but not a ghost)
;;; standing directly in a folder whose changed label says "(other files)"
;;; ('other_files' in 'shared/herald-styles.json'): the member records that
;;; relationship in its own file, and its change is drawn, and visited, at
;;; its node's editable occurrence; they visit it when the buffer holds no
;;; such occurrence. The commands ending in '-anywhere' (a capital last
;;; letter) visit every headline with change facts. So in any buffer of
;;; the diff view the plain commands reach each change at least once.
;;;
;;; Code:

(require 'cl-lib)
(require 'org)
(require 'skg-metadata)
(require 'skg-change-facts) ; for skg--processed-leaves
(require 'skg-processed) ; for skg--processed-p
(require 'skg-sexpr-search)
(require 'skg-shared) ; for skg-shared-folder-heralds

(defun skg-diffView-goto-next-change ()
  "Move point to the next headline with change facts after point,
skipping a write-protected member of a folder of other files'
relationships."
  (interactive)
  (skg--diffView-goto-change 'next nil nil))

(defun skg-diffView-goto-next-unprocessed-change ()
  "Move point to the next unprocessed headline with change facts after
point, skipping a write-protected member of a folder of other files'
relationships."
  (interactive)
  (skg--diffView-goto-change 'next 'unprocessed nil))

(defun skg-diffView-goto-next-processed-change ()
  "Move point to the next processed headline with change facts after
point, skipping a write-protected member of a folder of other files'
relationships."
  (interactive)
  (skg--diffView-goto-change 'next 'processed nil))

(defun skg-diffView-goto-previous-change ()
  "Move point to the previous headline with change facts before point,
skipping a write-protected member of a folder of other files'
relationships."
  (interactive)
  (skg--diffView-goto-change 'previous nil nil))

(defun skg-diffView-goto-previous-unprocessed-change ()
  "Move point to the previous unprocessed headline with change facts
before point, skipping a write-protected member of a folder of other
files' relationships."
  (interactive)
  (skg--diffView-goto-change 'previous 'unprocessed nil))

(defun skg-diffView-goto-previous-processed-change ()
  "Move point to the previous processed headline with change facts
before point, skipping a write-protected member of a folder of other
files' relationships."
  (interactive)
  (skg--diffView-goto-change 'previous 'processed nil))

(defun skg-diffView-goto-next-change-anywhere ()
  "Move point to the next headline with change facts after point."
  (interactive)
  (skg--diffView-goto-change 'next nil t))

(defun skg-diffView-goto-next-unprocessed-change-anywhere ()
  "Move point to the next unprocessed headline with change facts after point."
  (interactive)
  (skg--diffView-goto-change 'next 'unprocessed t))

(defun skg-diffView-goto-next-processed-change-anywhere ()
  "Move point to the next processed headline with change facts after point."
  (interactive)
  (skg--diffView-goto-change 'next 'processed t))

(defun skg-diffView-goto-previous-change-anywhere ()
  "Move point to the previous headline with change facts before point."
  (interactive)
  (skg--diffView-goto-change 'previous nil t))

(defun skg-diffView-goto-previous-unprocessed-change-anywhere ()
  "Move point to the previous unprocessed headline with change facts before point."
  (interactive)
  (skg--diffView-goto-change 'previous 'unprocessed t))

(defun skg-diffView-goto-previous-processed-change-anywhere ()
  "Move point to the previous processed headline with change facts before point."
  (interactive)
  (skg--diffView-goto-change 'previous 'processed t))

(defun skg--diffView-goto-change (direction processed anywhere)
  "Move point to the nearest headline with change facts after point (DIRECTION
'next) or before it (DIRECTION 'previous), in buffer order, without
wrapping: one that is PROCESSED ('processed or 'unprocessed), or
any headline with change facts when PROCESSED is nil. Unless ANYWHERE,
skip one that `skg--diffView-change-of-other-files-p' calls a change of
other files. Point lands at the start of that headline's line, where
it is easiest to see. When there is none, say so and leave point; if
the command with ANYWHERE would find one, say which key that is."
  (let ((target (skg--diffView-change-position direction processed anywhere)))
    (if target
        (goto-char target)
      (message "%s" (skg--diffView-no-change-message
                     direction processed
                     (and (not anywhere)
                          (skg--diffView-change-position
                           direction processed t)))))))

(defun skg--diffView-no-change-message (direction processed others-exist)
  "What a motion between changes in DIRECTION, of kind PROCESSED, says
when it finds none. OTHERS-EXIST non-nil when it skipped some that its
'-anywhere' command, whose key it names, would visit."
  (let ((kind (concat (if (eq direction 'next) "further" "earlier")
                      (when processed (concat " " (symbol-name processed))))))
    (if others-exist
        (format "No %s change but ☮ ones in \"(other files)\" folders; C-c r %s %s visits them"
                kind
                (if (eq direction 'next) "n" "p")
                (pcase processed
                  ('processed "P") ('unprocessed "U") (_ "C")))
      (format "No %s change" kind))))

(defun skg--diffView-change-position (direction processed anywhere)
  "Where `skg--diffView-goto-change' would move point, or nil."
  (let ((start-pos (point))
        (step (if (eq direction 'next) 1 -1)))
    (save-excursion
      (beginning-of-line)
      (cl-loop for change-pos = (skg--diffView-change-start-on-line
                                 processed anywhere)
               when (and change-pos
                         (if (eq direction 'next)
                             (> change-pos start-pos)
                           (< change-pos start-pos)))
               return change-pos
               while (and (zerop (forward-line step))
                          (not (eobp)))))))

(defun skg--diffView-change-start-on-line (processed anywhere)
  "On a headline with change facts that is PROCESSED (any when nil),
and, unless ANYWHERE, is no change of other files
\(`skg--diffView-change-of-other-files-p'), the position of the start
of its line; otherwise nil."
  (when (looking-at "^\\*+ (skg")
    (let ((line-start (match-beginning 0))
          (metadata-sexp (ignore-errors
                           (skg--metadata-sexp-at-point-or-nil))))
      (when (and metadata-sexp
                 (skg--processed-leaves metadata-sexp)
                 (pcase processed
                   ('processed (skg--processed-p metadata-sexp))
                   ('unprocessed (not (skg--processed-p metadata-sexp)))
                   (_ t))
                 (or anywhere
                     (not (skg--diffView-change-of-other-files-p
                           metadata-sexp))))
        line-start))))

(defun skg--diffView-change-of-other-files-p (metadata-sexp)
  "Non-nil when the headline at point, with METADATA-SEXP, is a
write-protected occurrence (☮, not a ghost) and its parent is a folder
of other files: one listed by 'other_files', in 'folder_heralds' of
'shared/herald-styles.json'; or a forksFolder, where the occurrence is
born only of forking the folder's viewparent
\(`skg--born-only-forking-its-folders-viewparent-p'), which it records
in its own file; and its node stands editable elsewhere in the buffer
\(`skg--diffView-node-stands-editable-in-buffer-p'). Its changes are
drawn at that editable occurrence, so the plain motions skip it. Where
the buffer holds none, they visit it: its changes are drawn nowhere
else, and none that a commit of the processed waits for may be out of
their reach. A ghost is visited: a deleted forker's fork, say, is
drawn nowhere else. So is a forkee or a mutual in a forksFolder: the
viewparent records that fork."
  (and (skg--node-write-protected-p metadata-sexp)
       (save-excursion
         (and (org-up-heading-safe)
              (let ((folder (skg--folder-atom
                             (ignore-errors
                               (skg--metadata-sexp-at-point-or-nil)))))
                (and folder
                     (or (member (symbol-name folder)
                                 (skg-shared-folder-heralds 'other_files))
                         (and (eq folder 'forksFolder)
                              (skg--born-only-forking-its-folders-viewparent-p
                               metadata-sexp)))))))
       (skg--diffView-node-stands-editable-in-buffer-p
        (skg--metadata-gnid metadata-sexp))))

(defun skg--diffView-node-stands-editable-in-buffer-p (gnid)
  "Non-nil when some headline of the buffer is an occurrence of GNID
that is not write-protected: where the refresh draws every change the
node records. A buffer not extended to every change can lack one, as
after an empty fork (C-c m e) redraws it with its roots kept: the new
fork then stands only in its original's forks folder."
  (and gnid
       (save-excursion
         (goto-char (point-min))
         (let ((needle (format "(gnid %s)" gnid)))
           (cl-loop
            while (search-forward needle nil t)
            thereis
            (save-excursion
              (beginning-of-line)
              (and (looking-at "^\\*+ (skg")
                   (let ((occurrence (ignore-errors
                                       (skg--metadata-sexp-at-point-or-nil))))
                     (and (skg--occurrence-sexp-p occurrence)
                          (equal (skg--metadata-gnid occurrence) gnid)
                          (not (skg--node-write-protected-p occurrence)))))))))))

(defun skg--born-only-forking-its-folders-viewparent-p (metadata-sexp)
  "Non-nil when METADATA-SEXP's birth facts name '(forks out 2)' and no
'(forks in 2)': a member of a forksFolder that forks the folder's
viewparent, which does not fork it."
  (let ((birth (skg-sexp-cdr-at-path metadata-sexp '(skg view birth))))
    (and (member '(forks out 2) birth)
         (not (member '(forks in 2) birth)))))

(provide 'skg-diff-view-motions)
