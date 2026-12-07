;;; skg-define.el --- Go to where the docs define a term  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; 'skg-define' (C-c h d, bound globally) asks for a term, completing
;;; over every term the docs define, and opens that doc at the line
;;; that defines it, its folds opened. The terms
;;; ('skg-define--candidates') are each comma-separated name in a
;;; headline of 'docs/glossary.org', each term set in bold there
;;; ('*stale*'), and each key and command name in a headline of
;;; 'docs/COMMANDS.org' ('C-c f i', 'skg-search-interactive', 'M-x
;;; skg-reload'). Typed
;;; text that is no candidate is matched ignoring case: a term equal
;;; to it, or else one containing it, is visited; several are offered
;;; again; none is said. The repo root is 'skg--project-root'
;;; ('skg-request-text-search.el'), which the search's help (C-c f i,
;;; option h) uses too. The Neovim twin is 'nvim/lua/skg/define.lua'.
;;;
;;; Code:

(require 'cl-lib)
(require 'org)
(require 'subr-x)
(require 'skg-request-text-search) ; for skg--project-root

(defconst skg-define--glossary-file "docs/glossary.org"
  "The glossary, relative to the repo root.")

(defconst skg-define--commands-file "docs/COMMANDS.org"
  "The command reference, relative to the repo root.")

(cl-defstruct (skg-define--term (:constructor skg-define--term-create))
  "A term the docs define: its NAME, the FILE (relative to the repo
root) and LINE (1-based) that define it, and the COLUMN there."
  name file line column)

(defun skg-define--term-display (term)
  "How TERM is offered: its name, then its file in parentheses."
  (format "%s (%s)" (skg-define--term-name term)
          (file-name-nondirectory (skg-define--term-file term))))

(defun skg-define (phrase &optional candidates)
  "Open the doc that defines PHRASE, at the line that defines it.
Interactively, ask for PHRASE, completing over every term in
'docs/glossary.org' and every key and command in 'docs/COMMANDS.org'
\(`skg-define--candidates'; CANDIDATES, when given, is that list, so
that the docs are read once). A PHRASE that is no candidate is matched
ignoring case, as `skg-define--matches' says: one match is visited,
several are offered again, none is said."
  (interactive
   (let (( candidates (skg-define--candidates) ))
     (list (completing-read
            "Define: "
            (mapcar #'skg-define--term-display candidates))
           candidates)))
  (skg-define--visit-match phrase (or candidates (skg-define--candidates))))

(defun skg-define--visit-match (phrase candidates)
  "Visit the one term of CANDIDATES that PHRASE matches; when several
match, ask again among them; when none, say so."
  (let (( matches (skg-define--matches phrase candidates) ))
    (cond
     ((null matches)
      (message "No term in the glossary or COMMANDS.org matches %s"
               phrase))
     ((null (cdr matches))
      (skg-define--visit (car matches)))
     (t (skg-define--visit-match
         (completing-read
          "Define: " (mapcar #'skg-define--term-display matches) nil t)
         matches)))))

(defun skg-define--matches (phrase candidates)
  "The terms of CANDIDATES that PHRASE names: the one shown as PHRASE,
else those whose name equals PHRASE ignoring case, else those whose
shown form contains PHRASE ignoring case."
  (let (( wanted (downcase (string-trim phrase)) ))
    (or (cl-remove-if-not
         (lambda (term) (equal (skg-define--term-display term) phrase))
         candidates)
        (cl-remove-if-not
         (lambda (term) (equal (downcase (skg-define--term-name term))
                               wanted))
         candidates)
        (cl-remove-if-not
         (lambda (term) (string-search
                         wanted (downcase (skg-define--term-display term))))
         candidates))))

(defun skg-define--visit (term)
  "Open TERM's file, widened, with point where TERM is defined and the
folds hiding it opened. The line comes from the file on disk; in a
buffer edited since, it is found again by its text
\(`skg-define--defining-line-start')."
  (let (( file (expand-file-name (skg-define--term-file term)
                                 (skg-define--repo-root)) ))
    (find-file file)
    (widen)
    (goto-char (skg-define--defining-line-start term file))
    (forward-char (min (skg-define--term-column term)
                       (- (line-end-position) (point))))
    (org-reveal)))

(defun skg-define--defining-line-start (term file)
  "Where the line that defines TERM starts in the current buffer, which
visits FILE, widened. TERM's line number is FILE's on disk; when the
buffer is modified, the line is the one, of those with the same text
as that line on disk, nearest that number, if any is."
  (let (( line (skg-define--term-line term) ))
    (save-excursion
      (or (and (buffer-modified-p)
               (let (( text (with-temp-buffer
                              (insert-file-contents file)
                              (forward-line (1- line))
                              (buffer-substring-no-properties
                               (point) (line-end-position))) )
                     ( best nil ))
                 (goto-char (point-min))
                 (while (re-search-forward
                         (concat "^" (regexp-quote text) "$") nil t)
                   (let (( found (line-beginning-position) ))
                     (when (or (null best)
                               (< (abs (- (line-number-at-pos found) line))
                                  (abs (- (line-number-at-pos best) line))))
                       (setq best found))))
                 best))
          (progn (goto-char (point-min))
                 (forward-line (1- line))
                 (point))))))

(defun skg-define--repo-root ()
  "The repo root, or a user error when it is unknown."
  (or skg--project-root
      (user-error "Cannot locate the repo root to find the docs")))

(defun skg-define--candidates ()
  "Every term the glossary and COMMANDS.org define, glossary first,
each name shown once per file."
  (let (( root (skg-define--repo-root) )
        ( shown (make-hash-table :test #'equal) ))
    (cl-remove-if
     (lambda (term)
       (let (( display (skg-define--term-display term) ))
         (prog1 (gethash display shown)
           (puthash display t shown))))
     (append (skg-define--glossary-terms root skg-define--glossary-file)
             (skg-define--commands-terms root skg-define--commands-file)))))

(defun skg-define--file-lines (root file)
  "The lines of FILE (relative to ROOT), or a user error when absent."
  (let (( path (expand-file-name file root) ))
    (unless (file-exists-p path)
      (user-error "Doc not found: %s" path))
    (with-temp-buffer
      (insert-file-contents path)
      (split-string (buffer-string) "\n"))))

(defconst skg-define--headline-regex "\\`\\*+ \\(.*\\)\\'"
  "An Org headline line; group 1 is its title.")

(defconst skg-define--bold-regex
  "\\(?:\\`\\|[^[:alnum:]*]\\)\\(\\*\\([^*[:space:]]\\(?:[^*]*[^*[:space:]]\\)?\\)\\*\\)\\(?:[^[:alnum:]*]\\|\\'\\)"
  "A term set in Org bold ('*stale*'); group 1 is the term with its
stars, group 2 the term.")

(defun skg-define--glossary-terms (root file)
  "The terms FILE (the glossary, relative to ROOT) defines: each
comma-separated name in each headline, without its quotation marks,
then each term set in bold in its text, each where it stands. A
headline's name comes before the same name in bold."
  (let (( headline-terms nil )
        ( bold-terms nil )
        ( line-number 0 ))
    (dolist (line (skg-define--file-lines root file))
      (setq line-number (1+ line-number))
      (if (string-match skg-define--headline-regex line)
          (dolist (name (split-string (match-string 1 line) "," t))
            (let (( name (string-trim (string-replace "\"" "" name)
                                      "[ \t']+" "[ \t']+") ))
              (unless (string-empty-p name)
                (push (skg-define--term-create
                       :name name :file file :line line-number :column 0)
                      headline-terms))))
        (let (( start 0 ))
          (while (string-match skg-define--bold-regex line start)
            (push (skg-define--term-create
                   :name (match-string 2 line) :file file
                   :line line-number :column (match-beginning 1))
                  bold-terms)
            (setq start (match-end 1))))))
    (append (nreverse headline-terms) (nreverse bold-terms))))

(defconst skg-define--command-name-regex "\\`\\(skg-\\|:Skg\\)"
  "How a command's name begins: 'skg-' in Emacs, ':Skg' in Neovim.")

(defun skg-define--command-name-starting (text)
  "The first word of TEXT (after any 'M-x '), when it names a
command; else nil."
  (let (( word (car (split-string (string-remove-prefix "M-x " text))) ))
    (and word
         (string-match-p skg-define--command-name-regex word)
         word)))

(defun skg-define--commands-terms (root file)
  "The keys and command names the headlines of FILE (COMMANDS.org,
relative to ROOT) name: in 'KEY : TEXT', the key, and the command TEXT
begins with, if any; in any other headline, the command it begins
with, if any ('M-x skg-show-unsaved-changes')."
  (let (( terms nil )
        ( line-number 0 ))
    (dolist (line (skg-define--file-lines root file))
      (setq line-number (1+ line-number))
      (when (string-match skg-define--headline-regex line)
        (let* (( title (string-trim (match-string 1 line)) )
               ( sides (split-string title "[ \t]+:[ \t]+") )
               ( names (delq nil
                             (if (cdr sides)
                                 (list (car sides)
                                       (skg-define--command-name-starting
                                        (cadr sides)))
                               (list (skg-define--command-name-starting
                                      title)))) ))
          (dolist (name names)
            (push (skg-define--term-create
                   :name name :file file :line line-number :column 0)
                  terms)))))
    (nreverse terms)))

(provide 'skg-define)
