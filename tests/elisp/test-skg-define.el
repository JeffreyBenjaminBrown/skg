;;; test-skg-define.el --- Tests for skg-define  -*- lexical-binding: t; -*-

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'skg-define)

(defun test-skg-define--candidate (display)
  "The candidate shown as DISPLAY, from the real docs, or nil."
  (seq-find (lambda (term) (equal (skg-define--term-display term) display))
            (skg-define--candidates)))

(defun test-skg-define--line-of (term)
  "The text of the line TERM points to, from its file."
  (with-temp-buffer
    (insert-file-contents (expand-file-name (skg-define--term-file term)
                                            skg--project-root))
    (forward-line (1- (skg-define--term-line term)))
    (buffer-substring-no-properties (point) (line-end-position))))

(ert-deftest test-skg-define-candidates-from-the-real-docs ()
  "The candidates, read from the real docs, hold a glossary headline's
names, a bold glossary term, and a COMMANDS.org key and command, each
at the line that defines it."
  (let (( stale (test-skg-define--candidate "stale (glossary.org)") )
        ( key (test-skg-define--candidate "C-c f i (COMMANDS.org)") )
        ( command (test-skg-define--candidate
                   "skg-search-interactive (COMMANDS.org)") )
        ( bold (test-skg-define--candidate "clean baseline (glossary.org)") ))
    (should stale)
    (should (equal (test-skg-define--line-of stale)
                   "*** baseline, stale, edited, unedited"))
    (should key)
    (should (string-match-p "\\`\\*+ C-c f i +: skg-search-interactive"
                            (test-skg-define--line-of key)))
    (should (equal (skg-define--term-line key)
                   (skg-define--term-line command)))
    (should bold)
    (should (string-match-p "\\*clean baseline\\*"
                            (test-skg-define--line-of bold)))
    ;; A section title is not a candidate: only keys and commands are.
    (should-not (test-skg-define--candidate "text search (COMMANDS.org)"))))

(ert-deftest test-skg-define-reads-the-docs-once ()
  "Asked interactively, skg-define reads the docs once, for the prompt
and the match both."
  (let (( reads 0 )
        ( visited nil )
        ( read-candidates (symbol-function 'skg-define--candidates) ))
    (cl-letf (( (symbol-function 'skg-define--candidates)
                (lambda () (setq reads (1+ reads)) (funcall read-candidates)) )
              ( (symbol-function 'completing-read)
                (lambda (&rest _) "stale (glossary.org)") )
              ( (symbol-function 'skg-define--visit)
                (lambda (term) (setq visited term)) ))
      (call-interactively #'skg-define))
    (should (= reads 1))
    (should (equal (skg-define--term-display visited) "stale (glossary.org)"))))

(ert-deftest test-skg-define-matching ()
  "A shown candidate is itself; a name equal ignoring case wins over
names containing it; else every candidate containing it matches."
  (let* (( make (lambda (name file)
                  (skg-define--term-create :name name :file file
                                           :line 1 :column 0)) )
         ( stale (funcall make "stale" "docs/glossary.org") )
         ( stale-graphnode (funcall make "edited stale graphnode"
                                    "docs/glossary.org") )
         ( search (funcall make "C-c f i" "docs/COMMANDS.org") )
         ( candidates (list stale stale-graphnode search) ))
    (should (equal (skg-define--matches "stale (glossary.org)" candidates)
                   (list stale)))
    (should (equal (skg-define--matches "STALE" candidates) (list stale)))
    (should (equal (skg-define--matches "Stal" candidates)
                   (list stale stale-graphnode)))
    (should (equal (skg-define--matches "c-c f" candidates) (list search)))
    (should-not (skg-define--matches "nothing like it" candidates))))

(ert-deftest test-skg-define-visits-the-defining-line ()
  "Choosing a term opens its file, folds opened, at its line; several
matches are offered again, narrowed; none is said."
  (let (( opened nil ))
    (unwind-protect
        (progn
          (skg-define "stale")
          (setq opened (current-buffer))
          (should (equal (buffer-file-name)
                         (expand-file-name "docs/glossary.org"
                                           skg--project-root)))
          (should (looking-at-p "\\*\\*\\* baseline, stale, edited, unedited"))
          (should-not (invisible-p (point)))
          (let (( offered nil ))
            (cl-letf (( (symbol-function 'completing-read)
                        (lambda (_prompt collection &rest _)
                          (setq offered collection)
                          "skg-goto-by-id-and-close-this (COMMANDS.org)") ))
              (skg-define "-AND-close-this"))
            (should (member "skg-goto-by-id-and-close-this (COMMANDS.org)"
                            offered))
            (should (member "skg-goto-most-focused-and-close-this (COMMANDS.org)" offered))
            (should-not (seq-find (lambda (shown)
                                    (not (string-search "-and-close-this"
                                                        (downcase shown))))
                                  offered)))
          (should (looking-at-p
                   "\\*+ C-c G i +: skg-goto-by-id-and-close-this"))
          (let (( said nil ))
            (cl-letf (( (symbol-function 'message)
                        (lambda (format-string &rest args)
                          (setq said (apply #'format format-string args))) ))
              (skg-define "no such term at all"))
            (should (equal said "No term in the glossary or COMMANDS.org matches no such term at all"))))
      (dolist (file '("docs/glossary.org" "docs/COMMANDS.org"))
        (let (( buf (get-file-buffer
                     (expand-file-name file skg--project-root)) ))
          (when buf (kill-buffer buf)))))))

(ert-deftest test-skg-define-in-an-open-edited-narrowed-doc ()
  "When the doc is already open, edited (a line added above the term)
and narrowed elsewhere, skg-define widens it, finds the defining line
by its text, and opens only the folds around it, not every fold."
  (let* (( file (expand-file-name "docs/glossary.org" skg--project-root) )
         ( buf (find-file-noselect file) ))
    (unwind-protect
        (with-current-buffer buf
          (goto-char (point-min))
          (insert "* an added headline\nadded text\n")
          (goto-char (point-max))
          (narrow-to-region (- (point-max) 10) (point-max))
          (widen)
          (org-overview)
          (narrow-to-region (- (point-max) 10) (point-max))
          (skg-define "stale")
          (should (eq (current-buffer) buf))
          (should-not (buffer-narrowed-p))
          (should (looking-at-p "\\*\\*\\* baseline, stale, edited, unedited"))
          (should-not (invisible-p (point)))
          (goto-char (point-min))
          (search-forward "added text")
          (should (invisible-p (point)))) ;; that fold stays closed
      (with-current-buffer buf (set-buffer-modified-p nil))
      (kill-buffer buf))))

(ert-deftest test-skg-define-keyed-in-zippy-mode ()
  "C-c h d is bound in content views, reports and buffers visiting a
.skg file too, so zippy mode, which reads only those maps, reaches it
as \"f d\"."
  (require 'skg-keymaps-and-aliases)
  (should (eq (lookup-key skg-file-minor-mode-map (kbd "C-c h d"))
              'skg-define))
  (should (eq (lookup-key skg-content-view-mode-map (kbd "C-c h d"))
              'skg-define))
  (should (eq (lookup-key skg-report-mode-map (kbd "C-c h d"))
              'skg-define)))

(ert-deftest test-skg-define-keybinding ()
  "C-c h d is bound globally to skg-define."
  (require 'skg-keymaps-and-aliases)
  (should (eq (lookup-key global-map (kbd "C-c h d")) 'skg-define)))

(provide 'test-skg-define)
