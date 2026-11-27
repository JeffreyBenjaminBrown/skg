;;; skg-sexpr-cycling.el --- S-left/S-right in the metadata editor  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; S-left / S-right in the metadata editor ('skg-sexpr-edit.el'):
;;; 'skg-sexp-edit-cycle-left' and 'skg-sexp-edit-cycle-right' replace
;;; the field value at point with the previous or next value the field
;;; may take, prompting for the arguments of one that takes them.
;;; Dispatch is based on the parent headline text; what a field's
;;; cycle runs through comes from 'shared/metadata-fields.json'
;;; ('skg-metadata-fields.el'), a nodeRepo's from the owned skgrepos.
;;; Whether to offer restoreRel asks 'skg--removed-membership-p'
;;; ('skg-restore-requests.el'). The keys are bound in
;;; 'skg-sexp-edit-mode-map' ('skg-keymaps-and-aliases.el').
;;;
;;; Code:

(require 'cl-lib)
(require 'skg-config)
(require 'skg-metadata)
(require 'skg-restore-requests) ; for skg--removed-membership-p
(require 'skg-metadata-fields)
(require 'skg-state)

;; Buffer-local in the edit buffer; defined in skg-sexpr-edit.el.
(defvar skg-sexp-edit--kind)
(defvar skg-sexp-edit--source-buffer)
(defvar skg-sexp-edit--start)
(defvar skg-sexp-edit--end)

;;
;; Helpers
;;

(defun skg-sexp-edit--parent-headline-text ()
  "Return the text of the parent headline, trimmed."
  (save-excursion
    (condition-case nil
        (progn
          (outline-up-heading 1)
          (string-trim (org-get-heading t t t t)))
      (error nil))))

(defun skg-sexp-edit--cycle-through (field-value values direction)
  "Cycle FIELD-VALUE through VALUES by DIRECTION (+1 or -1).
Returns the new value. FIELD-VALUE is found in VALUES whole, or by its
first word when it carries arguments ('merge ID'); if it is not
there, cycling starts at index 0."
  (let* ((idx (or (cl-position field-value values :test #'string=)
                  (cl-position (car (split-string field-value)) values
                               :test #'equal)
                  0))
         (new-idx (mod (+ idx direction) (length values))))
    (nth new-idx values)))

;;
;; Cycle values per field
;;

(defun skg-sexp-edit--cycle-values-for-field (field-name)
  "Return the list of values to cycle through for FIELD-NAME.
Every field but the nodeRepo of '(skgRepos ...)' cycles as 'shared/metadata-fields.json' says for
the kind of the headline being edited: a value offered only to an
editable headline is left out when the edit buffer sets writeProtected
to true or to the request for an editable view, and one offered only to
a removed member when the headline's metadata lacks '(diff (rel
removed))'. On a headline write-protected when the editor opened,
writeProtected cycles between 'true' and that request, never off
\(`skg-metadata-fields-cycle-values'). The diff view's restore
requests are described in 'docs/diff-view.org', \"Restoring what a
change removed\". Returns nil if the field is not cycleable."
  (if (string= field-name "nodeRepo") ;; from the config
      (skg--owned-repos)
    (let ((source-sexp (skg-sexp-edit--source-sexp)))
      (skg-metadata-fields-cycle-values
       skg-sexp-edit--kind
       field-name
       (skg-sexp-edit--editable-p)
       (skg--removed-membership-p source-sexp)
       (skg--node-write-protected-p source-sexp)))))

(defun skg-sexp-edit--editable-p ()
  "Whether the headline being edited is editable: the edit buffer sets
its writeProtected field neither to true nor to the request for an
editable view, which keeps the mark until the server redraws it."
  (save-excursion
    (goto-char (point-min))
    (not (and (re-search-forward "^\\(\\*+\\) writeProtected$" nil t)
              (let ((level (length (match-string 1))))
                (forward-line 1)
                (looking-at (format "^\\*\\{%d\\} \\(true\\|%s\\)$"
                                    (1+ level)
                                    skg-metadata-fields--editable-view-request)))))))

(defun skg-sexp-edit--read-argument (value argument)
  "Prompt for ARGUMENT of the field value VALUE, as
'shared/metadata-fields.json' describes it: an id (a pasted link is
accepted), a skgrepo, or one of a fixed list."
  (let ((of (alist-get 'of argument)))
    (cond ((equal of "id")
           (read-string (format "%s: ID (or paste a link): " value)))
          ((equal of "skgrepo")
           (completing-read (format "%s: skgrepo: " value)
                            (skg--repo-names)))
          (t (completing-read (format "%s: " value)
                              (alist-get 'one_of argument) nil t)))))

(defun skg-sexp-edit--read-arguments (value arguments)
  "Prompt for each of ARGUMENTS of the field value VALUE
\(`skg-sexp-edit--read-argument'), returning the answers, trimmed; or
nil at the first blank answer, so that the value is left without
arguments."
  (catch 'blank
    (mapcar (lambda (argument)
              (let ((answer (string-trim
                             (skg-sexp-edit--read-argument value argument))))
                (when (string-empty-p answer) (throw 'blank nil))
                answer))
            arguments)))

(defun skg-sexp-edit--source-sexp ()
  "The metadata sexp the edit buffer was opened on, as its source
buffer still holds it, or nil."
  (when (and (bound-and-true-p skg-sexp-edit--source-buffer)
             (buffer-live-p skg-sexp-edit--source-buffer))
    (let ((start skg-sexp-edit--start)
          (end skg-sexp-edit--end))
      (with-current-buffer skg-sexp-edit--source-buffer
        (ignore-errors
          (car (read-from-string
                (buffer-substring-no-properties start end))))))))

;;
;; Dispatch
;;

(defun skg-sexp-edit--cycle (direction)
  "Cycle the headline value at point.
DIRECTION is 1 for right, -1 for left.
Dispatch is based on the parent headline text."
  (unless (org-at-heading-p)
    (user-error "Not on a headline"))
  (let* ((field-value (string-trim (org-get-heading t t t t)))
         (parent (skg-sexp-edit--parent-headline-text)))
    (unless parent
      (user-error "Cannot determine parent field"))
    (let ((values (skg-sexp-edit--cycle-values-for-field parent)))
      (cond
       (values
        (let* ((new-val (skg-sexp-edit--cycle-through
                         field-value values direction))
               (arguments (skg-metadata-fields-value-arguments
                           skg-sexp-edit--kind parent new-val)))
          (org-edit-headline new-val)
          (when arguments
            (let ((answers (skg-sexp-edit--read-arguments new-val arguments)))
              (when answers
                (org-edit-headline
                 (mapconcat #'identity (cons new-val answers) " ")))))))
       ;; Skgrepo with no config: prompt; a blank answer changes nothing
       ((string= parent "nodeRepo")
        (let ((answer (string-trim (read-string "Repo: " field-value))))
          (unless (string-empty-p answer)
            (org-edit-headline answer))))
       (t
        (user-error "Field '%s' is not cycleable" parent))))))

;;
;; Interactive commands
;;

(defun skg-sexp-edit-cycle-left ()
  "Cycle the headline value at point to the left (previous)."
  (interactive)
  (skg-sexp-edit--cycle -1))

(defun skg-sexp-edit-cycle-right ()
  "Cycle the headline value at point to the right (next)."
  (interactive)
  (skg-sexp-edit--cycle 1))

(provide 'skg-sexpr-cycling)
