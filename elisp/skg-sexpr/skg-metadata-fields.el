;;; skg-metadata-fields.el --- Fields a user may set on a headline  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; When the metadata editor ('skg-sexpr-edit.el', 'skg-view-metadata')
;;; opens, show every field the user may set on the headline, at its
;;; default where unset; when it applies, drop the defaults again; and
;;; say what each field's S-left/S-right cycle runs through
;;; ('skg-sexpr-cycling.el'). The fields of each kind of headline,
;;; their defaults and their values come from
;;; 'shared/metadata-fields.json', whose comments describe them.
;;; After 'sexp-to-org', filling in inserts each missing field at its
;;; default, every part where the server writes it; before
;;; 'org-to-sexp', stripping removes each field at its default and
;;; writes a value that took arguments as a list. On a write-protected
;;; occurrence the writeProtected field never runs back to its default:
;;; it cycles between 'true' and the request for an editable view
;;; (C-c s e), shown there as 'editableView', which the strip writes
;;; into '(viewRequests ...)', the mark kept; a mark removed by hand
;;; would make the save refuse the occurrence ('docs/COMMANDS.org',
;;; "The metadata editor"). Both clients pass the
;;; cases of 'tests/shared/metadata-editor-cases.txt'. The Neovim
;;; analog is nvim/lua/skg/sexpr/metadata_fields.lua.
;;; 'skg-metadata.el' reads the table too: which fields a kind has
;;; ('skg-metadata-fields-field-names'), and where a part ranks
;;; ('skg-metadata-fields--part-rank').
;;;
;;; ENTRY POINTS: 'skg-metadata-fields-kind-of-sexp',
;;; 'skg-metadata-fields-fillIn-defaults-in-org',
;;; 'skg-metadata-fields-strip-defaults-from-org',
;;; 'skg-metadata-fields-cycle-values',
;;; 'skg-metadata-fields-value-arguments', 'skg-headlines-to-org'.
;;;
;;; Code:

(require 'cl-lib)
(require 'skg-sexpr-org-bijection)
(require 'skg-shared)

;;
;; The table
;;

(defun skg-metadata-fields-kind-of-sexp (sexp)
  "The kind of the metadata SEXP, '(skg ...)', from
'shared/metadata-fields.json': the kind of the first atom of SEXP,
bare or heading a list, that the table names, or, when it names none,
the occurrence's, since the server reads such metadata as a node's.
Nil when SEXP is no '(skg ...)'."
  (when (eq (car-safe sexp) 'skg)
    (or (cl-some (lambda (element)
                   (let (( atom (if (consp element) (car element) element) ))
                     (and atom (symbolp atom)
                          (skg-shared-metadata-kind (symbol-name atom)))))
                 (cdr sexp))
        (skg-shared-metadata-kind "node"))))

(defun skg-metadata-fields-field-names (kind)
  "The names of the fields a user may set on KIND, in the table's order."
  (mapcar (lambda (field) (alist-get 'name field))
          (alist-get 'fields kind)))

(defun skg-metadata-fields--field (kind name)
  "The field of KIND named NAME, or nil."
  (cl-find name (alist-get 'fields kind)
           :key (lambda (field) (alist-get 'name field))
           :test #'equal))

(defun skg-metadata-fields--shown-default (field)
  "FIELD's default as the editor shows it: 'DEFAULT (default)'."
  (concat (alist-get 'default field) " (default)"))

(defun skg-metadata-fields--default-p (field text)
  "Whether TEXT is FIELD's default, shown or bare."
  (member (string-trim text)
          (list (alist-get 'default field)
                (skg-metadata-fields--shown-default field))))

(defun skg-metadata-fields--part-rank (name)
  "Where the server writes the part NAME of '(skg ...)': its position
in `skg-shared-metadata-parts', a kind's atom standing at \"KIND\"'s.
A part the table does not list ranks after every part it lists."
  (or (cl-position (if (skg-shared-metadata-kind name) "KIND" name)
                   skg-shared-metadata-parts :test #'equal)
      (length skg-shared-metadata-parts)))

(defun skg-metadata-fields--value-entry (field word)
  "The entry of FIELD's values whose value is WORD, or nil."
  (cl-find word (alist-get 'values field)
           :key (lambda (entry) (alist-get 'value entry))
           :test #'equal))

(defconst skg-metadata-fields--editable-view-request "editableView"
  "The request for an editable view (C-c s e): a value of the
viewRequests field, which the editor shows as the writeProtected
field's value on a write-protected occurrence.")

(defun skg-metadata-fields-cycle-values
    (kind field-name editable removed-member &optional write-protected)
  "What the cycle of KIND's field FIELD-NAME runs through: its default as
shown, then each value the headline may take, given whether it is
EDITABLE (not write-protected) and a REMOVED-MEMBER. On a headline
WRITE-PROTECTED when the editor opened, the writeProtected field runs
through 'true' and the request for an editable view instead, never
back to its default. Nil when KIND has no such field."
  (let (( field (skg-metadata-fields--field kind field-name) ))
    (cond
     ((null field) nil)
     ((and write-protected (equal field-name "writeProtected"))
      (list "true" skg-metadata-fields--editable-view-request))
     (t
      (cons (skg-metadata-fields--shown-default field)
            (delq nil
                  (mapcar
                   (lambda (entry)
                     (let (( condition (alist-get 'when entry) ))
                       (when (cond ((null condition) t)
                                   ((equal condition "editable") editable)
                                   ((equal condition "removedMember")
                                    removed-member))
                         (alist-get 'value entry))))
                   (alist-get 'values field))))))))

(defun skg-metadata-fields-value-arguments (kind field-name value)
  "The arguments the VALUE of KIND's field FIELD-NAME takes, each an
alist with 'of' (\"id\" or \"skgrepo\") or 'one_of' (a list); nil for
a value that takes none."
  (alist-get 'arguments
             (skg-metadata-fields--value-entry
              (skg-metadata-fields--field kind field-name) value)))

;;
;; Headlines <-> org text
;;

(defun skg-headlines-to-org (headlines)
  "Convert HEADLINES (list of (LEVEL . TEXT) pairs) to org text."
  (mapconcat
   (lambda (hl)
     (concat (make-string (car hl) ?*) " " (cdr hl)))
   headlines
   "\n"))

(defun skg-metadata-fields--group-children (headlines child-level)
  "Split HEADLINES into children of node and remainder.
Children are groups starting at CHILD-LEVEL.
Returns (CHILDREN . REMAINDER) where CHILDREN is a list of
headline groups, each being a list of headlines."
  (let ((children '())
        (current-group nil)
        (rest headlines)
        (done nil))
    (while (and rest (not done))
      (let* ((hl (car rest))
             (level (car hl)))
        (cond
         ((= level child-level)
          (when current-group
            (push (nreverse current-group) children))
          (setq current-group (list hl))
          (setq rest (cdr rest)))
         ((> level child-level)
          (when current-group
            (push hl current-group))
          (setq rest (cdr rest)))
         (t
          (setq done t)))))
    (when current-group
      (push (nreverse current-group) children))
    (cons (nreverse children) rest)))

(defun skg-metadata-fields--root-index (headlines kind)
  "The index in HEADLINES of the root, '(skg ...)', whose children are
KIND's fields, beside the kind's atom."
  (or (cl-position-if (lambda (hl) (= (car hl) 1)) headlines)
      (error "skg-metadata-fields: no headline holds the fields of a %s"
             (alist-get 'kind kind))))

(defun skg-metadata-fields--map-fields (headlines kind transform)
  "HEADLINES with the children of the root replaced by
(TRANSFORM CHILDREN CHILD-LEVEL), a flat headline list;
CHILDREN is a list of headline groups, one per child."
  (let* (( index (skg-metadata-fields--root-index headlines kind) )
         ( child-level (1+ (car (nth index headlines))) )
         ( groups (skg-metadata-fields--group-children
                   (cl-subseq headlines (1+ index)) child-level) ))
    (append (cl-subseq headlines 0 (1+ index))
            (funcall transform (car groups) child-level)
            (cdr groups))))

;;
;; Fill in
;;

(defun skg-metadata-fields-fillIn-defaults-in-org
    (org-text kind &optional display-title)
  "ORG-TEXT, the metadata of a headline of KIND as org text, with each
field KIND's headlines may set shown: every part where the server
writes it, a missing field at its default, a bare atom with a 'true'
child, a request for an editable view on a write-protected headline
as writeProtected's value
\(`skg-metadata-fields--editable-view-request-under-writeProtected').
If DISPLAY-TITLE is non-nil and non-empty, prepend a read-only
title display group."
  (let* (( headlines (org-to-sexp--extract-headlines
                      (split-string org-text "\n")) )
         ( filledIn
           (if (alist-get 'fields kind)
               (skg-metadata-fields--map-fields
                headlines kind
                (lambda (children child-level)
                  (skg-metadata-fields--fillIn-and-reorder
                   (skg-metadata-fields--editable-view-request-under-writeProtected
                    children child-level)
                   child-level kind)))
             headlines) ))
    (skg-headlines-to-org
     (skg-metadata-fields--maybe-prepend-title filledIn display-title))))

(defun skg-metadata-fields--maybe-prepend-title (headlines display-title)
  "Maybe prepend the read-only DISPLAY-TITLE group to HEADLINES."
  (if (and display-title
           (not (string-empty-p (string-trim display-title))))
      (append (list (cons 1 "title")
                    (cons 2 display-title))
              headlines)
    headlines))

(defun skg-metadata-fields--fillIn-and-reorder
    (children child-level kind)
  "CHILDREN (headline groups at CHILD-LEVEL), each of KIND's fields
filled in (`skg-metadata-fields--fillIn-one'), flat, every part where
the server writes it (`skg-metadata-fields--part-rank'): a missing
field at its default, a part the table does not list last, parts of
one rank in their order. A second group for a field is dropped."
  (let* (( field-names (skg-metadata-fields-field-names kind) )
         ( groups-shown ;; CHILDREN but a second group for a field
           (let (( names-seen nil ))
             (cl-remove-if
              (lambda (group)
                (let (( name (skg-metadata-fields--group-name group) ))
                  (prog1 (and (member name field-names)
                              (member name names-seen))
                    (push name names-seen))))
              children)) )
         ( names-shown (mapcar #'skg-metadata-fields--group-name
                               groups-shown) )
         ( ranked ;; (RANK . HEADLINES), one per part shown
           (mapcar (lambda (name-and-group)
                     (cons (skg-metadata-fields--part-rank
                            (car name-and-group))
                           (skg-metadata-fields--fillIn-one
                            (car name-and-group) (cdr name-and-group)
                            child-level kind)))
                   (append (cl-mapcar #'cons names-shown groups-shown)
                           (mapcar #'list
                                   (cl-remove-if
                                    (lambda (name) (member name names-shown))
                                    field-names)))) ))
    (apply #'append
           (mapcar #'cdr (sort ranked #'car-less-than-car)))))

(defun skg-metadata-fields--group-name (group)
  "The name of the child whose headline group is GROUP: its first
headline's text."
  (string-trim (cdr (car group))))

(defun skg-metadata-fields--group-named (groups name)
  "The first of GROUPS (headline groups) named NAME, or nil."
  (cl-find name groups :key #'skg-metadata-fields--group-name :test #'equal))

(defun skg-metadata-fields--editable-view-request-under-writeProtected
    (children child-level)
  "CHILDREN (headline groups at CHILD-LEVEL), but where writeProtected
is set and viewRequests holds the request for an editable view, that
request shown as writeProtected's value instead, and viewRequests
without it (left out when it holds nothing else, so that it is shown
at its default). The strip puts it back
\(`skg-metadata-fields--writeProtected-request-as-saved')."
  (let* (( protected (skg-metadata-fields--group-named
                      children "writeProtected") )
         ( requests (skg-metadata-fields--group-named
                     children "viewRequests") )
         ( request-groups (and requests
                               (car (skg-metadata-fields--group-children
                                     (cdr requests) (1+ child-level)))) )
         ( editable (skg-metadata-fields--group-named
                     request-groups skg-metadata-fields--editable-view-request) ))
    (if (not (and protected (null (cdr protected)) editable))
        children
      (let (( kept (remq editable request-groups) ))
        (delq nil
              (mapcar (lambda (group)
                        (cond ((eq group protected)
                               (list (car group)
                                     (cons (1+ child-level)
                                           skg-metadata-fields--editable-view-request)))
                              ((eq group requests)
                               (and kept (cons (car group) (apply #'append kept))))
                              (t group)))
                      children))))))

(defun skg-metadata-fields--fillIn-one
    (name group child-level kind)
  "The headlines that show the child NAME of KIND, whose group is GROUP
or nil when absent: a missing field at its default; an editRequest
holding nothing but a processed request with the other request at its
default before it; a bare atom with a 'true' child."
  (let (( field (skg-metadata-fields--field kind name) ))
    (cond
     ((and field (null group))
      (list (cons child-level name)
            (cons (1+ child-level)
                  (skg-metadata-fields--shown-default field))))
     ((and field (equal name "editRequest")
           (skg-metadata-fields--only-processed-requests-p
            group child-level))
      (append (list (car group)
                    (cons (1+ child-level)
                          (skg-metadata-fields--shown-default field)))
              (cdr group)))
     ((and field (= (length group) 1)
           (equal (alist-get 'shape field) "atom"))
      (list (car group)
            (cons (1+ child-level) "true")))
     (t group))))

(defun skg-metadata-fields--only-processed-requests-p (group child-level)
  "Whether GROUP, an editRequest at CHILD-LEVEL, holds nothing but a
processed request, '(processed ...)' or '(unprocessed ...)', which the
processed commands set and the editor shows. Its fill-in then shows
the other request at its default beside it."
  (let (( value-groups (car (skg-metadata-fields--group-children
                             (cdr group) (1+ child-level))) ))
    (and value-groups
         (cl-every (lambda (value-group)
                     (member (skg-metadata-fields--group-name value-group)
                             '("processed" "unprocessed" "(processed)" "(unprocessed)")))
                   value-groups))))

;;
;; Strip
;;

(defun skg-metadata-fields-strip-defaults-from-org (org-text kind)
  "ORG-TEXT, the metadata of a headline of KIND as org text, ready for
org-to-sexp: without the display-only title group, each field at its
default removed, each bare atom set to 'true' collapsed back to the
atom, each value that took arguments written as a list."
  (let* (( headlines (skg-metadata-fields--remove-title-headlines
                      (org-to-sexp--extract-headlines
                       (split-string org-text "\n"))) ))
    (skg-headlines-to-org
     (if (alist-get 'fields kind)
         (skg-metadata-fields--map-fields
          headlines kind
          (lambda (children child-level)
            (apply #'append
                   (mapcar (lambda (group)
                             (skg-metadata-fields--strip-one
                              group child-level kind))
                           (skg-metadata-fields--writeProtected-request-as-saved
                            children child-level)))))
       headlines))))

(defun skg-metadata-fields--writeProtected-request-as-saved
    (children child-level)
  "CHILDREN (headline groups at CHILD-LEVEL), but where writeProtected's
value is the request for an editable view, writeProtected set and the
request first among viewRequests' values, unless it is there already:
the mark kept, as C-c s e keeps it. A viewRequests the editor no
longer shows is added where the server writes it."
  (let (( protected (skg-metadata-fields--group-named
                     children "writeProtected") ))
    (if (not (and protected (cdr protected)
                  (equal (string-trim (cdr (nth 1 protected)))
                         skg-metadata-fields--editable-view-request)))
        children
      (let* (( request (cons (1+ child-level)
                             skg-metadata-fields--editable-view-request) )
             ( requests (skg-metadata-fields--group-named
                         children "viewRequests") )
             ( set (mapcar (lambda (group)
                             (if (eq group protected)
                                 (list (car group) (cons (1+ child-level) "true"))
                               group))
                           children) ))
        (cond
         ((null requests)
          (skg-metadata-fields--with-group-at-its-rank
           set (list (cons child-level "viewRequests") request)))
         ((skg-metadata-fields--group-named
           (car (skg-metadata-fields--group-children
                 (cdr requests) (1+ child-level)))
           skg-metadata-fields--editable-view-request)
          set)
         (t (mapcar (lambda (group)
                      (if (eq group requests)
                          (cons (car group) (cons request (cdr group)))
                        group))
                    set)))))))

(defun skg-metadata-fields--with-group-at-its-rank (groups group)
  "GROUPS (headline groups) with GROUP before the first of them the
server writes after it (`skg-metadata-fields--part-rank'), else last."
  (let* (( rank (skg-metadata-fields--part-rank
                 (skg-metadata-fields--group-name group)) )
         ( at (or (cl-position-if
                   (lambda (each)
                     (> (skg-metadata-fields--part-rank
                         (skg-metadata-fields--group-name each))
                        rank))
                   groups)
                  (length groups)) ))
    (append (cl-subseq groups 0 at) (list group) (nthcdr at groups))))

(defun skg-metadata-fields--remove-title-headlines (headlines)
  "Remove the display-only title group from HEADLINES, if present."
  (if (and headlines
           (= (caar headlines) 1)
           (string= (string-trim (cdar headlines)) "title"))
      (let ((rest (cdr headlines)))
        (while (and rest (> (caar rest) 1))
          (setq rest (cdr rest)))
        rest)
    headlines))

(defun skg-metadata-fields--strip-one (group child-level kind)
  "The headlines that GROUP, a child of KIND at CHILD-LEVEL, saves as:
nil for a field at its default."
  (let* (( name (string-trim (cdr (car group))) )
         ( field (skg-metadata-fields--field kind name) )
         ( value-text (when (> (length group) 1)
                        (string-trim (cdr (nth 1 group)))) ))
    (cond
     ((and field (equal (alist-get 'shape field) "atom"))
      (cond ((or (null value-text)
                 (skg-metadata-fields--default-p field value-text))
             nil)
            ((string= value-text "true")
             (list (cons child-level name)))
            (t group)))
     (field
      (let (( values
              (apply #'append
                     (mapcar (lambda (value-group)
                               (unless (skg-metadata-fields--default-p
                                        field (cdr (car value-group)))
                                 (skg-metadata-fields--value-as-saved
                                  value-group field)))
                             (car (skg-metadata-fields--group-children
                                   (cdr group) (1+ child-level))))) ))
        (when values
          (cons (cons child-level name) values))))
     ((string= name "skgRepos")
      (skg-metadata-fields--skgRepos-as-saved group child-level))
     (t group))))

(defun skg-metadata-fields--skgRepos-as-saved (group child-level)
  "GROUP, a skgRepos at CHILD-LEVEL, as it saves: a skgrepo with no
value dropped, and nil when none is left."
  (let (( repo-groups
          (cl-remove-if-not #'cdr
                            (car (skg-metadata-fields--group-children
                                  (cdr group) (1+ child-level)))) ))
    (when repo-groups
      (cons (car group) (apply #'append repo-groups)))))

(defun skg-metadata-fields--value-as-saved (value-group field)
  "VALUE-GROUP, one value of FIELD, as it saves: a value that takes
arguments, typed on one line as 'VALUE ARG...', becomes the value with
one child per argument; an id argument typed as a link becomes the
link's id."
  (let* (( head (car value-group) )
         ( level (car head) )
         ( text (string-trim (cdr head)) )
         ( word (car (split-string text)) )
         ( arguments (alist-get 'arguments
                                (skg-metadata-fields--value-entry field word)) ))
    (cond
     ((null arguments) value-group)
     ((cdr value-group)
      (let (( argument-index -1 )) ;; of the child, among the arguments
        (cons head
              (mapcar
               (lambda (child)
                 (if (/= (car child) (1+ level))
                     child
                   (cl-incf argument-index)
                   (if (equal (alist-get 'of (nth argument-index arguments))
                              "id")
                       (cons (car child)
                             (skg-metadata-fields--extract-id-from-text
                              (cdr child)))
                     child)))
               (cdr value-group)))))
     ((string= text word) value-group)
     (t
      (let (( rest (string-trim (substring text (length word))) ))
        (cons (cons level word)
              (mapcar (lambda (argument-text)
                        (cons (1+ level) argument-text))
                      (if (cdr arguments)
                          (split-string rest)
                        (list (if (equal (alist-get 'of (car arguments)) "id")
                                  (skg-metadata-fields--extract-id-from-text rest)
                                rest))))))))))

(defun skg-metadata-fields--extract-id-from-text (text)
  "Extract an ID from TEXT, handling org links like [[id:X][label]].
If TEXT is an org link, extracts the ID part. Otherwise returns TEXT trimmed."
  (let ((trimmed (string-trim text)))
    (if (string-match "\\[\\[id:\\([^]]+\\)\\]\\[" trimmed)
        (match-string 1 trimmed)
      trimmed)))

(provide 'skg-metadata-fields)
