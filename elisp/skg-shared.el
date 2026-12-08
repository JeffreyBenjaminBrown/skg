;;; skg-shared.el --- Read the JSON tables in 'shared/'  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Read the data files in 'shared/', which the server (embedding them
;;; at compile time) and both clients read: 'herald-styles.json' (the
;;; herald styles and how relationship heralds use them, and the view
;;; faces: 'skg-shared-herald-styles', 'skg-shared-styles'),
;;; 'relations.json' (the node-node relations: 'skg-shared-relation',
;;; 'skg-shared-relations-in-display-order') and 'metadata-fields.json'
;;; (the fields a user may set on each kind of headline:
;;; 'skg-shared-metadata-kind', 'skg-shared-metadata-parts'). Each is
;;; read once, at load, and its text kept ('skg-shared--loaded-texts'),
;;; so that 'skg-shared-files-differing-from' can name those that differ
;;; from the server's copies, which come with its herald rules: an
;;; Emacs that loaded them before they changed draws by old tables
;;; until it reloads (a renamed relation vanished from the heralds
;;; that way). Drawing the heralds is 'heralds-minor-mode.el's;
;;; using the fields is 'skg-metadata-fields.el's. The Neovim analog is
;;; nvim/lua/skg/shared.lua.
;;;
;;; Code:

(require 'cl-lib)
(require 'json)

(defconst skg-shared-directory
  (expand-file-name
   "../shared/"
   (file-name-directory (or load-file-name buffer-file-name)))
  "The 'shared/' directory, found relative to this file.")

(defvar skg-shared--loaded-texts nil
  "Alist from each file name in 'shared/' this Emacs read to its text,
as read.")

(defun skg-shared--read-json (file-name)
  "Parse FILE-NAME in `skg-shared-directory', keeping its text in
`skg-shared--loaded-texts'. Objects become alists with symbol keys, and
arrays become lists."
  (with-temp-buffer
    (insert-file-contents (expand-file-name file-name skg-shared-directory))
    (setf (alist-get file-name skg-shared--loaded-texts nil nil #'equal)
          (buffer-string))
    (json-parse-buffer :object-type 'alist :array-type 'list
                       :null-object nil)))

(defun skg-shared-files-differing-from (shared-data)
  "The names of the files in SHARED-DATA, the server's
'(sharedData (NAME TEXT)...)', whose text differs from what this Emacs
read of them, or which it did not read."
  (cl-loop for (name text) in (cdr shared-data)
           unless (equal text (alist-get name skg-shared--loaded-texts
                                         nil nil #'equal))
           collect name))

(defun skg-shared-warn-of-differences (shared-data)
  "Warn when a file of SHARED-DATA, the server's '(sharedData ...)',
differs from this Emacs's copy (`skg-shared-files-differing-from'):
then client and server read different tables, and the heralds, the
metadata fields or the relations can be drawn or read wrong. Return
the differing names."
  (let ((differing (skg-shared-files-differing-from shared-data)))
    (when differing
      (display-warning
       'skg
       (format "The server's %s in 'shared/' differ%s from what this Emacs loaded, so heralds may be missing or wrong. If the server is newer, M-x skg-reload (or restart Emacs); if the client is, rebuild and restart the server."
               (mapconcat (lambda (name) (format "'%s'" name)) differing ", ")
               (if (cdr differing) "" "s"))
       :warning))
    differing))

(defconst skg-shared-herald-styles
  (skg-shared--read-json "herald-styles.json")
  "The parsed 'shared/herald-styles.json'.")

(defconst skg-shared-relations
  (alist-get 'relations (skg-shared--read-json "relations.json"))
  "The relations in 'shared/relations.json', in the file's order.")

(defconst skg-shared-metadata-fields
  (skg-shared--read-json "metadata-fields.json")
  "The parsed 'shared/metadata-fields.json'.")

(defconst skg-shared-metadata-kinds
  (alist-get 'kinds skg-shared-metadata-fields)
  "The headline kinds in 'shared/metadata-fields.json', each with the
fields a user may set on it.")

(defconst skg-shared-metadata-parts
  (alist-get 'parts skg-shared-metadata-fields)
  "The parts of '(skg ...)' in the order the server writes them, from
'shared/metadata-fields.json': strings, \"KIND\" standing for a kind's
atom.")

(defun skg-shared-styles ()
  "The herald styles: an alist from style name (a symbol) to its look."
  (alist-get 'styles skg-shared-herald-styles))

(defun skg-shared-folder-heralds (key)
  "The entry KEY of 'folder_heralds' in 'shared/herald-styles.json':
for instance 'write_protected' or 'other_files', each a list of
folder atoms as strings."
  (alist-get key (alist-get 'folder_heralds skg-shared-herald-styles)))

(defconst skg-shared--style-keywords-computed-at-load
  (mapcar (lambda (style) (intern (upcase (symbol-name (car style)))))
          (skg-shared-styles))
  "The value of `skg-shared-style-keywords', computed once.")

(defun skg-shared-style-keywords ()
  "Each style name in capitals, as the served rule table spells it."
  skg-shared--style-keywords-computed-at-load)

(defun skg-shared-relations-in-display-order ()
  "The relations, sorted by their display position."
  (sort (copy-sequence skg-shared-relations)
        (lambda (a b) (< (alist-get 'display_position a)
                         (alist-get 'display_position b)))))

(defun skg-shared-relation (name)
  "The relation named NAME (a string), or nil."
  (cl-find name skg-shared-relations
           :key (lambda (relation) (alist-get 'name relation))
           :test #'equal))

(defun skg-shared-metadata-kind (atom)
  "The kind in 'shared/metadata-fields.json' known by the atom ATOM (a
string), or nil."
  (cl-find-if (lambda (kind) (member atom (alist-get 'atoms kind)))
              skg-shared-metadata-kinds))

(provide 'skg-shared)
