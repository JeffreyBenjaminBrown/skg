;;; test-skg-metadata-editor-cases.el --- The metadata editor's shared cases

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'skg-metadata)
(require 'skg-request-server-warnings)
(require 'skg-sexpr-edit)

;; Each case of the file, which the Neovim tests read too: an alist
;; from each field's key (a string) to its value, a string; a block's
;; lines are joined by newlines. The key "name" holds the case's name.
(defconst test-skg-metadata-editor--cases-file
  (expand-file-name "../shared/metadata-editor-cases.txt"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun test-skg-metadata-editor--cases ()
  "Parse `test-skg-metadata-editor--cases-file'."
  (let ((cases nil) (case nil) (block-key nil))
    (dolist (line (split-string
                   (with-temp-buffer
                     (insert-file-contents test-skg-metadata-editor--cases-file)
                     (buffer-string))
                   "\n"))
      (cond ((string-prefix-p "==== " line)
             (when case (push (nreverse case) cases))
             (setq case (list (cons "name" (substring line 5)))
                   block-key nil))
            ((string-match "\\`---- \\([^:]+\\):\\(?: \\(.*\\)\\)?\\'" line)
             (let ((key (match-string 1 line))
                   (value (match-string 2 line)))
               (setq block-key (unless value key))
               (push (cons key (or value "")) case)))
            ((and block-key (not (string-empty-p line)))
             (let ((entry (assoc block-key case)))
               (setcdr entry (if (string-empty-p (cdr entry))
                                 line
                               (concat (cdr entry) "\n" line)))))))
    (when case (push (nreverse case) cases))
    (nreverse cases)))

(defun test-skg-metadata-editor--field (case key)
  "The value of CASE's field KEY, or nil."
  (cdr (assoc key case)))

(defun test-skg-metadata-editor--with-field-set (shown set)
  "SHOWN, the editor's text, with the value under the field SET names
replaced by the value it names: SET is 'FIELD VALUE'."
  (let* ((words (split-string set))
         (lines (split-string shown "\n"))
         (at (cl-position-if (lambda (line)
                               (string-match-p
                                (format "\\`\\*+ %s\\'" (regexp-quote (car words)))
                                line))
                             lines)))
    (setf (nth (1+ at) lines)
          (concat (make-string (1+ (string-match " " (nth at lines))) ?*)
                  " " (cadr words)))
    (mapconcat #'identity lines "\n")))

(ert-deftest test-skg-metadata-editor-shared-cases ()
  "The editor shows each case's metadata as its fill-in, saves it
untouched as its strip, and the request writers place a request as
the case says. The cases are shared with Neovim."
  (let ((cases (test-skg-metadata-editor--cases)))
    (should (> (length cases) 10))
    (dolist (case cases)
      (let ((name (test-skg-metadata-editor--field case "name"))
            (metadata (test-skg-metadata-editor--field case "metadata")))
        (when metadata
          (let* ((sexp (car (read-from-string metadata)))
                 (shown (skg-sexp-edit--org-text-to-show
                         sexp (test-skg-metadata-editor--field case "title"))))
            (should (equal (list name shown)
                           (list name (test-skg-metadata-editor--field
                                       case "fill-in"))))
            (should (equal (list name (skg-sexp-edit--metadata-text-to-save
                                       shown
                                       (skg-metadata-fields-kind-of-sexp sexp)))
                           (list name (test-skg-metadata-editor--field
                                       case "strip"))))
            (let ((set (test-skg-metadata-editor--field case "set")))
              (when set
                (should (equal
                         (list name (skg-sexp-edit--metadata-text-to-save
                                     (test-skg-metadata-editor--with-field-set
                                      shown set)
                                     (skg-metadata-fields-kind-of-sexp sexp)))
                         (list name (test-skg-metadata-editor--field
                                     case "with it set"))))))
            (dolist (writer `(("edit request" "with the edit request"
                               ,#'skg--metadata-with-edit-request)
                              ("processed request" "with the processed request"
                               ,#'skg--metadata-with-processed-request)))
              (let ((request (test-skg-metadata-editor--field
                              case (nth 0 writer))))
                (when request
                  (should (equal
                           (list name (prin1-to-string
                                       (funcall (nth 2 writer) sexp
                                                (car (read-from-string request)))))
                           (list name (test-skg-metadata-editor--field
                                       case (nth 1 writer))))))))))))))

(provide 'test-skg-metadata-editor-cases)
;;; test-skg-metadata-editor-cases.el ends here
