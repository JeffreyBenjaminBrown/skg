;;; skg-test-utils.el --- Test-only: load path and fixtures  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Test-only; the client never loads it. Most tests in tests/elisp/
;;; load it first, which puts elisp/ and its subdirectories on the
;;; load path. 'skg-test-install-herald-script' stands in for the
;;; server's heralds: it draws each line's metadata by the herald script
;;; in heralds/, built with GHC and run as the server runs it, with the
;;; skgrepo labels of tests/shared/, every question about the graph
;;; answered nil, a line's parent read from the headline levels
;;; ('skg-test-draw-heralds'); 'find-skg-content-buffer' finds an open
;;; content view.
;;;
;;; For unit tests in tests/elisp/, load this file first to set up
;;; load-path:
;;;   (load-file "../../elisp/skg-test-utils.el")
;;;   (require 'ert)
;;;   (require 'your-module-here)
;;;
;;; Code:

(require 'cl-lib)

;; Set up load-path for test files.
;; This adds both elisp/ and elisp/skg-sexpr/ directories.
(defvar skg-test--project-root nil
  "Repo root, captured when skg-test-utils.el is loaded.")
(when load-file-name
  (let ((elisp-dir (file-name-directory load-file-name)))
    (setq skg-test--project-root
          (file-name-directory (directory-file-name elisp-dir)))
    (add-to-list 'load-path elisp-dir)
    (add-to-list 'load-path (expand-file-name "skg-sexpr" elisp-dir))
    (add-to-list 'load-path (expand-file-name "skg-sexpr-edit" elisp-dir))
    (add-to-list 'load-path (expand-file-name "skg-request-save" elisp-dir))))

;;; The herald script, as the server runs it

(defvar skg-test--herald-script-process nil
  "The herald script the tests draw heralds with, once started.")

(defvar skg-test--herald-script-output ""
  "What the herald script wrote that no request has read yet.")

(defun skg-test--herald-script-program ()
  "Build heralds/Main.hs with GHC into target/heralds-test-build/elisp/
\(where GHC finds what it built before, so that a build with nothing
changed is quick), and return the program."
  (let* ((root skg-test--project-root)
         (build (expand-file-name "target/heralds-test-build/elisp" root))
         (program (expand-file-name "heralds" build)))
    (make-directory (expand-file-name "objects" build) t)
    (with-temp-buffer
      (unless (zerop (call-process
                      (or (getenv "SKG_GHC") "ghc") nil t nil
                      "-O1" "-v0"
                      ;; The herald library imports skg's language (dsl/).
                      (concat "-i" (expand-file-name "heralds" root)
                              ":" (expand-file-name "dsl" root))
                      "-outputdir" (expand-file-name "objects" build)
                      "-o" program
                      (expand-file-name "heralds/Main.hs" root)))
        (error "GHC could not build the herald script: %s" (buffer-string))))
    program))

(defun skg-test--herald-script-ask (line)
  "Send LINE to the herald script and return its answer, read."
  (setq skg-test--herald-script-output "")
  (process-send-string skg-test--herald-script-process (concat line "\n"))
  (while (not (string-match-p "\n" skg-test--herald-script-output))
    (unless (accept-process-output skg-test--herald-script-process 30)
      (error "The herald script did not answer: %s" line)))
  (car (read-from-string skg-test--herald-script-output)))

(defun skg-test--herald-script-line (form)
  "FORM printed on one line, as the herald script reads it."
  (let ((print-escape-newlines t)
        (print-escape-nonascii nil))
    (prin1-to-string form)))

;;; FORM printed on one line is what the script reads; its answers
;;; are read back. The tests stand in for the server: they draw a
;;; buffer's heralds from its text (`skg-test-draw-heralds'), as the
;;; server draws them from the view, and the metadata editor's hints
;;; (`skg-test--draw-metadata'). The script's questions about the
;;; graph are answered with nothing.

(defun skg-test--herald-script-render (form)
  "The herald script's answer to the render FORM, each question it
asks first answered with nil."
  (let ((answer (skg-test--herald-script-ask (skg-test--herald-script-line form))))
    (while (eq (car-safe answer) 'ask)
      (setq answer (skg-test--herald-script-ask
                    (skg-test--herald-script-line
                     `(answers ,@(mapcar (lambda (question) (list (car question) nil))
                                         (cdr answer)))))))
    answer))

(defun skg-test--draw-metadata (scheme metadata)
  "The tests' `heralds-metadata-drawer': METADATA, a list of metadata
strings, drawn by SCHEME, each as a headline of no view."
  (let* ((ids (mapcar #'number-to-string (number-sequence 1 (length metadata))))
         (answer (skg-test--herald-script-render
                  `(render ,scheme
                           (outline ,@(cl-mapcar (lambda (id m) (list id nil m)) ids metadata))
                           (draw ,@ids)))))
    (if (eq (car-safe answer) 'heralds)
        (mapcar #'cadr (cdr answer))
      answer)))

(defun skg-test-draw-heralds ()
  "Draw the current buffer's heralds as the server draws a view's: the
first '(skg ...)' metadata of each line, a headline's under the nearest
headline with metadata above it, another line's as a headline of no
parent, drawn by the buffer's `heralds-scheme' and installed whole
\(`heralds-install')."
  (let ((rows nil) (stack nil) (n 0))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let* ((level (and (looking-at "\\(\\*+\\) ") (length (match-string 1))))
               (metadata (save-excursion
                           (and (search-forward "(skg" (line-end-position) t)
                                (skg--metadata-on-line (- (point) 4))))))
          (when level
            (while (and stack (>= (car (car stack)) level)) (pop stack)))
          (when metadata
            (let ((id (number-to-string (setq n (1+ n)))))
              (push (list id (and level (cdr (car stack)))
                          (buffer-substring-no-properties (nth 0 metadata) (nth 1 metadata)))
                    rows)
              (when level (push (cons level id) stack)))))
        (forward-line 1)))
    (setq rows (nreverse rows))
    (let ((answer (skg-test--herald-script-render
                   `(render ,heralds-scheme (outline ,@rows)
                            (draw ,@(mapcar #'car rows))))))
      (unless (eq (car-safe answer) 'heralds)
        (error "The herald script did not draw: %S" answer))
      (heralds-install
       (current-buffer)
       (cl-mapcar (lambda (row drawn) (cons (nth 2 row) (cadr drawn)))
                  rows (cdr answer))
       t))))

(defun skg-test--draw-heralds-on-turning-on ()
  "On `heralds-minor-mode-hook': draw the buffer's heralds when the mode
turns on, as the server sends a view's after drawing it."
  (when heralds-minor-mode (skg-test-draw-heralds)))

(defun skg-test-herald-of-metadata (metadata)
  "The herald of METADATA, a string, drawn as a headline of no view by
this buffer's scheme: a display string, or nil for none."
  (car (heralds-draw-metadata (list metadata))))

(defun skg-test-install-herald-script ()
  "Draw the heralds by the herald script, built from heralds/ and run
as the server runs it (`server/herald_schemes.rs'), with the skgrepo
label table of tests/shared/herald-skgrepo-labels.sexp, which the
shared rendering cases assume: a buffer's whenever its
`heralds-minor-mode' turns on, and on `skg-test-draw-heralds'. Starts
the script the first time."
  (require 'heralds-minor-mode)
  (let ((labels (with-temp-buffer
                  (insert-file-contents
                   (expand-file-name "tests/shared/herald-skgrepo-labels.sexp"
                                     skg-test--project-root))
                  (car (read-from-string (buffer-string))))))
    (heralds-install-skgrepo-labels labels)
    (unless (process-live-p skg-test--herald-script-process)
      (setq skg-test--herald-script-process
            (make-process
             :name "skg-test-herald-script"
             :command (list (skg-test--herald-script-program))
             :connection-type 'pipe
             :coding 'utf-8
             :noquery t
             :stderr (get-buffer-create " *skg-test-herald-script-stderr*")
             :filter (lambda (_process text)
                       (setq skg-test--herald-script-output
                             (concat skg-test--herald-script-output text)))))
      (let ((answer (skg-test--herald-script-ask
                     (skg-test--herald-script-line
                      `(init (sharedData ,@(mapcar (lambda (entry)
                                                     (list (car entry) (cdr entry)))
                                                   skg-shared--loaded-texts))
                             ,labels)))))
        (unless (eq (car-safe answer) 'schemes)
          (error "The herald script refused its tables: %S" answer)))))
  (setq heralds-metadata-drawer #'skg-test--draw-metadata)
  (add-hook 'heralds-minor-mode-hook #'skg-test--draw-heralds-on-turning-on))

(defun find-skg-content-buffer ()
  "Find a skg content view buffer that's not a search buffer."
  (car (cl-remove-if-not
        (lambda (b)
          (and (with-current-buffer b
                 (derived-mode-p 'skg-content-view-mode))
               (not (string-prefix-p "*?" (buffer-name b)))))
        (buffer-list))))

(provide 'skg-test-utils)
