;;; skg-test-utils.el --- Test-only: load path and fixtures  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; Test-only; the client never loads it. Most tests in tests/elisp/
;;; load it first, which puts elisp/ and its subdirectories on the
;;; load path. 'skg-test-install-herald-script' draws the heralds by the
;;; herald script in heralds/, built with GHC and run as the server runs
;;; it, with the skgrepo labels of tests/shared/; 'find-skg-content-buffer'
;;; finds an open content view.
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
                      (concat "-i" (expand-file-name "heralds" root))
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

(defun skg-test--herald-script-render (scheme headlines callback)
  "The tests' `heralds-renderer': HEADLINES drawn by SCHEME at once,
asking the herald script as the server does."
  (let ((answer (skg-test--herald-script-ask
                 (skg-test--herald-script-line
                  `(render ,scheme ,@headlines)))))
    (funcall callback (if (eq (car-safe answer) 'heralds)
                          (cdr answer)
                        answer))))

(defun skg-test-install-herald-script ()
  "Draw the heralds by the herald script, built from heralds/ and run
as the server runs it (`server/herald_schemes.rs'), its answers at
once, with the skgrepo label table of
tests/shared/herald-skgrepo-labels.sexp, which the shared rendering
cases assume. Starts the script the first time."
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
  (setq heralds-renderer #'skg-test--herald-script-render
        heralds-render-at-once t)
  (heralds-forget-rendered))

(defun find-skg-content-buffer ()
  "Find a skg content view buffer that's not a search buffer."
  (car (cl-remove-if-not
        (lambda (b)
          (and (with-current-buffer b
                 (derived-mode-p 'skg-content-view-mode))
               (not (string-prefix-p "*?" (buffer-name b)))))
        (buffer-list))))

(provide 'skg-test-utils)
