;;; walk-and-mark.el --- Does C-c r n u reach every change?  -*- lexical-binding: t; -*-
;;;
;;; Opens the diff view of the server of SKGDV_DATA, walks C-c r n u
;;; from the top, gives C-c m b p at every stop, saves once, and
;;; reports the processed summary: when the plain motion reaches every
;;; change, it says that all the changed nodes are processed. It then
;;; lists whatever C-c r n U still finds unprocessed, and writes the
;;; buffer to SKGDV_OUT.buffer. It marks, so run it on data whose marks
;;; may be thrown away (the server's 'processed-marks-*.json'). See
;;; 'README.org' beside this file. Environment:
;;;   SKGDV_ELISP  the elisp/ folder of the client
;;;   SKGDV_DATA   the data root, its server running on its config's port
;;;   SKGDV_OUT    a file this appends its results to
(require 'cl-lib)
(defvar skgdv-elisp (file-name-as-directory (getenv "SKGDV_ELISP")))
(defvar skgdv-data (file-name-as-directory (getenv "SKGDV_DATA")))
(defvar skgdv-out (getenv "SKGDV_OUT"))
(let ((load-prefer-newer t))
  (load (expand-file-name "skg-init.el" skgdv-elisp) nil t))
(defun skgdv-say (fmt &rest args)
  (let ((line (apply #'format fmt args)))
    (message "%s" line)
    (write-region (concat line "\n") nil skgdv-out t 'silent)))
(defun skgdv-wait (predicate &optional timeout)
  (let ((deadline (+ (float-time) (or timeout 600))) result)
    (while (and (not (setq result (funcall predicate)))
                (< (float-time) deadline))
      (accept-process-output nil 0.01))
    result))
(defun skgdv-idle-p ()
  (and (= 0 skg-lp--pending-count) (null skg-lp--bytes-left) (= 0 (length skg-lp--buf))))
(defun skgdv-diffView-buffer ()
  (cl-find-if (lambda (b) (string-match-p "diff-view: all changes" (buffer-name b)))
              (buffer-list)))
(defun skgdv-gnid-here ()
  (let ((line (buffer-substring (line-beginning-position) (line-end-position))))
    (if (string-match "(gnid \\([0-9a-f-]+\\))" line) (match-string 1 line)
      (concat "NO-GNID@" (number-to-string (line-number-at-pos))))))
(defun skgdv-walk (command start)
  "Positions COMMAND stops at, starting from START, until it stops moving."
  (goto-char start)
  (let (stops (last -1))
    (while (progn (funcall command) (/= (point) last))
      (setq last (point))
      (push (point) stops))
    (nreverse stops)))
(defun skgdv-gnids (positions)
  (let ((h (make-hash-table :test 'equal)))
    (dolist (p positions) (goto-char p) (puthash (skgdv-gnid-here) (cons p (gethash (skgdv-gnid-here) h)) h))
    h))


(defvar skgdv-summaries nil)
(advice-add 'skg--processed-summary-message :filter-return
            (lambda (s) (push s skgdv-summaries) s))
(defun skgdv-dump-errors (label)
  (dolist (b (buffer-list))
    (when (string-match-p "SKG.*Error\\|SKG.*Warning" (buffer-name b))
      (with-current-buffer b
        (skgdv-say "!! %s after %s (%d chars): %s" (buffer-name b) label (buffer-size)
                   (buffer-substring (point-min) (min (point-max) 3000))))
      (kill-buffer b))))
(defun skgdv-count-walk (command)
  (save-excursion
    (goto-char (point-min))
    (let ((n (if (skg--diffView-change-start-on-line 'unprocessed (eq command #'skg-diffView-goto-next-unprocessed-change-anywhere)) 1 0))
          (last (point)))
      (while (progn (funcall command) (/= (point) last))
        (setq last (point) n (1+ n)))
      n)))

(skg-client-init (concat skgdv-data "skgconfig.toml"))
(skg-diffView-open)
(skgdv-wait (lambda () (skgdv-diffView-buffer)))
(skgdv-wait #'skgdv-idle-p)
(skgdv-wait (lambda () nil) 1)
(switch-to-buffer (skgdv-diffView-buffer))
(skgdv-say "summary on opening: %s" (car skgdv-summaries))
(skgdv-say "before: plain unprocessed stops %d, capital %d"
           (skgdv-count-walk #'skg-diffView-goto-next-unprocessed-change)
           (skgdv-count-walk #'skg-diffView-goto-next-unprocessed-change-anywhere))
;; walk C-c r n u from the top, C-c m b p at every stop
(goto-char (point-min))
(let ((marked 0) (refused 0) (last (point)) refusals
      (here (skg--diffView-change-start-on-line 'unprocessed nil)))
  (cl-flet ((mark ()
              (condition-case err
                  (progn (save-excursion (skg-mark-both-processed nil)) (setq marked (1+ marked)))
                (error (setq refused (1+ refused))
                       (when (< (length refusals) 5)
                         (push (format "%S at: %s" err
                                       (truncate-string-to-width (buffer-substring (line-beginning-position) (line-end-position)) 260))
                               refusals))))
              (beginning-of-line)))
    (when here (mark))
    (while (progn (skg-diffView-goto-next-unprocessed-change) (/= (point) last))
      (setq last (point))
      (mark)
      (setq last (point))))
  (skgdv-say "marked at %d stops, refused at %d" marked refused)
  (dolist (r refusals) (skgdv-say "  refused: %s" r)))
(let ((t0 (float-time)))
  (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
    (skg-request-save-buffer))
  (skgdv-wait #'skgdv-idle-p)
  (skgdv-say "saved in %.1f s" (- (float-time) t0)))
(skgdv-dump-errors "the save")
(switch-to-buffer (skgdv-diffView-buffer))
(skgdv-say "summary after the save: %s" (car skgdv-summaries))
(skgdv-say "after: plain unprocessed stops %d, capital %d"
           (skgdv-count-walk #'skg-diffView-goto-next-unprocessed-change)
           (skgdv-count-walk #'skg-diffView-goto-next-unprocessed-change-anywhere))
;; what is still unprocessed, wherever it stands
(goto-char (point-min))
(let ((last (point)) (n 0))
  (when (skg--diffView-change-start-on-line 'unprocessed t)
    (skgdv-say "  LEFT line 1: %s" (truncate-string-to-width (buffer-substring (line-beginning-position) (line-end-position)) 420)))
  (while (progn (skg-diffView-goto-next-unprocessed-change-anywhere) (/= (point) last))
    (setq last (point) n (1+ n))
    (when (<= n 40)
      (skgdv-say "  LEFT line %d: %s" (line-number-at-pos)
                 (truncate-string-to-width (buffer-substring (line-beginning-position) (line-end-position)) 420))
      (save-excursion
        (when (org-up-heading-safe)
          (skgdv-say "       under: %s" (truncate-string-to-width (buffer-substring (line-beginning-position) (line-end-position)) 200)))))))
(write-region (point-min) (point-max) (concat skgdv-out ".buffer") nil 'silent)
(kill-emacs 0)
