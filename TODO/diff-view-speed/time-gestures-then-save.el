;;; time-gestures-then-save.el --- Time the diff view's gestures, and the save after each  -*- lexical-binding: t; -*-
;;;
;;; As 'time-gestures.el', for clients since 24d88c930 (2026-11-29),
;;; whose gestures write requests and leave the save to the user: each
;;; gesture is timed, then the save that carries it ("  save after:
;;; ..."), so no two gestures' requests meet in one save. It also runs
;;; on data 'make-data.py' did not write, a copy of real skgrepos say:
;;; without 'SKGDV_DATA/manifest.json' the content view is
;;; 'SKGDV_BIG', an ID, its buffer found by the regexp
;;; 'SKGDV_BIG_NAME', and the new tree's step is left out. With
;;; 'SKGDV_EDIT' set it saves a one-word title edit of the first new,
;;; editable note of a skgrepo named "public", then takes the word off
;;; and saves again. A save the server refuses is reported ("!!"), its
;;; error buffer appended to SKGDV_OUT.errors. See 'README.org' beside
;;; this file. Environment:
;;;   SKGDV_ELISP  the elisp/ folder of the client to time
;;;   SKGDV_DATA   the data root, its server running on its config's port
;;;   SKGDV_OUT    a file this appends its results to
;;;   SKGDV_PROFILE  when set, a CPU profile of each step, appended too
;;;
;;; The columns are those of 'time-gestures.el'.

(require 'cl-lib)
(defvar skgdv-elisp (file-name-as-directory (getenv "SKGDV_ELISP")))
(defvar skgdv-data (file-name-as-directory (getenv "SKGDV_DATA")))
(defvar skgdv-out (getenv "SKGDV_OUT"))
(defvar skgdv-profile (not (member (getenv "SKGDV_PROFILE") (quote (nil "")))))
(let ((load-prefer-newer t))
  (load (expand-file-name "skg-init.el" skgdv-elisp) nil t))

(defun skgdv-say (fmt &rest args)
  (let ((line (apply #'format fmt args)))
    (message "%s" line)
    (when skgdv-out
      (write-region (concat line "\n") nil skgdv-out t 'silent))))

(defun skgdv-wait (predicate &optional timeout)
  (let ((deadline (+ (float-time) (or timeout 600))) result)
    (while (and (not (setq result (funcall predicate)))
                (< (float-time) deadline))
      (accept-process-output nil 0.01))
    result))

(defun skgdv-idle-p ()
  (and (= 0 skg-lp--pending-count)
       (null skg-lp--bytes-left)
       (= 0 (length skg-lp--buf))))

;; SKGDV_HEAP_MB=N keeps about N MB of small live objects, as a user's
;; long-running Emacs holds: each garbage collection marks them all.
(defvar skgdv-ballast
  (let ((mb (string-to-number (or (getenv "SKGDV_HEAP_MB") "0"))))
    (cl-loop repeat (* mb 1024 16) collect (list (random) (random) "x"))))

;;; Instrumentation

(defvar skgdv-saves 0)
(defvar skgdv-t-sent nil)
(defvar skgdv-after 0.0)
(defvar skgdv-streamed 0.0)
(defvar skgdv-depth 0)
(defvar skgdv-redisplay 0.0)
(defvar skgdv-cpu-at-start 0.0)
(defvar skgdv-chunks 0)
(defvar skgdv-chunk-bytes 0)
(defvar skgdv-gcs-at-start 0)
(defvar skgdv-gc-elapsed-at-start 0.0)
(advice-add 'skg-lp-handle-generic-chunk :before
            (lambda (_proc chunk)
              (setq skgdv-chunks (1+ skgdv-chunks)
                    skgdv-chunk-bytes (+ skgdv-chunk-bytes (string-bytes chunk)))))

(defun skgdv-around-handler (kind)
  (lambda (orig &rest args)
    (let ((t0 (float-time)) (outer (= skgdv-depth 0)))
      (setq skgdv-depth (1+ skgdv-depth))
      (unwind-protect (apply orig args)
        (setq skgdv-depth (1- skgdv-depth))
        (when outer
          (let ((dt (- (float-time) t0)))
            (if (eq kind 'answer)
                (setq skgdv-after (+ skgdv-after dt))
              (setq skgdv-streamed (+ skgdv-streamed dt)))))))))

(advice-add 'skg--send-save-buffer :after
            (lambda (&rest _)
              (setq skgdv-saves (1+ skgdv-saves)
                    skgdv-t-sent (float-time))))
(advice-add 'skg--save-result-handler :around (skgdv-around-handler 'answer))
(advice-add 'skg--collateral-view-handler :around (skgdv-around-handler 'streamed))
(advice-add 'skg--handle-diffView-response :around (skgdv-around-handler 'answer))
(advice-add 'skg-handle-content-view-sexp :around (skgdv-around-handler 'answer))

(defvar skgdv-wrapped-times (make-hash-table :test 'eq))
(defvar skgdv-wrapped-depth (make-hash-table :test 'eq))
(defconst skgdv-wrapped
  '(skg--buffer-snapshot-with-save-metadata skg--transient-save-atoms
    skg--other-view-buffer-snapshots skg--processed-requests-for-subtree
    skg--processed-write-requests-if-confirmed skg--write-processed-request
    skg-handle-save-sexp skg-replace-buffer-with-new-content
    skg--patch-buffer-with-delta skg--reherald-after-rewrites
    heralds-after-change skg-link-annotations-refresh
    skg--capture-clean-baseline skg-fold-marked-headlines
    org-fold-show-all garbage-collect)
  "Client functions whose time each step reports, outermost calls only.")
(dolist (sym skgdv-wrapped)
  (when (fboundp sym)
    (advice-add sym :around
                (lambda (orig &rest args)
                  (let ((t0 (float-time)) (d (gethash sym skgdv-wrapped-depth 0)))
                    (puthash sym (1+ d) skgdv-wrapped-depth)
                    (unwind-protect (apply orig args)
                      (puthash sym d skgdv-wrapped-depth)
                      (when (= d 0)
                        (puthash sym (+ (gethash sym skgdv-wrapped-times 0)
                                        (- (float-time) t0))
                                 skgdv-wrapped-times)))))
                '((name . skgdv)))))

;;; The server's span times, from its log

(defun skgdv-server-log ()
  (car (sort (file-expand-wildcards
              (concat skgdv-data "skgconfig.toml.running/*/server-to-user.log"))
             #'file-newer-than-file-p)))
(defvar skgdv-log-offset 0)
(defun skgdv-log-mark ()
  (setq skgdv-log-offset (file-attribute-size (file-attributes (skgdv-server-log)))))
(defun skgdv-server-busy ()
  "The server's busy time in ms for the step's saves, or the diff
view's and content view's requests: the outermost spans it logged."
  (let ((total 0.0))
    (dolist (span (skgdv-log-spans))
      (when (string-match "\\`\\(update_from_and_rerender_buffer\\|single_root_view\\|diff_view_buffer\\)=\\([0-9.]+\\)\\(µs\\|ms\\|s\\)\\'" span)
        (let ((value (string-to-number (match-string 2 span)))
              (unit (match-string 3 span)))
          (setq total (+ total (* value (pcase unit ("µs" 0.001) ("ms" 1) ("s" 1000))))))))
    (format "%d" (round total))))

(defun skgdv-log-spans ()
  "The span closes the server logged since 'skgdv-log-mark': (NAME . BUSY)."
  (with-temp-buffer
    (insert-file-contents (skgdv-server-log) nil skgdv-log-offset)
    (let (spans)
      (goto-char (point-min))
      (while (re-search-forward
              "\\([A-Za-z_:]+\\): close time.busy=\\([0-9.]+\\)\\(µs\\|ms\\|s\\)" nil t)
        (push (format "%s=%s%s" (match-string 1) (match-string 2) (match-string 3))
              spans))
      (nreverse spans))))

;;; Steps

(defun skgdv-write-profile (label)
  "Append the CPU profile of step LABEL, expanded, to SKGDV_OUT.profile."
  (save-window-excursion (save-current-buffer (skgdv-write-profile-1 label))))

(defun skgdv-write-profile-1 (label)
  (profiler-report)
  (let ((report (cl-find-if (lambda (b) (string-match-p "Profiler-Report" (buffer-name b)))
                            (buffer-list))))
    (with-current-buffer report
      (goto-char (point-min))
      (while (not (eobp))
        (ignore-errors (profiler-report-expand-entry t))
        (forward-line 1))
      (write-region (concat "\n=== " label "\n") nil (concat skgdv-out ".profile") t 'silent)
      (write-region (point-min) (point-max) (concat skgdv-out ".profile") t 'silent))
    (kill-buffer report))
  (profiler-reset))

(defun skgdv-reset ()
  (setq skgdv-saves 0 skgdv-t-sent nil
        skgdv-after 0.0 skgdv-streamed 0.0 skgdv-redisplay 0.0
        skgdv-chunks 0 skgdv-chunk-bytes 0)
  (clrhash skgdv-wrapped-times)
  (skgdv-log-mark)
  (garbage-collect)
  (setq skgdv-gcs-at-start gcs-done skgdv-gc-elapsed-at-start gc-elapsed
        skgdv-cpu-at-start (float-time (get-internal-run-time))))

(defun skgdv-report (label t0 t-end)
  (let* ((sent (or skgdv-t-sent t0))
         (after (+ skgdv-after skgdv-streamed))
         (ms (lambda (s) (round (* 1000 s)))))
    (skgdv-say "| %s | %d | %d | %d | %d | %d | %d | %d | %d | %s |"
               label (funcall ms (- t-end t0)) (funcall ms (- sent t0))
               (funcall ms (- t-end sent after))
               (funcall ms after) (funcall ms skgdv-redisplay)
               skgdv-saves (count-lines (point-min) (point-max))
               (funcall ms (- (float-time (get-internal-run-time)) skgdv-cpu-at-start))
               (skgdv-server-busy))
    (skgdv-say "    received %d chunks, %d bytes; %d garbage collections, %d ms"
               skgdv-chunks skgdv-chunk-bytes (- gcs-done skgdv-gcs-at-start)
               (funcall ms (- gc-elapsed skgdv-gc-elapsed-at-start)))
    (let (rows)
      (maphash (lambda (k v) (push (cons k v) rows)) skgdv-wrapped-times)
      (skgdv-say "    client: %s"
                 (mapconcat (lambda (r) (format "%s %d" (car r) (funcall ms (cdr r))))
                            (sort rows (lambda (a b) (> (cdr a) (cdr b)))) ", ")))
    (skgdv-say "    server: %s" (string-join (skgdv-log-spans) ", "))))

(defmacro skgdv-step (label &rest body)
  "Time BODY, a gesture, until its answer is handled, as step LABEL."
  `(progn
     (skgdv-reset)
     (when skgdv-profile (profiler-start (if (equal (getenv "SKGDV_PROFILE") "mem") 'mem 'cpu)))
     (let ((t0 (float-time)))
       (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
         ,@body)
       (skgdv-wait #'skgdv-idle-p)
       (let ((t-end (float-time)))
         ;; In a terminal Emacs, the redisplay the command loop would do
         ;; next, with its font-lock, is timed too.
         (unless noninteractive
           (let ((t-redisplay (float-time)))
             (redisplay t)
             (setq skgdv-redisplay (- (float-time) t-redisplay))))
         (skgdv-report ,label t0 t-end)))
     (when skgdv-profile
       (profiler-stop)
       (skgdv-write-profile ,label))))

(defun skgdv-diffView-buffer ()
  (cl-find-if (lambda (b) (string-match-p "diff-view: all changes" (buffer-name b)))
              (buffer-list)))

(defun skgdv-subtree-headlines ()
  "Headlines in the subtree at point, itself included."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (org-end-of-subtree t t) (point))) (n 0))
      (while (< (point) end)
        (setq n (1+ n))
        (outline-next-heading))
      n)))

(defun skgdv-headline-of-subtree-size (target)
  "The position of a headline not of a new node, with change facts,
whose subtree's headline count is nearest TARGET."
  (let (best best-gap)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^\\*+ (skg " nil t)
        (beginning-of-line)
        (let ((line (buffer-substring (point) (line-end-position))))
          (when (and (string-match-p "(diff " line)
                     (not (string-match-p "(node added)\\|(node new)" line)))
            (let ((gap (abs (- target (skgdv-subtree-headlines)))))
              (when (or (null best) (< gap best-gap))
                (setq best (point) best-gap gap)))))
        (end-of-line)))
    best))

(defun skgdv-goto-gnid (gnid)
  (goto-char (point-min))
  (re-search-forward (concat "^\\*+ (skg .*" (regexp-quote gnid)))
  (beginning-of-line))

;;; The run

(defun skgdv-content-buffer ()
  (cl-find-if (lambda (b) (string-match-p (or (getenv "SKGDV_BIG_NAME") "the big topic") (buffer-name b)))
              (buffer-list)))

(let ((t0 (float-time)))
  (skgdv-reset)
  (skg-client-init (concat skgdv-data "skgconfig.toml"))
  (skgdv-say "client %s, compiled %s; connected in %d ms" skgdv-elisp
             (byte-code-function-p (symbol-function 'skg--mark-processed))
             (round (* 1000 (- (float-time) t0)))))

(defvar skgdv-manifest
  (let ((file (concat skgdv-data "manifest.json")))
    (if (file-exists-p file)
        (json-read-file file)
      (list (cons 'big (getenv "SKGDV_BIG"))))))


(defun skgdv-dump-errors (label)
  "Append any save-error buffer's text to SKGDV_OUT.errors, and kill it."
  (dolist (b (buffer-list))
    (when (string-match-p "SKG Save Errors\\|SKG.*Error\\|SKG.*Warning" (buffer-name b))
      (with-current-buffer b
        (write-region (format "\n=== after %s: buffer %s, %d chars\n" label (buffer-name b) (buffer-size))
                      nil (concat skgdv-out ".errors") t 'silent)
        (write-region (point-min) (min (point-max) 6000) (concat skgdv-out ".errors") t 'silent))
      (skgdv-say "    !! %s after %s (%d chars)" (buffer-name b) label (buffer-size b))
      (kill-buffer b))))

(defun skgdv-save-step (label)
  (switch-to-buffer (skgdv-diffView-buffer))
  (skgdv-step (concat "  save after: " label)
    (set-buffer-modified-p t)
    (skg-request-save-buffer))
  (skgdv-dump-errors label)
  (switch-to-buffer (skgdv-diffView-buffer)))

(skgdv-say "| step | total ms | before | server | after | redisplay | saves | lines | client CPU | server busy |")
(skgdv-step "open the diff view"
  (skg-diffView-open)
  (skgdv-wait (lambda () (skgdv-diffView-buffer)))
  (skgdv-wait #'skgdv-idle-p))
(skgdv-wait (lambda () nil) 1)
(switch-to-buffer (skgdv-diffView-buffer))
(skgdv-say "all-changes buffer: %d chars, %d headlines; buffers %s"
           (buffer-size) (count-matches "^\\*+ " (point-min) (point-max))
           (mapcar #'buffer-name (cl-remove-if-not
                                  (lambda (b) (string-match-p "diff-view" (buffer-name b)))
                                  (buffer-list))))

(skgdv-save-step "nothing (unchanged)")

(dolist (target '(10 100 500))
  (goto-char (skgdv-headline-of-subtree-size target))
  (let* ((n (skgdv-subtree-headlines))
         (label (format "C-u C-c m b p, %d headlines" n)))
    (skgdv-say "at: %s" (truncate-string-to-width (buffer-substring (line-beginning-position) (line-end-position)) 200))
    (skgdv-step label (skg-mark-both-processed '(4)))
    (skgdv-save-step label)))

(goto-char (skgdv-headline-of-subtree-size 500))
(let* ((n (skgdv-subtree-headlines))
       (label (format "C-u C-c m b u, %d headlines" n)))
  (skgdv-step label (skg-mark-both-unprocessed '(4)))
  (skgdv-save-step label))

(defun skgdv-top-of-largest ()
  (let (best best-n)
    (goto-char (point-min))
    (while (re-search-forward "^\\* " nil t)
      (let ((n (skgdv-subtree-headlines)))
        (when (or (null best) (> n best-n)) (setq best (line-beginning-position) best-n n)))
      (end-of-line))
    (goto-char best)
    best-n))

(let* ((n (skgdv-top-of-largest))
       (label (format "C-u C-c m b p at the top of the largest tree, %d headlines" n)))
  (skgdv-step label (skg-mark-both-processed '(4)))
  (skgdv-save-step label))
(let* ((n (skgdv-top-of-largest))
       (label (format "C-u C-c m b u at the top of the largest tree, %d headlines" n)))
  (skgdv-step label (skg-mark-both-unprocessed '(4)))
  (skgdv-save-step label))

(when (alist-get 'new_tree skgdv-manifest)
  (skgdv-goto-gnid (alist-get 'new_tree skgdv-manifest))
  (let ((label (format "C-u C-c m b p at the new tree's root, %d headlines"
                       (skgdv-subtree-headlines))))
    (skgdv-step label (skg-mark-both-processed '(4)))
    (skgdv-save-step label)))

(goto-char (skgdv-headline-of-subtree-size 1))
(skgdv-step "C-c m b p, one headline" (skg-mark-both-processed nil))
(skgdv-save-step "C-c m b p, one headline")
(goto-char (skgdv-headline-of-subtree-size 1))
(skgdv-step "C-c m b u, one headline" (skg-mark-both-unprocessed nil))
(skgdv-save-step "C-c m b u, one headline")

(defconst skgdv-new-public-note-regexp
  "^\\*+ (skg [^\n]*node (gnid [0-9a-f-]+) (skgRepos (nodeRepo public)[^\n]*(diff (node added)[^\n]*$")
(defun skgdv-goto-editable-new-note ()
  "Move to the end of the first headline of a new note of 'public' that
is editable and whose title holds no link; nil when there is none."
  (goto-char (point-min))
  (let (found)
    (while (and (not found)
                (re-search-forward skgdv-new-public-note-regexp nil t))
      (setq found (not (save-excursion
                         (beginning-of-line)
                         (looking-at-p ".*writeProtected\\|.*\\[\\[id:")))))
    found))

(when (and (not (member (getenv "SKGDV_EDIT") '(nil "")))
           (skgdv-goto-editable-new-note))
  (skgdv-say "editing: %s" (truncate-string-to-width (buffer-substring (line-beginning-position) (line-end-position)) 200))
  (skgdv-step "save of the diff view after a one-word title edit"
    (end-of-line)
    (insert " word")
    (skg-request-save-buffer))
  (skgdv-dump-errors "one-word edit")
  ;; and take the word off again, so that the data stays as it was
  (switch-to-buffer (skgdv-diffView-buffer))
  (goto-char (point-min))
  (when (re-search-forward " word$" nil t)
    (skgdv-step "save of the diff view after taking the word off"
      (replace-match "")
      (skg-request-save-buffer))
    (skgdv-dump-errors "word off")))

(skgdv-step "open a content view"
  (skg-request-single-root-content-view-from-id (alist-get 'big skgdv-manifest))
  (skgdv-wait (lambda () (skgdv-content-buffer)) 60)
  (skgdv-wait #'skgdv-idle-p))
(let ((content-buffer (skgdv-content-buffer)))
  (switch-to-buffer content-buffer)
  (org-fold-show-all)
  (skgdv-say "content view: %d chars, %d headlines"
             (buffer-size) (count-matches "^\\*+ " (point-min) (point-max)))
  (skgdv-step "unchanged save of the content view"
    (set-buffer-modified-p t)
    (skg-request-save-buffer))
  (skgdv-dump-errors "content save"))

(kill-emacs 0)
