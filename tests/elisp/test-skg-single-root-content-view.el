(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'skg-id-search)
(require 'skg-request-single-root-content-view)

(ert-deftest test-single-root-request-carries-id-and-view-id ()
  "The request identifies both the node and the new client view."
  (let ((request (skg--single-root-view-request-string
                  "some-id" "some-view-id")))
    (should (string-match-p "some-id" request))
    (should (string-match-p "some-view-id" request))))

(ert-deftest test-single-root-request-carries-exact-overPrivateText-approvals ()
  "A confirmed retry names the approved PIDs; an ordinary request does not."
  (let ((ordinary (skg--single-root-view-request-string
                   "some-id" "some-view-id"))
        (approved (skg--single-root-view-request-string
                   "some-id" "some-view-id" '("pid-a" "pid-b"))))
    (should-not (string-match-p "approved-overPrivateText-pids" ordinary))
    (should (equal
             '("pid-a" "pid-b")
             (cdr (assoc 'approved-overPrivateText-pids (read approved)))))))

(ert-deftest test-skg-a-goto-that-closed-its-buffer-lands-in-that-window ()
  "With the frame split, an -and-close-this goto changes one window:
the answer lands where the closed buffer was, even though the other
window already shows the target. A plain goto selects that other
window, as `pop-to-buffer' does."
  (let ((target (generate-new-buffer "target view"))
        (origin (generate-new-buffer "origin view")))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (let* ((this (selected-window))
                 (other (split-window this)))
            (set-window-buffer other target)
            (set-window-buffer this origin)
            ;; an -and-close-this goto, its answer arriving
            (setq skg--goto-window this)
            (skg--go-to-open-occurrence target nil nil)
            (should (eq (selected-window) this))
            (should (eq (window-buffer this) target))
            (should (eq (window-buffer other) target))
            (should (null skg--goto-window))
            ;; a plain goto
            (set-window-buffer this origin)
            (select-window this)
            (skg--go-to-open-occurrence target nil nil)
            (should (eq (selected-window) other))
            (should (eq (window-buffer this) origin))))
      (setq skg--goto-window nil)
      (kill-buffer target)
      (kill-buffer origin))))
