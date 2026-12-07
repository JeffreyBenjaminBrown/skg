;;; test-skg-view-faces.el --- Skg dictates the faces in its views  -*- lexical-binding: t; -*-

(load-file (expand-file-name "../../elisp/skg-test-utils.el"
                             (file-name-directory load-file-name)))
(require 'ert)
(require 'skg-buffer)

(ert-deftest test-skg-view-faces-remap-default-and-org-faces ()
  "A view remaps, buffer-locally, the default face and the Org faces it
uses to the view_faces of shared/herald-styles.json, leaving other
buffers alone."
  (with-temp-buffer
    (skg-content-view-mode)
    (let ((default-remap (cadr (assq 'default face-remapping-alist)))
          (headline-remap (cadr (assq 'org-level-1 face-remapping-alist))))
      (should (equal (plist-get default-remap :foreground) "white"))
      (should (equal (plist-get default-remap :background) "black"))
      (should (equal (plist-get headline-remap :foreground) "#ff8888"))
      (should (eq (plist-get headline-remap :weight) 'normal))
      ;; a face with no background of its own gets the default's
      (should (equal (plist-get headline-remap :background) "black"))
      (should (assq 'org-link face-remapping-alist))))
  (with-temp-buffer
    (org-mode)
    (should-not (assq 'default face-remapping-alist))))

(ert-deftest test-skg-view-faces-rainbow-headlines-toggle ()
  "C-c v r turns the headline colors off in every open view, the stars
and title then in the default view face, and back on; the herald faces
are not view faces, so they keep their colors."
  (let ((skg-rainbow-headlines t))
    (with-temp-buffer
      (skg-content-view-mode)
      (let ((view (current-buffer))
            (level-1 (lambda ()
                       (plist-get (cadr (assq 'org-level-1 face-remapping-alist))
                                  :foreground))))
        (should (equal (funcall level-1) "#ff8888"))
        (skg-toggle-rainbow-headlines)
        (with-current-buffer view
          (should-not skg-rainbow-headlines)
          (should (equal (funcall level-1) "white"))
          (should (equal (plist-get (cadr (assq 'org-level-5 face-remapping-alist))
                                    :foreground)
                         "white"))
          ;; one remap per face: the old ones were removed
          (should (= (cl-count 'org-level-1 face-remapping-alist :key #'car) 1))
          (should (equal (plist-get (cadr (assq 'org-link face-remapping-alist))
                                    :foreground)
                         "#00ffff")))
        (skg-toggle-rainbow-headlines)
        (should (equal (funcall level-1) "#ff8888"))))))
