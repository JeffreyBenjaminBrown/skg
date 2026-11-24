;;; -*- lexical-binding: t; -*-
;;; Tests for 'skg-delete-overlays-tagged'.

(require 'ert)
(require 'skg-overlays)

(ert-deftest test-skg-delete-overlays-tagged-deletes-only-that-tag-in-range ()
  "Only the overlays carrying TAG and overlapping the range go; an
overlay of another feature, or outside the range, stays."
  (with-temp-buffer
    (insert "0123456789")
    (let ((tagged-inside (make-overlay 2 4))
          (tagged-outside (make-overlay 7 9))
          (other-inside (make-overlay 2 4)))
      (overlay-put tagged-inside 'my-feature t)
      (overlay-put tagged-outside 'my-feature t)
      (overlay-put other-inside 'other-feature t)
      (skg-delete-overlays-tagged 'my-feature 1 5)
      (should-not (overlay-buffer tagged-inside))
      (should (overlay-buffer tagged-outside))
      (should (overlay-buffer other-inside)))))
