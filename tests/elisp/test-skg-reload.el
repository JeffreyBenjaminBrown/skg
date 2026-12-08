(require 'ert)
(require 'cl-lib)
(require 'heralds-minor-mode)
(require 'skg-state)
(require 'skg-reload)

(ert-deftest test-skg-reload-preserves-skgrepo-labels-on-load-error ()
  "A load error mid-reload must not strip the skgrepo label table.

Regression guard for a volatile-session-state bug: the labels are
fetched once per connect (`skg-request-herald-rules') and have no
on-disk copy. `skg-reload' unloads `heralds-minor-mode' -- which wipes
them -- and is supposed to re-install the captured copy afterward.
When the re-install was a plain sequential step (it then restored the
herald rule table too), any error in a reloaded file (a stray
edit-in-progress, say) aborted `skg-reload' before that step, leaving
them nil for the rest of the session.

The fix wraps the re-install in `unwind-protect'.  Here we stub the
destructive `skg--reload-modules' so the real reload machinery never
runs (no feature is actually unloaded); the stub mimics the failure by
wiping the labels and signalling.  `skg-reload' must still surface the
error and leave the captured labels installed."
  (let ((heralds--skgrepo-labels '(("main" . "m")))
        (heralds--foreign-skgrepos '("theirs")))
    (cl-letf (((symbol-function 'skg--reload-read-self) #'ignore)
              ((symbol-function 'skg--reload-modules)
               (lambda (&rest _)
                 (setq heralds--skgrepo-labels nil
                       heralds--foreign-skgrepos nil)
                 (error "simulated load error during reload"))))
      (should-error (skg-reload))
      (should (equal heralds--skgrepo-labels '(("main" . "m"))))
      (should (equal heralds--foreign-skgrepos '("theirs"))))))

(ert-deftest test-skg-reload-preserves-client-settings ()
  "`skg-reload' must keep what `skg-client-init' set, and the linkstack.

Regression guard: `skg-reload' unloads `skg-state', which wiped
`skg-port', `skg-config-file-path' and `skg-config-dir'.  The next
request then failed with \"Wrong type argument: stringp, nil\" (no port
to reconnect to) until the user ran `skg-client-init' again.  It also
wiped the user's `skg-linkstack'.

As above, `skg--reload-modules' is stubbed so nothing is actually
unloaded; the stub wipes the variables the way `unload-feature' does.
Checked both when the reload succeeds and when a reloaded file
signals."
  (dolist (fails '(nil t))
    (let ((skg-port "1999")
          (skg-config-file-path "/x/y.toml")
          (skg-config-dir "/x/")
          (skg-linkstack '(("id1" "title 1")))
          (heralds--skgrepo-labels nil))
      (cl-letf (((symbol-function 'skg--reload-read-self) #'ignore)
		((symbol-function 'skg--reload-modules)
                 (lambda (&rest _)
                   (setq skg-port nil
                         skg-config-file-path nil
                         skg-config-dir nil
                         skg-linkstack nil)
                   (when fails
                     (error "simulated load error during reload")))))
        (if fails
            (should-error (skg-reload))
          (skg-reload))
        (should (equal skg-port "1999"))
        (should (equal skg-config-file-path "/x/y.toml"))
        (should (equal skg-config-dir "/x/"))
        (should (equal skg-linkstack '(("id1" "title 1"))))))))

(ert-deftest test-skg-reload-unloads-every-client-feature ()
  "`skg-reload' must unload every feature the client's files provide
that the session loaded, but for those it keeps on purpose. It reads
them from `load-history' (`skg--reload-loaded-client-features'), so a
file added after the session first loaded `skg-reload.el' is unloaded
too: when they came from a list in that file, a session's old list
missed the new 'skg-title-completion', which kept its old commands, and
C-c f RET found no `skg-find-fast'.

Regression guard: `skg-redraw-delta' was missing from the unload list,
so a reload kept the definitions it was first loaded with, requiring
it again being a no-op. When `skg--stripped-text-and-atom-headlines'
moved into that file, a reloaded `skg-request-save' called it void;
the save-result handler logged the error and redrew nothing, so every
save whose answer was not a headline-only delta (one that adds a
folder, say) left the buffer as it was, saying nothing."
  (let* ((elisp-dir
          (file-name-directory (symbol-file 'skg-reload 'defun)))
         (directories ;; those `skg-init' puts on the load path
          (mapcar (lambda (subdirectory)
                    (expand-file-name subdirectory elisp-dir))
                  '("." "skg-sexpr" "skg-request-save" "skg-sexpr-edit")))
         (provided nil))
    (dolist (directory directories)
      (dolist (file (directory-files directory t "\\.el\\'"))
        (with-temp-buffer
          (insert-file-contents file)
          (while (re-search-forward
                  "^(provide '\\([a-zA-Z0-9-]+\\))" nil t)
            (push (intern (match-string 1)) provided)))))
    (should (memq 'skg-redraw-delta provided))
    (let ((unloaded (skg--reload-loaded-client-features elisp-dir)))
      (should (memq 'skg-redraw-delta unloaded))
      (should (memq 'skg-title-completion unloaded))
      (should-not (cl-intersection unloaded skg--reload-kept-features))
      (should (equal
               (cl-remove-if (lambda (feature)
                               (or (not (featurep feature))
                                   (memq feature unloaded)
                                   (memq feature skg--reload-kept-features)))
                             provided)
               nil)))))

(provide 'test-skg-reload)
