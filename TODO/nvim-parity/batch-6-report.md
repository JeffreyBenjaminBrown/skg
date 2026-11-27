# Batch 6, metadata and editing: report

Each difference is named by its catalog note's title (Claude's fork of
"client irregularities", 3631f3a5, port 1761).

## The differences

- set-repo writes a raw ENSURE: mended (2a0bdd9cc). Reproduced first.
- set-repo's warning wording: mended in part (2a0bdd9cc): the warnings are
  plain messages, as Emacs's are. "SkgSetRepo:" and "See :messages" stay:
  they are Neovim's names for 'skg-set-repo' and '*Messages*'.
- a relRepo answer lands on the next headline: mended (a769b7946); the flag
  command's "The headline changed" refusal, the same fault, too.
- the editor splits a value of several words: mended (355c5897b).
- a skgrepo name with a space: mended (355c5897b).
- the reader and printer differ on rare input: mended (355c5897b), with a
  case file both clients pass ('tests/shared/sexp-reader-printer-cases.txt').
  Also printed now as Emacs does: a chain of pairs as '(a b . c)'. Not
  done: the empty list still prints '()' ("the empty list prints as '()'",
  under "the editors differ here"): the catalog said the server reads
  both, but it reads 'nil' as a symbol where it wants a list (the save
  envelope's other-views refused it, as the integration tests showed), and
  Emacs's own save envelope writes '()' there for that reason; Emacs's "'x", '`x', ',x', '#...' and
  '[...]' syntaxes are not read (nothing on the wire holds them; the
  printer escapes them, as Emacs does); a string's '\M-' escape. Not mine:
  "'(leaves)' without a count reads as 0" is in change_facts.lua (batch 7).
- TODO cycling: one route wrapped: mended (621536843). Worse than catalogued:
  in a view, which nvim-orgmode cannot read as a file, its TODO commands
  failed outright. Every route into nvim-orgmode's TODO commands now runs
  skg's cycle in a skg buffer or on a headline with metadata. From a body
  line Neovim cycles the headline above; Emacs corrupts the metadata there:
  Emacs is wrong (for the Emacs batch). Tags are kept as typed; Emacs
  re-aligns them to 'org-tags-column' when 'org-auto-align-tags' is on.
- new headlines: stars land above: mended (621536843): in a view
  insert-heading-respect-content inserts after the subtree; M-RET
  (meta_return) no longer asks for a skgrepo, as in Emacs.
- the metadata editor: cursor and save key: mended (ac506a062). Nearest
  equivalent for the key: ':w' refuses (E382, the buffer is no file), where
  Emacs's C-x C-s offers to write a file; '<localleader>cc' applies.
- applying after the source is gone: Emacs is wrong (for the Emacs batch);
  Neovim already refuses and keeps the edits.
- cycling a value drops its TODO and tags: mended (621536843).
- delete on the last line: mended (3c1e4a11d).
- fork-dedup reads trailing spaces differently: mended (a308173bb).
- iterate reads fewer keys: mended in part (c0ac577e3): ':' after the
  iteration's keys reads a command's name, as M-x does; Escape or Ctrl-C
  runs nothing and says nothing, as C-g quits. Nearest equivalent: only
  '<localleader>' keys are read (every command the iteration runs has
  one); a non-view key is "undefined" at once, where Emacs reads the whole
  sequence and names its command; messages name Neovim's command names
  ('SetEditable'), Emacs's its own.
- iterate passes no prefix argument: not a difference in effect: each
  prefix form is a command of its own with a key of its own
  (DeleteRecursive on '<localleader>dR', MarkNodeProcessedContentward on
  '<localleader>mnP', ...), and the iteration runs it:
  '<localleader>ic<localleader>dR' is 'C-u C-c i c C-c <backspace>'.
- the relationship menu explains nothing: mended (a769b7946): a menu
  buffer, as Emacs's.
- the repo list shows in this window: mended (00d701258).
- refusals after an answer show differently: mended (a769b7946): they show
  as any refusal does. Emacs's "Error running timer:" prefix and curly
  apostrophes are not copied.
- strip-attribution off a headline: mended (3c1e4a11d).
- fork on a folder: Emacs is wrong (for the Emacs batch); Neovim already
  refuses.
- a link repeated in one title: mended (bd68c4e2a), the link checked before
  the container too.
- the flag from a body line: mended (a769b7946).
- relRepo rules copied by hand: nearest equivalent (ced768072): a spec
  reads Emacs's two tables from elisp/skg-request-relRepo-info.el and fails
  when Neovim's copies differ. Serving or sharing the tables (a
  'shared/*.json', as relations.json) would need an Emacs edit; Jeff's
  call whether that is worth it.
- receipt choices cancel instead of resending: not a difference: Escape
  at Neovim's selection menu is Emacs's C-g, which sends nothing either;
  a selection menu has no blank answer to resend with.
- view-without-metadata copies whole lines: mended by batch 2 (07b6319ea),
  whose mend and mine met at the rebase; I kept batch 2's and added the
  spec that it does nothing without a selection (3c1e4a11d).
- Esc at a prompt goes on (the parts in this batch's files): mended for
  the receipt and merge prompts (85f2161c9) and the link-label prompt
  (bd68c4e2a). The rest are other batches'.
- default prompts start filled in (fork-empty's skgrepo): mended
  (faad7f71d).
- a wrong answer closes the prompt (the metadata editor's one-of
  arguments): left to batch 5: it is skg.picker's behaviour.
- typed text in read-only parts (the editor's title group): nearest
  equivalent, unchanged: title edits are discarded at apply.
- a trailing space after a redraw: not taken: a display item (batch 4).

## Suites

'bash/all-tests.sh' in the worktree, rebased on main at 07ee54c44: all
green. Nextest 1480, Emacs 671, Neovim 769 specs (with batches 1 to 3),
integration 91/91, generated docs, AI reader, team tools, doctests.

## What a Neovim user notices at once

- TODO cycling ('cit', 'ciT', and nvim-orgmode's own keys) works in views.
- In the metadata editor ':w' no longer applies: '<localleader>cc' does.
- M-RET in a view no longer asks for a skgrepo; C-RET's twin
  ('<prefix>ih') does, and inserts in the right place.
- The recursive relRepo gesture's kind menu is a buffer: <CR> picks, q
  leaves.
- ':SkgViewRepoList' opens a split and keeps the cursor where it was.

## Lines touched in other batches' files

- nvim/lua/skg/buffer.lua (batch 2): one line, installing the TODO wrap
  beside the insert-heading wrap.
- nvim/lua/skg/picker.lua (batch 5): 'view_repo_list' only.

## Run against a server, and only unit-tested

Against a real server, headless, only through the Neovim halves of the
integration tests that reach this batch's code: fork, fork-chain,
fork-owned and fork-repo (the skgrepo move without ENSURE), fork-empty
(its prompt), repo-cycling (the metadata editor), iterate-set-editable
(the iteration), and every save (the printer). They caught one mend of
mine that was wrong: printing the empty list 'nil', which the server
refuses in a save; it was taken back before landing. Everything else
was only unit-tested, headless and without a server: TODO cycling and
insert-heading under nvim-orgmode, the relationship menu, the relRepo
and flag answers (by a stub dispatch), the reader and printer, the
metadata editor's keys, fork-dedup, the receipt and merge prompts, the
skgrepo list. None was tried by a person.
