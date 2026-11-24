;;; heralds-relationships.el --- Render the relationship heralds  -*- lexical-binding: t; -*-
;;;
;;; Commentary:
;;;
;;; The relationship heralds and property counts, rendered from the
;;; semantic facts the server writes in a headline's '(view ...)': its
;;; '(rels ...)', '(birth ...)' and '(props ...)'.
;;; 'heralds--render-rel-facts' turns them into one propertized string;
;;; 'heralds-from-metadata' ('heralds-minor-mode.el') splices it in
;;; where the rule table's sentinel stands. 'heralds--styled' gives text
;;; a herald style's face, which 'heralds-minor-mode.el' defines.
;;;
;;; All presentation lives here (letters, styles, order, count-omission,
;;; fractions); the server sends only facts. The letters and order come
;;; from shared/relations.json, and the tiers and floors from
;;; shared/herald-styles.json, which the Neovim client reads too; its
;;; twin of this file, 'nvim/lua/skg/heralds_relationships.lua', mirrors
;;; this one. docs/heralds.org states the rules: a side's tier is shown
;;; by its carrier, which is its numeral if it shows one, else its
;;; ancestor flags; every other glyph shows its floor, except the slash,
;;; which shows the side's tier.
;;;
;;; Code:

(require 'cl-lib)
(require 'skg-shared)

(defconst heralds--rel-order
  (mapcar (lambda (relation) (intern (alist-get 'name relation)))
          (skg-shared-relations-in-display-order))
  "Relation symbols in display order, from 'shared/relations.json'.")

(defun heralds--rel-letter (rel)
  "The display letter for relation symbol REL, from
'shared/relations.json'."
  (let ((relation (skg-shared-relation (symbol-name rel))))
    (if relation (alist-get 'letter relation) "?")))

(defun heralds--relationship-heralds (key)
  "The entry KEY of the relationship_heralds section of
'shared/herald-styles.json'."
  (alist-get key (alist-get 'relationship_heralds skg-shared-herald-styles)))

(defun heralds--relationship-style (key)
  "The tier or style named at KEY in the relationship_heralds section of
'shared/herald-styles.json', as a symbol."
  (intern (heralds--relationship-heralds key)))

(defun heralds--side-tier (rel key)
  "The tier of relation REL's side KEY (`in', `out', or a variant such as
`in_substantive') in the side-tier table."
  (intern (alist-get key (alist-get rel (heralds--relationship-heralds
                                         'side_tiers)))))

(defun heralds--floor (key)
  "The floor named KEY in 'shared/herald-styles.json'."
  (intern (alist-get key (heralds--relationship-heralds 'floors))))

(defun heralds--max-tier (a b)
  "The greater of tiers A and B, per tier_order."
  (let ((order (mapcar #'intern (alist-get 'tier_order skg-shared-herald-styles))))
    (if (> (cl-position a order) (cl-position b order)) a b)))

(defun heralds--styled (text style)
  "TEXT in the face of STYLE (a symbol such as `high')."
  (propertize text 'face (intern (format "heralds-%s-face" style))))

(defun heralds--gen-list (gens)
  "Return sorted distinct ancestor generations from GENS."
  (sort (delete-dups (copy-sequence gens)) #'<))

(defun heralds--ancestor-glyph (ancestor-generation)
  "The ancestor flag for ANCESTOR-GENERATION: a for the parent, b for the
grandparent, ..., then {N}."
  (if (and (>= ancestor-generation 1) (<= ancestor-generation 26))
      (char-to-string (+ ?a (1- ancestor-generation)))
    (format "{%s}" ancestor-generation)))

(defun heralds--ancestor-text (gens carrier-tier)
  "Render the ancestor flags GENS. Each shows its floor, or the greater
of its floor and CARRIER-TIER when the flags carry a tier."
  (mapconcat
   (lambda (ancestor-generation)
     (let ((floor (heralds--floor (if (= ancestor-generation 1) 'ancestor_a
                                    'ancestor_b_and_higher))))
       (heralds--styled (heralds--ancestor-glyph ancestor-generation)
                        (if carrier-tier (heralds--max-tier floor carrier-tier)
                          floor))))
   (heralds--gen-list gens) ""))

(defun heralds--part-text (count gens tier &optional members-gens)
  "COUNT then its ancestor flags GENS, carrying TIER. The numeral is
omitted when it equals the number of ancestor members, MEMBERS-GENS
\(default GENS); then the flags carry the tier."
  (let* ((gens (heralds--gen-list (or gens '())))
         (show-numeral
          (not (= count (length (heralds--gen-list (or members-gens gens)))))))
    (concat (if show-numeral
                (heralds--styled (number-to-string count) tier) "")
            (heralds--ancestor-text gens (unless show-numeral tier)))))

(defun heralds--side-text (count gens tier)
  "Render a side with COUNT members and ancestor flags GENS, at TIER."
  (if (and (= count 0) (null gens)) ""
    (heralds--part-text count gens tier)))

(defun heralds--fraction-text
    (total total-gens numerator numerator-gens side-tier subset-tier)
  "Render a side with a subset of its own tier: NUMERATOR (with flags
NUMERATOR-GENS, at SUBSET-TIER) of TOTAL (with flags TOTAL-GENS, at
SIDE-TIER). The slash shows SIDE-TIER."
  (unless (<= numerator total)
    (error "Herald subset %s exceeds total %s" numerator total))
  (let* ((total-gens (heralds--gen-list (or total-gens '())))
         (numerator-gens (heralds--gen-list (or numerator-gens '())))
         (remaining-gens (cl-set-difference total-gens numerator-gens)))
    (cond ((= total 0) "")
          ((= numerator 0)
           (heralds--side-text total total-gens side-tier))
          (t (concat (heralds--part-text numerator numerator-gens subset-tier)
                     (heralds--styled "/" side-tier)
                     (if (= numerator total) ""
                       (heralds--part-text total remaining-gens side-tier
                                           total-gens)))))))

(defun heralds--side-facts (form side)
  "FORM is a relation form like (contains (in 2 (ancestors 1)) (out 1));
return (COUNT GENS SUBFORMS) for SIDE (`in' or `out'), or nil if absent."
  (let ((s (assq side (cdr form))))
    (when s
      (list (or (cl-find-if #'integerp (cdr s)) 0)
            (cdr (assq 'ancestors (cdr s)))
            (cdr s)))))

(defun heralds--subset-facts (side-facts key)
  "The (COUNT . GENS) of subset KEY (e.g. `substantive') in SIDE-FACTS."
  (let ((subset (assq key (nth 2 side-facts))))
    (when subset
      (cons (or (cl-find-if #'integerp (cdr subset)) 0)
            (cdr (assq 'ancestors (cdr subset)))))))

(defun heralds--birth-explained-p (rel side count gens birth)
  "Non-nil if the side's only members are ancestors that BIRTH, a list
of birth facts (RELATION SIDE [GEN]), already accounts for."
  (and gens
       (= count (length (heralds--gen-list gens)))
       (cl-every (lambda (ancestor-generation)
                   (cl-some (lambda (fact)
                              (and (eq (nth 0 fact) rel)
                                   (eq (nth 1 fact) side)
                                   (eql (nth 2 fact) ancestor-generation)))
                            birth))
                 gens)))

(defun heralds--rel-side-text (rel side form birth write-protected)
  "Render relation REL's SIDE from FORM."
  (let ((facts (heralds--side-facts form side)))
    (if (not facts) ""
      (let* ((count (nth 0 facts))
             (gens (nth 1 facts))
             (tier (cond ((heralds--birth-explained-p rel side count gens birth)
                          (heralds--relationship-style 'birth_explained_side))
                         ((and (eq rel 'contains) (eq side 'out) write-protected)
                          (heralds--side-tier rel 'out_write_protected))
                         (t (heralds--side-tier rel side))))
             (subset-key (cond ((and (eq rel 'contains) (eq side 'out)) 'unintegrated)
                               ((and (eq rel 'linksTo) (eq side 'in)) 'substantive)))
             (subset (and subset-key (heralds--subset-facts facts subset-key))))
        (concat
         (if subset
             (heralds--fraction-text
              count gens (car subset) (cdr subset) tier
              (heralds--side-tier rel (if (eq subset-key 'unintegrated)
                                          'out_unintegrated 'in_substantive)))
           (heralds--side-text count gens tier))
         (heralds--users-graph-marker facts))))))

(defun heralds--users-graph-marker (side-facts)
  "The marker \"•\" when SIDE-FACTS, from `heralds--side-facts', carry
the atom `usersGraph': a note of the user's graph is among the side's
members (on contains, one but the note the headline stands under).
Else the empty string."
  (if (memq 'usersGraph (nth 2 side-facts))
      (heralds--styled "•" (heralds--relationship-style 'users_graph))
    ""))

(defun heralds--rel-token (rel form birth write-protected in-place-of)
  "Render relation REL's token from FORM, or nil if it has nothing to show."
  (let ((in-s (heralds--rel-side-text rel 'in form birth write-protected))
        (out-s (heralds--rel-side-text rel 'out form birth write-protected))
        (shows-in-place-of (and (eq rel 'forks) in-place-of)))
    (unless (and (string-empty-p in-s) (string-empty-p out-s) (not shows-in-place-of))
      (concat in-s
              (heralds--styled (heralds--rel-letter rel)
                               (if (assq rel birth)
                                   (heralds--relationship-style 'birth_letter)
                                 (heralds--relationship-style 'letter)))
              (if shows-in-place-of (heralds--styled "ĥ" (heralds--relationship-style
                                             'in_place_of))
                "")
              out-s))))

(defun heralds--render-rel-facts (sexp)
  "Render the semantic `(rels ...)' and `(props ...)' facts in SEXP's
`(view ...)', styled by its `(birth ...)', to one propertized string,
or nil if there are none / they produce nothing. Tokens are the
relations in display order (C L K H), then the property counts A I
F, space-separated."
  (let* ((view (cdr (assq 'view (cdr sexp))))
         (rels (assq 'rels view))
         (props (assq 'props view)))
    (when (or rels props)
      (let* ((parts (cdr sexp)) ;; a node's parts stand beside its kind atom
             (birth (cdr (assq 'birth view))) ;; facts (RELATION SIDE [GEN])
             (write-protected (memq 'writeProtected parts))
             (in-place-of (assq 'inPlaceOf parts))
             (property-style (heralds--relationship-style 'property_counts))
             (tokens '()))
        (dolist (rel heralds--rel-order)
          (let ((form (assq rel (cdr rels))))
            (when (or form (and (eq rel 'forks) in-place-of))
              (let ((tok (heralds--rel-token rel form birth write-protected
                                             in-place-of)))
                (when tok (push tok tokens))))))
        (dolist (count '((aliases . "A") (extraIds . "I") (flags . "F")))
          (let ((k (cadr (assq (car count) (cdr props)))))
            (when k (push (heralds--styled (format "%s%d" (cdr count) k)
                                           property-style)
                          tokens))))
        (setq tokens (nreverse tokens))
        (when tokens (mapconcat #'identity tokens " "))))))

(provide 'heralds-relationships)
