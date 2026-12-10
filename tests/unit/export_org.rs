//! DB-free unit tests for server/export_org.rs and its submodules.
//! Included via `#[path = "../tests/unit/export_org.rs"] mod tests;`,
//! so `super::*` reaches the module's private items, and the
//! submodules' 'pub(super)' items are in reach.

use super::*;
use super::discover::{parse_extend_titles_to, parse_root_headline, parse_target_filepath};
use super::header::export_header_length;
use super::homes::relpath;
use crate::types::misc::RelPartner;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::misc::{ID, SkgrepoName, rel_partners_at_relRepo};
use crate::types::nodes::complete::empty_graphnode;

use std::fs;

const MAGIC : &str = "3d9aa9be-d95a-48bc-b362-33f9e7ebdf6f";

fn node (
  pid      : &str,
  title    : &str,
  body     : Option<&str>,
  contains : &[&str],
) -> Graphnode {
  let mut n : Graphnode = empty_graphnode ();
  n . pid      = ID::from (pid);
  n . title    = title . to_string ();
  n . body     = body . map ( |s| s . to_string () );
  n . home_skgrepo   = SkgrepoName::from ("main");
  n . contains = rel_partners_at_relRepo (
    & n . home_skgrepo,
    contains . iter () . map ( |c| ID::from (*c) ) . collect () );
  n }

fn restriction_all () -> SkgrepoRestriction {
  SkgrepoRestriction::of_privacy_order_for_test (&["main"], "main") }

//
// relpath
//

#[test]
fn relpath_cases () {
  assert_eq! (relpath ("a", "broken"),        "./broken.org");
  assert_eq! (relpath ("broken", "a"),        "./a.org");
  assert_eq! (relpath ("a", "sub/n"),         "./sub/n.org");
  assert_eq! (relpath ("sub/n", "a"),         "../a.org");
  assert_eq! (relpath ("docs/setup", "org_export_is_partial"),
              "../org_export_is_partial.org");
  assert_eq! (relpath ("a/b/c", "a/d/e"),     "../d/e.org");
  assert_eq! (relpath ("docs/setup", "docs/commands"),
              "./commands.org");
}

//
// parse_target_filepath
//

#[test]
fn parse_target_filepath_cases () {
  assert_eq! (
    parse_target_filepath (Some ("target_filepath = docs/setup")) . unwrap (),
    Some ("docs/setup" . to_string ()) );
  assert_eq! (
    parse_target_filepath (Some ("target_filepath = org_export_is_partial")) . unwrap (),
    Some ("org_export_is_partial" . to_string ()) );
  assert_eq! ( // quoted value may contain whitespace
    parse_target_filepath (Some ("target_filepath = \"with space\"")) . unwrap (),
    Some ("with space" . to_string ()) );
  assert_eq! ( // a leading ./ is stripped
    parse_target_filepath (Some ("target_filepath = ./docs/x")) . unwrap (),
    Some ("docs/x" . to_string ()) );
  assert_eq! (
    parse_target_filepath (Some ("# comment\ntarget_filepath = x")) . unwrap (),
    Some ("x" . to_string ()) );
  assert_eq! (parse_target_filepath (Some ("nope = 1")) . unwrap (), None);
  assert_eq! (parse_target_filepath (None) . unwrap (), None);
  // refusals
  assert! (parse_target_filepath (Some ("target_filepath = with space")) . is_err ());
  assert! (parse_target_filepath (Some ("target_filepath = ../etc")) . is_err ());
  assert! (parse_target_filepath (Some ("target_filepath = /abs")) . is_err ());
  assert! (parse_target_filepath (Some ("target_filepath = a/../b")) . is_err ());
}

#[test]
fn parse_root_headline_cases () {
  assert_eq! (parse_root_headline (None), Ok (true));
  assert_eq! (parse_root_headline (Some ("target_filepath = a")), Ok (true));
  assert_eq! (
    parse_root_headline (Some ("target_filepath = a\nroot_headline = false")),
    Ok (false) );
  assert_eq! (parse_root_headline (Some ("root_headline=true")), Ok (true));
  assert! (parse_root_headline (Some ("root_headline = no")) . is_err ());
}

//
// end-to-end export
//

fn sample_nodes () -> Vec<Graphnode> {
  vec! [
    node ("a", "Root A",
          Some ("see [[id:b][bee]] and [[id:zzz][gone]]"),
          &["ma", "b", "n"]),
    node ("ma", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = a"), &[]),
    node ("b", "Bee", Some ("back to [[id:a][rootlink]]"), &["c"]),
    node ("c", "Cee", None, &[]),
    node ("n", "Enn", None, &["mn"]),
    node ("mn", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = sub/n"), &[]),
    node (BROKEN_LINK_SINK_ID, "Broken sink",
          Some ("deep [[id:c][cee-link]]"), &["ms"]),
    node ("ms", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = broken"), &[]),
  ] }

#[test]
fn export_preflight_names_rendered_nodes_and_markers_only () {
  let mut nodes : Vec<Graphnode> = sample_nodes ();
  nodes . push (node ("unrelated", "not exported", None, &[]));
  let candidates : Vec<ID> = export_candidate_pids (&restriction_all (), None, &nodes);
  assert! ( candidates . contains (&ID::from ("a")) );
  assert! ( candidates . contains (&ID::from ("b")) );
  assert! ( candidates . contains (&ID::from ("ma")),
    "marker bodies determine output paths and cross the release boundary" );
  assert! ( ! candidates . contains (&ID::from ("unrelated")) );
}

#[test]
fn export_writes_expected_files_and_links () {
  let nodes : Vec<Graphnode> = sample_nodes ();
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  let report : ExportReport =
    export_to_org (&restriction_all (), &nodes, dir . path ()) . unwrap ();

  assert_eq! (report . roots_found, 3);
  assert_eq! (report . broken_links, 1); // the [[id:zzz]] link
  assert_eq! (
    report . files_written,
    vec! ["a.org" . to_string (),
          "broken.org" . to_string (),
          "sub/n.org" . to_string ()] );

  let a : String =
    fs::read_to_string (dir . path () . join ("a.org")) . unwrap ();
  assert! (a . contains ("* Root A"), "a.org:\n{}", a);
  assert! (a . contains ("[[*Bee][bee]]"), "a.org:\n{}", a);
  assert! (a . contains ("[[./broken.org][gone]]"), "a.org:\n{}", a);
  assert! (a . contains ("** Bee"), "a.org:\n{}", a);
  assert! (a . contains ("[[*Root A][rootlink]]"), "a.org:\n{}", a);
  assert! (a . contains ("*** Cee"), "a.org:\n{}", a);
  assert! (a . contains ("** [[./sub/n.org][Enn]]"), "a.org:\n{}", a);
  // The nested root's subtree is not inlined.
  assert! (! a . contains ("Cee\n* "), "nested inlined? a.org:\n{}", a);

  let n : String =
    fs::read_to_string (dir . path () . join ("sub/n.org")) . unwrap ();
  assert_eq! (n, "\
# This file was generated from the skg node with this ID:
# n
# DON'T EDIT THIS FILE. Such edits would be clobbered by the next skg export.

* Enn
");
  assert_eq! (export_header_length (&n), n . len () - "* Enn\n" . len ());

  let broken : String =
    fs::read_to_string (dir . path () . join ("broken.org")) . unwrap ();
  assert! (broken . contains ("* Broken sink"), "broken.org:\n{}", broken);
  assert! (broken . contains ("[[./a.org::*Cee][cee-link]]"),
           "broken.org:\n{}", broken);
}

#[test]
fn headline_links_survive_and_linked_ones_get_custom_ids () {
  // A title containing a link keeps it (rewritten like a body link).
  // Org's '*Heading' search cannot match such a headline, so links to
  // it use '#PID', and its headline gets a CUSTOM_ID drawer -- but
  // only if some link actually addresses it.
  let nodes : Vec<Graphnode> = vec! [
    node ("a","Root A", Some ("ref [[id:hl][to headline]]"),
          &["ma","hl","quiet","other"]),
    node ("ma", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = a"), &[]),
    node ("hl", "Pre [[id:other][mid]] Post", Some ("hl body"), &[]),
    node ("quiet", "Unlinked [[id:other][also]]", None, &[]),
    node ("other","Other", None, &[]),
    node ("z","Zed", Some ("far [[id:hl][cross-file]]"), &["mz"]),
    node ("mz", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = z"), &[]),
  ];
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  export_to_org (&restriction_all (), &nodes, dir . path ()) . unwrap ();
  let a : String =
    fs::read_to_string (dir . path () . join ("a.org")) . unwrap ();
  assert! (a . contains (
    "** Pre [[*Other][mid]] Post\n:PROPERTIES:\n:CUSTOM_ID: hl\n:END:\nhl body"),
    "a.org:\n{}", a);
  assert! (a . contains ("[[#hl][to headline]]"), "a.org:\n{}", a);
  assert! (a . contains ("** Unlinked [[*Other][also]]\n** Other"),
    "an unlinked headline gets no drawer:\n{}", a);
  assert_eq! (a . matches (":CUSTOM_ID:") . count (), 1, "a.org:\n{}", a);
  let z : String =
    fs::read_to_string (dir . path () . join ("z.org")) . unwrap ();
  assert! (z . contains ("[[./a.org::#hl][cross-file]]"), "z.org:\n{}", z);

  // A root whose title contains a link: a same-file self-link uses
  // its CUSTOM_ID; a link from another file needs none (it targets
  // the file), so without the self-link there is no drawer.
  let nodes2 : Vec<Graphnode> = vec! [
    node ("r","Root [[id:x][X]] tail",
          Some ("self [[id:r][back to root]]"), &["mr","x"]),
    node ("mr", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = r"), &[]),
    node ("x","Ex", None, &[]),
    node ("s","Ess", Some ("to [[id:r][that root]]"), &["ms"]),
    node ("ms", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = s"), &[]),
  ];
  let dir2 : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  export_to_org (&restriction_all (), &nodes2, dir2 . path ()) . unwrap ();
  let r : String =
    fs::read_to_string (dir2 . path () . join ("r.org")) . unwrap ();
  assert! (r [export_header_length (&r) ..] . starts_with (
    "* Root [[*Ex][X]] tail\n:PROPERTIES:\n:CUSTOM_ID: r\n:END:\n"),
    "r.org:\n{}", r);
  assert! (r . contains ("[[#r][back to root]]"), "r.org:\n{}", r);
  let s : String =
    fs::read_to_string (dir2 . path () . join ("s.org")) . unwrap ();
  assert! (s . contains ("[[./r.org][that root]]"), "s.org:\n{}", s);
}

#[test]
fn diamond_node_rendered_once_then_linked () {
  // a -> b -> shared -> leaf ; a -> c -> shared. The shared subtree
  // must render exactly once; the second container links to it.
  let nodes : Vec<Graphnode> = vec! [
    node ("a","Root A", None, &["ma","b","c"]),
    node ("ma", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = a"), &[]),
    node ("b","Bee", None, &["shared"]),
    node ("c","Cee", None, &["shared"]),
    node ("shared","Shared", Some ("shared body"), &["leaf"]),
    node ("leaf","Leaf", None, &[]),
  ];
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  export_to_org (&restriction_all (), &nodes, dir . path ()) . unwrap ();
  let a : String =
    fs::read_to_string (dir . path () . join ("a.org")) . unwrap ();
  assert_eq! (a . matches ("Shared\nshared body") . count (), 1,
              "shared subtree duplicated:\n{}", a);
  assert_eq! (a . matches ("**** Leaf") . count (), 1,
              "leaf duplicated:\n{}", a);
  // the second occurrence is a link to the first.
  assert! (a . contains ("[[*Shared][Shared]]"),
           "second container should link to shared:\n{}", a);
  // Not a repeated title (it is the same node, once), so no CUSTOM_ID.
  assert! (! a . contains (":CUSTOM_ID:"), "a.org:\n{}", a);
}

#[test]
fn links_to_a_repeated_title_use_custom_id () {
  // Org's '*language' finds the first such headline, so only links to
  // a later one need its CUSTOM_ID, and only it gets the drawer.
  let nodes : Vec<Graphnode> = vec! [
    node ("a","Root A",
          Some ("[[id:l1][first]] [[id:l2][second]]"),
          &["ma","p","q"]),
    node ("ma", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = a"), &[]),
    node ("p","Pee", None, &["l1"]),
    node ("q","Queue", None, &["l2","l3"]),
    node ("l1","language", None, &[]),
    node ("l2","language", None, &[]),
    node ("l3","language", None, &[]), // repeated, but nothing links to it
  ];
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  let report : ExportReport =
    export_to_org (&restriction_all (), &nodes, dir . path ()) . unwrap ();
  let a : String =
    fs::read_to_string (dir . path () . join ("a.org")) . unwrap ();
  assert! (a . contains ("[[*language][first]]"), "a.org:\n{}", a);
  assert! (a . contains ("[[#l2][second]]"), "a.org:\n{}", a);
  assert! (a . contains (
    "*** language\n:PROPERTIES:\n:CUSTOM_ID: l2\n:END:\n*** language\n"),
    "a.org:\n{}", a);
  assert_eq! (a . matches (":CUSTOM_ID:") . count (), 1, "a.org:\n{}", a);
  assert! (report . warnings . is_empty (), "{:?}", report . warnings);
}

#[test]
fn title_link_to_instruction_without_target_is_content () {
  // A node whose title links to the instruction node but has no
  // target_filepath is ordinary content, not a marker: it must not
  // be excluded from the export.
  let nodes : Vec<Graphnode> = vec! [
    node ("a","Root A", None, &["ma","doc"]),
    node ("ma", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = a"), &[]),
    node ("doc", &format! ("see [[id:{}][the instruction node]]", MAGIC),
          Some ("explanatory body"), &[]),
  ];
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  export_to_org (&restriction_all (), &nodes, dir . path ()) . unwrap ();
  let a : String =
    fs::read_to_string (dir . path () . join ("a.org")) . unwrap ();
  assert! (a . contains ("** see the instruction node"),
           "doc node wrongly excluded:\n{}", a);
  assert! (a . contains ("explanatory body"), "a.org:\n{}", a);
}

#[test]
fn marker_child_is_excluded_from_content () {
  let nodes : Vec<Graphnode> = sample_nodes ();
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  export_to_org (&restriction_all (), &nodes, dir . path ()) . unwrap ();
  let a : String =
    fs::read_to_string (dir . path () . join ("a.org")) . unwrap ();
  // "how" is the marker child's label; it must not appear as content.
  assert! (! a . contains ("how"), "marker leaked into a.org:\n{}", a);
}

//
// relRepo gating (visible composition)
//

#[test]
fn private_skgrepo_relationship_is_omitted_from_restricted_export () {
  // Root and both children live in "main", but the relationship to "priv"
  // is recorded in skgrepo "private". A main-only export renders the
  // visible composition: "pub" appears, "priv" does not -- even though
  // priv's home is unrestricted.
  let mut root : Graphnode =
    node ("r", "Root", None, &["ma"]);
  root . contains . push ( RelPartner::at_relRepo (
    SkgrepoName::from ("main"), ID::from ("pub") ));
  root . contains . push ( RelPartner::at_relRepo (
    SkgrepoName::from ("private"), ID::from ("priv") ));
  let nodes : Vec<Graphnode> = vec! [
    root,
    node ("ma", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = r"), &[]),
    node ("pub",  "Public child",  None, &[]),
    node ("priv", "Private child", None, &[]),
  ];
  let main_only : SkgrepoRestriction =
    SkgrepoRestriction::of_privacy_order_for_test (&["main", "private"], "main");
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  export_to_org (&main_only, &nodes, dir . path ()) . unwrap ();
  let content : String =
    fs::read_to_string ( dir . path () . join ("r.org") ) . unwrap ();
  assert! ( content . contains ("Public child"), "{}", content );
  assert! ( ! content . contains ("Private child"),
            "an relationship from a private repo leaked into a main-only export:\n{}",
            content );
  { // Under "main", both children render.
    let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
    export_to_org (&restriction_all (), &nodes, dir . path ()) . unwrap ();
    let content : String =
      fs::read_to_string ( dir . path () . join ("r.org") ) . unwrap ();
    assert! ( content . contains ("Private child"), "{}", content ); }}

#[test]
fn example_links_in_literal_text_are_not_rewritten () {
  let body : &str = "\
a =[[id:gone][LABEL]]= link is inserted
: [[id:gone][fixed width]]
#+begin_example
[[id:gone][in a block]]
#+end_example
real [[id:gone][broken]]";
  let nodes : Vec<Graphnode> = vec! [
    node ("a","Root A", Some (body), &["ma"]),
    node ("ma", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = a"), &[]),
  ];
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  let report : ExportReport =
    export_to_org (&restriction_all (), &nodes, dir . path ()) . unwrap ();
  let a : String =
    fs::read_to_string (dir . path () . join ("a.org")) . unwrap ();
  assert! (a . contains (&body [.. body . len () - "real [[id:gone][broken]]" . len ()]),
           "literal text changed:\n{}", a);
  assert! (a . ends_with ("real broken\n"), "a.org:\n{}", a);
  assert_eq! (report . broken_links, 1);
}

#[test]
fn headline_like_body_lines_are_defused () {
  let body : &str = "\
* bullet
#+begin_src org
* inside a block
#+end_src
```
* inside a fence
```
#+title: kept";
  let nodes : Vec<Graphnode> = vec! [
    node ("a","Root A", Some (body), &["ma"]),
    node ("ma", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = a"), &[]),
  ];
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  let report : ExportReport =
    export_to_org (&restriction_all (), &nodes, dir . path ()) . unwrap ();
  let a : String =
    fs::read_to_string (dir . path () . join ("a.org")) . unwrap ();
  assert_eq! (&a [export_header_length (&a) ..], "\
* Root A
  * bullet
#+begin_src org
,* inside a block
#+end_src
```
  * inside a fence
```
#+title: kept
");
  assert! (report . warnings . is_empty (), "{:?}", report . warnings);
}

#[test]
fn a_root_without_headline_opens_its_file_with_its_body () {
  // 'root_headline = false': the root's body is the file's opening
  // text, its children are top-level headlines, and a same-file link
  // to the root, having no headline to search for, names the file.
  let nodes : Vec<Graphnode> = vec! [
    node ("a", "a", Some ("#+title: Ay\nPreamble [[id:b][to bee]]."),
          &["ma", "b", "c"]),
    node ("ma", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = a\nroot_headline = false"), &[]),
    node ("b", "Bee", Some ("back to [[id:a][the top]]"), &["d"]),
    node ("c", "Cee", None, &[]),
    node ("d", "Dee", None, &[]),
  ];
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  let report : ExportReport =
    export_to_org (&restriction_all (), &nodes, dir . path ()) . unwrap ();
  let a : String =
    fs::read_to_string (dir . path () . join ("a.org")) . unwrap ();
  assert_eq! (&a [export_header_length (&a) ..], "\
#+title: Ay
Preamble [[*Bee][to bee]].
* Bee
back to [[./a.org][the top]]
** Dee
* Cee
");
  assert! (report . warnings . is_empty (), "{:?}", report . warnings);
}

#[test]
fn an_unreadable_root_headline_value_is_a_warning () {
  let nodes : Vec<Graphnode> = vec! [
    node ("a", "Root A", None, &["ma"]),
    node ("ma", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = a\nroot_headline = maybe"), &[]),
  ];
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  let report : ExportReport =
    export_to_org (&restriction_all (), &nodes, dir . path ()) . unwrap ();
  let a : String =
    fs::read_to_string (dir . path () . join ("a.org")) . unwrap ();
  assert_eq! (&a [export_header_length (&a) ..], "* Root A\n");
  assert_eq! (report . warnings . len (), 1, "{:?}", report . warnings);
  assert! (report . warnings [0] . contains ("maybe"));
}

#[test]
fn a_link_whose_label_wraps_is_rewritten () {
  // Org reads a link whose label wraps across lines of a paragraph; a
  // blank line ends the paragraph, and so cannot be in a label.
  let nodes : Vec<Graphnode> = vec! [
    node ("a", "Root A",
          Some ("see [[id:b][the\n  bee]] here\n[[id:b][not\n\na link]]"),
          &["ma", "b"]),
    node ("ma", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = a"), &[]),
    node ("b", "Bee", None, &[]),
  ];
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  export_to_org (&restriction_all (), &nodes, dir . path ()) . unwrap ();
  let a : String =
    fs::read_to_string (dir . path () . join ("a.org")) . unwrap ();
  assert! (a . contains ("see [[*Bee][the\n  bee]] here\n[[id:b][not\n\na link]]"),
           "a.org:\n{}", a);
}

#[test]
fn a_label_that_is_its_own_destination_exports_unlabeled () {
  // The importer labels an unlabeled link with its destination. If
  // that label, read as a link, goes where the export link goes, the
  // link exports unlabeled, as it was. A label that Org would read as
  // a text search ('b.org') keeps the link labeled.
  let nodes : Vec<Graphnode> = vec! [
    node ("a", "Root A",
          Some ("[[id:b][file:b.org]] [[id:b][./b.org]] [[id:b][b.org]] [[id:c][file:b.org::*Cee]] [[id:a2][*Ay two]] [[id:c][file:other.org]]"),
          &["ma", "a2"]),
    node ("ma", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = a"), &[]),
    node ("a2", "Ay two", None, &[]),
    node ("b", "Bee", None, &["mb", "c"]),
    node ("mb", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = b"), &[]),
    node ("c", "Cee", None, &[]),
  ];
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  export_to_org (&restriction_all (), &nodes, dir . path ()) . unwrap ();
  let a : String =
    fs::read_to_string (dir . path () . join ("a.org")) . unwrap ();
  assert! (a . contains (
    "[[file:b.org]] [[./b.org]] [[./b.org][b.org]] [[file:b.org::*Cee]] [[*Ay two]] [[./b.org::*Cee][file:other.org]]"),
    "a.org:\n{}", a);
}

#[test]
fn a_headline_with_its_own_custom_id_is_linked_by_it () {
  // A CUSTOM_ID in the drawer that begins a body (as an imported
  // document has) addresses that headline, even where the exporter
  // would otherwise use '#PID', and no second drawer is added.
  let nodes : Vec<Graphnode> = vec! [
    node ("a", "Root A",
          Some ("[[id:t][plain]] [[id:l][linked]] [[id:r][repeat]]"),
          &["ma", "t", "l", "first", "r"]),
    node ("ma", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = a"), &[]),
    node ("t", "Target",
          Some (":PROPERTIES:\n:CUSTOM_ID: tee\n:END:\nText"), &[]),
    node ("l", "Has [[id:t][a link]]",
          Some (":properties:\n:ID: x\n:custom_id: ell\n:end:"), &[]),
    node ("first", "Same", None, &[]),
    node ("r", "Same", Some (":PROPERTIES:\n:CUSTOM_ID: r\n:END:"), &[]),
    node ("z", "Zed", Some ("[[id:t][far]]"), &["mz"]),
    node ("mz", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = z"), &[]),
  ];
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  export_to_org (&restriction_all (), &nodes, dir . path ()) . unwrap ();
  let a : String =
    fs::read_to_string (dir . path () . join ("a.org")) . unwrap ();
  assert! (a . contains ("[[#tee][plain]] [[#ell][linked]] [[#r][repeat]]"),
           "a.org:\n{}", a);
  assert_eq! (a . matches (":PROPERTIES:") . count (), 2, "a.org:\n{}", a);
  assert_eq! (a . matches (":CUSTOM_ID:") . count (), 2, "a.org:\n{}", a);
  let z : String =
    fs::read_to_string (dir . path () . join ("z.org")) . unwrap ();
  assert! (z . contains ("[[./a.org::#tee][far]]"), "z.org:\n{}", z);
}

#[test]
fn leading_spaces_in_a_title_are_kept () {
  let nodes : Vec<Graphnode> = vec! [
    node ("a", "Root A", None, &["ma", "b"]),
    node ("ma", &format! ("[[id:{}][how]]", MAGIC),
          Some ("target_filepath = a"), &[]),
    node ("b", "   spaced", None, &[]),
  ];
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  export_to_org (&restriction_all (), &nodes, dir . path ()) . unwrap ();
  let a : String =
    fs::read_to_string (dir . path () . join ("a.org")) . unwrap ();
  assert! (a . ends_with ("* Root A\n**    spaced\n"), "a.org:\n{}", a);
}

//
// extend_titles_to and roots_in
//

/// 'r' (in main) holds 'pub' (main) and 'priv' (private, with a body
/// and a child 'deep'), and a marker whose body is 'marker_body'.
fn tree_with_a_private_child (
  marker_body : &str,
) -> Vec<Graphnode> {
  let mut private : Graphnode =
    node ("priv", "Private child", Some ("private body"), &["deep"]);
  private . home_skgrepo = SkgrepoName::from ("private");
  let mut deep : Graphnode = node ("deep", "Deep child", None, &[]);
  deep . home_skgrepo = SkgrepoName::from ("private");
  vec! [
    node ("r", "Root", None, &["ma", "pub", "priv"]),
    node ("ma", &format! ("[[id:{}][how]]", MAGIC),
          Some (marker_body), &[]),
    node ("pub", "Public child", None, &[]),
    private, deep ] }

fn exported_r (
  restriction : &SkgrepoRestriction,
  nodes       : &[Graphnode],
) -> (String, ExportReport) {
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  let report : ExportReport =
    export_to_org (restriction, nodes, dir . path ()) . unwrap ();
  ( fs::read_to_string ( dir . path () . join ("r.org") ) . unwrap (),
    report ) }

#[test]
fn parse_extend_titles_to_cases () {
  assert_eq! ( parse_extend_titles_to (Some ("extend_titles_to = pers-i")),
               Some (SkgrepoName::from ("pers-i")) );
  assert_eq! ( parse_extend_titles_to (
                 Some ("target_filepath = x\n  extend_titles_to=\"a b\"")),
               Some (SkgrepoName::from ("a b")) );
  assert_eq! ( parse_extend_titles_to (Some ("target_filepath = x")), None );
  assert_eq! ( parse_extend_titles_to (Some ("extend_titles_to =")), None );
  assert_eq! ( parse_extend_titles_to (None), None ); }

#[test]
fn owned_kept_out_through_names_the_rungs_through_it () {
  let r : SkgrepoRestriction = SkgrepoRestriction::of_privacy_order_for_test (
    &["a", "b", "c", "d"], "b");
  let names = |v : Vec<SkgrepoName>| -> Vec<String> {
    v . into_iter () . map ( |n| n . 0 ) . collect () };
  assert_eq! ( r . owned_kept_out_through (&SkgrepoName::from ("c"))
               . map (names), Some (vec! ["c" . to_string ()]) );
  assert_eq! ( r . owned_kept_out_through (&SkgrepoName::from ("d"))
               . map (names),
               Some (vec! ["c" . to_string (), "d" . to_string ()]) );
  assert_eq! ( r . owned_kept_out_through (&SkgrepoName::from ("a")), None );
  assert_eq! ( r . owned_kept_out_through (&SkgrepoName::from ("zz")), None ); }

#[test]
fn a_kept_out_note_shows_by_title_alone_where_its_marker_extends_titles () {
  let main_only : SkgrepoRestriction =
    SkgrepoRestriction::of_privacy_order_for_test (&["main", "private"], "main");
  { // Without the line, the private child is omitted, as ever.
    let (content, _) = exported_r (
      &main_only, &tree_with_a_private_child ("target_filepath = r") );
    assert! ( ! content . contains ("Private child"), "{}", content ); }
  let (content, report) = exported_r (
    &main_only, &tree_with_a_private_child (
      "target_filepath = r\nextend_titles_to = private") );
  assert! ( content . ends_with (
              "* Root\n** Public child\n** Private child\n" ),
            "{}", content );
  assert! ( ! content . contains ("private body"), "{}", content );
  assert! ( ! content . contains ("Deep child"), "{}", content );
  assert! ( report . warnings . is_empty (), "{:?}", report . warnings );
  { // Under no restriction the line asks for nothing: all of it is shown.
    let (content, report) = exported_r (
      &SkgrepoRestriction::of_privacy_order_for_test (
        &["main", "private"], "private"),
      &tree_with_a_private_child (
        "target_filepath = r\nextend_titles_to = private") );
    assert! ( content . contains ("private body"), "{}", content );
    assert! ( content . contains ("*** Deep child"), "{}", content );
    assert! ( report . warnings . is_empty (), "{:?}", report . warnings ); }}

#[test]
fn extend_titles_to_naming_no_kept_out_skgrepo_is_a_warning () {
  let main_only : SkgrepoRestriction =
    SkgrepoRestriction::of_privacy_order_for_test (&["main", "private"], "main");
  let (content, report) = exported_r (
    &main_only, &tree_with_a_private_child (
      "target_filepath = r\nextend_titles_to = nowhere") );
  assert! ( ! content . contains ("Private child"), "{}", content );
  assert! ( report . warnings . iter ()
            . any ( |w| w . contains ("extend_titles_to names nowhere") ),
            "{:?}", report . warnings ); }

#[test]
fn roots_in_exports_only_the_roots_homed_there () {
  let mut other_root : Graphnode = node ("o", "Other root", None, &["mo"]);
  other_root . home_skgrepo = SkgrepoName::from ("private");
  let mut nodes : Vec<Graphnode> =
    tree_with_a_private_child ("target_filepath = r");
  nodes . push (other_root);
  nodes . push ( node ("mo", &format! ("[[id:{}][how]]", MAGIC),
                       Some ("target_filepath = o"), &[]) );
  let dir : tempfile::TempDir = tempfile::tempdir () . unwrap ();
  let report : ExportReport = export_to_org_with_roots_in (
    &SkgrepoRestriction::of_privacy_order_for_test (
      &["main", "private"], "private"),
    Some (&SkgrepoName::from ("main")), &nodes, dir . path () ) . unwrap ();
  assert_eq! ( report . files_written, vec! ["r.org" . to_string ()] );
  let content : String =
    fs::read_to_string ( dir . path () . join ("r.org") ) . unwrap ();
  assert! ( content . contains ("Deep child"), "{}", content ); }
