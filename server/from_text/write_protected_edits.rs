//! Detect edits that a save would otherwise ignore because the occurrence
//! carrying them is write-protected (or, for a flags folder, server-owned).
//! A write-protected occurrence emits nothing at save extraction, so each is
//! judged by the graph: it must say what the graph says, or, for its
//! title and home skgrepo, where the graph changed them after the
//! buffer was rendered, what the baseline's occurrences of its
//! graphnode say.
//!
//! And refuse an occurrence the baseline drew write-protected that the
//! buffer holds editable ('error_for_occurrences_made_editable_by_their_lines').
//! The server draws an occurrence write-protected wherever it draws none
//! of its content, and the save reads an editable occurrence's body and
//! children as the note's whole body and content; so such an occurrence,
//! its 'writeProtected' mark removed by hand, would erase an owned note's
//! body and content, or fork a foreign note empty. The way to edit it is
//! to ask for an editable view (C-c s e), which keeps the mark until the
//! server redraws the occurrence with its content.

use crate::types::errors::{BufferValidationError, HeadlineName};
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::{Flag, Graphnode};
use crate::from_text::save_staleness::OccurrenceInTheBaseline;
use crate::types::tree::forest::ViewForest;
use crate::types::viewnode::{RelationshipEditRequest, PropertyMember, Occurrence, Viewnode, ViewnodeId, ViewnodeKind, Vognode};
use crate::types::viewnode::folder::Folder;
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::node_lookup::graphnode_from_graph;
use crate::followed_text::title_of_note_under_else_gnid;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::nodes::complete::flag_is_true;

use ego_tree::NodeRef;
use std::collections::BTreeMap;

/// Every write-protected occurrence of the saved view must agree with
/// the graph: its title equals what the node reads as under the skgrepo
/// 'restriction' ('text_of_note_under': its stored title, unless it
/// follows its title), its home skgrepo the node's (or, for either,
/// those of
/// an occurrence of it in the baseline, editable or write-protected:
/// an occurrence still showing what the server drew is no edit), and its
/// alias folder, when present, shows the node's aliases whose records
/// the skgrepo 'restriction' shows (each, unrestricted) in order and
/// takes no relRepo request. Under a write-protected parent no child
/// claims membership, so what else stands there (an alias the node
/// lacks, a child, a folder's members) is the user's note or the diff
/// view's, which the refresh shows unwarranted, and is not checked.
/// (Its ID folder is checked for every recorder, by
/// 'find_buffer_errors_for_saving'.) Every present flags folder, under
/// any recorder, is server-owned and must show the node's flags.
pub fn errors_for_writeProtected_occurrences (
  viewforest      : &ViewForest,
  graph           : &InRustGraph,
  restriction     : &SkgrepoRestriction,
  baseline_occurrences : &BTreeMap<ID, Vec<OccurrenceInTheBaseline>>, // by pid ('WhatTheBaselineShows::occurrences' in 'server/from_text/save_staleness.rs')
) -> Vec<BufferValidationError> {
  let mut errors : Vec<BufferValidationError> =
    flags_surface_errors_against_graph (viewforest, graph, restriction);
  for node in viewforest . nodes () {
    let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =
      &node . value () . kind else { continue; };
    if ! occurrence . is_writeProtected () { continue; }
    if let Some (graphnode) = graphnode_from_graph (graph, &occurrence . gnid) {
      let title_as_it_reads : String =
        title_of_note_under_else_gnid (graph, &graphnode . pid, Some (restriction));
      let differences : Vec<String> =
        writeProtected_differences_from_graph (
          node, occurrence, &graphnode, &title_as_it_reads,
          baseline_occurrences . get ( &graph . pid_else_raw_id (&occurrence . gnid) )
            . map (Vec::as_slice) . unwrap_or_default (),
          restriction );
      if ! differences . is_empty () {
        errors . push (BufferValidationError::EditedWriteProtectedOccurrence {
          gnid    : occurrence . gnid . clone (),
          title    : title_as_it_reads,
          changes  : differences,
          headline : node . value () . headline_name (), }); }}}
  errors }

/// One error naming every editable occurrence of the saved view that
/// the baseline drew write-protected, if any. The baseline's occurrence
/// is the one whose viewnode ID the buffer's keeps, if the baseline gave
/// that ID to an occurrence of the same node; one the baseline gave no
/// such occurrence (a line typed, or pasted from another view) is new
/// here, and is not refused. Where the baseline drew the node with no
/// viewnode IDs (a test's baseline), occurrences pair by node: the
/// occurrence is refused if the baseline drew the node and drew it only
/// write-protected. An empty baseline draws nothing, so refuses
/// nothing. A request for an editable view (C-c s e) keeps the mark
/// until the redraw, so it is never refused here.
pub fn error_for_occurrences_made_editable_by_their_lines (
  viewforest           : &ViewForest,
  graph                : &InRustGraph,
  restriction          : &SkgrepoRestriction,
  baseline_occurrences : &BTreeMap<ID, Vec<OccurrenceInTheBaseline>>, // by pid ('WhatTheBaselineShows::occurrences' in 'server/from_text/save_staleness.rs')
) -> Option<BufferValidationError> {
  let mut occurrences : Vec<(HeadlineName, String)> = Vec::new ();
  for node in viewforest . nodes () {
    let ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =
      &node . value () . kind else { continue; };
    if occurrence . is_writeProtected () { continue; }
    let pid : ID = graph . pid_else_raw_id (&occurrence . gnid);
    let Some (drawn) : Option<&Vec<OccurrenceInTheBaseline>> =
      baseline_occurrences . get (&pid) else { continue; };
    if was_drawn_write_protected ( node . value () . viewnode_id . as_ref (), drawn ) {
      occurrences . push ((
        node . value () . headline_name (),
        if graph . pid_of (&pid) . is_some () {
          title_of_note_under_else_gnid (graph, &pid, Some (restriction))
        } else { occurrence . title . clone () } )); }}
  ( ! occurrences . is_empty () )
    . then ( || BufferValidationError::MadeEditableByTheirLines (occurrences) ) }

/// Whether the baseline drew write-protected the occurrence whose
/// viewnode ID is 'viewnode_id', among 'drawn', the baseline's
/// occurrences of its node ('error_for_occurrences_made_editable_by_their_lines').
fn was_drawn_write_protected (
  viewnode_id : Option<&ViewnodeId>,
  drawn       : &[OccurrenceInTheBaseline],
) -> bool {
  let paired : Option<&OccurrenceInTheBaseline> =
    viewnode_id . and_then ( |viewnode_id|
      drawn . iter () . find ( |shown| shown . viewnode_id . as_ref () == Some (viewnode_id) ));
  match paired {
    Some (shown) => ! shown . editable,
    None => drawn . iter () . all ( |shown| shown . viewnode_id . is_none ()
                                            && ! shown . editable ), }}

/// What the occurrence says that the graph does not. Its title is
/// compared with 'title_as_it_reads', what the node reads as. A title
/// or home skgrepo equal to an occurrence's of the same graphnode in
/// the baseline is not counted.
fn writeProtected_differences_from_graph (
  node                 : NodeRef<Viewnode>,
  occurrence           : &Occurrence,
  graphnode            : &Graphnode,
  title_as_it_reads    : &str,
  baseline_occurrences : &[OccurrenceInTheBaseline],
  restriction          : &SkgrepoRestriction,
) -> Vec<String> {
  let mut differences : Vec<String> = Vec::new ();
  if occurrence . title != title_as_it_reads
    && ! baseline_occurrences . iter () . any (
      |drawn| drawn . title == occurrence . title ) {
    differences . push (format! (
      "title {:?} differs from the graph's {:?}",
      occurrence . title, title_as_it_reads )); }
  if occurrence . home_skgrepo != graphnode . home_skgrepo
    && ! baseline_occurrences . iter () . any (
      |drawn| drawn . home_skgrepo == occurrence . home_skgrepo ) {
    differences . push (format! (
      "home skgrepo {} differs from the graph's {}",
      occurrence . home_skgrepo, graphnode . home_skgrepo )); }
  if let Some (aliases_in_view) = aliases_of_occurrence (node) {
    let aliases_in_graph : Vec<String> =
      graphnode . visible_aliases (restriction)
      . map ( |alias| alias . member . clone () )
      . collect ();
    let differs : bool =
      aliases_in_view . iter () . any ( |(_, request)| request . is_some () )
      || aliases_in_view . into_iter ()
         . map ( |(alias, _)| alias )
         . filter ( |alias| aliases_in_graph . contains (alias) )
         . collect::<Vec<String>> () != aliases_in_graph;
    if differs {
      differences . push ("aliases differ from the graph's" . to_string ()); }}
  differences }

/// The aliases in the occurrence's alias folder, in order, each with
/// its relRepo request; None if it has no alias folder. Under a
/// write-protected occurrence no alias claims membership, so an alias
/// the worktree lost stands here as any other.
fn aliases_of_occurrence (
  node : NodeRef<Viewnode>,
) -> Option<Vec<(String, Option<SkgrepoName>)>> {
  node . children () . find ( |child| matches! (
    &child . value () . kind, ViewnodeKind::Folder (Folder::Alias)))
    . map ( |alias_folder| alias_folder . children () . filter_map ( |alias| {
      let ViewnodeKind::PropertyMember (PropertyMember::Alias {
        text, relationshipEditRequest, .. }) =
        &alias . value () . kind else { return None; };
      Some ((text . clone (),
             RelationshipEditRequest::relRepo_of (relationshipEditRequest) . cloned ()))
    }) . collect () ) }

#[derive(Clone, Debug, PartialEq, Eq)]
struct FlagsFolderSurface {
  title          : String,
  body           : Option<String>,
  viewnodes      : Vec<(Flag, String, Option<String>)>,
  other_children : Vec<String>,
}

#[derive(Clone, Debug)]
struct LocatedFlagsSurface {
  recorder_gnid    : ID,
  recorder_headline : HeadlineName,
  folders           : Vec<FlagsFolderSurface>,
}

fn flags_surfaces_in (forest : &ViewForest) -> Vec<LocatedFlagsSurface> {
  let mut result : Vec<LocatedFlagsSurface> = Vec::new ();
  for root in forest . roots () {
    collect_flags_surfaces (root, &mut result); }
  result
}

fn collect_flags_surfaces (
  node   : NodeRef<Viewnode>,
  result : &mut Vec<LocatedFlagsSurface>,
) {
  if let ViewnodeKind::Vognode (Vognode::Occurrence (recorder)) = &node . value () . kind {
    let folders : Vec<FlagsFolderSurface> = node . children ()
      . filter_map (|child| {
        let ViewnodeKind::Folder (Folder::Flags {
          title, body }) = &child . value () . kind
        else { return None; };
        let mut viewnodes : Vec<(Flag, String, Option<String>)> = Vec::new ();
        let mut other_children : Vec<String> = Vec::new ();
        for leaf in child . children () {
          match &leaf . value () . kind {
            ViewnodeKind::PropertyMember (PropertyMember::Flag {
              flag, title, body, .. }) =>
              viewnodes . push ((*flag, title . clone (), body . clone ())),
            // A tombstone (a stale flag holding something) and a
            // vognode standing in the folder, which claims nothing
            // there, are no part of its surface.
            ViewnodeKind::Tombstone | ViewnodeKind::Vognode (_) => (),
            other => other_children . push (format! ("{:?}", other)), } }
        viewnodes . sort_by_key ( |(flag, _, _)| // The flags are a set.
          Flag::ALL . iter () . position ( |each| each == flag ) );
        Some (FlagsFolderSurface {
          title : title . clone (), body : body . clone (),
          viewnodes, other_children }) })
      . collect ();
    result . push (LocatedFlagsSurface {
      recorder_gnid    : recorder . gnid . clone (),
      recorder_headline : node . value () . headline_name (),
      folders, }); }
  for child in node . children () {
    collect_flags_surfaces (child, result); }
}

/// Validate every present flags folder against graph state. Absence is
/// fine (it expresses no opinion); presence must be canonical, up to the
/// order of the flags. A refusal names the recorder by the title it
/// reads as under 'restriction'.
fn flags_surface_errors_against_graph (
  current     : &ViewForest,
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
) -> Vec<BufferValidationError> {
  let mut errors : Vec<BufferValidationError> = Vec::new ();
  for surface in flags_surfaces_in (current) {
    if surface . folders . is_empty () { continue; }
    let Some (node) = graphnode_from_graph (graph, &surface . recorder_gnid)
    else { continue; };
    let expected_viewnodes : Vec<(Flag, String, Option<String>)> =
      Flag::ALL
      . into_iter ()
      . filter (|flag| flag_is_true (&node . flags, *flag))
      . map (|flag| (flag, String::new (), None))
      . collect ();
    let expected = vec![FlagsFolderSurface {
      title    : String::new (),
      body     : None,
      viewnodes : expected_viewnodes,
      other_children : Vec::new (), }];
    if surface . folders != expected {
      errors . push (BufferValidationError::FlagsSurfaceEdited {
        recorder_gnid : node . pid . clone (),
        recorder_title : title_of_note_under_else_gnid (
                           graph, &node . pid, Some (restriction) ),
        changes        : flags_surface_changes (
          &expected, &surface . folders),
        headline       : surface . recorder_headline . clone (), }); }
  }
  errors
}

fn flags_surface_changes (
  before : &[FlagsFolderSurface],
  after  : &[FlagsFolderSurface],
) -> Vec<String> {
  if before . is_empty () && ! after . is_empty () {
    return vec!["added flagsFolder" . to_string ()]; }
  if ! before . is_empty () && after . is_empty () {
    return vec!["removed flagsFolder" . to_string ()]; }
  if before . len () != after . len () {
    return vec![format! ("changed flagsFolder count from {} to {}",
                         before . len (), after . len ())]; }
  let mut changes : Vec<String> = Vec::new ();
  for (old_folder, new_folder) in before . iter () . zip (after) {
    if old_folder . title != new_folder . title {
      changes . push (format! (
        "changed flagsFolder headline from {:?} to {:?}",
        old_folder . title, new_folder . title)); }
    describe_body_change (
      &mut changes, "flagsFolder", &old_folder . body, &new_folder . body);
    if old_folder . other_children != new_folder . other_children {
      changes . push ("changed non-flag children in flagsFolder"
                      . to_string ()); }
    for flag in Flag::ALL {
      let old = old_folder . viewnodes . iter ()
        . position (|(p, _, _)| *p == flag);
      let new = new_folder . viewnodes . iter ()
        . position (|(p, _, _)| *p == flag);
      match (old, new) {
        (Some (_), None) => changes . push (format! (
          "removed {}", flag . wire_name ())),
        (None, Some (_)) => changes . push (format! (
          "added {}", flag . wire_name ())),
        (Some (old_pos), Some (new_pos)) => {
          if old_pos != new_pos { changes . push (format! (
            "moved {} from position {} to position {} in flagsFolder", flag . wire_name (),
            old_pos + 1, new_pos + 1)); }
          let old_title = &old_folder . viewnodes [old_pos] . 1;
          let new_title = &new_folder . viewnodes [new_pos] . 1;
          if old_title != new_title { changes . push (format! (
            "changed {} headline from {:?} to {:?}",
            flag . wire_name (), old_title, new_title)); } },
        (None, None) => (), } }
    for (flag, _, old_body) in &old_folder . viewnodes {
      if let Some ((_, _, new_body)) = new_folder . viewnodes . iter ()
        . find (|(candidate, _, _)| candidate == flag)
      { describe_body_change (
          &mut changes, flag . wire_name (), old_body, new_body); } }
    for (index, ((old_flag, _, _), (new_flag, _, _))) in
      old_folder . viewnodes . iter () . zip (&new_folder . viewnodes) . enumerate ()
    { if old_flag != new_flag { changes . push (format! (
        "changed flag metadata in viewnode {} from {} to {}", index + 1,
        old_flag . wire_name (), new_flag . wire_name ())); } }
  }
  if changes . is_empty () {
    changes . push ("changed flags viewnodes" . to_string ()); }
  changes
}

fn describe_body_change (
  changes : &mut Vec<String>,
  label   : &str,
  before  : &Option<String>,
  after   : &Option<String>,
) {
  if before == after { return; }
  let description = match (before, after) {
    (None, Some (_)) => format! ("added body text to {}", label),
    (Some (_), None) => format! ("removed body text from {}", label),
    (Some (_), Some (_)) => format! ("changed body text on {}", label),
    (None, None) => return, };
  changes . push (description);
}

#[cfg(test)]
mod tests {
  use super::*;
  use crate::dbs::in_rust_graph::InRustGraph;
  use crate::from_text::buffer_to_viewnodes::uninterpreted
    ::org_to_viewforest;
  use crate::from_text::buffer_to_viewnodes::add_missing_info::IdResolution;
  use crate::types::config::SkgConfig;
  use crate::types::misc::{MSV, rel_partners_at_relRepo};
  use std::collections::HashMap;
  use crate::consts::UNREACHABLE_FOLLOWED_TITLE;
  use crate::types::nodes::complete::{FollowedFields, empty_graphnode};
  use indoc::indoc;

  fn forest (text : &str) -> ViewForest {
    let (forest, errors, _warnings, _supplied) =
      org_to_viewforest (text, IdResolution::AsWritten) . unwrap ();
    assert! (errors . is_empty (), "unexpected parse errors: {:?}", errors);
    forest
  }

  /// root contains recorder, which contains c1 then c2, has the alias
  /// "another name" and the flag noSearchMatching, and forks
  /// sub and to private_sub, whose home is the skgrepo private.
  fn graph () -> InRustGraph {
    let main : SkgrepoName = SkgrepoName::from ("main");
    let node = |pid : &str| -> Graphnode { Graphnode {
      pid          : ID::from (pid),
      title        : pid . to_string (),
      home_skgrepo : main . clone (),
      .. empty_graphnode () }};
    InRustGraph::from_graphnodes (&[
      Graphnode {
        contains : rel_partners_at_relRepo (&main, vec! [ID::from ("recorder")]),
        .. node ("root") },
      Graphnode {
        contains : rel_partners_at_relRepo (
          &main, vec! [ID::from ("c1"), ID::from ("c2")]),
        aliases  : MSV::Specified (rel_partners_at_relRepo (
          &main, vec! ["another name" . to_string ()])),
        flags    : vec! [Flag::NoSearchMatching],
        forks : MSV::Specified (rel_partners_at_relRepo (
          &main, vec! [ID::from ("sub"), ID::from ("private_sub")])),
        .. node ("recorder") },
      node ("c1"),
      node ("c2"),
      node ("typed"),
      node ("sub"),
      Graphnode {
        home_skgrepo : SkgrepoName::from ("private"),
        .. node ("private_sub") } ]) }

  fn errors_in (text : &str) -> Vec<BufferValidationError> {
    errors_for_writeProtected_occurrences ( &forest (text), &graph (), &SkgrepoRestriction::unrestricted (&SkgConfig::dummyFromSkgrepos (HashMap::new ())), &BTreeMap::new () ) }

  #[test]
  fn an_occurrence_that_agrees_with_the_graph_passes () {
    assert_eq! (errors_in (indoc! {"
      * (skg node (gnid root) (skgRepos (nodeRepo main))) root
      ** (skg node (gnid recorder) (skgRepos (nodeRepo main)) writeProtected) recorder
      *** (skg aliasFolder)
      **** (skg alias) another name
      *** (skg flagsFolder)
      **** (skg (flag noSearchMatching))
    "}), vec! []);
  }

  /// Under a write-protected occurrence no child claims membership:
  /// a typed child, even one the editable-view request will extend,
  /// is the user's note, which the refresh shows unwarranted.
  #[test]
  fn a_child_typed_under_a_writeProtected_occurrence_passes () {
    for text in [ indoc! {"
      * (skg node (gnid root) (skgRepos (nodeRepo main))) root
      ** (skg node (gnid recorder) (skgRepos (nodeRepo main)) writeProtected) recorder
      *** (skg node (gnid typed) (skgRepos (nodeRepo main))) typed
    "}, indoc! {"
      * (skg node (gnid recorder) (skgRepos (nodeRepo main)) writeProtected (viewRequests editableView)) recorder
      ** (skg node (gnid typed) (skgRepos (nodeRepo main))) typed
    "} ] {
      assert_eq! (errors_in (text), vec! [], "{}", text); }
  }

  #[test]
  fn reordered_non_member_children_pass () {
    // The graph has c1 before c2; children claiming nothing are the user's own.
    assert_eq! (errors_in (indoc! {"
      * (skg node (gnid recorder) (skgRepos (nodeRepo main)) writeProtected) recorder
      ** (skg node (gnid c2) (skgRepos (nodeRepo main)) noClaim) c2
      ** (skg node (gnid c1) (skgRepos (nodeRepo main)) noClaim) c1
    "}), vec! []);
  }

  #[test]
  fn a_changed_title_is_refused () {
    let errors : Vec<BufferValidationError> = errors_in (indoc! {"
      * (skg node (gnid recorder) (skgRepos (nodeRepo main)) writeProtected) changed
    "});
    assert! (matches! (&errors[..],
      [BufferValidationError::EditedWriteProtectedOccurrence {
        gnid, title, changes, .. }] if gnid == &ID::from ("recorder")
          && title == "recorder"
          && changes == &vec! ["title \"changed\" differs from the graph's \"recorder\"" . to_string ()]),
      "{:?}", errors);
    assert! (errors [0] . to_string () . contains ("differs from the graph"),
             "{}", errors [0]);
  }

  /// An occurrence showing the title the baseline drew, which the graph
  /// has since changed, is no edit; one showing a third title is.
  #[test]
  fn a_title_as_the_baseline_drew_it_passes () {
    let baseline_occurrences : BTreeMap<ID, Vec<OccurrenceInTheBaseline>> =
      BTreeMap::from ([ (
        ID::from ("recorder"),
        vec! [ OccurrenceInTheBaseline {
          title        : "recorder as drawn" . to_string (),
          home_skgrepo : SkgrepoName::from ("main"),
          editable     : true,
          body         : None,
          viewnode_id  : None, } ] ) ]);
    let errors_in_with_baseline = |text : &str| -> Vec<BufferValidationError> {
      errors_for_writeProtected_occurrences (
        &forest (text), &graph (),
        &SkgrepoRestriction::unrestricted (&SkgConfig::dummyFromSkgrepos (HashMap::new ())),
        &baseline_occurrences ) };
    assert_eq! (errors_in_with_baseline (
      "* (skg node (gnid recorder) (skgRepos (nodeRepo main)) writeProtected) recorder as drawn\n"),
      vec! []);
    assert_eq! (errors_in_with_baseline (
      "* (skg node (gnid recorder) (skgRepos (nodeRepo main)) writeProtected) a third title\n") . len (),
      1);
  }

  /// A write-protected occurrence of a note that follows its title is
  /// compared with what the note reads as: its original's title passes,
  /// and another title is refused, the refusal naming the note by what
  /// it reads as.
  #[test]
  fn a_following_notes_title_is_compared_with_what_it_reads_as () {
    let main : SkgrepoName = SkgrepoName::from ("main");
    let graph : InRustGraph = InRustGraph::from_graphnodes (&[
      Graphnode { pid          : ID::from ("n"),
                  title        : "the original" . to_string (),
                  home_skgrepo : main . clone (),
                  .. empty_graphnode () },
      Graphnode { pid             : ID::from ("f"),
                  title           : UNREACHABLE_FOLLOWED_TITLE . to_string (),
                  followed_fields : FollowedFields { title : true, body : true },
                  home_skgrepo    : main . clone (),
                  forks           : MSV::Specified ( rel_partners_at_relRepo (
                                      &main, vec! [ID::from ("n")] )),
                  .. empty_graphnode () } ]);
    let errors_in_following = |text : &str| -> Vec<BufferValidationError> {
      errors_for_writeProtected_occurrences (
        &forest (text), &graph,
        &SkgrepoRestriction::unrestricted (&SkgConfig::dummyFromSkgrepos (HashMap::new ())),
        &BTreeMap::new () ) };
    assert_eq! ( errors_in_following (
      "* (skg node (gnid f) (skgRepos (nodeRepo main)) writeProtected) the original\n"),
      vec! [] );
    let errors : Vec<BufferValidationError> = errors_in_following (
      "* (skg node (gnid f) (skgRepos (nodeRepo main)) writeProtected) another title\n");
    assert! ( matches! ( &errors[..],
      [BufferValidationError::EditedWriteProtectedOccurrence { title, changes, .. }]
        if title == "the original"
           && changes == &vec! ["title \"another title\" differs from the graph's \"the original\"" . to_string ()] ),
      "{:?}", errors );
  }

  /// The alias folder must show the node's aliases, in order, and take
  /// no relRepo request. An alias the node lacks claims nothing there
  /// (as an alias the worktree lost, which the diff view shows), and
  /// passes.
  #[test]
  fn an_alias_folder_that_differs_is_refused_and_an_absent_one_passes () {
    for differing in [
      "*** (skg alias) other name\n",
      "*** (skg alias (editRequest (relRepo main))) another name\n", ]
    { let text : String = format! (
        "* (skg node (gnid recorder) (skgRepos (nodeRepo main)) writeProtected) recorder\n** (skg aliasFolder)\n{}",
        differing);
      let errors : Vec<BufferValidationError> = errors_in (&text);
      assert! (matches! (&errors[..],
        [BufferValidationError::EditedWriteProtectedOccurrence {
          changes, .. }] if changes == &vec! ["aliases differ from the graph's" . to_string ()]),
        "{}: {:?}", text, errors); }
    assert_eq! (errors_in (
      "* (skg node (gnid recorder) (skgRepos (nodeRepo main)) writeProtected) recorder\n"),
      vec! []);
    assert_eq! (errors_in (
      "* (skg node (gnid recorder) (skgRepos (nodeRepo main)) writeProtected) recorder\n** (skg aliasFolder)\n*** (skg alias) one more\n*** (skg alias) another name\n"),
      vec! []);
  }

  /// A partner folder under a write-protected occurrence is not
  /// checked: its members claim nothing, so a missing, an extra or a
  /// removed member is the refresh's to correct.
  #[test]
  fn a_partner_folder_under_a_writeProtected_occurrence_is_not_checked () {
    for members in [
      "",
      "*** (skg node (gnid root) (skgRepos (nodeRepo main)) writeProtected) root\n*** (skg node (gnid c1) (skgRepos (nodeRepo main)) writeProtected) c1\n",
      "*** (skg node (gnid root) (skgRepos (nodeRepo main)) writeProtected) root\n*** (skg unknown (gnid gone))\n", ]
    { let text : String = format! (
        "* (skg node (gnid recorder) (skgRepos (nodeRepo main)) writeProtected) recorder\n** (skg containerFolder)\n{}",
        members );
      assert_eq! (errors_in (&text), vec! [], "{}", text); }
  }

  #[test]
  fn an_editable_occurrence_is_not_judged_by_the_graph () {
    assert_eq! (errors_in (indoc! {"
      * (skg node (gnid recorder) (skgRepos (nodeRepo main))) changed
      ** (skg aliasFolder)
      *** (skg alias) other name
      ** (skg node (gnid typed) (skgRepos (nodeRepo main))) typed
    "}), vec! []);
  }

  #[test]
  fn body_on_an_writeProtected_occurrence_is_a_parse_error () {
    let (_forest, errors, _warnings, _supplied) = org_to_viewforest (
      indoc! {"
        * (skg node (gnid recorder) (skgRepos (nodeRepo main)) writeProtected) recorder
        body that would otherwise disappear
      "}, IdResolution::AsWritten) . unwrap ();
    assert! (matches! (&errors[..],
      [BufferValidationError::EditedWriteProtectedOccurrence {
        gnid, title, changes, .. }] if gnid == &ID::from ("recorder")
          && title == "recorder" && changes == &vec!["added body text" . to_string ()]));
  }

  #[test]
  fn flags_surface_edits_report_recorder_identity_and_concrete_changes () {
    let errors : Vec<BufferValidationError> = errors_in (indoc! {"
      * (skg node (gnid recorder) (skgRepos (nodeRepo main))) recorder
      ** (skg flagsFolder) edited folder headline
      added folder body
      *** (skg (flag noSearchMatching)) renamed
      added leaf body
      *** (skg (flag wasOverloaded))
    "});
    assert! (matches! (&errors[..],
      [BufferValidationError::FlagsSurfaceEdited {
        recorder_gnid, recorder_title, changes, .. }]
      if recorder_gnid == &ID::from ("recorder")
        && recorder_title == "recorder"
        && changes . iter () . any (|c| c . contains ("added wasOverloaded"))
        && changes . iter () . any (|c| c . contains ("headline"))
        && changes . iter () . any (|c| c == "added body text to flagsFolder")
        && changes . iter () . any (|c| c == "added body text to noSearchMatching")),
      "{:?}", errors);
  }

  /// The baseline's occurrences of 'n', each as (its viewnode ID,
  /// whether editable).
  fn drawn_n (
    occurrences : &[(Option<&str>, bool)],
  ) -> BTreeMap<ID, Vec<OccurrenceInTheBaseline>> {
    BTreeMap::from ([ ( ID::from ("n"),
      occurrences . iter () . map ( |(viewnode_id, editable)| OccurrenceInTheBaseline {
        title        : "n" . to_string (),
        home_skgrepo : SkgrepoName::from ("main"),
        editable     : *editable,
        body         : None,
        viewnode_id  : viewnode_id . map ( |id| ViewnodeId (id . to_string ()) ), } )
      . collect () ) ]) }

  /// The titles 'error_for_occurrences_made_editable_by_their_lines'
  /// names in 'text', saved over 'drawn'.
  fn made_editable_in (
    text  : &str,
    drawn : &BTreeMap<ID, Vec<OccurrenceInTheBaseline>>,
  ) -> Vec<String> {
    let graph : InRustGraph = InRustGraph::from_graphnodes (&[ Graphnode {
      pid          : ID::from ("n"),
      title        : "n" . to_string (),
      home_skgrepo : SkgrepoName::from ("main"),
      .. empty_graphnode () } ]);
    match error_for_occurrences_made_editable_by_their_lines (
      &forest (text), &graph,
      &SkgrepoRestriction::unrestricted (&SkgConfig::dummyFromSkgrepos (HashMap::new ())),
      drawn )
    { Some (BufferValidationError::MadeEditableByTheirLines (occurrences)) =>
        occurrences . into_iter () . map ( |(_, title)| title ) . collect (),
      other => { assert! (other . is_none (), "{:?}", other); Vec::new () }, }}

  /// An editable occurrence pairs with the baseline's that carried its
  /// viewnode ID, and is refused if that one was write-protected.
  #[test]
  fn an_occurrence_is_paired_by_its_viewnode_id () {
    let editable : &str = "* (skg (vnid 0b) node (gnid n) (skgRepos (nodeRepo main))) n\n";
    assert_eq! ( made_editable_in (editable, &drawn_n (&[ (Some ("0b"), false) ])), vec! ["n"] );
    assert_eq! ( made_editable_in (editable, &drawn_n (&[ (Some ("0a"), true), (Some ("0b"), false) ])),
                 vec! ["n"],
                 "another occurrence drawn editable does not excuse it" );
    assert! ( made_editable_in (editable, &drawn_n (&[ (Some ("0b"), true), (Some ("0c"), false) ])) . is_empty (),
              "drawn editable" ); }

  /// An occurrence whose viewnode ID the baseline gave no occurrence
  /// of its node (pasted from another view), or that carries none
  /// (typed), is new here where the baseline drew the node with
  /// viewnode IDs: not refused, though the node was drawn
  /// write-protected only.
  #[test]
  fn an_occurrence_the_baseline_did_not_draw_is_not_refused () {
    let drawn : BTreeMap<ID, Vec<OccurrenceInTheBaseline>> = drawn_n (&[ (Some ("0b"), false) ]);
    for text in [ "* (skg (vnid zz) node (gnid n) (skgRepos (nodeRepo main))) n\n",
                  "* (skg node (gnid n) (skgRepos (nodeRepo main))) n\n" ] {
      assert! ( made_editable_in (text, &drawn) . is_empty (), "{}", text ); }}

  /// A baseline drawn without viewnode IDs pairs by node: an editable
  /// occurrence is refused if the baseline drew its node write-protected
  /// only.
  #[test]
  fn without_viewnode_ids_occurrences_are_paired_by_node () {
    let text : &str = "* (skg node (gnid n) (skgRepos (nodeRepo main))) n\n";
    assert_eq! ( made_editable_in (text, &drawn_n (&[ (None, false), (None, false) ])), vec! ["n"] );
    assert! ( made_editable_in (text, &drawn_n (&[ (None, false), (None, true) ])) . is_empty () ); }

  /// What no rule here refuses: a write-protected occurrence asking for
  /// an editable view (C-c s e), and anything saved over an empty
  /// baseline.
  #[test]
  fn a_request_and_an_empty_baseline_are_not_refused () {
    assert! ( made_editable_in (
      "* (skg (vnid 0b) node (gnid n) (skgRepos (nodeRepo main)) writeProtected (viewRequests editableView)) n\n",
      &drawn_n (&[ (Some ("0b"), false) ]) ) . is_empty () );
    assert! ( made_editable_in (
      "* (skg (vnid 0b) node (gnid n) (skgRepos (nodeRepo main))) n\n", &BTreeMap::new () ) . is_empty () ); }

  #[test]
  fn an_absent_flags_folder_passes () {
    assert_eq! (errors_in (
      "* (skg node (gnid recorder) (skgRepos (nodeRepo main))) recorder\n"), vec! []);
  }
}
