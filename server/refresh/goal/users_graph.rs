//! The user's graph ('docs/glossary.org', "integrated"), as the
//! goals and the save read it: whether a note is one of its notes
//! ('is_a_note_of_the_users_graph') or a foreign one
//! ('is_a_foreign_note'), which of its notes contain a node, as
//! the graph has them or as a save leaves them
//! ('owned_notes_containing', 'ContainsAfterSave'), what a member as
//! such of a followed-and-followers folder shows of its content
//! ('what_the_member_shows'), and what it contains that the user keeps
//! elsewhere ('integrated_elsewhere').

use super::resolve_all;
use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::relation_accessors::NodeRelation;
use crate::refresh::Walk;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName};

use std::collections::HashSet;
use std::slice::from_ref;

/// 'contents', the content of 'member', less what 'note' hides or
/// contains and, where 'kept_elsewhere_counts', less what an owned
/// note but 'member' contains ('owned_notes_containing'), as the truth
/// has it: what a member as such of the note's followed-and-followers folder shows of
/// its content ('docs/glossary.org', "what a member shows"),
/// whichever role the member plays there. All of 'contents' when
/// there is no note. The restricted members among them are drawn as
/// Restricted vognodes. The stats pass counts a member's unintegrated
/// content from it, so that the count is what is drawn. 'contents'
/// keep their raw IDs; extra IDs are resolved before comparing
/// membership, without substituting mirrors.
pub(crate) fn what_the_member_shows (
  graph                 : &InRustGraph,
  config                : &SkgConfig,
  restriction           : &SkgrepoRestriction,
  member                : &ID,
  note                  : Option<&ID>,
  contents              : &[ID],
  kept_elsewhere_counts : bool,
) -> Vec<ID> {
  let Some (note) : Option<&ID> = note
    else { return contents . to_vec (); };
  let hidden_or_contained : HashSet<ID> =
    resolve_all (
      &graph . outbound_gnids_for_relation_gated (
        note, NodeRelation::Hides, restriction ), graph )
    . into_iter ()
    . chain ( resolve_all (
      &graph . outbound_gnids_for_relation_gated (
        note, NodeRelation::Contains, restriction ), graph ))
    . collect ();
  resolve_all (contents, graph) . into_iter ()
    . filter ( |gnid| ! hidden_or_contained . contains (gnid)
                      && ! ( kept_elsewhere_counts
                             && ! owned_notes_containing (
                                    graph, config, restriction, gnid,
                                    from_ref (member), None ) . is_empty () ))
    . collect () }

/// The notes a save writes, as the question which owned notes
/// contain a node after it reads them ('owned_notes_containing'): each
/// note it saves with its contains specified, by its pid, with its
/// home and those contents, each resolved
/// ('InRustGraph::pid_else_raw_id'); and the notes it deletes. A note
/// it names in neither stands as the graph has it.
#[derive(Default)]
pub(crate) struct ContainsAfterSave {
  pub saved   : Vec<(ID, SkgrepoName, HashSet<ID>)>,
  pub deleted : HashSet<ID>,
}

impl ContainsAfterSave {
  /// The contents the save leaves to 'pid', if it saves that note's
  /// contains.
  fn contents_saved_for (
    &self,
    pid : &ID,
  ) -> Option<&HashSet<ID>> {
    self . saved . iter ()
      . find ( |(saved, _, _)| saved == pid )
      . map ( |(_, _, contents)| contents ) }
}

/// The notes of the user's graph ('docs/glossary.org', "integrated")
/// that contain 'gnid', but those 'excepted' names: notes homed in an
/// owned skgrepo, each shown by the skgrepo restriction, whose record
/// of 'gnid' it shows. As the graph has them, or, given 'after_save',
/// as that save leaves them: a note it saves by its contains then, a
/// note it deletes not at all, any other as the graph has it. The
/// graph's containers first, in its order, then those the save adds.
/// IDs are compared resolved, without substituting mirrors: a note
/// containing a mirror of 'gnid' does not contain 'gnid'.
pub(crate) fn owned_notes_containing (
  graph       : &InRustGraph,
  config      : &SkgConfig,
  restriction : &SkgrepoRestriction,
  gnid        : &ID,
  excepted    : &[ID],
  after_save  : Option<&ContainsAfterSave>,
) -> Vec<ID> {
  let target : ID = graph . pid_else_raw_id (gnid);
  let excepted : HashSet<ID> = resolve_all (excepted, graph) . into_iter () . collect ();
  let unwritten : ContainsAfterSave = ContainsAfterSave::default ();
  let save : &ContainsAfterSave = after_save . unwrap_or (&unwritten);
  let in_the_graph : Vec<ID> =
    graph . inbound_pids_for_relation_gated (&target, NodeRelation::Contains, restriction)
    . into_iter ()
    . filter ( |container| ! excepted . contains (container)
                           && ! save . deleted . contains (container)
                           && is_a_note_of_the_users_graph (
                                graph, config, restriction, container )
                           && save . contents_saved_for (container)
                              . is_none_or ( |contents| contents . contains (&target) ) )
    . collect ();
  let added_by_the_save : Vec<ID> =
    save . saved . iter ()
    . filter ( |(pid, home, contents)|
               contents . contains (&target)
               && ! excepted . contains (pid)
               && ! in_the_graph . contains (pid)
               && config . skgrepo_is_owned (home)
               && ! SkgrepoRestriction::node_is_restricted (restriction, home) )
    . map ( |(pid, _, _)| pid . clone () )
    . collect ();
  in_the_graph . into_iter () . chain (added_by_the_save) . collect () }

/// Whether 'pid' names a note of the user's graph ('docs/glossary.org',
/// "integrated"): a node homed in an owned skgrepo, which the skgrepo
/// restriction shows.
pub(crate) fn is_a_note_of_the_users_graph (
  graph       : &InRustGraph,
  config      : &SkgConfig,
  restriction : &SkgrepoRestriction,
  pid         : &ID,
) -> bool {
  shown_note_is_owned (graph, config, restriction, pid) == Some (true) }

/// Whether 'pid' names a foreign note: a node homed in a skgrepo the
/// user does not own, which the skgrepo restriction shows. Of the
/// nodes the restriction shows, each is either this or a note of the
/// user's graph ('is_a_note_of_the_users_graph').
pub(crate) fn is_a_foreign_note (
  graph       : &InRustGraph,
  config      : &SkgConfig,
  restriction : &SkgrepoRestriction,
  pid         : &ID,
) -> bool {
  shown_note_is_owned (graph, config, restriction, pid) == Some (false) }

/// Whether the user owns the home skgrepo of the node 'pid' names, or
/// None when the skgrepo restriction does not show it.
fn shown_note_is_owned (
  graph       : &InRustGraph,
  config      : &SkgConfig,
  restriction : &SkgrepoRestriction,
  pid         : &ID,
) -> Option<bool> {
  if ! graph . node_is_shown (pid, restriction) { return None; }
  graph . get (pid) . map (
    |node| config . skgrepo_is_owned (&node . home_skgrepo) ) }

/// What 'member', a member as such of the followed-and-followers folder of 'note',
/// contains that the user keeps elsewhere: the goal of its folder
/// 'Folder::IntegratedElsewhere'. Its content by the records the
/// skgrepo restriction shows that an owned note but 'member' contains
/// ('owned_notes_containing': 'note' among them when the user owns
/// it), less what 'note' hides (which stands in the member's folder of
/// what the note hides in it instead), in the member's list's order.
/// What a foreign 'note' contains is its own content, kept by its
/// owner, not the user: the member shows it neither among its content
/// nor here.
pub(crate) fn integrated_elsewhere (
  member : &ID,
  note   : &ID,
  walk   : &Walk,
) -> Vec<ID> {
  let graph : &InRustGraph = walk . truth . graph;
  let restriction : &SkgrepoRestriction = walk . truth . restriction;
  let contents : Vec<ID> = resolve_all (
    &graph . outbound_gnids_for_relation_gated (
      member, NodeRelation::Contains, restriction ),
    graph );
  let hidden : HashSet<ID> = resolve_all (
    &graph . outbound_gnids_for_relation_gated (
      note, NodeRelation::Hides, restriction ),
    graph ) . into_iter () . collect ();
  contents . into_iter ()
    . filter ( |gnid| ! hidden . contains (gnid) )
    . filter ( |gnid| ! owned_notes_containing (
                          graph, walk . truth . config, restriction, gnid,
                          from_ref (member), None ) . is_empty () )
    . collect () }
