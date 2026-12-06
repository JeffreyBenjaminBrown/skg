//! The empty follower ('docs/follows.org', "The empty follower"): a new note F,
//! in a skgrepo the user owns, that follows a note N, has N's title and
//! body, and contains and hides nothing. So all of N's content that
//! the user keeps nowhere stands under N in F's followed-and-followers folder, as
//! unintegrated content, to take one at a time. It is the state a
//! new note reaches when N is typed into its followed-and-followers folder and saved
//! ('docs/follows.org', "Typing a note into the folder"), with the
//! attribution the follow operation records ('docs/follows.org',
//! "Attribution"), which no save of a typed note writes. This module
//! plans it from the graph; the "follow-empty" request
//! ('server/serve/handlers/follow_empty.rs') writes it.
//! .
//! F is built as the follow operation builds a clone
//! ('build_follow_clone'), from N with its content left out, so that
//! nothing is copied and nothing hidden. The follow operation's guard
//! ('docs/follows.org', "Once followed: the follow operation's guard") does
//! not apply: it guards the edit that would make a second clone by
//! accident, and this request says what it makes; a user who already
//! follows N is told so.

use crate::dbs::in_rust_graph::InRustGraph;
use crate::from_text::default_clone_skgrepo;
use crate::from_text::follow::{build_follow_clone, existing_owned_follow_of};
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::Graphnode;
use crate::types::nodes::rust::GraphnodeInRust;
use crate::types::save::{Followspec, NodeInstruction, SaveNode};

/// What the user asks for.
#[derive(Clone, Debug)]
pub struct FollowEmptyRequest {
  pub original : ID,                  // N, by any of its IDs
  pub into     : Option<SkgrepoName>, // F's skgrepo; none asks which
  pub context  : Option<ID>,          // the nearest node above N in the user's view, whose skgrepo, if owned, is suggested for a foreign N, as the follow operation suggests it
}

/// The write an empty follower makes, and what it says of it.
pub struct FollowEmptyPlan {
  pub spec  : Followspec, // F, and the N it follows
  pub lines : Vec<String>,
}

impl FollowEmptyPlan {
  /// The one write: F.
  pub fn node_instructions (
    &self,
  ) -> Vec<NodeInstruction> {
    vec! [ NodeInstruction::Save ( SaveNode ( self . spec . clone . 0 . clone () )) ] }

  /// F's pid.
  pub fn follow_pid (
    &self,
  ) -> &ID {
    &self . spec . clone . 0 . pid }
}

/// Why an empty follower writes nothing. 'ChooseSkgrepo' says what the
/// user must choose; a client asks, and sends the request again.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum FollowEmptyRefusal {
  Plain (String),
  ChooseSkgrepo { message   : String,
                  choices   : Vec<SkgrepoName>, // the owned skgrepos the skgrepo restriction shows, in declaration order
                  suggested : SkgrepoName }, // one of 'choices'
}

impl FollowEmptyRefusal {
  pub fn message (
    &self,
  ) -> &str {
    match self {
      FollowEmptyRefusal::Plain (message)
        | FollowEmptyRefusal::ChooseSkgrepo { message, .. } => message, } }
}

/// Plan the empty follower 'request' asks for, against 'graph'.
pub fn plan_follow_empty (
  graph       : &InRustGraph,
  config      : &SkgConfig,
  restriction : &SkgrepoRestriction,
  request     : &FollowEmptyRequest,
) -> Result<FollowEmptyPlan, FollowEmptyRefusal> {
  let original : &GraphnodeInRust = graph . pid_of (&request . original)
    . filter ( |pid| graph . node_is_shown (pid, restriction) )
    . and_then ( |pid| graph . nodes . get (&pid) )
    . ok_or_else ( || FollowEmptyRefusal::Plain ( format! (
      "No note the skgrepo restriction shows has the ID {}.",
      request . original ))) ?;
  let choices : Vec<SkgrepoName> = config . privacy_ladder () . into_iter ()
    . filter ( |skgrepo| restriction . contains_skgrepo (skgrepo) )
    . collect ();
  if choices . is_empty () {
    return Err ( FollowEmptyRefusal::Plain (
      "An empty follower goes into a skgrepo you own, but you own none the \
       skgrepo restriction shows." . to_string () )); }
  let listed = || -> String {
    choices . iter () . map ( |s| s . to_string () )
      . collect::<Vec<String>> () . join (", ") };
  let into : SkgrepoName = match &request . into {
    None => return Err ( FollowEmptyRefusal::ChooseSkgrepo {
      message : format! ( "Choose the skgrepo of the empty follower of '{}'.",
                          original . title ),
      suggested : suggested_skgrepo (
        graph, config, restriction, original, request . context . as_ref (), &choices ),
      choices } ),
    Some (into) if ! config . skgrepo_is_owned (into) =>
      return Err ( FollowEmptyRefusal::Plain ( format! (
        "'{}' is no skgrepo you own, so an empty follower cannot go there. Yours: {}.",
        into, listed () ))),
    Some (into) if ! restriction . contains_skgrepo (into) =>
      return Err ( FollowEmptyRefusal::Plain ( format! (
        "The skgrepo restriction keeps '{}' out; an invisible follower is never \
         made silently. Show it first, or choose one of: {}.",
        into, listed () ))),
    Some (into) => into . clone (), };
  let without_content : Graphnode = {
    let mut node : Graphnode = Graphnode::from (original);
    node . contains = Vec::new ();
    node };
  let spec : Followspec = build_follow_clone (
    &without_content, &original . title, &[], into . clone (),
    true, config, restriction );
  Ok ( FollowEmptyPlan {
    lines : lines_of_follow_empty (graph, config, original, &spec),
    spec } ) }

/// The skgrepo the follow operation would suggest for a follower of
/// 'original': for a foreign note, the skgrepo of the node above it
/// in the view, 'context', when that is owned
/// ('owned_ancestor_skgrepos_for_foreign_vognodes'); else the first
/// owned skgrepo the restriction shows ('default_clone_skgrepo').
/// Always one of 'choices', which is not empty.
fn suggested_skgrepo (
  graph       : &InRustGraph,
  config      : &SkgConfig,
  restriction : &SkgrepoRestriction,
  original    : &GraphnodeInRust,
  context     : Option<&ID>,
  choices     : &[SkgrepoName],
) -> SkgrepoName {
  let inferred : Option<SkgrepoName> =
    if config . skgrepo_is_owned (&original . home_skgrepo) { None }
    else { context
           . and_then ( |id| graph . pid_of (id) )
           . and_then ( |pid| graph . nodes . get (&pid) )
           . map ( |node| node . home_skgrepo . clone () ) };
  let a_choice = |skgrepo : &SkgrepoName| choices . contains (skgrepo);
  inferred . filter (a_choice)
    . or_else ( || default_clone_skgrepo (config, restriction)
                   . filter (a_choice) )
    . unwrap_or_else ( || choices [0] . clone () ) }

/// What the empty follower 'spec' of 'original' writes: F, its
/// attribution, and the user's other followers of 'original', if any.
fn lines_of_follow_empty (
  graph    : &InRustGraph,
  config   : &SkgConfig,
  original : &GraphnodeInRust,
  spec     : &Followspec,
) -> Vec<String> {
  let follow : &Graphnode = &spec . clone . 0;
  let mut lines : Vec<String> = vec! [ format! (
    "Makes an empty follower of '{}' ({}, of '{}') in '{}': a new note with its \
     title and body, which contains nothing and hides nothing, so its \
     content stands under it in the new note's followed-and-followers folder.",
    original . title, original . pid, original . home_skgrepo,
    follow . home_skgrepo ) ];
  lines . push ( match &follow . attribution {
    Some (attribution) => format! (
      "Records, as a follower does, that it came from '{}' (its attribution).",
      attribution . skgrepo ),
    None => format! (
      "Records no attribution: '{}' is homed in '{}' too.",
      original . title, follow . home_skgrepo ), } );
  if let Some (existing) = existing_owned_follow_of (config, graph, &original . pid) {
    let title : String = graph . nodes . get (&existing)
      . map ( |node| node . title . clone () ) . unwrap_or_default ();
    lines . push ( format! (
      "You already follow it, in '{}' ({}); this is another follower of it.",
      title, existing )); }
  lines }
