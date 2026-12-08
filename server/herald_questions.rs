//! PURPOSE: Answer a herald script's questions about the graph
//! ('heralds/Skg/Herald/Query.hs'), as the connection's skgrepo
//! restriction shows it: a node it hides is answered as one the graph
//! lacks, with nothing.
//!
//!   (ask (QID (QUESTION "GNID"))...)  ->  (answers (QID ANSWER)...)
//!
//! QUESTION is one of
//!   containers content mentions mentioners hides hiders follows
//!   followers mirrors    -> ("GNID"...)
//!   skgrepo title        -> "TEXT"
//!   aliases extraIds flags -> ("TEXT"...)
//!   isMine hasBody       -> t | nil
//! An unknown question is answered with nil.

use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::mirrors::mirrors_of;
use crate::dbs::in_rust_graph::relation_accessors::NodeRelation;
use crate::herald_schemes::quote_for_script;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::ID;
use crate::types::nodes::rust::GraphnodeInRust;

use sexp::{Atom, Sexp};

/// The '(answers ...)' line for the script's '(ask ...)' line ASK.
pub fn answer_questions (
  ask         : &str,
  graph       : &InRustGraph,
  config      : &SkgConfig,
  restriction : &SkgrepoRestriction,
) -> String {
  let questions : Vec<Sexp> = match sexp::parse (ask) {
    Ok (Sexp::List (items)) => items . into_iter () . skip (1) . collect (),
    _ => Vec::new (), };
  let mut line : String = "(answers" . to_string ();
  for question in &questions {
    if let Sexp::List (pair) = question {
      if let [qid, Sexp::List (asked)] = pair . as_slice () {
        line . push_str ( &format! ( " ({} {})", atom_text (qid),
                                     answer (asked, graph, config, restriction) )); }}}
  line . push (')');
  line }

/// The answer to one question, '(QUESTION "GNID")'.
fn answer (
  asked       : &[Sexp],
  graph       : &InRustGraph,
  config      : &SkgConfig,
  restriction : &SkgrepoRestriction,
) -> String {
  let (question, gnid) : (String, ID) = match asked {
    [question, gnid] => ( atom_text (question), ID ( atom_text (gnid) )),
    _ => return "nil" . to_string (), };
  let pid : ID = graph . pid_else_raw_id (&gnid);
  let node : Option<&GraphnodeInRust> =
    if graph . node_is_shown (&pid, restriction) { graph . get (&pid) } else { None };
  let ids = |ids : Vec<ID>| -> String { strings (
    ids . iter () . filter ( |id| graph . node_is_shown (id, restriction) )
      . map ( |id| id . 0 . as_str () )) };
  let outbound = |relation : NodeRelation| -> String {
    if node . is_none () { return "()" . to_string (); }
    ids ( graph . outbound_pids_for_relation_gated (&pid, relation, restriction) ) };
  let inbound = |relation : NodeRelation| -> String {
    if node . is_none () { return "()" . to_string (); }
    ids ( graph . inbound_pids_for_relation_gated (&pid, relation, restriction) ) };
  match question . as_str () {
    "containers" => inbound  (NodeRelation::Contains),
    "content"    => outbound (NodeRelation::Contains),
    "mentions"   => outbound (NodeRelation::Mentions),
    "mentioners" => inbound  (NodeRelation::Mentions),
    "hides"      => outbound (NodeRelation::Hides),
    "hiders"     => inbound  (NodeRelation::Hides),
    "follows"    => outbound (NodeRelation::Follows),
    "followers"  => inbound  (NodeRelation::Follows),
    "mirrors"    => match node {
      None => "()" . to_string (),
      Some (_) => ids ( mirrors_of (graph, restriction, &pid, None) . members . into_iter ()
                        . map ( |mirror| mirror . pid )
                        . filter ( |mirror| mirror != &pid ) . collect () ), },
    "skgrepo" => node . map_or ( "\"\"" . to_string (),
                                 |n| quote_for_script (&n . home_skgrepo . 0) ),
    "isMine" => truth ( node . is_some_and ( |n|
      config . skgrepos . get (&n . home_skgrepo) . is_some_and ( |skgrepo| skgrepo . owned ))),
    "title" => node . map_or ( "\"\"" . to_string (), |n| quote_for_script (&n . title) ),
    "aliases" => node . map_or ( "()" . to_string (), |n| strings (
      SkgrepoRestriction::visible_records (restriction, n . aliases . or_default ())
        . map ( |alias| alias . member . as_str () ))),
    "extraIds" => node . map_or ( "()" . to_string (), |n| strings (
      n . extra_ids . iter () . map ( |id| id . 0 . as_str () ))),
    "flags" => node . map_or ( "()" . to_string (), |n| strings (
      n . flags . iter () . map ( |flag| flag . wire_name () ))),
    "hasBody" => truth ( node . is_some_and ( |n|
      n . body . as_ref () . is_some_and ( |body| ! body . trim () . is_empty () ))),
    _ => "nil" . to_string (), }}

fn strings <'a> (
  items : impl Iterator<Item = &'a str>,
) -> String {
  format! ( "({})", items . map (quote_for_script) . collect::<Vec<_>> () . join (" ") ) }

fn truth (
  b : bool,
) -> String {
  ( if b { "t" } else { "nil" } ) . to_string () }

fn atom_text (
  sexp : &Sexp,
) -> String {
  match sexp {
    Sexp::Atom (Atom::S (s)) => s . clone (),
    Sexp::Atom (Atom::I (i)) => i . to_string (),
    Sexp::Atom (Atom::F (f)) => f . to_string (),
    Sexp::List (_) => String::new (), }}

#[cfg(test)]
#[path = "../tests/unit/herald_questions.rs"]
mod tests;
