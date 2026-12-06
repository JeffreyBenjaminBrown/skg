//! The last step of visibility resolution: the edits of the folder of
//! what a note hides outside its follow partners
//! ('apply_hiddenoutside_edits').

use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::node_lookup::graphnode_from_graph;
use crate::refresh::goal::follows_folder::follows_folder_members_shown;
use crate::from_text::local_fieldintent_collection::lower::LoweredNodeIntents;
use crate::from_text::local_fieldintent_collection::types::HiddenOutsideEdit;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::errors::BufferValidationError;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, RelPartner};
use crate::types::save::PostSkgsaveCommitNoticeCandidate;

use std::collections::HashSet;
use std::error::Error;

/// Applies the submitted visible-outside subset after all ordinary hide
/// inference.  Only the old *visible outside* hides are replaceable: hides
/// whose records are restricted, and members inside a member of the followed-and-followers folder, remain owned
/// by the graph and survive an edit of this compound partner folder. A hide is
/// visible, and so replaceable, when the skgrepo restriction holds its relRepo
/// ('SkgrepoRestriction::record_is_visible'): the folder as drawn showed its
/// member, as an occurrence or a gnid-only vognode, so the submitted
/// folder is the whole set of hides with a visible record outside the
/// followed-and-followers folder's members, and a folder saved under a skgrepo restriction never unhides a
/// member it could not show. Nor does it unhide a member it showed as a
/// restricted viewnode (its node kept out): deleting that line changes
/// no relationship to the note it stands for. What counts as inside is what the folder's goal
/// subtracts ('hidden_outside_of_follow_partners'): the content
/// of each member the followed-and-followers folder shows, followee, follower or indirect
/// ('follows_folder_members_shown'), by the records the skgrepo restriction
/// shows. So a hide of something only a follower contains, which the
/// view draws in that follower's folder of what the note hides in it,
/// is not replaced here: a save that moves it out of that folder
/// unhides it ('resolve_follower_visibility') whether or not the buffer
/// keeps this folder.
pub(super) fn apply_hiddenoutside_edits (
  lowered                : &mut LoweredNodeIntents,
  edits                  : &[(ID, HiddenOutsideEdit)],
  graph                  : &InRustGraph,
  config                 : &SkgConfig,
  skgrepo_restriction    : &SkgrepoRestriction,
) -> Result<Vec<PostSkgsaveCommitNoticeCandidate>, Box<dyn Error>> {
  let mut seen : HashSet<ID> = HashSet::new ();
  let mut candidates : Vec<PostSkgsaveCommitNoticeCandidate> = Vec::new ();
  for (hider, edit) in edits {
    if ! seen . insert (hider . clone ()) {
      return Err (Box::new (BufferValidationError::Other (
        format! ("More than one HiddenOutsideOfFollowPartners edit was submitted for hider {}", hider) ))); }
    let Some (hider_from_disk) =
      graphnode_from_graph (graph, hider)
    else { continue; };
    if ! config . skgrepo_is_owned (&hider_from_disk . home_skgrepo) {
      continue; }

    let key : &dyn Fn (&ID) -> ID =
      &|gnid : &ID| -> ID { graph . pid_else_raw_id (gnid) };
    let is_visible : &dyn Fn (&RelPartner<ID>) -> bool =
      &|member : &RelPartner<ID>| -> bool {
      SkgrepoRestriction::record_is_visible (
        skgrepo_restriction, &member . relRepo ) };
    let partner_gnids : Vec<ID> = follows_folder_members_shown (
      graph, skgrepo_restriction, &hider_from_disk . pid,
      &lowered . note_follows_after_save (&hider_from_disk) );
    let mut inside : HashSet<ID> = HashSet::new ();
    for partner_gnid in partner_gnids {
      let Some (partner) =
        graphnode_from_graph (graph, &partner_gnid)
      else { continue; };
      for member in partner . contains . iter ()
        . filter (|member| is_visible (member)) {
        inside . insert (key (&member . member)); }}

    // The replacement domain is intentionally built from disk, rather than
    // from newly inferred hides: preceding user actions in this save retain
    // their ordinary inference semantics.
    let replaceable_outside : HashSet<ID> =
      hider_from_disk . hides . or_default ()
      . iter ()
      . filter (|member| is_visible (member))
      // A hide of a node the restriction keeps out stood as a
      // restricted viewnode, whose line edits no hide.
      . filter (|member| ! graph . node_is_restricted (&member . member, skgrepo_restriction))
      .map (|member| key (&member . member))
      .filter (|member_key| ! inside . contains (member_key))
      .collect ();
    let submitted : HashSet<ID> =
      edit . members . iter () . map (|gnid| key (gnid)) . collect ();
    let disk_hide_keys : HashSet<ID> =
      hider_from_disk . hides . or_default ()
      . iter () . map (|member| key (&member . member)) . collect ();
    for member in &edit . members {
      if ! disk_hide_keys . contains (&key (member)) {
        candidates . push (
          PostSkgsaveCommitNoticeCandidate::HiddenOutsideAdded {
            follower : hider . clone (), member : member . clone () }); }}
    let current_hides : Vec<ID> =
      lowered . note_hides_after_resolution (&hider_from_disk);
    let inferred_unhides : Vec<ID> = current_hides . iter ()
      . filter (|gnid| {
        let member_key : ID = key (gnid);
        replaceable_outside . contains (&member_key)
          && ! submitted . contains (&member_key) })
      . cloned () . collect ();
    let current_keys : HashSet<ID> =
      current_hides . iter () . map (|gnid| key (gnid)) . collect ();
    let inferred_hides : Vec<ID> = edit . members . iter ()
      . filter (|gnid| ! current_keys . contains (&key (gnid)))
      . cloned () . collect ();
    if ! inferred_hides . is_empty () || ! inferred_unhides . is_empty () {
      lowered . apply_hiderel_delta_to_hider (
        hider_from_disk, &inferred_hides, &inferred_unhides); }}
  Ok (candidates) }
