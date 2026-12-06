//! What a save hides and stops hiding, in words a user can read
//! ('docs/api-and-formats.org', "Save buffer": the '(hides ...)'
//! entry). A hide is never typed: the server infers it from what left
//! a follower's content ('local_fieldintent_collection/resolve_visibility.rs'), or from an edit
//! of a hidden folder. So a gesture that hides nothing looks, in the
//! buffer, just like one that works; these lines tell them apart.
//! .
//! The lines compare the plan with the graph, not the inference's own
//! steps: for each follower the plan writes (a follower's clone
//! included), its hides as the plan leaves them against its hides on
//! disk. That catches every source of a hide, and reports what the
//! save will in fact write. Then each child that left an owned
//! note with a member its followed-and-followers folder shows (a note it follows, or a
//! follower or an indirect member it does not hide), and whose departure hid
//! nothing, earns a "Hides nothing:" line naming the rule that held:
//! among them, that an owned note keeps it after the save
//! ('owned_notes_containing'), so that no member of the followed-and-followers folder
//! shows it.
//! .
//! Only what the skgrepo restriction shows counts, as in the
//! inference: a hide or a member whose record is kept out of sight is
//! neither reported nor counted as removed. A node the same save
//! deletes is left out: deleting it strips its hides anyway.
//! .
//! A hide that deleting a member of the mirrored-content folder wrote
//! (gesture 1, 'apply_mirrored_content_gestures') adds to its line how
//! to undo it, since the save cannot tell a deletion from a cut that
//! was pasted into another view, and, where the member hidden is a
//! mirror of the note, what becomes of it in the followed-and-followers folder and what
//! leaves the folder with it; and such a deletion that hid nothing,
//! because an owned note keeps the member after the save, or because
//! the note hides or contains it by a record the skgrepo restriction
//! keeps out, earns a "Hides nothing:" line too. Nothing else of the gestures is
//! reported here: a restricted member deleted, or one whose note left
//! the graph, edits no hide, and its line comes back at the redraw.

use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::node_lookup::graphnode_from_graph;
use crate::echoed_text::title_of_note_under_else_gnid;
use crate::from_text::mirrored_content_edits::{MemberDeleted, MirroredContentGestures};
use crate::from_text::local_fieldintent_collection::resolve_visibility::{
  member_it_stands_for, skgrepo_of_a_record_out_of_sight};
use crate::refresh::goal::follows_folder::follows_folder_members_shown;
use crate::refresh::goal::users_graph::{ContainsAfterSave, owned_notes_containing};
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, MSV, RelPartner};
use crate::types::nodes::complete::Graphnode;
use crate::types::save::{Followspec, NodeInstruction};

use std::collections::{HashMap, HashSet};

/// One line per hide and per unhide the plan writes, then one per
/// removal from a follower that hides nothing, saying why. 'gestures'
/// are the mirrored-content folder's ('mirrored_content_edits'): a hide
/// deleting a member there wrote says how to undo it, and such a
/// deletion that hid nothing since an owned note keeps the member says
/// so.
pub fn hide_report_lines (
  graph             : &InRustGraph,
  config            : &SkgConfig,
  restriction       : &SkgrepoRestriction,
  node_instructions : &[NodeInstruction],
  follow_specs        : &[Followspec],
  gestures          : &MirroredContentGestures,
) -> Vec<String> {
  let saved : Vec<&Graphnode> =
    node_instructions . iter ()
    . filter_map (NodeInstruction::saved_graphnode)
    . chain ( follow_specs . iter () . map ( |spec| & spec . clone . 0 ))
    . collect ();
  let deleted : HashSet<ID> =
    node_instructions . iter ()
    . filter_map (NodeInstruction::deleted_gnid)
    . map ( |gnid| graph . pid_else_raw_id (gnid) )
    . collect ();
  let titles : HashMap<ID, String> = // the plan's kept titles, which a new clone has only here
    saved . iter ()
    . filter ( |node| ! node . echoed_fields . title )
    . map ( |node| ( node . pid . clone (), node . title . clone () ))
    . collect ();
  let label = |gnid : &ID| -> String { // else the title it reads as under the restriction
    let pid : ID = graph . pid_else_raw_id (gnid);
    let title : String = titles . get (&pid) . cloned ()
      . unwrap_or_else ( || title_of_note_under_else_gnid (
                              graph, gnid, Some (restriction) ));
    format! ("'{}'", title) };
  let clones : HashSet<ID> =
    follow_specs . iter () . map ( |spec| spec . clone . 0 . pid . clone () ) . collect ();
  let follower_label = |pid : &ID| -> String { // a clone keeps its original's title, so it is named as the follower
    if clones . contains (pid) { format! ("the follower {}", label (pid)) }
    else { label (pid) } };
  let key = |gnid : &ID| -> ID { graph . pid_else_raw_id (gnid) };
  let visible_members = |list : &[RelPartner<ID>]| -> Vec<ID> {
    list . iter ()
      . filter ( |member| SkgrepoRestriction::record_is_visible (
        restriction, &member . relRepo ))
      . map ( |member| key (&member . member) )
      . collect () };
  let contains_after_save : HashMap<ID, Vec<ID>> = // each saved note's content as the plan leaves it
    saved . iter ()
    . map ( |node| ( node . pid . clone (), visible_members (&node . contains) ))
    . collect ();
  let after_save : ContainsAfterSave = ContainsAfterSave {
    saved : saved . iter ()
      . map ( |node| ( node . pid . clone (), node . home_skgrepo . clone (),
                       visible_members (&node . contains) . into_iter () . collect () ))
      . collect (),
    deleted : deleted . clone () };
  let mut changes : Vec<String> = Vec::new ();
  let mut nothings : Vec<String> = Vec::new ();
  let deleted_from_the_folder = |note : &ID, member : &ID| -> bool {
    gestures . hides . iter () . any ( |deletion|
      key (&deletion . note) == *note && key (&deletion . member) == *member ) };
  for node in &saved {
    if ! config . skgrepo_is_owned (&node . home_skgrepo) { continue; }
    let on_disk : Option<Graphnode> = graphnode_from_graph (graph, &node . pid);
    let disk_hides : Vec<ID> = on_disk . as_ref ()
      . map ( |disk| visible_members (disk . hides . or_default ()) )
      . unwrap_or_default ();
    let hides_after : Vec<ID> = match &node . hides {
      MSV::Specified (hides) => visible_members (hides),
      MSV::Unspecified => disk_hides . clone (), };
    let followees : Vec<ID> = match &node . follows {
      MSV::Specified (followees) => visible_members (followees),
      MSV::Unspecified => on_disk . as_ref ()
        . map ( |disk| visible_members (disk . follows . or_default ()) )
        . unwrap_or_default (), };
    let partner_contents : Vec<(ID, Vec<ID>)> =
      follows_folder_members_shown (graph, restriction, &node . pid, &followees) . iter ()
      . map ( |partner| (
        partner . clone (),
        graphnode_from_graph (graph, partner)
          . map ( |partner| visible_members (&partner . contains) )
          . unwrap_or_default () ))
      . collect ();
    let containers_of = |member : &ID| -> String { // the followed-and-followers folder's members whose content holds 'member', named
      partner_contents . iter ()
        . filter ( |(_, content)| content . contains (member) )
        . map ( |(partner, _)| label (partner) )
        . collect::<Vec<String>> () . join (" and ") };
    let as_content_of = |member : &ID| -> String {
      let containers : String = containers_of (member);
      if containers . is_empty () { String::new () }
      else { format! (", as content of {}", containers) } };
    let what_only_it_shows = |mirror : &ID| -> Vec<String> {
      // What 'mirror', a member of the followed-and-followers folder, contains that no
      // other member does, and that the note neither contains nor
      // hides after the save: the folder's content that leaves with it.
      partner_contents . iter ()
        . find ( |(partner, _)| partner == mirror )
        . map ( |(_, content)| content . iter ()
                . filter ( |gnid| ! partner_contents . iter () . any ( |(partner, other)|
                                    partner != mirror && other . contains (gnid) )
                                  && ! hides_after . contains (gnid)
                                  && ! contains_after_save . get (&node . pid)
                                       . is_some_and ( |content| content . contains (gnid) ))
                . map (label) . collect () )
        . unwrap_or_default () };
    let what_a_mirror_hidden_does = |member : &ID| -> String {
      // Where the member hidden from the mirrored-content folder is a
      // mirror of the note too: a followee stays in its followed-and-followers folder, any
      // other leaves it, and what only it showed leaves with it.
      if followees . contains (member) {
        format! ( " {} is a note {} follows: it stays in the followed-and-followers folder of {}, and what it contains stays in the mirrored-content folder. To stop following it, delete it from the followed-and-followers folder.",
                  label (member), label (&node . pid), label (&node . pid) )
      } else if partner_contents . iter () . any ( |(partner, _)| partner == member ) {
        let leaving : Vec<String> = what_only_it_shows (member);
        format! ( " {} is a mirror of {}: it leaves the followed-and-followers folder of {}{}.",
                  label (member), label (&node . pid), label (&node . pid),
                  if leaving . is_empty () { String::new () }
                  else { format! ( ", and with it {} {} the mirrored-content folder",
                                   leaving . join (" and "),
                                   if leaving . len () == 1 { "leaves" } else { "leave" } ) } )
      } else { String::new () }};
    let hidden : Vec<&ID> = hides_after . iter ()
      . filter ( |member| ! disk_hides . contains (member) )
      . filter ( |member| ! deleted . contains (*member) )
      . collect ();
    let unhidden : Vec<&ID> = disk_hides . iter ()
      . filter ( |member| ! hides_after . contains (member) )
      . filter ( |member| ! deleted . contains (*member) )
      . collect ();
    for member in &hidden {
      let undo : String =
        if deleted_from_the_folder (&node . pid, member) {
          format! ( "{} If you moved {} into another view rather than deleting it, unhide it: open a mirror holding it in the followed-and-followers folder of {} for editing, and move {} out of the folder of what {} hides in that mirror.",
                    what_a_mirror_hidden_does (member),
                    label (member), label (&node . pid), label (member), label (&node . pid) )
        } else { String::new () };
      changes . push ( format! ( "Hides {} from {}{}.{}",
        label (member), follower_label (&node . pid), as_content_of (member), undo )); }
    for member in &unhidden {
      changes . push ( format! ( "Stops hiding {} from {}{}.",
        label (member), follower_label (&node . pid), as_content_of (member) )); }
    let Some (disk) = &on_disk else { continue; };
    if partner_contents . is_empty () { continue; }
    let contains_after : Vec<ID> = visible_members (&node . contains);
    let removed : Vec<ID> = visible_members (&disk . contains) . into_iter ()
      . filter ( |child| ! contains_after . contains (child) )
      . filter ( |child| ! deleted . contains (child) )
      . collect ();
    let all_content : HashSet<ID> = partner_contents . iter ()
      . flat_map ( |(_, content)| content . iter () . cloned () )
      . collect ();
    for child in &removed {
      let stands_for : Option<ID> = member_it_stands_for (
        graph, restriction, child, &all_content ) . map ( |member| key (&member) );
      let it_or = |member : &ID| -> String {
        if member == child { "it" . to_string () } else { label (member) } };
      let keepers : Vec<String> = // the owned notes keeping what it stands for after the save
        stands_for . as_ref ()
        . map ( |member| owned_notes_containing (
                  graph, config, restriction, member,
                  &[ node . pid . clone () ], Some (&after_save) ))
        . unwrap_or_default ()
        . iter () . map ( |keeper| label (keeper) ) . collect ();
      let placed_under : Vec<String> = // the followed-and-followers folder's members this save places the child under
        partner_contents . iter ()
        . filter ( |(partner, content_before)|
                   ! content_before . contains (child)
                   && contains_after_save . get (partner)
                      . is_some_and ( |content_after| content_after . contains (child) ))
        . map ( |(partner, _)| label (partner) )
        . collect ();
      let why : String = match stands_for {
        _ if ! placed_under . is_empty () => format! (
          "this save places it under {}", placed_under . join (" and ") ),
        None => format! (
          "it is no content of {}, nor a mirror of any",
          partner_contents . iter ()
            . map ( |(partner, _)| label (partner) )
            . collect::<Vec<String>> () . join (" or ") ),
        Some (member) if hidden . contains (&&member)
                         || deleted . contains (&member) => continue,
        Some (member) if hides_after . contains (&member) =>
          if member == *child { "it was hidden already" . to_string () }
          else { format! ("{}, which it stands for, was hidden already",
                         label (&member)) },
        Some (member) if contains_after . contains (&member) => format! (
          "{} still contains {}, which it stands for",
          label (&node . pid), label (&member) ),
        Some (member) if ! keepers . is_empty () => format! (
          "{} {} {}{}",
          keepers . join (" and "),
          if keepers . len () == 1 { "keeps" } else { "keep" },
          it_or (&member),
          if member == *child { "" } else { ", which it stands for" } ),
        Some (member) => format! (
          "this save shows {} under {}",
          it_or (&member), containers_of (&member) ), };
      nothings . push ( format! ( "Hides nothing: {} left {}, but {}.",
        label (child), label (&node . pid), why )); }}
  for MemberDeleted { note, member } in &gestures . hides {
    // A deletion from the mirrored-content folder that hid nothing,
    // since an owned note but the mirrors showing it keeps it.
    let (note, member) : (ID, ID) = (key (note), key (member));
    let Some (x) : Option<Graphnode> = graphnode_from_graph (graph, &note) else { continue; };
    let hides_after : Vec<ID> =
      match saved . iter () . find ( |node| node . pid == note ) . map ( |node| &node . hides ) {
        Some (MSV::Specified (hides)) => visible_members (hides),
        _ => visible_members (x . hides . or_default ()), };
    if hides_after . contains (&member) { continue; }
    let out_of_sight : Option<String> = // x hides or contains it by a record the restriction keeps out, so the gesture wrote nothing
      skgrepo_of_a_record_out_of_sight (x . hides . or_default (), &member, graph, restriction)
      . map ( |skgrepo| format! ( "which hides it already by a record in '{}', a skgrepo this view leaves out", skgrepo ))
      . or_else ( || skgrepo_of_a_record_out_of_sight (&x . contains, &member, graph, restriction)
        . map ( |skgrepo| format! ( "which contains it by a record in '{}', a skgrepo this view leaves out", skgrepo )) );
    if let Some (why) = out_of_sight {
      nothings . push ( format! ( "Hides nothing: {} left the mirrored-content folder of {}, {}.",
                                  label (&member), label (&note), why ));
      continue; }
    let mirrors_containing_it : Vec<ID> =
      follows_folder_members_shown (
        graph, restriction, &note, &visible_members (x . follows . or_default ()) )
      . into_iter ()
      . filter ( |mirror| graphnode_from_graph (graph, mirror)
                 . is_some_and ( |mirror| visible_members (&mirror . contains) . contains (&member) ))
      . collect ();
    let keepers : Vec<String> =
      owned_notes_containing (
        graph, config, restriction, &member, &mirrors_containing_it, Some (&after_save) )
      . iter () . map ( |keeper| label (keeper) ) . collect ();
    if keepers . is_empty () { continue; }
    nothings . push ( format! ( "Hides nothing: {} left the mirrored-content folder of {}, but {} {} it.",
      label (&member), label (&note), keepers . join (" and "),
      if keepers . len () == 1 { "keeps" } else { "keep" } )); }
  changes . extend (nothings);
  changes }
