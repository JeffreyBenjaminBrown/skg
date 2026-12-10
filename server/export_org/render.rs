//! Rendering: one root's events as the text of its file
//! ('render_root'), its links rewritten to reach their homes.

use super::{BROKEN_LINK_SINK_ID, ExportGraph};
use super::discover::ExportRoot;
use super::events::{Ev, EvKind};
use super::homes::{
  Home, anchor_text, link_uses_pid_as_custom_id, org_link_for_home,
  own_custom_id};
use crate::types::misc::ID;
use crate::types::nodes::complete::Graphnode;
use crate::types::links::org_literal_ranges::org_literal_ranges;
use crate::types::links::links_with_wrapped_labels_and_ranges_from_text;

use std::collections::{HashMap, HashSet};
use std::ops::Range;

/// PIDs that some rendered link addresses by CUSTOM_ID. Only their
/// headlines get a ':CUSTOM_ID:' drawer. Mirrors what 'render_root'
/// emits: links in titles and bodies of Normal events and titles of
/// TitleOnly ones (broken ones going to the sink), and LinkLeaf
/// headlines.
pub(super) fn custom_id_link_targets (
  root_events  : &[(&ExportRoot, Vec<Ev>)],
  homes        : &HashMap<ID, Home>,
  graph        : &ExportGraph,
) -> HashSet<ID> {
  let by_pid : &HashMap<ID, &Graphnode> = &graph . by_pid;
  let sink_pid : ID = ID::from (BROKEN_LINK_SINK_ID);
  let mut targets : HashSet<ID> = HashSet::new ();
  for (root, events) in root_events {
    let mut linked : Vec<ID> = Vec::new ();
    for ev in events {
      match ev . kind {
        EvKind::LinkLeaf => linked . push (ev . pid . clone ()),
        EvKind::Normal | EvKind::TitleOnly => {
          let Some (node) = by_pid . get (&ev . pid) else { continue; };
          let title_is_shown : bool =
            root . root_headline || ev . pid != root . root_pid;
          let body_is_shown : bool = matches! (ev . kind, EvKind::Normal);
          let texts : [&str; 2] = [
            if title_is_shown { graph . title_shown (node) } else { "" },
            if body_is_shown { graph . body_shown (node) . unwrap_or ("") }
            else { "" } ];
          for text in texts {
            for (_, link) in
              links_with_wrapped_labels_and_ranges_from_text (text) {
              let pid : ID = graph . resolve_pid (&link . gnid);
              linked . push (
                if homes . contains_key (&pid) { pid }
                else { sink_pid . clone () } ); }} }, }}
    for pid in linked {
      if let Some (home) = homes . get (&pid) {
        let drawer_declares_it : bool = by_pid . get (&pid)
          . is_some_and ( |node| own_custom_id (graph, node) . is_some () );
        if link_uses_pid_as_custom_id (home, &root . target, &pid)
           && ! drawer_declares_it {
          targets . insert (pid); }}}}
  targets }

pub(super) fn render_root (
  root         : &ExportRoot,
  events       : &[Ev],
  homes        : &HashMap<ID, Home>,
  custom_id_targets : &HashSet<ID>,
  graph        : &ExportGraph,
  broken       : &mut usize,
  warnings     : &mut Vec<String>,
) -> String {
  let target : &str = &root . target;
  let mut out : String = String::new ();
  for ev in events {
    let node : &Graphnode = match graph . by_pid . get (&ev . pid) {
      Some (n) => n,
      None     => continue, };
    let depth : usize = // the root, at depth 1, may have no headline
      if root . root_headline { ev . depth } else { ev . depth - 1 };
    let stars : String = "*" . repeat (depth);
    let label : String = anchor_text (graph, node);
    match ev . kind {
      EvKind::LinkLeaf => {
        let link : String = match homes . get (&ev . pid) {
          Some (home) => org_link_for_home (home, target, &label),
          None        => label, }; // unreachable: link-leaf targets are homed
        out . push_str ( & format! ("{} {}\n", stars, link) ); },
      EvKind::TitleOnly => { // never the root, so never at depth 0
        let headline : String =
          rewrite_links ( graph . title_shown (node), target, homes,
                          graph, broken, warnings );
        out . push_str ( & format! (
          "{} {}\n", stars, headline . trim_end () ) ); },
      EvKind::Normal => {
        if depth > 0 {
          let headline : String = // keeps its links, rewritten like body links
            rewrite_links ( graph . title_shown (node), target, homes,
                            graph, broken, warnings );
          out . push_str ( & format! ( // leading spaces, as in "*   x", are kept
            "{} {}\n", stars, headline . trim_end () ) );
          if custom_id_targets . contains (&node . pid) {
            out . push_str ( & format! (
              ":PROPERTIES:\n:CUSTOM_ID: {}\n:END:\n", node . pid ) ); }}
        if let Some (body) = graph . body_shown (node) {
          if ! body . trim () . is_empty () {
            let body : String = defuse_headline_lines (
              & rewrite_links ( body, target, homes,
                                graph, broken, warnings ));
            out . push_str ( body . trim_end_matches ('\n') );
            out . push ('\n'); }} }, }}
  out }

/// Rewrite every `[[id:UID][label]]` in `text` to a relative org
/// link, resolving UID to its export home (or the broken-link sink).
fn rewrite_links (
  text           : &str,
  current_target : &str,
  homes          : &HashMap<ID, Home>,
  graph          : &ExportGraph,
  broken         : &mut usize,
  warnings       : &mut Vec<String>,
) -> String {
  let sink_pid : ID = ID::from (BROKEN_LINK_SINK_ID);
  let mut out : String = String::new ();
  let mut copied_up_to : usize = 0;
  for (range, link) in links_with_wrapped_labels_and_ranges_from_text (text) {
    out . push_str (&text [copied_up_to .. range . start]);
    copied_up_to = range . end;
    let label : &str = &link . label;
    let pid : ID = graph . resolve_pid (&link . gnid);
    out . push_str (& match homes . get (&pid) {
      Some (home) => org_link_for_home (home, current_target, label),
      None => {
        *broken += 1;
        match homes . get (&sink_pid) {
          Some (sink) =>
            org_link_for_home (sink, current_target, label),
          None => {
            warnings . push ( format! (
              "broken link to {} ({:?}): not exported under this \
               skgrepo restriction, and the broken-link note is not either; \
               emitting the label as plain text",
              pid, label ) );
            label . to_string () }, }}, } ); }
  out . push_str (&text [copied_up_to ..]);
  out }

/// A body line that Org would read as a headline ('*'s then a space)
/// would split the exported document. Inside a '#+begin_' block, Org's
/// own comma escape hides it; elsewhere, two leading spaces make it a
/// list item (for '* ') or plain text.
fn defuse_headline_lines (
  body : &str,
) -> String {
  let org_blocks : Vec<Range<usize>> = org_literal_ranges (body)
    . into_iter ()
    . filter ( |range| body [range . clone ()] . trim_start ()
                       . to_ascii_lowercase () . starts_with ("#+begin_") )
    . collect ();
  let mut out : String = String::new ();
  let mut line_start : usize = 0;
  for line in body . split_inclusive ('\n') {
    let looks_like_headline : bool = {
      let stars : usize = line . bytes () . take_while (|b| *b == b'*') . count ();
      stars > 0 && line [stars ..] . starts_with (' ') };
    if looks_like_headline {
      let in_org_block : bool = org_blocks . iter ()
        . any ( |range| range . start < line_start && line_start < range . end );
      out . push_str (if in_org_block { "," } else { "  " }); }
    out . push_str (line);
    line_start += line . len (); }
  out }
