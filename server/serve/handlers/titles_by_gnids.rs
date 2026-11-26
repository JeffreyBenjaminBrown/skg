//! The "titles by ids" request: the title of each ID, from Tantivy,
//! and for a node the diff view shows as deleted or added, from the
//! git diff; for a note that follows its title, what it reads as
//! through its fork chain ('text_of_note_under').

use crate::dbs::in_rust_graph::relation_accessors::GnidPresence;
use crate::dbs::tantivy::{title_and_skgrepo_by_gnid, titles_by_gnids};
use crate::dbs::in_rust_graph::InRustGraph;
use crate::followed_text::title_of_note_under;
use crate::telescope::text_release::{
  TextReleaseDecision,
  approved_overPrivateText_pids_from_request,
  challenge_response,
  decide_for_overPrivateText_pids,
  with_the_pids_they_read_through};
use crate::git_ops::diff::compute_diff_for_every_skgrepo;
use crate::serve::protocol::TcpToClient;
use crate::serve::util::{send_response_with_length_prefix, tag_text_response};
use crate::sexp_string::quote_sexp_string;
use crate::skgrepo_sets::SkgrepoRestriction;
use crate::types::disk_home::home_from_disk;
use crate::types::git::SkgrepoDiff;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName, TantivyIndex};
use crate::types::sexp::extract_string_list_from_sexp;

use sexp::Sexp;
use std::collections::{HashMap, HashSet};
use std::net::TcpStream;

/// Handle a "titles by ids" request from Emacs.
/// Parses the ID list, performs a bulk Tantivy lookup, supplements
/// deleted-node titles from git diff data when needed,
/// and returns an alist of (id . title) pairs.
pub fn handle_titles_by_gnids_request (
  stream            : &mut TcpStream,
  request           : &str,
  graph             : &InRustGraph,
  tantivy_index     : &TantivyIndex,
  config            : &SkgConfig,
) {
  let restriction : SkgrepoRestriction =
    SkgrepoRestriction::unrestricted (config);
  handle_titles_by_gnids_request_with_skgrepo_set (
    stream, request, tantivy_index, config,
    &restriction, graph ) }

pub fn handle_titles_by_gnids_request_with_skgrepo_set (
  stream            : &mut TcpStream,
  request           : &str,
  tantivy_index     : &TantivyIndex,
  config            : &SkgConfig,
  restriction       : &SkgrepoRestriction,
  graph             : &InRustGraph,
) {
  let gnids : Vec<ID> =
    match requested_gnids_else_logged_error (request) {
      Ok (gnids) => gnids,
      Err (error) => {
        send_error_response (stream, &error);
        return; } };
  let mut title_map : HashMap<ID, String> =
    titles_by_gnids (tantivy_index, &gnids);
  read_followed_titles_through_their_fork_chains (
    &mut title_map, &gnids, graph, restriction );
  let skgrepo_diffs : Option<HashMap<SkgrepoName, SkgrepoDiff>> =
    if title_map . len () < gnids . len () {
      Some (compute_diff_for_every_skgrepo (config))
    } else { None };
  if let Some (skgrepo_diffs) = &skgrepo_diffs {
    add_addedNode_titles_by_gnids (
      &mut title_map, &gnids, skgrepo_diffs );
    add_deleted_node_titles_by_gnids (
      &mut title_map, &gnids, skgrepo_diffs ); }
  retain_titles_the_restriction_shows (
    &mut title_map, graph, tantivy_index, config, restriction );
  let overPrivateText_pids : Vec<ID> =
    overPrivateText_pids_requested (graph, &gnids, &skgrepo_diffs, restriction);
  let release = decide_for_overPrivateText_pids (
    "titles-by-ids", restriction, overPrivateText_pids,
    &approved_overPrivateText_pids_from_request (request) );
  if matches! (release, TextReleaseDecision::Challenge { .. }) {
    send_response_with_length_prefix (
      stream, &challenge_response (&release) . unwrap () );
    return; }
  let warnings : Vec<String> = match release {
    TextReleaseDecision::AllowWithWarning { warning } => vec! [warning],
    _ => Vec::new (), };
  send_response_with_length_prefix (
    stream, &titles_by_ids_response (&title_map, &warnings) ); }

/// The IDs a request asks titles for; else the error to send, which
/// is logged first.
fn requested_gnids_else_logged_error (
  request : &str,
) -> Result<Vec<ID>, String> {
  let parsed : Sexp =
    match sexp::parse (request) {
      Ok (s) => s,
      Err (e) => {
        tracing::error! (
          "titles_by_ids: failed to parse request: {}", e );
        return Err ( format! (
          "Failed to parse request: {}", e )); } };
  let id_strings : Vec<String> =
    match extract_string_list_from_sexp (&parsed, "ids") {
      Ok (gnids) => gnids,
      Err (e) => {
        tracing::error! (
          "titles_by_ids: failed to extract ids: {}", e );
        return Err ( format! (
          "Failed to extract ids: {}", e )); } };
  Ok ( id_strings . into_iter ()
       . map (ID)
       . collect () ) }

/// Keep only the titles of nodes the skgrepo restriction shows.
fn retain_titles_the_restriction_shows (
  title_map     : &mut HashMap<ID, String>,
  graph         : &InRustGraph,
  tantivy_index : &TantivyIndex,
  config        : &SkgConfig,
  restriction   : &SkgrepoRestriction,
) {
  title_map . retain ( |gnid, _| {
    restriction . is_unrestricted () // a gnid no store resolves (a deleted node's) keeps its title
    || match graph . gnid_presence_gated (gnid, restriction) {
         GnidPresence::Present    => true,
         GnidPresence::Restricted => false,
         GnidPresence::Absent     => // the graph lacks it: the other stores' home
           title_and_skgrepo_by_gnid (tantivy_index, gnid)
           . map (|(_, skgrepo)| skgrepo)
           . or_else (|| home_from_disk (gnid, config))
           . is_some_and ( |home| ! SkgrepoRestriction::node_is_restricted (
             restriction, &home )), }} ); }

/// The title of each of 'gnids' whose node follows its title is what
/// it reads as under 'restriction' ('title_of_note_under'), not the
/// empty string the search index holds for it. Every other title stays
/// as the search index gave it.
fn read_followed_titles_through_their_fork_chains (
  title_map   : &mut HashMap<ID, String>,
  gnids       : &[ID],
  graph       : &InRustGraph,
  restriction : &SkgrepoRestriction,
) {
  for gnid in gnids {
    let follows_its_title : bool =
      graph . pid_of (gnid) . and_then ( |pid| graph . get (&pid) )
      . is_some_and ( |node| node . followed_fields . title );
    if ! follows_its_title { continue; }
    if let Some (read) = title_of_note_under (graph, gnid, Some (restriction)) {
      title_map . insert ( gnid . clone (), read ); }}}

/// The pids of the overPrivateText nodes among those requested, and
/// among the pids their fork chains read through under 'restriction'
/// ('with_the_pids_they_read_through'): in the graph, then among the
/// nodes the git diff shows added or deleted, when it was read.
fn overPrivateText_pids_requested (
  graph         : &InRustGraph,
  gnids         : &[ID],
  skgrepo_diffs : &Option<HashMap<SkgrepoName, SkgrepoDiff>>,
  restriction   : &SkgrepoRestriction,
) -> Vec<ID> {
  let requested : HashSet<ID> = gnids . iter () . cloned () . collect ();
  let mut overPrivateText_pids : Vec<ID> =
    with_the_pids_they_read_through (gnids, graph, restriction) . iter ()
    . filter_map ( |gnid| graph . pid_of (gnid) )
    . filter ( |pid| graph . get (pid)
      . map ( |node| node . overPrivateText_telescope )
      . unwrap_or (false) )
    . collect ();
  if let Some (skgrepo_diffs) = skgrepo_diffs {
    for skgrepo_diff in skgrepo_diffs . values () {
      for node in skgrepo_diff . added_nodes . values ()
        . chain (skgrepo_diff . deleted_nodes . values ()) {
        if node . overPrivateText_telescope
           && node . all_gnids () . any ( |gnid| requested . contains (gnid) ) {
          overPrivateText_pids . push (node . pid . clone ()); }}}}
  overPrivateText_pids }

/// The 'titles-by-ids' answer: an alist of (id . title) pairs, and
/// the warnings.
fn titles_by_ids_response (
  title_map : &HashMap<ID, String>,
  warnings  : &[String],
) -> String {
  let content_pairs : Vec<String> =
    title_map . iter ()
    . map ( |(gnid, title)|
      format! (
        "({} . {})",
        quote_sexp_string (gnid . as_str ()),
        quote_sexp_string (title)) )
    . collect ();
  format! (
    "((response-type {}) (content ({})) (warnings ({})))",
    TcpToClient::TitlesByIds . repr_in_client (),
    content_pairs . join (" "),
    warnings . iter ()
    . map ( |warning| quote_sexp_string (warning) )
    . collect::<Vec<String>> () . join (" ") ) }

pub fn add_deleted_node_titles_by_gnids (
  title_map     : &mut HashMap<ID, String>,
  gnids           : &[ID],
  skgrepo_diffs : &HashMap<SkgrepoName, SkgrepoDiff>,
) {
  let requested_gnids : HashSet<ID> =
    gnids . iter () . cloned () . collect ();
  for skgrepo_diff in skgrepo_diffs . values () {
    for node in skgrepo_diff . deleted_nodes . values () {
      for gnid in node . all_gnids () {
        if requested_gnids . contains (gnid) {
          title_map
            . entry (gnid . clone ())
            . or_insert_with (|| node . title . clone ()); }}} }}

pub fn add_addedNode_titles_by_gnids (
  title_map     : &mut HashMap<ID, String>,
  gnids           : &[ID],
  skgrepo_diffs : &HashMap<SkgrepoName, SkgrepoDiff>,
) {
  let requested_gnids : HashSet<ID> =
    gnids . iter () . cloned () . collect ();
  for skgrepo_diff in skgrepo_diffs . values () {
    for node in skgrepo_diff . added_nodes . values () {
      for gnid in node . all_gnids () {
        if requested_gnids . contains (gnid) {
          title_map
            . entry (gnid . clone ())
            . or_insert_with (|| node . title . clone ()); }}} }}

fn send_error_response (
  stream : &mut TcpStream,
  msg    : &str,
) {
  send_response_with_length_prefix (
    stream, & tag_text_response (TcpToClient::Error, msg) ); }
