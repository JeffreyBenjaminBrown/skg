//! Each document's filename: its root's title made safe
//! ('filename_base') and a suffix of the root's ID that no other
//! document's name has taken ('assign_filenames', 'id_suffixes'). A
//! root that follows its title is named after the unreachable-text
//! placeholder, as its heading is.

use super::{Document, VaultIndex};
use crate::consts::UNREACHABLE_FOLLOWED_TITLE;
use crate::types::links::replace_each_link_with_its_label;
use crate::types::misc::ID;
use crate::types::nodes::complete::FollowedField;
use crate::types::nodes::fs::GraphnodeOnDisk;

use std::collections::HashSet;

/// Filenames are cut near this many characters, before the ID suffix.
const FILENAME_TITLE_CHARS : usize = 80;
/// And to at most this many bytes, so that a name stays under the
/// 255-byte limit of Linux and macOS.
const FILENAME_TITLE_BYTES : usize = 200;

pub(super) fn assign_filenames (
  documents : &mut [Document],
  index     : &VaultIndex,
) {
  let mut taken : HashSet<String> = HashSet::new (); // lowercased
  for document in documents . iter_mut () {
    let root : &GraphnodeOnDisk = index . by_pid [&document . root];
    let title : &str = root . title . as_deref ()
      . unwrap_or (
        if root . follows . contains (&FollowedField::Title) {
          UNREACHABLE_FOLLOWED_TITLE }
        else { "section" } );
    let base : String = filename_base (title);
    let stem : String = id_suffixes (&document . root) . into_iter ()
      . map ( |suffix| format! ("{} ({})", base, suffix) )
      . find ( |stem| ! taken . contains (&stem . to_lowercase ()) )
      . expect ("the last suffix is the whole ID in hex, unique");
    taken . insert (stem . to_lowercase ());
    document . stem = stem; }}

/// A title made safe as a filename: links reduced to their labels,
/// characters that Windows, macOS or Obsidian's links refuse replaced,
/// cut at a word near 'FILENAME_TITLE_CHARS'.
pub fn filename_base (
  title : &str,
) -> String {
  let plain : String = replace_each_link_with_its_label (title);
  let replaced : String = plain . chars ()
    . map ( |c| if c . is_control () || "*\"\\/<>:|?#^[]%`" . contains (c) { ' ' }
                else { c } )
    . collect ();
  let collapsed : String = replaced . split_whitespace () . collect::<Vec<&str>> () . join (" ");
  let trimmed : &str = collapsed . trim_start_matches ( |c| c == '.' || c == ' ' );
  let cut : String = cut_at_word (trimmed, FILENAME_TITLE_CHARS, FILENAME_TITLE_BYTES);
  let cut : &str = cut . trim_end_matches ( |c| c == '.' || c == ' ' );
  if cut . is_empty () { "untitled" . to_string () }
  else { cut . to_string () }}

fn cut_at_word (
  text      : &str,
  max_chars : usize,
  max_bytes : usize,
) -> String {
  let mut end : usize = 0; // a byte offset
  for (count, (offset, c)) in text . char_indices () . enumerate () {
    if count >= max_chars || offset + c . len_utf8 () > max_bytes {
      let head : &str = &text [.. end];
      return match head . rfind (' ') {
        Some (space) if space >= end / 2 => head [.. space] . to_string (),
        _ => head . to_string (), }; }
    end = offset + c . len_utf8 (); }
  text . to_string () }

/// Suffixes to try, shortest first: the ID's first 8, 12, 16 ... letters
/// and digits, lowercased, then the whole ID in hex.
pub(super) fn id_suffixes (
  pid : &ID,
) -> Vec<String> {
  let alnum : String = pid . as_str () . chars ()
    . filter ( |c| c . is_ascii_alphanumeric () )
    . map ( |c| c . to_ascii_lowercase () )
    . collect ();
  let mut out : Vec<String> = Vec::new ();
  let mut length : usize = 8;
  while length < alnum . len () {
    out . push (alnum [.. length] . to_string ());
    length += 4; }
  if ! alnum . is_empty () { out . push (alnum . clone ()); }
  out . push ( pid . as_str () . bytes () . map ( |b| format! ("{:02x}", b) ) . collect () );
  out }
