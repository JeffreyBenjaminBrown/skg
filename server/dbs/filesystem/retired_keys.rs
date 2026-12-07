//! The '.skg' keys retired in November and December 2026, which a
//! server refuses to read.
//!
//! In December 2026 'forks' became 'follows' ("follower follows
//! followee"), and the 'follows' of before, the fields a note echoes,
//! became 'echoes'. A file holding 'forks' is of before that change,
//! and its 'follows', if any, means 'echoes'; so it is refused whole,
//! and 'tools/migrate-follows-2026-12/migrate.py' rewrites it. So is
//! a file whose 'follows' lists only 'title' and 'body' ('OLD_FOLLOWS'):
//! a section that echoed, whose 'forks' stood in another section.
//!
//! 'subscribesTo' and 'overrides' became one key, 'forks', and
//! 'hidesFromSubs' became 'hides' (as did the October 2026 names of
//! the first two, 'subscribes_to' and 'overrides_view_of').
//! 'GraphnodeOnDisk' has no fields for them, and serde would
//! drop an unknown key silently; the next save of the section would
//! then erase it. So a worktree file holding one is unreadable, and a
//! git tree holding one is refused. The one-time tool
//! 'tools/migrate-forks-2026-11/migrate.py' rewrites old files; its
//! README.org says how to run it. This check stays until every
//! skgrepo is migrated.
//!
//! A server set to the keys of before December 2026
//! ('server/types/nodes/keys_before_december_2026.rs') reads 'forks'
//! and the old 'follows', and refuses 'echoes' instead ('ECHOES'),
//! a key of after.

use std::error::Error;
use std::fmt;
use std::path::PathBuf;

use crate::types::nodes::keys_before_december_2026;

pub const RETIRED_SKG_KEYS : [&str; 6] = [
  "subscribesTo", "overrides", "hidesFromSubs",
  "subscribes_to", "overrides_view_of", "forks" ];

/// How a file of before December 2026 shows itself without 'forks':
/// its 'follows' lists only 'title' and 'body', the fields it echoed
/// (a section of a note whose 'forks' stood in another skgrepo's
/// section). Read as of today, those would be the IDs it follows.
pub const OLD_FOLLOWS : &str = "follows (listing title or body)";

/// The keys retired in December 2026.
pub const DECEMBER_2026_KEYS : [&str; 2] = [ "forks", OLD_FOLLOWS ];

/// The key of after December 2026 that a server set to the keys of
/// before refuses.
pub const ECHOES : &str = "echoes";

pub const FOLLOWS_MIGRATION_TOOL : &str =
  "tools/migrate-follows-2026-12/migrate.py";

pub const FORKS_MIGRATION_TOOL : &str =
  "tools/migrate-forks-2026-11/migrate.py";

/// The October 2026 keys, which 'FORKS_MIGRATION_TOOL' refuses: the
/// October tool renames them first.
pub const OCTOBER_2026_KEYS : [&str; 2] = [ "subscribes_to", "overrides_view_of" ];

pub const OCTOBER_2026_MIGRATION_TOOL : &str =
  "tools/migrate-skg-keys-2026-10/migrate.py";

/// The tool, or tools in order, that rewrite a file holding 'keys':
/// the November one, after the October one where an October key is
/// among them.
/// Why a server set to the keys of before December 2026 refuses
/// 'ECHOES', and what to do.
pub const ECHOES_REFUSED : &str =
  "'echoes' is a key of after December 2026, and this server's skgconfig.toml sets 'keys_before_december_2026', so it reads the keys of before: migrate every skgrepo it reads (tools/migrate-follows-2026-12/migrate.py, then commit each), then remove that line from skgconfig.toml";

/// When KEYS were retired, as a clause: 'forks' in December 2026,
/// the others in November.
pub fn retired_when (
  keys : &[&str],
) -> &'static str {
  let december : bool = keys . iter () . any ( |key| DECEMBER_2026_KEYS . contains (key) );
  let november : bool = keys . iter () . any ( |key| ! DECEMBER_2026_KEYS . contains (key) );
  match (november, december) {
    (true, true)  => "these keys were retired in November and December 2026",
    (false, true) => "these keys were retired in December 2026",
    _             => "these keys were retired in November 2026" }}

pub fn migration_tools_for (
  keys : &[&str],
) -> String {
  let november : bool = keys . iter () . any ( |key| ! DECEMBER_2026_KEYS . contains (key) );
  let mut tools : Vec<&str> = Vec::new ();
  if keys . iter () . any ( |key| OCTOBER_2026_KEYS . contains (key) ) {
    tools . push (OCTOBER_2026_MIGRATION_TOOL); }
  if november { tools . push (FORKS_MIGRATION_TOOL); }
  tools . push (FOLLOWS_MIGRATION_TOOL);
  tools . join (", then ") }

/// The retired keys among the top-level keys of 'yaml', in
/// 'RETIRED_SKG_KEYS' order; empty when it holds none, or does not
/// parse (whose error the ordinary read reports). Parses only a text
/// that contains a retired key's name somewhere. Set to the keys of
/// before December 2026 ('keys_before_december_2026'), it holds those
/// keys unretired, and 'ECHOES' retired.
pub fn retired_keys_held (
  yaml : &str,
) -> Vec<&'static str> {
  let old_keys : bool = keys_before_december_2026::on ();
  if ! RETIRED_SKG_KEYS . iter () . any ( |key| yaml . contains (key) )
     && ! yaml . contains ("follows")
     && ! ( old_keys && yaml . contains (ECHOES) ) {
    return Vec::new (); }
  let Ok (yaml_serde::Value::Mapping (mapping)) =
    yaml_serde::from_str::<yaml_serde::Value> (yaml)
    else { return Vec::new (); };
  let mut held : Vec<&'static str> = RETIRED_SKG_KEYS . into_iter ()
    . filter ( |key| mapping . contains_key (*key) )
    . filter ( |key| ! ( old_keys && DECEMBER_2026_KEYS . contains (key) ))
    . collect ();
  if old_keys {
    if mapping . contains_key (ECHOES) {
      held . push (ECHOES); } }
  else if lists_only_fields ( mapping . get ("follows") ) {
    held . push (OLD_FOLLOWS); }
  held }

/// Whether 'value' is a nonempty list of nothing but 'title' and
/// 'body'.
fn lists_only_fields (
  value : Option<&yaml_serde::Value>,
) -> bool {
  let Some (yaml_serde::Value::Sequence (items)) = value
    else { return false; };
  ! items . is_empty ()
    && items . iter () . all ( |item| matches! (
         item . as_str (), Some ("title") | Some ("body") )) }

/// Files that hold retired keys, each with the keys it holds, sorted
/// by path. Carried inside an 'io::Error' by the worktree reads, so
/// that a reader of a whole folder can name every such file.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RetiredKeysInFiles {
  pub files : Vec<(PathBuf, Vec<&'static str>)>,
}

impl RetiredKeysInFiles {
  pub fn into_io_error (
    mut self,
  ) -> std::io::Error {
    self . files . sort ();
    std::io::Error::new ( std::io::ErrorKind::InvalidData, self ) }

  /// The 'RetiredKeysInFiles' an 'io::Error' carries, if it carries one.
  pub fn carried_by (
    error : &std::io::Error,
  ) -> Option<&RetiredKeysInFiles> {
    error . get_ref ()
      . and_then ( |inner| inner . downcast_ref::<RetiredKeysInFiles> () ) }
}

impl fmt::Display for RetiredKeysInFiles {
  fn fmt (
    &self,
    f : &mut fmt::Formatter<'_>,
  ) -> fmt::Result {
    let files : Vec<String> = self . files . iter ()
      . map ( |(path, keys)| format! (
        "{} (holds {})", path . display (), quoted_keys (keys) ))
      . collect ();
    let keys : Vec<&str> = self . files . iter ()
      . flat_map ( |(_, keys)| keys . iter () . copied () )
      . collect ();
    write! ( f, "{}; {}",
             files . join ("; "),
             what_to_do_about_retired_keys (None, &keys) ) }
}

impl Error for RetiredKeysInFiles {}

/// "'subscribesTo', 'overrides'"
pub fn quoted_keys (
  keys : &[&str],
) -> String {
  keys . iter ()
    . map ( |key| format! ("'{}'", key) )
    . collect::<Vec<String>> ()
    . join (", ") }

/// What to do about a file holding the retired 'keys': its skgrepo's
/// owner migrates it ('migration_tools_for'). 'owned' says whose
/// skgrepo it is, when known.
pub fn what_to_do_about_retired_keys (
  owned : Option<bool>,
  keys  : &[&str],
) -> String {
  if keys . contains (&ECHOES) {
    return ECHOES_REFUSED . to_string (); }
  let retired : &str = retired_when (keys);
  let tools : String = migration_tools_for (keys);
  let until_then : &str =
    if keys . iter () . all ( |key| DECEMBER_2026_KEYS . contains (key) ) {
      UNTIL_MIGRATED }
    else { "" };
  let advice : String = match owned {
    Some (true) => format! (
      "{}: run {} over your skgrepos (see the README.org beside each tool), then commit each",
      retired, tools ),
    Some (false) => format! (
      "{}: this skgrepo's owner should run {} over their skgrepos; until they have, you may remove it from skgconfig.toml",
      retired, tools ),
    None => format! (
      "{}: the skgrepo's owner should run {} (see the README.org beside each tool), or, for a foreign skgrepo, you may remove it from skgconfig.toml until its owner has",
      retired, tools ), };
  advice + until_then }

/// What a server can do about the keys of December 2026 alone until
/// every skgrepo it reads is migrated.
pub const UNTIL_MIGRATED : &str =
  ". Until then, 'keys_before_december_2026 = true' in skgconfig.toml makes the server read and write the old keys";

#[cfg(test)]
#[path = "../../../tests/unit/retired_keys.rs"]
mod tests;
