//! The '.skg' keys of before December 2026, for skgrepos not yet
//! migrated.
//!
//! In December 2026 'forks' became 'follows', and the 'follows' of
//! before (the fields a note echoes) became 'echoes'
//! ('server/dbs/filesystem/retired_keys.rs'). A server whose
//! skgconfig.toml sets 'keys_before_december_2026 = true' reads and
//! writes every '.skg' file in the old keys: it reads a top-level
//! 'follows:' line as 'echoes:' and a 'forks:' line as 'follows:', and
//! writes them back the same way, so a skgrepo of before can be edited
//! and committed with today's code before it is migrated
//! ('tools/migrate-follows-2026-12/'). Such a server refuses a file
//! holding 'echoes', which is of after. Only those two keys differ; the
//! rename touches whole key lines, as the migration tool does, and no
//! other byte.
//!
//! The setting is the process's, set once when the config is read
//! ('config_from_file_before_checking_paths'), since a file is read in
//! many places that hold no config.

use std::borrow::Cow;
use std::sync::atomic::{AtomicBool, Ordering};

static ON : AtomicBool = AtomicBool::new (false);

/// Whether this process reads and writes the old keys.
pub fn on () -> bool {
  ON . load (Ordering::Relaxed) }

pub fn set (
  on : bool,
) {
  ON . store (on, Ordering::Relaxed); }

/// Each old key, with the key it is read as.
const READ_AS : [(&str, &str); 2] =
  [ ("follows", "echoes"), ("forks", "follows") ];

/// 'text', a '.skg' file, in today's keys: itself unless the old keys
/// are on.
pub fn read (
  text : &str,
) -> Cow<'_, str> {
  if ! on () { return Cow::Borrowed (text); }
  renamed_key_lines (text, &READ_AS) }

/// The key a '.skg' file spells today's top-level 'key' as.
pub fn written_key (
  key : &str,
) -> &str {
  if ! on () { return key; }
  READ_AS . iter ()
    . find ( |(_, new)| *new == key )
    . map ( |(old, _)| *old )
    . unwrap_or (key) }

/// 'text' with each line that opens a top-level key renamed by
/// 'pairs', each (FROM, TO). A line is renamed by the first pair whose
/// key it opens.
fn renamed_key_lines<'a> (
  text  : &'a str,
  pairs : &[(&str, &str)],
) -> Cow<'a, str> {
  let renamed_line = |line : &str| -> Option<String> {
    pairs . iter () . find_map ( |(from, to)| {
      line . strip_prefix (from)
        . filter ( |rest| rest . starts_with (':') )
        . map ( |rest| format! ("{}{}", to, rest) ) } ) };
  if ! text . split ('\n') . any ( |line| renamed_line (line) . is_some () ) {
    return Cow::Borrowed (text); }
  Cow::Owned (
    text . split ('\n')
      . map ( |line| renamed_line (line)
              . unwrap_or_else ( || line . to_string () ))
      . collect::<Vec<String>> ()
      . join ("\n") ) }

#[cfg(test)]
#[path = "../../../tests/unit/keys_before_december_2026.rs"]
mod tests;
