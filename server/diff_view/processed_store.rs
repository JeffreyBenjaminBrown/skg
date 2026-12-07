//! The processed store: which change-forest leaves the user
//! has marked processed ('docs/diff-view.org',
//! "Marks, fingerprints and the store"). Each mark keeps the fingerprint of the change it
//! approved; a mark whose fingerprint no longer matches the current
//! change counts as absent. The store lives server-side, in the file
//! 'SkgConfig::processed_marks_path' names, rewritten after every
//! change.

use crate::diff_view::change_leaves::{ChangeLeaves, LeafKey};

use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::sync::atomic::{AtomicU64, Ordering};
use std::fs;
use std::io;
use std::path::{Path, PathBuf};

/// See the module comment.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct ProcessedStore {
  #[serde(with = "marks_as_list")]
  pub marks : HashMap<LeafKey, u64>, // the fingerprint each mark approved
  /// Changed by every change to 'marks', and distinct between stores
  /// (a process-wide counter): what the sets of the unprocessed buffers
  /// of the diff view are cached by ('prunedChangeView_sets_of_buffer').
  /// Not saved.
  #[serde(skip, default = "fresh_generation")]
  generation : u64,
}

static NEXT_GENERATION : AtomicU64 = AtomicU64::new (1);

fn fresh_generation () -> u64 {
  NEXT_GENERATION . fetch_add (1, Ordering::Relaxed) }

impl Default for ProcessedStore {
  fn default () -> ProcessedStore {
    ProcessedStore { marks : HashMap::new (), generation : fresh_generation () } }
}

/// Two stores are equal when they hold the same marks.
impl PartialEq for ProcessedStore {
  fn eq (&self, other : &ProcessedStore) -> bool {
    self . marks == other . marks } }
impl Eq for ProcessedStore {}

impl ProcessedStore {
  /// See the field's comment.
  pub fn generation (
    &self,
  ) -> u64 {
    self . generation }
  pub fn is_processed (
    &self,
    key         : &LeafKey,
    fingerprint : u64,
  ) -> bool {
    self . marks . get (key) == Some (&fingerprint) }

  pub fn mark (
    &mut self,
    key         : LeafKey,
    fingerprint : u64,
  ) {
    self . generation = fresh_generation ();
    self . marks . insert (key, fingerprint); }

  pub fn unmark (
    &mut self,
    key : &LeafKey,
  ) {
    self . generation = fresh_generation ();
    self . marks . remove (key); }

  /// Drop every mark whose leaf is not among 'leaves', as when the
  /// changes it approved were git-committed.
  pub fn drop_marks_of_vanished_leaves (
    &mut self,
    leaves : &ChangeLeaves,
  ) {
    self . generation = fresh_generation ();
    self . marks . retain ( |key, _| leaves . leaf (key) . is_some () ); }

  /// The store saved in 'marks_file', or, when that file is absent
  /// and 'old_marks_file' exists, the store saved there, which is
  /// then saved in 'marks_file' at once. The old file is left in
  /// place, so a server built before marks were called processed
  /// still finds it. When this goes is said at
  /// 'SkgConfig::old_readiness_marks_path'.
  pub fn load_or_take_over_old_file (
    marks_file     : &Path,
    old_marks_file : Option<PathBuf>,
  ) -> ProcessedStore {
    match old_marks_file {
      Some (old) if ! marks_file . exists () && old . exists () => {
        let store : ProcessedStore = ProcessedStore::load (&old);
        if let Err (e) = store . save (marks_file) {
          tracing::warn! (
            "The processed marks read from {} were not written to {}: {}",
            old . display (), marks_file . display (), e ); }
        store },
      _ => ProcessedStore::load (marks_file), }}

  /// The store saved in 'marks_file'. A missing or unreadable file
  /// means an empty store.
  pub fn load (
    marks_file : &Path,
  ) -> ProcessedStore {
    fs::read_to_string (marks_file)
      . ok ()
      . and_then ( |text| serde_json::from_str (&text) . ok () )
      . unwrap_or_default () }

  pub fn save (
    &self,
    marks_file : &Path,
  ) -> io::Result<()> {
    let text : String =
      serde_json::to_string_pretty (self)
      . map_err ( |e| io::Error::new (io::ErrorKind::InvalidData, e) ) ?;
    fs::write (marks_file, text) }
}

/// JSON object keys must be strings, so the marks are stored as a
/// list of '{ "leaf": ..., "fingerprint": ... }' entries.
mod marks_as_list {
  use crate::diff_view::change_leaves::LeafKey;

  use serde::{Deserialize, Deserializer, Serialize, Serializer};
  use std::collections::HashMap;

  #[derive(Serialize, Deserialize)]
  struct Mark {
    leaf        : LeafKey,
    fingerprint : u64,
  }

  pub fn serialize<S : Serializer> (
    marks      : &HashMap<LeafKey, u64>,
    serializer : S,
  ) -> Result<S::Ok, S::Error> {
    let mut list : Vec<Mark> =
      marks . iter ()
      . map ( |(leaf, fingerprint)| Mark {
        leaf : leaf . clone (), fingerprint : *fingerprint } )
      . collect ();
    list . sort_by_key ( |mark|
      serde_json::to_string (&mark . leaf) . unwrap_or_default () );
    list . serialize (serializer) }

  pub fn deserialize<'de, D : Deserializer<'de>> (
    deserializer : D,
  ) -> Result<HashMap<LeafKey, u64>, D::Error> {
    let list : Vec<Mark> = Vec::deserialize (deserializer) ?;
    Ok ( list . into_iter ()
         . map ( |mark| (mark . leaf, mark . fingerprint) )
         . collect () ) }
}

#[cfg(test)]
#[allow(non_snake_case)]
#[path = "../../tests/unit/processed_store.rs"]
mod tests;
