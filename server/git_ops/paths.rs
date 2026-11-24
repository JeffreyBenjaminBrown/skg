//! Where a skgrepo's '.skg' files are in its gitrepo: a path relative
//! to the gitrepo's root ('path_relative_to_gitrepo'), the skgrepo's
//! folder as such a path ('repo_prefix_in_gitrepo'), and whether such
//! a path is a '.skg' file of the skgrepo: under its folder at any
//! depth ('path_is_skgrepo_skg', which the reads of a git tree use) or
//! directly in it ('is_skg_directly_in', which a commit's changed
//! files use, as the live graph reads a skgrepo).

use git2::Repository;
use std::fs;
use std::path::{Path, PathBuf};

/// Convert an absolute path to a path relative to the repository root.
/// Returns None if the path is not within the repository.
pub fn path_relative_to_gitrepo (
  gitrepo     : &Repository,
  abs_path : &Path
) -> Option<PathBuf> {
  let workdir : &Path =
    gitrepo . workdir() ?;
  abs_path . strip_prefix (workdir) . ok () . map (
    |p| p . to_path_buf() ) }

/// The skgrepo's folder (canonicalized where it can be) relative to
/// its gitrepo's root.
pub(crate) fn repo_prefix_in_gitrepo (
  gitrepo        : &Repository,
  skgrepo_path   : &Path,
) -> Result<PathBuf, String> {
  let canonical_skgrepo_path : PathBuf =
    fs::canonicalize (skgrepo_path)
      . unwrap_or_else ( |_| skgrepo_path . to_path_buf () );
  path_relative_to_gitrepo (gitrepo, &canonical_skgrepo_path)
    . ok_or_else ( || format! (
      "Skg repo path {:?} is not inside its Git repository", skgrepo_path ))
}

/// Whether 'rel_path' (relative to the gitrepo's root) is a '.skg'
/// file under the folder 'prefix', at any depth.
pub(crate) fn path_is_skgrepo_skg (
  rel_path : &Path,
  prefix   : &Path,
) -> bool {
  rel_path . starts_with (prefix) &&
    rel_path . extension () . map_or (
      false, |ext| ext == "skg" )
}

/// Whether 'path' is a '.skg' file directly in the folder 'prefix'.
pub(crate) fn is_skg_directly_in (
  path   : &Path,
  prefix : &Path,
) -> bool {
  path . parent () == Some (prefix) && path_is_skgrepo_skg (path, prefix) }
