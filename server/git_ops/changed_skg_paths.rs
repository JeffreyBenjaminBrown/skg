//! Which '.skg' files differ from HEAD, found from Git, not from the
//! graph ('docs/diff-view.org', "Stage and commit"): every '.skg' path
//! of an owned skgrepo that is new (untracked), changed or gone since
//! HEAD, grouped by the file's stem, which is its node's pid
//! ('changed_skg_paths_by_stem'), as a commit takes them; how many
//! nodes of the foreign skgrepos changed so ('foreign_changed_node_count');
//! and the blobs of many changed paths, at HEAD and in the worktree,
//! and their text, each gitrepo opened and each HEAD tree read once
//! ('ChangedPathBlobs').

use crate::types::config::{SkgConfig, Skgrepo};
use crate::types::misc::{ID, SkgrepoName};

use super::paths::{is_skg_directly_in, repo_prefix_in_gitrepo};
use super::read_gitrepo::open_gitrepo;

use git2::{ObjectType, Oid, Repository, Tree, TreeWalkMode, TreeWalkResult};
use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::path::{Path, PathBuf};

/// A '.skg' path of an owned skgrepo whose worktree differs from HEAD.
#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub struct ChangedSkgPath {
  pub skgrepo     : SkgrepoName,
  /// Relative to the gitrepo's root.
  pub path        : PathBuf,
  /// False when the worktree lacks it: a deletion.
  pub in_worktree : bool,
}

/// Every '.skg' path of every owned skgrepo that is new, changed or
/// gone since HEAD, whatever the git index holds, by the file's stem
/// ('skg_paths_differing_from_head'). An owned skgrepo outside a
/// gitrepo, or without a HEAD commit, refuses.
pub fn changed_skg_paths_by_stem (
  config : &SkgConfig,
) -> Result<BTreeMap<ID, Vec<ChangedSkgPath>>, String> {
  let mut by_stem : BTreeMap<ID, Vec<ChangedSkgPath>> = BTreeMap::new ();
  for skgrepo_name in config . privacy_ladder () {
    let skgrepo : &Skgrepo = config . skgrepo_or_err (&skgrepo_name) ?;
    let in_skgrepo = |e : String| -> String {
      format! ( "skgrepo {}: {}", skgrepo_name, e ) };
    let gitrepo : Repository = open_gitrepo ( Path::new (&skgrepo . path) )
      . ok_or_else ( || in_skgrepo ( "it is not in a git repository" . to_string () )) ?;
    let prefix : PathBuf =
      repo_prefix_in_gitrepo ( &gitrepo, Path::new (&skgrepo . path) )
      . map_err (in_skgrepo) ?;
    for (path, in_worktree) in
      skg_paths_differing_from_head (&gitrepo, &prefix) . map_err (in_skgrepo) ? {
      let stem : String = path . file_stem ()
        . map ( |stem| stem . to_string_lossy () . to_string () )
        . unwrap_or_default ();
      by_stem . entry ( ID::from (stem) ) . or_default () . push ( ChangedSkgPath {
        skgrepo : skgrepo_name . clone (), path, in_worktree } ); }}
  Ok (by_stem) }

/// The '.skg' files directly in the folder 'prefix' (relative to the
/// gitrepo's root) whose worktree contents differ from HEAD's, with
/// whether the worktree holds each (false: a deletion), whatever the
/// git index holds. Only the folder itself, not its subfolders, as the
/// live graph reads a skgrepo ('read_skg_sections_from_folder'); and
/// a file the gitrepo ignores counts too, since the live graph reads it.
/// A file whose raw bytes hash differently from HEAD's blob is hashed
/// again through the gitrepo's filters (line endings, say), as 'git
/// add' would store it; that writes its blob to the object database.
pub fn skg_paths_differing_from_head (
  gitrepo : &Repository,
  prefix  : &Path,
) -> Result<Vec<(PathBuf, bool)>, String> {
  let head_tree : Tree = tree_at_head (gitrepo) ?;
  let workdir : &Path = gitrepo . workdir ()
    . ok_or_else ( || "its gitrepo has no worktree" . to_string () ) ?;
  let at_head : BTreeMap<PathBuf, Oid> = skg_blobs_in_tree (&head_tree, prefix) ?;
  let in_worktree : BTreeSet<PathBuf> = skg_files_in_worktree (workdir, prefix) ?;
  let mut differing : Vec<(PathBuf, bool)> = Vec::new ();
  for path in at_head . keys () . chain ( in_worktree . iter () )
    . collect::<BTreeSet<&PathBuf>> () {
    let in_worktree : bool = in_worktree . contains (path);
    let changed : bool = match ( at_head . get (path), in_worktree ) {
      (Some (head_blob), true) => {
        let file : PathBuf = workdir . join (path);
        let raw : Oid = Oid::hash_file ( ObjectType::Blob, &file )
          . map_err ( |e| format! ( "hashing {:?}: {}", path, e . message () )) ?;
        raw != *head_blob
          && gitrepo . blob_path (&file)
             . map_err ( |e| format! ( "hashing {:?}: {}", path, e . message () )) ?
             != *head_blob },
      _ => true, };
    if changed { differing . push (( path . clone (), in_worktree )); }}
  Ok (differing) }

/// Reads the blobs of changed paths, at HEAD and in the worktree, and
/// their text. It opens the gitrepo of each skgrepo asked about once,
/// and reads the '.skg' blobs of its HEAD tree once, however many
/// paths are asked: a commit of the processed asks about every changed
/// path ('files_hold_more_than_their_node'), and the tree of a skgrepo
/// is one flat folder, 2 MB for 36,000 notes, which a lookup of one
/// path in it reads whole.
pub struct ChangedPathBlobs<'a> {
  config   : &'a SkgConfig,
  /// By skgrepo; an Err where its gitrepo could not be read.
  gitrepos : BTreeMap<SkgrepoName, Result<GitrepoAtHead, String>>,
}

/// A skgrepo's gitrepo, with the blob of each '.skg' file directly in
/// the skgrepo's folder at HEAD, by its path relative to the gitrepo's
/// root ('skg_blobs_in_tree'): none without a HEAD commit.
struct GitrepoAtHead {
  gitrepo : Repository,
  at_head : BTreeMap<PathBuf, Oid>,
}

impl<'a> ChangedPathBlobs<'a> {
  pub fn new (
    config : &'a SkgConfig,
  ) -> Self {
    ChangedPathBlobs { config, gitrepos : BTreeMap::new () } }

  /// The blob 'path' has at HEAD, and the blob its worktree file would
  /// be stored as (through the gitrepo's filters, as 'git add' would
  /// store it, which writes it to the object database); None where it is
  /// absent. 'path' is one 'changed_skg_paths_by_stem' found: a '.skg'
  /// file directly in its skgrepo's folder.
  pub fn at_head_and_in_worktree (
    &mut self,
    path : &ChangedSkgPath,
  ) -> Result<(Option<Oid>, Option<Oid>), String> {
    let GitrepoAtHead { gitrepo, at_head } = self . gitrepo_at_head (&path . skgrepo) ?;
    let in_worktree : Option<Oid> =
      if ! path . in_worktree { None }
      else {
        let workdir : &Path = gitrepo . workdir ()
          . ok_or_else ( || "its gitrepo has no worktree" . to_string () ) ?;
        Some ( gitrepo . blob_path ( &workdir . join (&path . path) )
               . map_err ( |e| format! ( "hashing {:?}: {}", path . path, e . message () )) ? ) };
    Ok (( at_head . get (&path . path) . copied (), in_worktree )) }

  /// The text of the blob 'blob' in the gitrepo of the skgrepo 'skgrepo'.
  pub fn text (
    &mut self,
    skgrepo : &SkgrepoName,
    blob    : Oid,
  ) -> Result<String, String> {
    let found = self . gitrepo_at_head (skgrepo) ? . gitrepo . find_blob (blob)
      . map_err ( |e| format! ( "reading blob {}: {}", blob, e . message () )) ?;
    String::from_utf8 ( found . content () . to_vec () )
      . map_err ( |e| format! ( "blob {} is not UTF-8: {}", blob, e )) }

  /// The gitrepo of the skgrepo 'skgrepo' ('open_gitrepo') and its
  /// '.skg' blobs at HEAD, read on the first call for that skgrepo.
  fn gitrepo_at_head (
    &mut self,
    skgrepo : &SkgrepoName,
  ) -> Result<&GitrepoAtHead, String> {
    let config : &SkgConfig = self . config;
    self . gitrepos . entry ( skgrepo . clone () )
      . or_insert_with ( || {
        let skgrepo_config : &Skgrepo = config . skgrepo_or_err (skgrepo) ?;
        let skgrepo_path : &Path = Path::new (&skgrepo_config . path);
        let gitrepo : Repository = open_gitrepo (skgrepo_path)
          . ok_or_else ( || format! ( "skgrepo {} is not in a git repository", skgrepo )) ?;
        let at_head : BTreeMap<PathBuf, Oid> = match tree_at_head (&gitrepo) {
          Err (_) => BTreeMap::new (),
          Ok (tree) => skg_blobs_in_tree (
            &tree, &repo_prefix_in_gitrepo (&gitrepo, skgrepo_path) ? ) ?, };
        Ok ( GitrepoAtHead { gitrepo, at_head } ) } )
      . as_ref () . map_err ( |e| e . clone () ) }
}

/// The tree of the gitrepo's HEAD commit, refused without one.
pub(super) fn tree_at_head (
  gitrepo : &Repository,
) -> Result<Tree<'_>, String> {
  gitrepo . head ()
    . and_then ( |head| head . peel_to_tree () )
    . map_err ( |e| format! ( "it has no HEAD commit: {}", e . message () )) }

/// The blob ID of each '.skg' file directly in the folder 'prefix' in
/// 'tree', by its path relative to the gitrepo's root.
fn skg_blobs_in_tree (
  tree   : &Tree,
  prefix : &Path,
) -> Result<BTreeMap<PathBuf, Oid>, String> {
  let mut blobs : BTreeMap<PathBuf, Oid> = BTreeMap::new ();
  tree . walk ( TreeWalkMode::PreOrder, |root, entry| {
    if entry . kind () == Some (ObjectType::Blob) {
      let path : PathBuf = PathBuf::from (root) . join ( entry . name () . unwrap_or ("") );
      if is_skg_directly_in (&path, prefix) {
        blobs . insert ( path, entry . id () ); }}
    TreeWalkResult::Ok } )
    . map_err ( |e| format! ( "reading HEAD's tree: {}", e . message () )) ?;
  Ok (blobs) }

/// The '.skg' files directly in the folder 'prefix' of the worktree,
/// by their paths relative to the gitrepo's root.
fn skg_files_in_worktree (
  workdir : &Path,
  prefix  : &Path,
) -> Result<BTreeSet<PathBuf>, String> {
  let mut files : BTreeSet<PathBuf> = BTreeSet::new ();
  for entry in fs::read_dir ( workdir . join (prefix) )
    . map_err ( |e| format! ( "reading {:?}: {}", prefix, e )) ? {
    let entry : fs::DirEntry = entry
      . map_err ( |e| format! ( "reading {:?}: {}", prefix, e )) ?;
    let path : PathBuf = prefix . join ( entry . file_name () );
    // Following a symlink, as the live graph's reader does.
    let is_file : bool = workdir . join (&path) . is_file ();
    if is_file && is_skg_directly_in (&path, prefix) { files . insert (path); }}
  Ok (files) }

/// How many nodes of the foreign skgrepos changed between HEAD and
/// the worktree, found as the owned ones are
/// ('skg_paths_differing_from_head'): the stems of their changed '.skg' files, each
/// counted once, so that a node with sections in two foreign
/// skgrepos counts once. The graph straddle reads foreign skgrepos at
/// their worktrees, so their changes never reach it; the processed
/// summary reports this count instead. A foreign skgrepo that is not
/// in a gitrepo, or has no HEAD commit, counts nothing.
pub fn foreign_changed_node_count (
  config : &SkgConfig,
) -> usize {
  config . ordered_skgrepos () . into_iter ()
    . filter ( |skgrepo_name| ! config . skgrepo_is_owned (skgrepo_name) )
    . filter_map ( |skgrepo_name| {
      let skgrepo : &Skgrepo = config . skgrepos . get (&skgrepo_name) ?;
      let skgrepo_path : &Path = Path::new (&skgrepo . path);
      let gitrepo : Repository = open_gitrepo (skgrepo_path) ?;
      let prefix : PathBuf =
        repo_prefix_in_gitrepo (&gitrepo, skgrepo_path) . ok () ?;
      skg_paths_differing_from_head (&gitrepo, &prefix) . ok () } )
    . flatten ()
    . filter_map ( |(path, _)| path . file_stem ()
                   . map ( |stem| stem . to_string_lossy () . to_string () ))
    . collect::<BTreeSet<String>> ()
    . len () }
