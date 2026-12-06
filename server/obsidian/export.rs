//! Export one skgrepo as an Obsidian vault.
//!
//! 'TODO/export-obsidian/plan.org' (part 1) gives the mapping, and
//! 'progress.org' beside it where this departs from it. In brief: a
//! *document* is a note that nothing in the skgrepo contains, or that
//! follows something, with the tree it contains. Each becomes one
//! Markdown file in the vault's folder for the skgrepo: the root's
//! title as the H1 and its metadata as properties; every other note a
//! bullet ending in its block ID, its body indented under it, its
//! children nested. A note reached a second time (several containers,
//! or a cycle) is written once, where it is first reached, and
//! embedded everywhere else.
//!
//! Only the files of the skgrepo asked for are read, so no other
//! skgrepo's text can reach the vault. A link to a note outside it
//! keeps its label and ID (both already in this skgrepo's files) and
//! points to an explanation.
//!
//! 'render_vault' is pure: sections in, file texts out. 'write_vault'
//! puts them on disk.
//!
//! This file holds the report, the types every stage reads (the
//! index, the documents and their entries, where each note lives)
//! and the entry points. The stages, in the order they run:
//! - 'documents': the sections indexed, and the documents collected.
//! - 'filenames': each document's filename.
//! - 'render': each document's text, note by note.
//! - 'text': a title or body as Markdown, and where links point.
//! - 'properties': a note's metadata as properties.
//! - 'readme': the vault's README.

mod documents;
mod filenames;
mod properties;
mod readme;
mod render;
mod text;

use documents::{collect_documents, index_sections};
use filenames::{assign_filenames, id_suffixes};
use readme::render_readme;
use render::render_document;

use crate::attribution::remote_hash_of_skgrepo_path;
use crate::dbs::filesystem::multiple_nodes::read_skg_sections_from_folder;
use crate::git_ops::read_gitrepo::open_gitrepo;
use crate::obsidian::dialect::*;
use crate::obsidian::import::{VaultReadme, frontmatter_of, read_readme};
use crate::obsidian::org_markup::MarkupTally;
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::fs::GraphnodeOnDisk;

use std::collections::{BTreeMap, HashMap};
use std::error::Error;
use std::fs;
use std::path::{Path, PathBuf};

//
// Public types
//

/// What the vault's README records of the skgrepo's gitrepo.
#[derive(Clone, Debug, Default)]
pub struct SkgrepoGitFacts {
  pub remote_hash : Option<String>,
  pub commit      : Option<String>,
}

/// A vault as texts: relative path ('/'-separated) to content.
pub struct RenderedVault {
  pub files  : BTreeMap<String, String>,
  pub report : ObsidianExportReport,
}

/// Of the titles (or bodies) that hold Org markup the export writes as
/// Markdown: how many had all of it converted, some, or none.
#[derive(Debug, Default)]
pub struct MarkupCounts {
  pub wholly  : usize,
  pub partly  : usize,
  pub none    : usize,
  pub converted : BTreeMap<&'static str, usize>, // constructs, by kind
  pub reasons   : BTreeMap<&'static str, usize>, // texts, by why markup was left as text
}

impl MarkupCounts {
  fn add (
    &mut self,
    tally : &MarkupTally,
  ) {
    let converted : bool = ! tally . converted . is_empty ();
    match (converted, tally . declined . is_empty ()) {
      (false, true)  => return,
      (true, true)   => self . wholly += 1,
      (true, false)  => self . partly += 1,
      (false, false) => self . none += 1, }
    for (kind, n) in &tally . converted {
      * self . converted . entry (kind) . or_insert (0) += n; }
    for reason in &tally . declined {
      * self . reasons . entry (reason) . or_insert (0) += 1; }}

  fn summary (
    &self,
    what  : &str,
    total : usize,
  ) -> String {
    let with_markup : usize = self . wholly + self . partly + self . none;
    if with_markup == 0 { return String::new (); }
    let mut s : String = format! (
      "{} with Org markup: {} of {}; converted wholly {}, partly {}, not at all {}.\n",
      what, with_markup, total, self . wholly, self . partly, self . none );
    if ! self . converted . is_empty () {
      s . push_str ( & format! ("  Converted: {}.\n", self . converted . iter ()
        . map ( |(kind, n)| format! ("{} {}", n, kind) ) . collect::<Vec<String>> () . join (", ") )); }
    let mut reasons : Vec<(&&str, &usize)> = self . reasons . iter () . collect ();
    reasons . sort_by ( |a, b| b . 1 . cmp (a . 1) . then (a . 0 . cmp (b . 0)) );
    for (reason, n) in reasons {
      s . push_str ( & format! ("  Left as Org text in {} {}: {}.\n", n, what . to_lowercase (), reason )); }
    s }
}

#[derive(Debug, Default)]
pub struct ObsidianExportReport {
  pub skgrepo           : String,
  pub notes             : usize,
  pub documents         : usize,
  pub embeds            : usize,
  pub links             : usize,
  pub links_outside     : usize, // to a note not in the vault
  pub links_left_as_text : usize, // whose label a wikilink cannot carry
  pub title_fallbacks   : usize, // titles kept in 'skg-title'
  pub body_fallbacks    : usize, // bodies in a 'skg-verbatim' fence
  pub bodies            : usize,
  pub bodies_markup     : MarkupCounts,
  pub titles_markup     : MarkupCounts,
  pub absent_members    : usize, // 'contains' entries not in this skgrepo
  pub files_removed     : Vec<String>,
  pub warnings          : Vec<String>,
}

impl ObsidianExportReport {
  pub fn summary (
    &self,
  ) -> String {
    let mut s : String = format! (
      "Exported {} notes of skgrepo {} as {} documents.\n\
       {} embeds, {} links ({} to notes outside the vault, {} left as text).\n\
       Fallbacks: {} titles in skg-title, {} bodies in a skg-verbatim fence.\n",
      self . notes, self . skgrepo, self . documents,
      self . embeds, self . links, self . links_outside, self . links_left_as_text,
      self . title_fallbacks, self . body_fallbacks );
    s . push_str ( &self . bodies_markup . summary ("Bodies", self . bodies) );
    s . push_str ( &self . titles_markup . summary ("Titles", self . notes) );
    if self . absent_members > 0 {
      s . push_str ( & format! (
        "{} contains entries name notes outside this skgrepo.\n",
        self . absent_members )); }
    if ! self . files_removed . is_empty () {
      s . push_str ( & format! (
        "Removed {} file(s) of the previous export.\n",
        self . files_removed . len () )); }
    for warning in &self . warnings {
      s . push_str ( & format! ("Warning: {}\n", warning )); }
    s }
}

//
// Internal types
//

struct VaultIndex<'a> {
  by_pid       : BTreeMap<ID, &'a GraphnodeOnDisk>,
  pid_of_extra : HashMap<ID, ID>,
}

impl<'a> VaultIndex<'a> {
  fn resolve (
    &self,
    raw : &ID,
  ) -> Option<ID> {
    if self . by_pid . contains_key (raw) { return Some (raw . clone ()); }
    self . pid_of_extra . get (raw) . cloned () }
}

/// One line-level item of a document, in order.
enum Entry {
  Note   { pid : ID, depth : usize, listed_as : ID }, // written here
  Embed  { pid : ID, depth : usize, listed_as : ID }, // written elsewhere
  Anchor { depth : usize, anchor : ID },
  Absent { depth : usize, listed_as : ID },
}

impl Entry {
  fn depth (&self) -> usize {
    match self {
      Entry::Note { depth, .. } | Entry::Embed { depth, .. }
      | Entry::Anchor { depth, .. } | Entry::Absent { depth, .. } => *depth, }}
}

struct Document {
  root    : ID,
  stem    : String, // filename without '.md'
  entries : Vec<Entry>,
}

/// Where a note is written: its document, and whether it is the root.
struct Home {
  document : usize,
  is_root  : bool,
}

/// What rendering needs to address any note.
struct Addresses<'a> {
  index        : &'a VaultIndex<'a>,
  homes        : HashMap<ID, Home>,
  documents    : &'a [Document],
  root_of_stem : HashMap<&'a str, &'a ID>,
}

//
// Entry points
//

/// Export the owned skgrepo 'skgrepo' of 'config' into 'vault_dir'.
/// It reads that skgrepo's folder and no other, so no other
/// skgrepo's text can reach the vault.
pub fn export_skgrepo_to_vault (
  config    : &SkgConfig,
  skgrepo   : &SkgrepoName,
  vault_dir : &Path,
) -> Result<RenderedVault, Box<dyn Error>> {
  let skgrepo_path : &Path = match config . skgrepos . get (skgrepo) {
    None => return Err ( format! ("no skgrepo {} in the config", skgrepo) . into () ),
    Some (s) if ! s . owned => return Err ( format! (
      "{} is foreign; export-obsidian exports only owned skgrepos", skgrepo) . into () ),
    Some (s) => &s . path, };
  let sections : Vec<GraphnodeOnDisk> =
    read_skg_sections_from_folder (skgrepo, config) ?
    . into_iter () . map ( |(_, section)| section ) . collect ();
  let git_facts : SkgrepoGitFacts = SkgrepoGitFacts {
    remote_hash : remote_hash_of_skgrepo_path (skgrepo_path),
    commit      : open_gitrepo (skgrepo_path)
      . and_then ( |gitrepo| gitrepo . head () . ok ()
                   . and_then ( |head| head . peel_to_commit () . ok () )
                   . map ( |commit| commit . id () . to_string () )), };
  let mut vault : RenderedVault =
    render_vault (skgrepo, &sections, &git_facts) ?;
  write_vault (&mut vault, vault_dir) ?;
  Ok (vault) }

/// Render the vault of one skgrepo's sections.
pub fn render_vault (
  skgrepo   : &SkgrepoName,
  sections  : &[GraphnodeOnDisk],
  git_facts : &SkgrepoGitFacts,
) -> Result<RenderedVault, Box<dyn Error>> {
  let index : VaultIndex = index_sections (sections) ?;
  let (mut documents, homes) : (Vec<Document>, HashMap<ID, Home>) =
    collect_documents (&index);
  assign_filenames (&mut documents, &index);
  let folder : String = skgrepo . as_str () . to_string ();
  let root_of_stem : HashMap<&str, &ID> = documents . iter ()
    . map ( |document| (document . stem . as_str (), &document . root) )
    . collect ();
  let addresses : Addresses = Addresses {
    index : &index, homes, documents : &documents, root_of_stem };
  let mut report : ObsidianExportReport = ObsidianExportReport {
    skgrepo   : folder . clone (),
    notes     : index . by_pid . len (),
    documents : documents . len (),
    .. ObsidianExportReport::default () };
  let mut files : BTreeMap<String, String> = BTreeMap::new ();
  for document in &documents {
    files . insert (
      format! ("{}/{}.md", folder, document . stem),
      render_document (document, &addresses, &mut report) ); }
  files . insert (
    format! ("{}.md", README_STEM),
    render_readme (&folder, git_facts) );
  Ok (RenderedVault { files, report }) }

/// Write 'vault' into 'vault_dir'. The folder must be absent, empty,
/// or a vault an earlier export wrote (its README says so). Files that
/// earlier export wrote and this one does not are removed; nothing
/// else is ('is_file_an_export_wrote').
pub fn write_vault (
  vault     : &mut RenderedVault,
  vault_dir : &Path,
) -> Result<(), Box<dyn Error>> {
  let readme_path : PathBuf = vault_dir . join ( format! ("{}.md", README_STEM) );
  let mut previous_folders : Vec<String> = Vec::new ();
  if vault_dir . exists () && fs::read_dir (vault_dir) ? . next () . is_some () {
    let readme : Option<VaultReadme> = fs::read_to_string (&readme_path) . ok ()
      . and_then ( |text| read_readme (&text) . ok () )
      . filter ( |readme| readme . format . starts_with (VAULT_FORMAT_FAMILY) );
    let Some (readme) = readme else {
      return Err ( format! (
        "{} is neither empty nor a vault skg exported (its {}.md has no {} property); \
         refusing to write there",
        vault_dir . display (), README_STEM, KEY_FORMAT ) . into () ); };
    previous_folders = readme . folders; }
  for folder in previous_folders {
    let dir : PathBuf = vault_dir . join (&folder);
    if ! dir . is_dir () { continue; }
    let mut stale : Vec<(String, PathBuf)> = Vec::new ();
    for entry in fs::read_dir (&dir) ? {
      let path : PathBuf = entry ? . path ();
      let Some (file_name) = path . file_name () . and_then ( |n| n . to_str () ) else { continue; };
      let relative : String = format! ("{}/{}", folder, file_name);
      if ! vault . files . contains_key (&relative) && is_file_an_export_wrote (&path) {
        stale . push ((relative, path)); }}
    stale . sort ();
    for (relative, path) in stale {
      fs::remove_file (&path) ?;
      vault . report . files_removed . push (relative); }}
  for (relative, content) in &vault . files {
    let path : PathBuf = vault_dir . join (relative);
    if let Some (parent) = path . parent () {
      fs::create_dir_all (parent) ?; }
    fs::write (&path, content) ?; }
  Ok (( )) }

/// Whether the file at 'path' (in a skgrepo folder of a vault) is one
/// an export wrote: a Markdown file whose 'skg-id' property is a
/// document's ID, under the name the exporter gives it, which ends in
/// a suffix of that ID. A file the user wrote, or a copy of an
/// exported file ("... 1.md", as Obsidian names a copy), is not.
fn is_file_an_export_wrote (
  path : &Path,
) -> bool {
  let Some (stem) = path . file_name () . and_then ( |n| n . to_str () )
    . and_then ( |n| n . strip_suffix (".md") ) else { return false; };
  if ! path . is_file () { return false; }
  let Ok (text) = fs::read_to_string (path) else { return false; };
  let Ok ((properties, _)) = frontmatter_of (&text) else { return false; };
  let Some (pid) = properties . get (KEY_ID) . and_then ( |v| v . as_str () ) else { return false; };
  id_suffixes (&ID::from (pid)) . iter ()
    . any ( |suffix| stem . ends_with ( &format! (" ({})", suffix) )) }

#[cfg(test)]
#[path = "../../tests/unit/obsidian_export.rs"]
mod tests;
