//! Writing the search index: 'update_index_with_nodes' (one title
//! document and one per alias, for each node), the update a save's
//! nodeInstructions make ('update_tantivy_from_nodeInstructions', whose
//! spans keep the save's tracing target), the deletions by ID, and
//! 'tantivy_commit_with_status', which every writer commits through.

use crate::consts::TANTIVY_WRITER_BUFFER_BYTES;
use crate::dbs::tantivy::background_writer::lock_tantivy_writes;
use crate::dbs::tantivy::query_words::words_in_text;
use crate::types::misc::{ID, SkgrepoName, TantivyIndex};
use crate::types::nodes::complete::{Flag, flag_is_true};
use crate::types::nodes::tantivy::GraphnodeInTantivy;
use crate::types::save::NodeInstruction;
use crate::types::links::replace_each_link_with_its_label;

use tantivy::{IndexWriter, Term, TantivyDocument, doc};
use std::collections::HashMap;
use std::error::Error;

/// Updates the search index with the provided GraphnodeInTantivys.
///   For existing IDs, updates the title.
///   For new IDs, adds new entries.
/// Returns the number of documents processed.
pub fn update_index_with_nodes (
  nodes: &[GraphnodeInTantivy],
  tantivy_index: &TantivyIndex,
) -> Result<usize, Box<dyn Error>> {

  let _wlock = // serialize with the background search-index worker & other writers
    lock_tantivy_writes ();
  let mut writer: IndexWriter =
    tantivy_index . index . writer (
      TANTIVY_WRITER_BUFFER_BYTES)?;
  delete_nodes_from_index(
    // Delete those IDs from the search index. (They'll come back.)
    nodes . iter(), &mut writer, tantivy_index)?;
  let processed_count: usize = // Add new associations.
    add_documents_to_tantivy_writer (
      nodes, &mut writer, tantivy_index, &HashMap::new ())?;
  tantivy_commit_with_status(
    &mut writer, tantivy_index, processed_count, "Updated")?;
  Ok (processed_count) }

/// Updates the search index with the provided NodeInstructions.
/// Deletes IDs from the search index for every nodeInstruction,
/// but only adds documents for nodeInstructions where is_save.
/// Returns the number of documents processed.
pub(crate) fn update_tantivy_from_nodeInstructions (
  instructions  : &[NodeInstruction],
  tantivy_index : &TantivyIndex,
  prominence_sources : &HashMap<ID, String>, // pid -> prominence_source label, so each doc is indexed once with its final type (no second context pass needed). Empty for the nodeMerge path.
) -> Result<usize, Box<dyn Error>> {

  let _wlock = // one IndexWriter per directory; serialize all Tantivy writers
    lock_tantivy_writes ();
  let mut writer: IndexWriter =
    { let _span : tracing::span::EnteredSpan = tracing::info_span!(
        target : "skg::save", "tantivy_writer_create" ). entered();
      tantivy_index . index . writer (
        TANTIVY_WRITER_BUFFER_BYTES)? };
  { let _span : tracing::span::EnteredSpan = tracing::info_span!(
      target : "skg::save", "tantivy_delete" ). entered();
    delete_nodes_by_gnid_from_index(
      // Delete all IDs, be they from Saves or Deletes.
      // (The entry for each Save is then recreated.)
      instructions . iter() . map (NodeInstruction::gnid),
      &mut writer,
      tantivy_index)? ; }
  // Add documents only for non-deletion nodeInstructions.
  // Convert to GraphnodeInTantivy (narrow) at the boundary.
  let nodes_to_add: Vec<GraphnodeInTantivy> =
    instructions . iter()
    . filter_map (NodeInstruction::saved_graphnode)
    . map (GraphnodeInTantivy::from)
    . collect();
  let processed_count: usize =
    { let _span : tracing::span::EnteredSpan = tracing::info_span!(
        target : "skg::save", "tantivy_add" ). entered();
      add_documents_to_tantivy_writer(
        & nodes_to_add, &mut writer, tantivy_index,
        prominence_sources )? };
  { let _span : tracing::span::EnteredSpan = tracing::info_span!(
      target : "skg::save", "tantivy_commit" ). entered();
    tantivy_commit_with_status(
      &mut writer, tantivy_index, processed_count, "Updated")? ; }
  // Wait out the writer's background merge threads before returning, so
  // the search index is fully quiescent: 'commit()' alone can leave merge
  // threads writing segment files, which (when this runs on the
  // background worker) would race a test's search-index directory cleanup, and
  // makes 'wait_for_tantivy_writes_idle' mean what it says.
  { let _span : tracing::span::EnteredSpan = tracing::info_span!(
      target : "skg::save", "tantivy_wait_merging_threads" ). entered();
    writer . wait_merging_threads ()
      . map_err ( |e| -> Box<dyn Error> { e . into () }) ? ; }
  Ok (processed_count) }

pub fn delete_nodes_from_index<'a, I>(
  nodes_iter: I,
  writer: &mut IndexWriter,
  tantivy_index: &TantivyIndex,
) -> Result<(), Box<dyn Error>>
where I: Iterator<Item = &'a GraphnodeInTantivy>, {
  for node in nodes_iter {
    { let primary_gnid : &ID = &node . pid;
      writer . delete_term (
        Term::from_field_text( tantivy_index . id_field,
                               primary_gnid . as_str() ) ); }}
  Ok (( )) }

pub fn delete_nodes_by_gnid_from_index<'a, I>(
  ids_iter: I,
  writer: &mut IndexWriter,
  tantivy_index: &TantivyIndex,
) -> Result<(), Box<dyn Error>>
where I: Iterator<Item = &'a ID>, {
  for gnid in ids_iter {
    writer . delete_term (
      Term::from_field_text( tantivy_index . id_field,
                             gnid . as_str() ) ); }
  Ok (( )) }

pub fn add_documents_to_tantivy_writer<'a, I> (
  nodes         : I,
  writer        : &mut IndexWriter,
  tantivy_index : &TantivyIndex,
  prominence_sources : &HashMap<ID, String>, // pid -> prominence_source label; pids absent here index with "" (filled at init/rebuild).
) -> Result<usize, Box<dyn Error>>
where I: IntoIterator<Item = &'a GraphnodeInTantivy>, {

  let mut indexed_count: usize = 0;
  for node in nodes {
    let documents: Vec<TantivyDocument> =
      create_documents_from_node(
        node, tantivy_index, prominence_sources )?;
    for document in documents {
      writer . add_document (document)?;
      indexed_count += 1; }}
  Ok (indexed_count) }

fn create_documents_from_node (
  node: &GraphnodeInTantivy,
  tantivy_index: &TantivyIndex,
  prominence_sources : &HashMap<ID, String>,
) -> Result < Vec < TantivyDocument >,
              Box < dyn Error >> {
  let primary_gnid : &ID = &node . pid;
  let prominence_source : &str =
    prominence_sources . get (primary_gnid)
    . map ( |s| s . as_str () ) . unwrap_or ("");
  let had_id : &str =
    if node . flags . contains (
      &Flag::Had_ID_Before_Import )
    { "true" } else { "false" };
  // Only the primary-title doc carries the body.
  // Alias docs share the id so body search still returns
  // this node, but we don't duplicate the body text across
  // aliases.
  let body_text : String =
    node . body . as_deref () . map_or ( String::new (),
      |b| replace_each_link_with_its_label (b) );
  let mut documents: Vec<TantivyDocument> =
    Vec::new();
  let mut titles_and_aliases: Vec<(String, SkgrepoName)> =
    // Each entry with the repo its document will carry: the home
    // for the title, the alias's own privacy level for an alias --
    // so restricted search filtering excludes private aliases of
    // public nodes ('docs/api-and-formats.org', "Text search").
    vec![ ( node . title . clone(),
            node . home_skgrepo . clone() ) ];
  titles_and_aliases . extend (
    node . aliases . or_default () . iter ()
    . map ( |a| ( a . member . clone (),
                  a . relRepo . clone () )));
  for (i, (title_or_alias, doc_skgrepo)) in
    titles_and_aliases . iter() . enumerate()
  { let is_title : bool = i == 0;
    let is_title_str : &str =
      if is_title { "true" } else { "false" };
    let body_for_this_doc : &str =
      if is_title { body_text . as_str () } else { "" };
    // Un-reduced title preserved only on the primary-title doc;
    // alias docs get an empty string.
    let raw_title_for_this_doc : &str =
      if is_title { title_or_alias . as_str () } else { "" };
    let searchable_title_or_alias : String =
      replace_each_link_with_its_label (title_or_alias);
    documents . push (
      doc!(
        tantivy_index . id_field =>
          primary_gnid . as_str (),
        tantivy_index . title_words_field =>
          words_in_text (&searchable_title_or_alias) as u64,
        tantivy_index . title_or_alias_field =>
          searchable_title_or_alias,
        tantivy_index . raw_title_field =>
          raw_title_for_this_doc,
        tantivy_index . overPrivateText_telescope_field =>
          if node . overPrivateText_telescope { "true" } else { "false" },
        tantivy_index . no_search_matching_field =>
          if flag_is_true (
            &node . flags, Flag::NoSearchMatching )
          { "true" } else { "false" },
        tantivy_index . skgrepo_field =>
          doc_skgrepo . as_str(),
        tantivy_index . prominence_source_field =>
          prominence_source,
        tantivy_index . is_title_field =>
          is_title_str,
        tantivy_index . had_id_field =>
          had_id,
        tantivy_index . body_field =>
          body_for_this_doc ) ); }
  Ok (documents) }

pub fn tantivy_commit_with_status (
  writer        : &mut IndexWriter,
  tantivy_index : &TantivyIndex,
  indexed_count : usize,
  operation     : &str,
) -> Result<(), Box<dyn Error>> {
  if indexed_count > 0 {
    tracing::info!( "{} {} documents. Committing changes...",
              operation, indexed_count );
    { let _span : tracing::span::EnteredSpan = tracing::info_span!(
        "tantivy_writer_commit" ). entered();
      writer . commit () ? ; }
    // Force the shared reader to see the new tantivy-commit. With the
    // default 'ReloadPolicy::OnCommitWithDelay', the reader
    // refreshes asynchronously after a small delay, which races
    // with code (notably tests) that searches immediately after a
    // tantivy-commit. Manual reload makes the post-tantivy-commit state visible
    // synchronously.
    { let _span : tracing::span::EnteredSpan = tracing::info_span!(
        "tantivy_reader_reload" ). entered();
      tantivy_index . reader . reload () ? ; }
    crate::title_completion::refresh_titles_in_background (tantivy_index);
  } else {
    tracing::debug!("No documents to process found."); }
  Ok (( )) }
