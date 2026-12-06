//! The documents of a vault and where each note is written: the
//! sections indexed by PID and extra ID ('index_sections'), and the
//! documents in the order that decides a note's home
//! ('collect_documents').

use super::{Document, Entry, Home, VaultIndex};
use crate::telescope::types::ListItem;
use crate::types::misc::ID;
use crate::types::nodes::fs::GraphnodeOnDisk;

use std::collections::{BTreeMap, HashMap, HashSet};
use std::error::Error;

pub(super) fn index_sections (
  sections : &[GraphnodeOnDisk],
) -> Result<VaultIndex<'_>, Box<dyn Error>> {
  let mut by_pid : BTreeMap<ID, &GraphnodeOnDisk> = BTreeMap::new ();
  for section in sections {
    if by_pid . insert (section . pid . clone (), section) . is_some () {
      return Err ( format! ("two sections have the PID {}", section . pid) . into () ); }}
  let mut pid_of_extra : HashMap<ID, ID> = HashMap::new ();
  for section in sections {
    for extra in &section . extra_ids {
      if ! by_pid . contains_key (extra) {
        pid_of_extra . insert (extra . clone (), section . pid . clone ()); }}}
  Ok (VaultIndex { by_pid, pid_of_extra }) }

/// The documents, in the order that decides where a note with several
/// containers is written: roots by PID, then (for cycles no root
/// reaches) the smallest PID not yet written.
pub(super) fn collect_documents (
  index : &VaultIndex,
) -> (Vec<Document>, HashMap<ID, Home>) {
  let contained : HashSet<ID> = index . by_pid . values ()
    . flat_map ( |section| section . contains . iter () )
    . filter_map ( |item| match item {
      ListItem::Member (raw) => index . resolve (raw),
      ListItem::Anchor { .. } => None, } )
    . collect ();
  let mut roots : HashSet<ID> = index . by_pid . iter ()
    . filter ( |(pid, section)| ! contained . contains (*pid)
                                || ! section . follows . is_empty () )
    . map ( |(pid, _)| pid . clone () )
    . collect ();
  let mut documents : Vec<Document> = Vec::new ();
  let mut homes : HashMap<ID, Home> = HashMap::new ();
  let initial_roots : Vec<ID> = index . by_pid . keys ()
    . filter ( |pid| roots . contains (*pid) ) . cloned () . collect ();
  for root in initial_roots {
    let entries : Vec<Entry> =
      document_entries (&root, documents . len (), index, &roots, &mut homes);
    documents . push (Document { root, stem : String::new (), entries }); }
  let all_pids : Vec<ID> = index . by_pid . keys () . cloned () . collect ();
  for pid in all_pids {
    if homes . contains_key (&pid) { continue; }
    roots . insert (pid . clone ());
    let entries : Vec<Entry> =
      document_entries (&pid, documents . len (), index, &roots, &mut homes);
    documents . push (Document { root : pid, stem : String::new (), entries }); }
  (documents, homes) }

/// Preorder walk of one document. Iterative, so a deep outline cannot
/// overflow the stack. A note already written (here or in an earlier
/// document), and any other document's root, becomes an embed.
fn document_entries (
  root     : &ID,
  document : usize,
  index    : &VaultIndex,
  roots    : &HashSet<ID>,
  homes    : &mut HashMap<ID, Home>,
) -> Vec<Entry> {
  let mut entries : Vec<Entry> = Vec::new ();
  let mut stack : Vec<Entry> = vec! [
    Entry::Note { pid : root . clone (), depth : 0, listed_as : root . clone () } ];
  while let Some (entry) = stack . pop () {
    let Entry::Note { pid, depth, listed_as } = entry
      else { entries . push (entry); continue; };
    if homes . contains_key (&pid) {
      entries . push (Entry::Embed { pid, depth, listed_as });
      continue; }
    homes . insert (pid . clone (), Home { document, is_root : depth == 0 });
    let children : Vec<Entry> = index . by_pid [&pid] . contains . iter ()
      . map ( |item| match item {
        ListItem::Anchor { anchor } =>
          Entry::Anchor { depth : depth + 1, anchor : anchor . clone () },
        ListItem::Member (raw) => match index . resolve (raw) {
          None => Entry::Absent { depth : depth + 1, listed_as : raw . clone () },
          Some (child) if roots . contains (&child) =>
            Entry::Embed { pid : child, depth : depth + 1, listed_as : raw . clone () },
          Some (child) =>
            Entry::Note { pid : child, depth : depth + 1, listed_as : raw . clone () }, }, } )
      . collect ();
    entries . push (Entry::Note { pid, depth, listed_as });
    stack . extend (children . into_iter () . rev ()); }
  entries }
