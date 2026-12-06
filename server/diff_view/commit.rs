//! The commit of the diff view's stage-and-commit request
//! ('docs/diff-view.org', "Stage and commit"), once the nodes are
//! chosen ('commit_choice.rs'): which nodes go in with them
//! ('commit_nodes'), the check made before anything is committed
//! ('check_candidate'), and what the commit did ('CommitReport',
//! 'StageAndCommitAnswer'). The request, its answer's wire form and
//! the rerender after it are the handler's
//! ('server/serve/handlers/stage_and_commit.rs'); the two errors the
//! check logs keep that handler's tracing target.

use crate::dbs::in_rust_graph::InRustGraph;
use crate::dbs::in_rust_graph::complete_validation::validated_graph;
use crate::dbs::in_rust_graph::relation_accessors::RelationshipKey;
use crate::diff_view::change_leaves::LeafKey;
use crate::diff_view::commit_choice::WaitingNode;
use crate::diff_view::processed_summary::ProcessedSummary;
use crate::diff_view::other_changes::files_hold_more_than_their_node;
use crate::git_ops::git_snapshot::read_candidate_graph_snapshot;
use crate::git_ops::git_snapshot_types::GraphSnapshot;
use crate::git_ops::changed_skg_paths::{ChangedPathBlobs, ChangedSkgPath};
use crate::git_ops::stage_and_commit::{
  PreparedCommits, commit_prepared, prepare_commits};
use crate::graph_straddle::types::GraphStraddle;
use crate::graph_straddle::union_walk::{
  ROLES_OF_LISTED_MEMBERS, title_in_straddle};
use crate::types::config::SkgConfig;
use crate::types::misc::{ID, SkgrepoName};
use crate::types::nodes::complete::Graphnode;

use git2::Oid;
use std::collections::{BTreeMap, BTreeSet, HashSet};
use std::sync::Arc;

/// What a "stage and commit" request did.
#[derive(Debug)]
pub enum StageAndCommitAnswer {
  /// Nothing was committed, for the reason given.
  Refused (String),
  /// A commit of everything, unconfirmed, while some changed node is
  /// not processed. Nothing changed.
  NeedsConfirmation {
    summary : ProcessedSummary, },
  Committed (CommitReport),
}

/// What a commit did: the git-commit of each skgrepo committed, how
/// many changed nodes went in and how many did not, the processed
/// nodes held back (each with its title, and the title of what it
/// waits for), the nodes left out because one of their files is not
/// what skg writes for them though every mark is set (each with its
/// title), and any error met during or after the git-commits.
#[derive(Debug, Default)]
pub struct CommitReport {
  pub commits         : Vec<(SkgrepoName, Oid)>,
  pub committed_nodes : usize,
  pub left_nodes      : usize,
  pub waiting         : Vec<(WaitingNode, String, String)>,
  pub unmarkable      : Vec<(ID, String)>,
  pub errors          : Vec<String>,
}

/// The stems among 'paths_by_stem' that name a node of either graph
/// some changed file of which is not what skg writes for it, at HEAD or
/// in the worktree ('files_hold_more_than_their_node'). Every changed
/// path is asked about, whatever is marked, so one 'ChangedPathBlobs'
/// reads them all.
pub fn stems_whose_files_are_not_as_skg_writes_them (
  config        : &SkgConfig,
  straddle      : &GraphStraddle,
  paths_by_stem : &BTreeMap<ID, Vec<ChangedSkgPath>>,
) -> BTreeSet<ID> {
  let mut blobs : ChangedPathBlobs = ChangedPathBlobs::new (config);
  paths_by_stem . iter ()
    . filter ( |(stem, paths)| {
      let (before, after) = ( straddle . before . get (stem), straddle . after . get (stem) );
      ( before . is_some () || after . is_some () )
        && files_hold_more_than_their_node (config, &mut blobs, before, after, paths) } )
    . map ( |(stem, _)| stem . clone () )
    . collect () }

/// Commit the nodes 'going_in', and with them every owned node of the
/// live graph whose files Git lists as changed ('paths_by_stem') but
/// which 'going_in', 'left_out' and the changed nodes all lack: it
/// changed only in bytes the parser does not read. Such a node among
/// 'withheld' (whose files are not what skg writes for it, which a
/// commit of the processed withholds) does not go in: it is reported
/// among 'unmarkable', and counted among the nodes left. A stem Git
/// lists that names no owned node (a section of a foreign node in an
/// owned skgrepo, which the graph sets apart as an illegal edit) never
/// goes in. 'left_out' are the changed nodes that do not go in: the
/// commit is checked to leave exactly their changes
/// ('check_candidate'), and nothing is committed otherwise. 'waiting'
/// and 'unmarkable' are reported as they are, each node by the title
/// it reads as with no skgrepo restriction ('title_in_straddle'), which
/// stage and commit requires. The caller holds the mutation gate, and
/// 'straddle' is current.
pub fn commit_nodes (
  config        : &SkgConfig,
  straddle      : &GraphStraddle,
  paths_by_stem : &BTreeMap<ID, Vec<ChangedSkgPath>>,
  going_in      : &BTreeSet<ID>,
  left_out      : &BTreeSet<ID>,
  waiting       : &[WaitingNode],
  unmarkable    : &[ID],
  withheld      : &BTreeSet<ID>,
  message       : &str,
) -> StageAndCommitAnswer {
  let changed : BTreeSet<ID> = straddle . change_leaves () . changed_nodes (config);
  let byte_only = |stem : &ID| -> bool { // see the doc comment
    ! going_in . contains (stem) && ! left_out . contains (stem)
      && ! changed . contains (stem)
      && straddle . after . get (stem) . is_some_and (
        |node| config . skgrepo_is_owned (&node . home_skgrepo) ) };
  let byte_only_withheld : Vec<ID> = paths_by_stem . keys ()
    . filter ( |stem| byte_only (stem) && withheld . contains (*stem) )
    . cloned () . collect ();
  let committed : BTreeSet<ID> = going_in . iter () . cloned ()
    . chain ( paths_by_stem . keys ()
              . filter ( |stem| byte_only (stem) && ! withheld . contains (*stem) )
              . cloned () )
    . collect ();
  let paths : Vec<ChangedSkgPath> = committed . iter ()
    . filter_map ( |pid| paths_by_stem . get (pid) )
    . flatten () . cloned () . collect ();
  let mut report : CommitReport = CommitReport {
    committed_nodes : committed . len (),
    left_nodes      : left_out . len () + byte_only_withheld . len (),
    waiting         : waiting . iter ()
      . map ( |node| ( node . clone (),
                       title_in_straddle (straddle, &node . pid, None),
                       title_in_straddle (straddle, &node . waits_for, None) ))
      . collect (),
    unmarkable      : {
      let mut unmarkable : Vec<(ID, String)> =
        unmarkable . iter () . cloned ()
        . chain ( byte_only_withheld )
        . map ( |pid| {
          let title : String = title_in_straddle (straddle, &pid, None);
          (pid, title) } )
        . collect ();
      unmarkable . sort_by ( |a, b| a . 0 . cmp (&b . 0) );
      unmarkable },
    .. CommitReport::default () };
  let prepared : PreparedCommits = match prepare_commits (config, &paths) {
    Ok (prepared) => prepared,
    Err (e) => return StageAndCommitAnswer::Refused ( format! (
      "Nothing was committed: {}", e )), };
  if prepared . commits . is_empty () {
    // Nothing differs from HEAD, so nothing went in.
    report . committed_nodes = 0;
    return StageAndCommitAnswer::Committed (report); }
  if let Err (e) = check_candidate (config, straddle, &prepared, left_out) {
    return StageAndCommitAnswer::Refused (e); }
  let (commits, errors) = commit_prepared (&prepared, message);
  if commits . len () < prepared . commits . len () {
    // Some commit was not made: count only the nodes each of whose
    // files went in.
    let committed_skgrepos : BTreeSet<&SkgrepoName> =
      commits . iter () . map ( |(skgrepo, _)| skgrepo ) . collect ();
    report . committed_nodes = committed . iter ()
      . filter_map ( |pid| paths_by_stem . get (pid) )
      . filter ( |paths| paths . iter ()
                 . all ( |path| committed_skgrepos . contains (&path . skgrepo) ))
      . count (); }
  report . commits = commits;
  report . errors = errors;
  StageAndCommitAnswer::Committed (report) }

/// The check before anything is committed: the graph the prepared
/// commits would leave ('PreparedCommits::final_tree_of', with the
/// foreign skgrepos at their worktrees) must read back, pass the
/// whole-graph validation, name in the three lists no node it lacks
/// unless HEAD or the worktree names it so too, and differ from the
/// worktree by exactly the change-forest leaves the nodes 'left_out'
/// record, keys and fingerprints both, among the leaves recorded in an
/// owned skgrepo: a leaf recorded only in foreign skgrepos (a foreign
/// node listing an ID a merge re-resolved) is no commit's to make or
/// leave. Mentions are not checked: a link is text.
pub fn check_candidate (
  config   : &SkgConfig,
  straddle : &GraphStraddle,
  prepared : &PreparedCommits,
  left_out : &BTreeSet<ID>,
) -> Result<(), String> {
  let snapshot : GraphSnapshot =
    read_candidate_graph_snapshot (config, &prepared . final_tree_of)
    . map_err ( |e| format! (
      "Nothing was committed: the commit could not be read back: {}", e )) ?;
  let nodes : Vec<Graphnode> = snapshot . nodes . into_values () . collect ();
  let (candidate, _telescope_warnings, _follow_rule_warnings) = validated_graph (config, &nodes)
    . map_err ( |e| format! (
      "Nothing was committed: the commit would not validate: {}",
      e . replace ('\n', " ") )) ?;
  let allowed : HashSet<RelationshipKey> =
    dangling_relationships (&straddle . before) . into_iter ()
    . chain ( dangling_relationships (&straddle . after) )
    . collect ();
  let mut new_dangling : Vec<RelationshipKey> =
    dangling_relationships (&candidate) . into_iter ()
    . filter ( |key| ! allowed . contains (key) )
    . collect ();
  if ! new_dangling . is_empty () {
    new_dangling . sort_by ( |a, b|
      ( &a . recorder, &a . member ) . cmp (&( &b . recorder, &b . member )) );
    tracing::error! ( target : "skg::serve::handlers::stage_and_commit",
                      dangling = ?new_dangling,
                      "a commit of processed nodes would name nodes it lacks" );
    return Err ( format! (
      "Nothing was committed: the commit would leave {} naming {}, which it lacks. {}",
      new_dangling [0] . recorder, new_dangling [0] . member, NOT_EXPECTED )); }
  let candidate_straddle : GraphStraddle = GraphStraddle::new (
    Arc::new (candidate), straddle . after . clone (), String::new (), 0,
    straddle . owned_skgrepos . clone () );
  let leaves_of = |straddle : &GraphStraddle, pids : Option<&BTreeSet<ID>>|
    -> HashSet<(LeafKey, u64)> {
    let leaves = straddle . change_leaves ();
    let recorders : Vec<ID> = match pids {
      Some (pids) => pids . iter () . cloned () . collect (),
      None => leaves . recorders () . cloned () . collect (), };
    leaves . leaves_recorded_by_nodes (&recorders) . into_iter ()
      . filter ( |leaf| leaf . files . iter ()
                 . any ( |file| config . skgrepo_is_owned (&file . skgrepo) ))
      . map ( |leaf| ( leaf . key . clone (), leaf . fingerprint ))
      . collect () };
  let expected : HashSet<(LeafKey, u64)> = leaves_of (straddle, Some (left_out));
  let actual   : HashSet<(LeafKey, u64)> = leaves_of (&candidate_straddle, None);
  if expected != actual {
    tracing::error! (
      target : "skg::serve::handlers::stage_and_commit",
      expected = ?expected, actual = ?actual,
      "a commit would not leave exactly the changes of the nodes left out" );
    return Err ( format! (
      "Nothing was committed: the commit would not leave exactly the changes of the nodes left out. {}",
      NOT_EXPECTED )); }
  Ok (( )) }

/// Why a refusal of the last two checks can happen: the choice of
/// nodes should have prevented it.
const NOT_EXPECTED : &str =
  "Either a '.skg' file changed on disk and the server has not reloaded it yet, so try again in a moment, or this is a bug; the server's log has what was compared.";

/// The relationships of 'graph', in the three lists, whose member
/// resolves to no node.
fn dangling_relationships (
  graph : &InRustGraph,
) -> Vec<RelationshipKey> {
  graph . nodes . keys ()
    . flat_map ( |recorder| ROLES_OF_LISTED_MEMBERS . iter ()
      . flat_map ( move |role|
        graph . outbound_gnids_for_relation (recorder, role . relation)
          . into_iter ()
          . filter ( |gnid| graph . pid_of (gnid) . is_none () )
          . map ( move |member| RelationshipKey {
            relation : role . relation,
            recorder : recorder . clone (),
            member } )) )
    . collect () }
