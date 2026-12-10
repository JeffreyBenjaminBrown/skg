//! The 'skg' binary. With no argument, or a config file's path, it runs
//! the server ('run_server'): it loads the config, builds the stores
//! ('dbs/init.rs'), starts the repo watcher, and serves clients
//! ('serve.rs'). With a subcommand's name it runs that subcommand
//! instead ('subcommands.rs' holds their usage): 'import-org-roam',
//! 'export-org', 'export-obsidian', 'import-obsidian',
//! 'check-obsidian-vault', the attribution commands
//! ('check-attributions', 'fix-attributions', 'show-followed-original')
//! and 'check-config'. 'main' only dispatches. The config file is
//! described in 'docs/api-and-formats.org', "skgconfig.toml".

use skg::attribution::{
  attribution_problems, followed_original_at_follow_time, owned_attributed_files,
  owned_attributions, rewrite_attributions};
use skg::consts::{BUSYSIGNAL_POLL_INTERVAL_MS, BUSYSIGNAL_READ_TIMEOUT_MS};
use skg::prominence::{compute_and_store_prominence_sources, MapToContent, MapToContainers};
use skg::dbs::filesystem::multiple_nodes::read_all_skg_files_from_skgrepos;
use skg::dbs::filesystem::not_nodes::load_config;
use skg::herald_conformance::herald_styles_inconsistencies;
use skg::export_org::{
  export_candidate_pids, export_to_org_with_roots_in, ExportReport};
use skg::obsidian::export::{RenderedVault, export_skgrepo_to_vault};
use skg::obsidian::import::{ImportedVault, read_vault, write_imported_vault};
use skg::obsidian::vault_check::{VaultCheckReport, check_vault};
use skg::skgrepo_sets::SkgrepoRestriction;
use skg::subcommands::{
  Subcommand, asks_for_help, running_executable_for_user, subcommand_named,
  usage_text, usage_text_of_every_form};
use skg::telescope::dependencies_manifest::foreign_section_warnings;
use skg::telescope::text_release::overPrivateText_pids_an_export_releases;
use skg::dbs::init::{InitContextHandoff, initialize_dbs};
use skg::types::env::SkgEnv;
use skg::import_org_roam::{ImportStats, import_org_roam_directory};
use skg::repo_watch::watcher::{RepoWatcherHandle, start_repo_watcher};
use skg::serve::serve;
use skg::types::config::{SkgConfig, set_run_folder_from_config_path_as_given};
use skg::types::misc::{ID, SkgrepoName, TantivyIndex};
use skg::types::nodes::complete::Graphnode;

use std::collections::HashSet;
use std::error::Error;
use std::env;
use std::io::{BufRead, BufReader, Write};
use std::net::TcpListener;
use std::path::{Path, PathBuf, absolute};
use std::process::{Command, Stdio};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use tracing_subscriber::layer::SubscriberExt;
use tracing_subscriber::util::SubscriberInitExt;

/// The config the server and the subcommands read when none is given.
const DEFAULT_CONFIG_PATH : &str = "data/jeff/skgconfig.toml";

fn main() -> Result<(), Box<dyn Error>> {
  let args: Vec<String> = env::args() . collect();

  if args . len () == 2 && asks_for_help (&args[1..]) {
    print! ("{}", usage_text_of_every_form (&running_executable_for_user ()));
    return Ok (( )); }

  if let Some (subcommand) = args . get (1) . and_then ( |name| subcommand_named (name) ) {
    if asks_for_help (&args[2..]) {
      print! ("{}", usage_text (&running_executable_for_user (), subcommand));
      return Ok (( )); }}

  match args . get (1) . map ( |arg| arg . as_str () ) {
    Some ("import-org-roam") => {
      init_stderr_tracing ();
      run_import (&args) },
    Some ("export-org") => {
      init_stderr_tracing ();
      run_export_org (&args) },
    Some ("export-obsidian")      => run_export_obsidian (&args),
    Some ("import-obsidian")      => run_import_obsidian (&args),
    Some ("check-obsidian-vault") => run_check_obsidian_vault (&args),
    Some ( "check-attributions" | "fix-attributions"
           | "show-followed-original" ) => run_attribution_command (&args),
    Some ("check-config")         => run_check_config (&args),
    Some (config_path) => run_server (config_path), // config from command line
    None               => run_server (DEFAULT_CONFIG_PATH), }}

/// Log to stderr only, at the level RUST_LOG names (by default
/// "info"): what the subcommands that log use, in place of the
/// server's 'init_tracing'.
fn init_stderr_tracing (
) {
  tracing_subscriber::fmt()
    . with_env_filter (
      tracing_subscriber::EnvFilter::try_from_default_env ()
      . unwrap_or_else ( |_| tracing_subscriber::EnvFilter::new ("info") ) )
    . init (); }

/// Pre-flight used by bash/start-servers.sh: run the same
/// 'load_config' the server runs at startup (TOML parse +
/// skgrepo-set/path validation) and exit 0/1, reporting a bad config
/// exactly the way the real startup does (via 'die_bad_config'). No
/// tracing and no file walk. Its warnings (unknown keys) are
/// printed, one per line, and do not change the exit status.
fn run_check_config (
  args : &[String],
) -> Result<(), Box<dyn Error>> {
  let config_path: String =
    if args . len() > 2 { args[2] . clone() }
    else { DEFAULT_CONFIG_PATH . to_string() };
  match load_config (&config_path) {
    Ok (( _config, warnings )) => {
      for warning in &warnings {
        println! ("Warning: {}", warning); }
      Ok (( )) },
    Err (e) => die_bad_config (&config_path, e) }}

/// The real server start. load_config runs on every launch -- via
/// start-servers.sh, a cargo-watch auto-restart, or a manual
/// 'cargo run' -- so routing its failure through 'die_bad_config'
/// guarantees a bad skgconfig.toml is reported clearly (in red on a
/// terminal) no matter how skg was (re)started, rather than the
/// default '?' that dumps an unreadable Debug blob of the whole file.
/// The connections that arrive before the graph is loaded are each
/// told the server is initializing ('busysignal_accept_loop').
fn run_server (
  config_path : &str,
) -> Result<(), Box<dyn Error>> {
  { // The run folder follows the config path as given (made absolute,
    // not canonical), so a symlinked config gets its folder beside the
    // symlink, where the start script and the clients look.
    let config_path_as_given : PathBuf =
      absolute (config_path)
      . unwrap_or_else ( |_| PathBuf::from (config_path) );
    set_run_folder_from_config_path_as_given (&config_path_as_given); }
  let (config, config_warnings) : (SkgConfig, Vec<String>) =
    match load_config (config_path) {
      Ok (loaded) => loaded,
      Err (e)     => die_bad_config (config_path, e) };

  init_tracing (&config);
  for warning in &config_warnings {
    tracing::warn! ("{}", warning); }
  assert_herald_styles_consistent ();
  log_server_binary_and_its_age ();

  let listener: TcpListener = // precedes initialize_dbs so Emacs can connect during init
    TcpListener::bind (
      & format! ("0.0.0.0:{}", config . port) ) ?;
  tracing::info! (port = config . port,
                  "Listening for Emacs connections");
  listener . set_nonblocking (true) ?;

  // The "busy signal". See definition of 'busysignal_accept_loop'.
  let init_done: Arc<AtomicBool> =
    Arc::new (AtomicBool::new (false));
  let busysignal_handle: std::thread::JoinHandle<()> =
    spawn_busysignal_thread (&listener, &init_done, &config) ?;

  install_shutdown_signal_handler ();

  let ( env,
        InitContextHandoff { had_id_set,
                             all_node_gnids,
                             mentioned_gnids,
                             map_to_content,
                             map_to_containers },
        nodes,
        follow_rule_warnings )
      : (SkgEnv, InitContextHandoff, Vec<Graphnode>, Vec<String>) =
    { let _span : tracing::span::EnteredSpan = tracing::info_span! (
        "initialize_dbs") . entered ();
      initialize_dbs (&config) };
  let attribution_warnings : Vec<String> =
    attribution_problems ( &config, owned_attributions (&config, &nodes) );
  for warning in &attribution_warnings {
    tracing::warn! ("{}", warning); }
  drop (nodes); // 'initialize_dbs' checked and used them; nothing here needs them.
  for warning in &follow_rule_warnings {
    tracing::warn! ("{}", warning); }
  let manifest_warnings : Vec<String> =
    foreign_section_warnings (&config);
  for warning in &manifest_warnings {
    tracing::warn! ("{}", warning); }
  // GHC builds the herald script while the rest starts up.
  env . runtime . herald_schemes . start_building_in_background ();
  let runtime = env . runtime_snapshot ();
  compute_context_rankings (
    &runtime . tantivy_index, had_id_set, all_node_gnids,
    mentioned_gnids, map_to_content, map_to_containers );
  let (_repo_watcher, watcher_warnings) : (Option<RepoWatcherHandle>, Vec<String>) =
    // Files changed on disk are reloaded as they change, while the server serves.
    start_repo_watcher_else_warning ( env . clone () );
  for warning in &watcher_warnings {
    tracing::warn! ("{}", warning); }
  env . runtime . record_startup_warnings (
    config_warnings . into_iter () . chain (follow_rule_warnings)
      . chain (manifest_warnings) . chain (watcher_warnings)
      . chain (attribution_warnings) . collect () );

  init_done . store (true, Ordering::Release);
  busysignal_handle . join ()
    . expect ("busysignal thread panicked");
  listener . set_nonblocking (false) ?;
  tracing::info! ("Server ready.");
  if config . beep_when_server_becomes_available {
    play_ready_sound_in_background (); }

  serve (env, listener)
    . map_err ( |e| Box::new (e)
                 as Box<dyn Error>) ?;
  Ok (( )) }

/// Spawn the thread that answers, on a clone of 'listener', each
/// connection arriving before 'init_done' is set
/// ('busysignal_accept_loop').
fn spawn_busysignal_thread (
  listener  : &TcpListener,
  init_done : &Arc<AtomicBool>,
  config    : &SkgConfig,
) -> Result<std::thread::JoinHandle<()>, Box<dyn Error>> {
  let init_done_clone: Arc<AtomicBool> =
    Arc::clone (init_done);
  let busysignal_listener: TcpListener =
    listener . try_clone () ?;
  let logs_dir_for_busysignal : String =
    config . logs_dir () . display () . to_string ();
  Ok ( std::thread::spawn ( move || {
    busysignal_accept_loop (
      busysignal_listener,
      init_done_clone,
      &logs_dir_for_busysignal ); } )) }

/// Start the repo watcher. If it cannot start, the server runs
/// without it, and the second value is the warning saying so.
fn start_repo_watcher_else_warning (
  env : SkgEnv,
) -> (Option<RepoWatcherHandle>, Vec<String>) {
  match start_repo_watcher (env) {
    Ok (handle) => (Some (handle), Vec::new ()),
    Err (e) => (None, vec! [ format! (
      "The server cannot watch the skgrepo directories, so files changed on disk are not reloaded until a rebuild: {}",
      e ) ] ), } }

/// shared/herald-styles.json is embedded at compile time, so an
/// inconsistency in it is a build defect, not a runtime condition.
fn assert_herald_styles_consistent (
) {
  let herald_style_problems : Vec<String> =
    herald_styles_inconsistencies ();
  assert! ( herald_style_problems . is_empty (),
            "shared/herald-styles.json is inconsistent:\n{}",
            herald_style_problems . join ("\n") ); }

/// Log which binary this is and how old it is, so a stale
/// long-running server (one predating a code change) is obvious
/// from the logs.
fn log_server_binary_and_its_age (
) {
  let exe : std::path::PathBuf =
    std::env::current_exe ()
    . unwrap_or_else ( |_| "unknown" . into () );
  let age : String =
    exe . metadata ()
    . and_then ( |m| m . modified () )
    . ok () . and_then ( |t| t . elapsed () . ok () )
    . map ( |d| { let s : u64 = d . as_secs ();
                  format! ( "{}h {}m {}s",
                            s / 3600, (s % 3600) / 60, s % 60 ) } )
    . unwrap_or_else ( || "unknown" . to_string () );
  tracing::info! ( exe = %exe . display (),
                   binary_age = %age,
                   "Server binary" ); }

/// The attribution subcommands ('docs/follows.org', "Attribution"):
///   check-attributions CONFIG
///     prints what is doubtful in the owned skgrepos' attributions;
///   fix-attributions CONFIG OLD SKGREPO
///     rewrites each attribution whose remote hash or skgrepo name is
///     OLD to name SKGREPO as it is now;
///   show-followed-original CONFIG FOLLOW_ID
///     prints the original's home file at the commit the follow records.
fn run_attribution_command (
  args : &[String],
) -> Result<(), Box<dyn Error>> {
  let argument_count : usize = match args[1] . as_str () {
    "check-attributions" => 3,
    "fix-attributions"   => 5,
    _                    => 4, }; // show-followed-original
  if args . len () != argument_count {
    exit_with_usage (&args[1]); }
  let config_path : &str = &args[2];
  let (config, _warnings) : (SkgConfig, Vec<String>) =
    match load_config (config_path) {
      Ok (loaded) => loaded,
      Err (e)     => die_bad_config (config_path, e) };
  match args[1] . as_str () {
    "check-attributions" => {
      let files = owned_attributed_files (&config) ?;
      let problems : Vec<String> = attribution_problems (
        &config, files . iter () . filter_map ( |(_, _, node_fs)| node_fs . attribution . as_ref () ));
      println! ( "{} attributed followers in the owned skgrepos.", files . len () );
      for problem in &problems { println! ("{}", problem); }
      Ok (( )) },
    "fix-attributions" => {
      let rewritten = rewrite_attributions (
        &config, &args[3], &SkgrepoName::from (args[4] . as_str ()) ) ?;
      for path in &rewritten { println! ("Rewrote {}", path . display ()); }
      println! ( "{} files rewritten.", rewritten . len () );
      Ok (( )) },
    _ => { // show-followed-original
      print! ( "{}", followed_original_at_follow_time (
        &config, &ID::from (args[3] . as_str ()) ) ? );
      Ok (( )) }, }}

/// Print a subcommand's usage to stderr, and exit(2): the arguments
/// given it do not fit it.
fn exit_with_usage (
  subcommand_name : &str,
) -> ! {
  let subcommand : &Subcommand = subcommand_named (subcommand_name)
    . expect ("exit_with_usage is called only for a subcommand");
  eprint! ("{}", usage_text (&running_executable_for_user (), subcommand));
  std::process::exit (2); }

/// Report a config-load failure and exit(1). Bold red when stderr is a
/// terminal; plain text otherwise (e.g. the start script's log), so the
/// message reads cleanly wherever skg's stderr points. Routing every
/// 'load_config' failure here -- the real startup and the
/// 'check-config' pre-flight alike -- means a bad skgconfig.toml is
/// reported identically no matter how skg was launched.
fn die_bad_config (
  config_path : &str,
  err         : Box<dyn Error>,
) -> ! {
  let msg : String = format! (
    "Invalid skg config '{}': {}", config_path, err);
  if std::io::IsTerminal::is_terminal (&std::io::stderr ()) {
    eprintln! ("\x1b[1;31m{}\x1b[0m", msg); // bold red on a terminal
  } else {
    eprintln! ("{}", msg); }
  std::process::exit (1); }

/// During initialization, accept connections and reply
/// with an "initializing" message to every request line.
fn busysignal_accept_loop (
  listener  : TcpListener,
  init_done : Arc<AtomicBool>,
  logs_dir  : &str,
) {
  let init_msg : String = format! (
    "((busy-initializing . \"Server is initializing, please wait. \
     See {}/server-to-user.log for progress.\"))\n",
    logs_dir );
  while ! init_done . load (Ordering::Acquire) {
    match listener . accept () {
      Ok (( stream, addr )) => {
        let mut stream: std::net::TcpStream = stream;
        tracing::debug! ("Busysignal: connection from {}", addr);
        stream . set_nonblocking (false)
          . ok ();
        // Set a read timeout so we don't block forever
        // if init finishes while we're mid-read.
        stream . set_read_timeout (
          Some (std::time::Duration::from_millis (
            BUSYSIGNAL_READ_TIMEOUT_MS )) )
          . ok ();
        let mut reader: BufReader<std::net::TcpStream> =
          BufReader::new (
            stream . try_clone ()
              . expect ("try_clone in busysignal") );
        let mut line: String = String::new ();
        while let Ok (n) =
          reader . read_line (&mut line) {
            if n == 0 { break; }
            let _: Result<(), _> =
              stream . write_all (init_msg . as_bytes ());
            line . clear ();
            if init_done . load (Ordering::Acquire) {
              break; } } }
      Err (ref e)
        if e . kind ()
           == std::io::ErrorKind::WouldBlock => {
          std::thread::sleep (
            std::time::Duration::from_millis (
              BUSYSIGNAL_POLL_INTERVAL_MS ) ); }
      Err (e) => {
        tracing::warn! ("Busysignal accept error: {}", e); } } } }

fn play_ready_sound_in_background (
) {
  const READY_SOUND : &str =
    "/home/sound/beep-glorious.wav";
  if ! Path::new (READY_SOUND) . exists () {
    tracing::debug! (
      sound = READY_SOUND,
      "Ready sound not found; skipping playback" );
    return; }
  std::thread::spawn ( || {
    let result : Result<std::process::ExitStatus, std::io::Error> =
      Command::new ("pw-play")
      . arg (READY_SOUND)
      . stdin (Stdio::null ())
      . stdout (Stdio::null ())
      . stderr (Stdio::null ())
      . status ();
    if let Err (e) = result {
      tracing::debug! (
        error = %e,
        "Ready sound playback failed" ); } } );
}

/// Safely ends upon receiving any SIGINT:
///  -Ctrl-C
///  -`kill
///  -INT`/`kill -2`
///  -SIGTERM (plain `kill`)
///  -SIGHUP (terminal close)
/// The `termination` feature on the `ctrlc` crate is what enables
/// SIGTERM and SIGHUP coverage;
/// without it, only SIGINT would be caught.
fn install_shutdown_signal_handler (
) {
  ctrlc::set_handler ( move || {
    tracing::info! ("Received shutdown signal...");
    tracing::info! ("Shutdown complete.");
    std::process::exit (0);
  } ) . expect ("Error setting Ctrl+C handler"); }

/// Compute prominence sources for search ranking.
/// Fully in-Rust-graph: all data is pre-computed from Graphnodes at init.
/// Consumes (and frees) the large lookup maps after use.
fn compute_context_rankings (
  tantivy_index     : &TantivyIndex,
  had_id_set        : HashSet<ID>,
  all_node_gnids   : HashSet<ID>,
  mentioned_gnids  : HashSet<ID>,
  map_to_content    : MapToContent,
  map_to_containers : MapToContainers,
) {
  let _span : tracing::span::EnteredSpan = tracing::info_span! (
    "context_computation") . entered ();
  match compute_and_store_prominence_sources (
    tantivy_index,
    &had_id_set,
    &all_node_gnids,
    &mentioned_gnids,
    &map_to_content,
    &map_to_containers )
  { Ok (_) => {}
    Err (e) => { tracing::warn! (
      error = %e,
      "context computation failed, \
       search results will not have context-based ranking"
    ); }} }

fn run_import (
  args : &[String],
) -> Result<(), Box<dyn Error>> {
  if args . len() < 5 {
    exit_with_usage (&args[1]); }
  let org_dir    : &Path       = Path::new (&args[2]);
  let output_dir : &Path       = Path::new (&args[3]);
  let skgrepo    : SkgrepoName  = SkgrepoName::from (&args[4]);
  let stats : ImportStats =
    match import_org_roam_directory (org_dir, output_dir, &skgrepo) {
      Ok (stats) => stats,
      Err (e) => { // printed plainly; a returned error's newlines would be escaped
        eprintln! ("{}", e);
        std::process::exit (1); }};
  tracing::info! ("{}", stats);
  for err in &stats . errors {
    tracing::warn! ("  {}", err); }
  println! ( // reminder printed in yellow
    "\x1b[1;33mRemember to commit the imported .skg files in {:?} to git, \
     so that the diff view can detect changes.\x1b[0m",
    output_dir );
  Ok (( )) }

/// Server-free entry point for the org export. The
/// primary, documented path is the Emacs command
/// 'skg-export-some-to-org' (the "export to org" TCP endpoint); this
/// subcommand runs the same core for scripting and testing.
///
/// USAGE: cargo run --bin skg -- export-org [config-path] [skgrepo-restriction] [output-dir] [--include-overPrivateText-telescopes] [--roots-in SKGREPO]
/// (skgrepo-restriction, the most private skgrepo to export, defaults to the
/// config's most private skgrepo, output-dir to "org-exports";
/// '--roots-in' exports only the roots homed in SKGREPO).
/// output-dir is resolved against the current working directory; an
/// absolute path is used as-is.
fn run_export_org (
  args : &[String],
) -> Result<(), Box<dyn Error>> {
  let include_overPrivateText_telescopes : bool =
    args . iter () . any ( |arg| arg == "--include-overPrivateText-telescopes" );
  let mut roots_in : Option<SkgrepoName> = None;
  let mut positional : Vec<&String> = Vec::new ();
  let mut rest = args . iter () . skip (2);
  while let Some (arg) = rest . next () {
    match arg . as_str () {
      "--include-overPrivateText-telescopes" => {},
      "--roots-in" => roots_in = Some ( SkgrepoName::from (
        rest . next () . ok_or ("--roots-in needs a skgrepo") ? . as_str () )),
      _ => positional . push (arg), }}
  let config_path : String =
    if ! positional . is_empty () { positional[0] . clone () }
    else { DEFAULT_CONFIG_PATH . to_string() };
  let config : SkgConfig =
    load_config (&config_path) ? . 0;
  let restriction : SkgrepoRestriction =
    if positional . len () > 1 {
      SkgrepoRestriction::named (
        &config, SkgrepoName::from (positional[1] . as_str()) ) ? }
    else { SkgrepoRestriction::unrestricted (&config) };
  let output_dir : String =
    if positional . len () > 2 { positional[2] . clone () }
    else { "org-exports" . to_string() };
  let nodes : Vec<Graphnode> =
    read_all_skg_files_from_skgrepos (&config) ?;
  let overPrivateText_pids : Vec<ID> =
    overPrivateText_pids_an_export_releases (
      &export_candidate_pids (&restriction, roots_in . as_ref (), &nodes),
      &nodes, &restriction );
  if ! overPrivateText_pids . is_empty () {
    let pids : String = overPrivateText_pids . iter ()
      . map ( |pid| pid . as_str () )
      . collect::<Vec<&str>> () . join (", ");
    if ! restriction . is_unrestricted () && ! include_overPrivateText_telescopes {
      return Err (format! (
        "export-org would release title or body selected below home for PIDs {} under the skgrepo restriction {}; rerun with --include-overPrivateText-telescopes to approve",
        pids, restriction . most_private_shown ) . into ()); }
    eprintln! (
      "Warning: export-org includes title or body selected below home for PIDs {}.",
      pids ); }
  let output_base : PathBuf =
    std::env::current_dir () ? . join (output_dir);
  let report : ExportReport =
    export_to_org_with_roots_in (
      &restriction, roots_in . as_ref (), &nodes, &output_base ) ?;
  print! ("{}", report . summary ());
  Ok (( )) }

/// Export one skgrepo as an Obsidian vault
/// ('TODO/export-obsidian/plan.org'). It reads that skgrepo's files
/// and no others, and needs no server.
///
/// USAGE: cargo run --bin skg -- export-obsidian [config-path] [skgrepo] [output-dir]
/// (skgrepo defaults to the config's most public owned skgrepo,
/// output-dir to "obsidian-vault"; a foreign skgrepo is refused).
fn run_export_obsidian (
  args : &[String],
) -> Result<(), Box<dyn Error>> {
  let config_path : String =
    args . get (2) . cloned ()
    . unwrap_or_else ( || DEFAULT_CONFIG_PATH . to_string () );
  let config : SkgConfig =
    load_config (&config_path) ? . 0;
  let skgrepo : SkgrepoName = match args . get (3) {
    Some (name) => SkgrepoName::from (name . as_str ()),
    None => config . privacy_ladder () . into_iter () . next ()
      . ok_or ("the config owns no skgrepo") ?, };
  let output_dir : PathBuf = std::env::current_dir () ?
    . join ( args . get (4) . map ( |s| s . as_str () ) . unwrap_or ("obsidian-vault") );
  let vault : RenderedVault =
    export_skgrepo_to_vault (&config, &skgrepo, &output_dir) ?;
  print! ("{}", vault . report . summary ());
  println! ("Wrote {} files to {}.", vault . files . len (), output_dir . display ());
  Ok (( )) }

/// Read a vault that export-obsidian wrote back into .skg files, one
/// folder of OUT-DIR per skgrepo folder of the vault
/// ('server/obsidian/import.rs'). Each such folder must be absent or
/// empty. It needs no server, and touches no configured skgrepo.
///
/// USAGE: cargo run --bin skg -- import-obsidian VAULT-DIR OUT-DIR
fn run_import_obsidian (
  args : &[String],
) -> Result<(), Box<dyn Error>> {
  let (Some (vault_dir), Some (out_dir)) = (args . get (2), args . get (3))
    else { exit_with_usage (&args[1]); };
  let vault : ImportedVault = read_vault (Path::new (vault_dir)) ?;
  let written : usize = write_imported_vault (&vault, Path::new (out_dir)) ?;
  println! ("Wrote {} .skg files, for the skgrepo folder(s) {}, into {}.",
            written, vault . keys () . cloned () . collect::<Vec<String>> () . join (", "), out_dir);
  Ok (( )) }

/// Check a vault against Obsidian's rules ('server/obsidian/vault_check.rs').
/// Exits 1 if it finds a problem.
///
/// USAGE: cargo run --bin skg -- check-obsidian-vault VAULT-DIR
fn run_check_obsidian_vault (
  args : &[String],
) -> Result<(), Box<dyn Error>> {
  let Some (vault) : Option<&String> = args . get (2)
    else { exit_with_usage (&args[1]); };
  let report : VaultCheckReport = check_vault (Path::new (vault)) ?;
  print! ("{}", report . summary ());
  if ! report . problems . is_empty () { std::process::exit (1); }
  Ok (( )) }

/// Set up where log output goes. Four destinations:
///
/// 1. Stderr (always on): human-readable lines like
///      2026-03-09T14:00:00 INFO Listening for Emacs connections port=1730
///    Verbosity is controlled by the RUST_LOG environment variable.
///    Default is "info". Examples:
///      RUST_LOG=debug                              — everything
///      RUST_LOG=info,skg::update_buffer=debug      — one module louder
///    See https://docs.rs/tracing-subscriber/latest/tracing_subscriber/filter/struct.EnvFilter.html
///
/// 2. Human-readable file (always on):
///    Same format and content as stderr,
///    appended to CONFIG.running/START/server-to-user.log
///    ('SkgConfig::logs_dir': CONFIG the config file's path as given
///    to the server, so a symlinked config gets its folder beside the
///    symlink, where the start script and the clients look; START this
///    process's start, so each server run has its own folder).
///    Useful when the server runs in the background and stderr is lost.
///
/// 3. JSON file (when timing_log = true in skgconfig.toml):
///    Appends one JSON object per log event to
///    CONFIG.running/START/server.jsonl. Queryable with jq, e.g.:
///      jq 'select(.fields.message | test("rerender"))' \
///        data/jeff/skgconfig.toml.running/START/server.jsonl
///
/// 4. View snapshots (always on): CONFIG.running/START/views/ holds,
///    for each view, the text it was last sent and the buffer of its
///    last save, each overwritten at every exchange
///    ('server/view_snapshots.rs'). The logs above hold each request's
///    header only; these hold what the buffer looked like.
fn init_tracing (
  config : &SkgConfig,
) {
  use tracing_subscriber as tsub;
  use tracing_appender as tapp;
  use tsub::fmt::format::FmtSpan;
  use tsub::Layer;
  let logs_dir : std::path::PathBuf =
    config . logs_dir ();
  std::fs::create_dir_all (&logs_dir) . ok ();
  let env_filter : tsub::EnvFilter =
    tsub::EnvFilter::try_from_default_env ()
    . unwrap_or_else ( |_| tsub::EnvFilter::new ("info") );
  let stderr_is_tty : bool =
    std::io::IsTerminal::is_terminal (&std::io::stderr ());
  let stderr_layer : Box<dyn Layer<_> + Send + Sync> =
    Box::new (
      tsub::fmt::layer ()
      . with_writer (std::io::stderr)
      . with_target (false)
      . with_ansi (stderr_is_tty)
      . with_span_events (FmtSpan::CLOSE) );
  let user_log_appender : tapp::rolling::RollingFileAppender =
    tapp::rolling::never (&logs_dir, "server-to-user.log");
  let user_log_layer : Box<dyn Layer<_> + Send + Sync> =
    Box::new (
      tsub::fmt::layer ()
      . with_writer (user_log_appender)
      . with_target (false)
      . with_ansi (false) // omit the terminal color escape codes stderr receives
      . with_span_events (FmtSpan::CLOSE) );
  let json_layer : Option<Box<dyn Layer<_> + Send + Sync>> =
    if config . timing_log {
      let file_appender : tapp::rolling::RollingFileAppender =
        tapp::rolling::never (&logs_dir, "server.jsonl");
      Some ( Box::new (
        tsub::fmt::layer ()
        . json ()
        . with_writer (file_appender)
        . with_span_events (FmtSpan::CLOSE) ))
    } else { None };
  tsub::registry ()
    . with (env_filter)
    . with (stderr_layer)
    . with (user_log_layer)
    . with (json_layer)
    . init ();
  skg::view_snapshots::enable (&logs_dir); }
