//! PURPOSE: The herald schemes, which draw each headline's heralds:
//! a Haskell script ('heralds/Main.hs' unless the config's
//! 'herald_schemes' names another) built on the library in
//! 'heralds/Skg/Herald/'. The server builds the script with GHC into
//! 'CONFIG.running/.heralds-build/', runs it, and relays the clients'
//! the heralds of each open view to it ('server/serve/view_heralds.rs').
//!
//! The script reads one s-expression a line on its standard input and
//! answers each with one line ('heralds/Skg/Herald/Protocol.hs'):
//!
//!   (init (sharedData ("NAME" "TEXT")...) (skgrepoLabels ...)) -> (schemes "NAME"...)
//!   (schemes)                                                  -> (schemes "NAME"...)
//!   (render "SCHEME" (outline ...) (draw ...))                 -> (heralds ...)
//!
//! A render may first get '(ask (QID QUESTION)...)', questions about
//! the graph, which the server answers with '(answers (QID ANSWER)...)'
//! ('server/herald_questions.rs') until the script gives the heralds.
//! Any of them may instead get '(error "WHY")'. Before the first
//! request, and whenever the skgrepo labels change, the server sends
//! 'init'. A script that dies, or takes longer than
//! 'SCRIPT_ANSWER_TIMEOUT' to answer, is stopped and started again at
//! the next request. What it writes to its standard error is logged.

use crate::heralds::skgrepo_labels_sexp;
use crate::shared_data::SHARED_FILES;
use crate::types::config::SkgConfig;

use std::io::{BufRead, BufReader, Write};
use std::os::unix::process::CommandExt;
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStdin, Command, Stdio};
use std::sync::mpsc::{Receiver, RecvTimeoutError, channel};
use std::sync::{Arc, Mutex, MutexGuard};
use std::time::{Duration, SystemTime};

/// How long the script may take to answer one request.
pub const SCRIPT_ANSWER_TIMEOUT : Duration = Duration::from_secs (20);

/// The library of herald schemes, 'heralds/' in this server's source
/// tree: every script is built with it on its search path.
pub fn herald_library_dir () -> PathBuf {
  PathBuf::from ( env! ("CARGO_MANIFEST_DIR") ) . join ("heralds") }

/// skg's language ('dsl/' in this server's source tree), which the
/// library reads requests with ('heralds/Skg/Herald/Requests.hs'):
/// every script is built with it on its search path too.
pub fn language_dir () -> PathBuf {
  PathBuf::from ( env! ("CARGO_MANIFEST_DIR") ) . join ("dsl") }

/// The GHC that builds the script: '$SKG_GHC', or else 'ghc' on the PATH.
fn ghc_program () -> String {
  std::env::var ("SKG_GHC") . unwrap_or_else ( |_| "ghc" . to_string () ) }

/// One herald script: where its source is, where it is built, and the
/// process running it, if any. Requests to it are served one at a time.
pub struct HeraldSchemes {
  source    : PathBuf,
  build_dir : PathBuf,
  state     : Arc<Mutex<ScriptState>>,
}

#[derive(Default)]
struct ScriptState {
  /// The built program, or why it could not be built; None before
  /// the first build.
  built   : Option<Result<Built, String>>,
  running : Option<RunningScript>,
}

#[derive(Clone)]
struct Built {
  program  : PathBuf,
  modified : Option<SystemTime>, // the program's, when it was built
}

struct RunningScript {
  child : Child,
  stdin : ChildStdin,
  lines : Receiver<String>,
  /// The 'init' line it was last sent, or None.
  init  : Option<String>,
}

impl Drop for RunningScript {
  fn drop (&mut self) {
    let _ = self . child . kill ();
    let _ = self . child . wait (); }}

impl HeraldSchemes {
  /// The script at SOURCE, built in BUILD_DIR. Nothing runs yet.
  pub fn new (
    source    : PathBuf,
    build_dir : PathBuf,
  ) -> HeraldSchemes {
    HeraldSchemes { source, build_dir,
                    state : Arc::new ( Mutex::new ( ScriptState::default () )) } }

  /// The config's script ('SkgConfig::herald_schemes_path'), built in
  /// '.heralds-build/' of the config's run folder: hidden, so that it
  /// is never taken for the newest run's log folder.
  pub fn for_config (
    config : &SkgConfig,
  ) -> HeraldSchemes {
    let logs_dir : PathBuf = config . logs_dir ();
    let run_folder : &Path = logs_dir . parent () . unwrap_or (&logs_dir);
    HeraldSchemes::new ( config . herald_schemes_path (),
                         run_folder . join (".heralds-build") ) }

  pub fn source (&self) -> &Path { &self . source }

  /// Build the script in a thread of its own, so the first request
  /// need not wait for GHC. A request made meanwhile waits for it.
  pub fn start_building_in_background (&self) {
    let state  : Arc<Mutex<ScriptState>> = self . state . clone ();
    let source : PathBuf = self . source . clone ();
    let build_dir : PathBuf = self . build_dir . clone ();
    std::thread::spawn ( move || {
      let mut state : MutexGuard<ScriptState> = lock (&state);
      if state . built . is_none () {
        state . built = Some ( build (&source, &build_dir) ); }} ); }

  /// The script's answer to RENDER_LINE, '(heralds ...)' or '(error
  /// ...)', after INIT_LINE ('init_line') if the script has not seen it.
  /// Each '(ask ...)' the script sends first is answered with what
  /// ANSWER makes of it.
  pub fn render (
    &self,
    init_line   : &str,
    render_line : &str,
    answer      : &mut dyn FnMut (&str) -> String,
  ) -> Result<String, String> {
    let mut state : MutexGuard<ScriptState> = lock (&self . state);
    if state . built . is_none () {
      state . built = Some ( build (&self . source, &self . build_dir) ); }
    self . ask (&mut state, init_line, render_line, answer) }

  /// The script's schemes, '(schemes "NAME"...)', or '(error ...)'.
  /// The script is built again first, so that one the user changed is
  /// what answers, and restarted if that changed its program.
  pub fn scheme_names (
    &self,
    init_line : &str,
  ) -> Result<String, String> {
    let mut state : MutexGuard<ScriptState> = lock (&self . state);
    let before : Option<Built> =
      state . built . clone () . and_then ( |built| built . ok () );
    let rebuilt : Result<Built, String> = build (&self . source, &self . build_dir);
    let changed : bool = match (&before, &rebuilt) {
      (Some (old), Ok (new)) => old . modified != new . modified,
      _ => true, };
    if changed { state . running = None; }
    state . built = Some (rebuilt);
    self . ask (&mut state, init_line, "(schemes)", &mut |_| "(answers)" . to_string () ) }

  /// LINE's answer, starting the script if it is not running and
  /// sending INIT_LINE first if it has not seen it, and answering each
  /// '(ask ...)' the script sends before it with ANSWER. A script that
  /// fails to answer is stopped, and the request tried once more.
  fn ask (
    &self,
    state     : &mut ScriptState,
    init_line : &str,
    line      : &str,
    answer    : &mut dyn FnMut (&str) -> String,
  ) -> Result<String, String> {
    let program : PathBuf = match &state . built {
      Some (Ok (built)) => built . program . clone (),
      Some (Err (why))  => return Err (why . clone ()),
      None              => return Err ("the herald script is not built" . to_string ()), };
    let mut last_error : String = String::new ();
    for _attempt in 0..2 {
      let alive : bool = match &mut state . running {
        Some (running) => matches! (running . child . try_wait (), Ok (None)),
        None => false, };
      if ! alive {
        state . running = Some ( start (&program) ? ); }
      let running : &mut RunningScript = state . running . as_mut () . unwrap ();
      let result : Result<String, String> = ( || {
        if running . init . as_deref () != Some (init_line) {
          let reply : String = exchange (running, init_line) ?;
          if ! reply . starts_with ("(schemes") {
            return Err ( format! ("the herald script refused its tables: {}", reply )); }
          running . init = Some ( init_line . to_string () ); }
        let mut reply : String = exchange (running, line) ?;
        while reply . starts_with ("(ask") {
          reply = exchange (running, &answer (&reply)) ?; }
        Ok (reply) } ) ();
      match result {
        Ok (reply) => return Ok (reply),
        Err (why) => {
          tracing::warn! ("herald script {}: {}", self . source . display (), why);
          state . running = None;
          last_error = why; }}}
    Err (last_error) }
}

fn lock (
  state : &Arc<Mutex<ScriptState>>,
) -> MutexGuard<'_, ScriptState> {
  state . lock () . unwrap_or_else ( |poisoned| poisoned . into_inner () ) }

/// Build SOURCE with GHC into BUILD_DIR, the library and skg's
/// language on its search path, beside SOURCE's own folder. GHC rebuilds only what changed.
fn build (
  source    : &Path,
  build_dir : &Path,
) -> Result<Built, String> {
  let objects : PathBuf = build_dir . join ("objects");
  std::fs::create_dir_all (&objects) . map_err ( |e| format! (
    "could not make {}: {}", objects . display (), e )) ?;
  let program : PathBuf = build_dir . join ("heralds");
  let source_dir : PathBuf = source . parent () . map (Path::to_path_buf)
    . unwrap_or_else ( || PathBuf::from (".") );
  let mut ghc : Command = Command::new ( ghc_program () );
  dies_with_this_thread (&mut ghc);
  let output = ghc
    . arg ("-O1") . arg ("-v0")
    . arg ( format! ( "-i{}:{}:{}", source_dir . display (),
                      herald_library_dir () . display (),
                      language_dir () . display () ))
    . arg ("-outputdir") . arg (&objects)
    . arg ("-o") . arg (&program)
    . arg (source)
    . output ()
    . map_err ( |e| format! (
      "could not run GHC ('{}') to build the herald script {}: {}",
      ghc_program (), source . display (), e )) ?;
  if ! output . status . success () {
    return Err ( format! (
      "GHC could not build the herald script {}:\n{}",
      source . display (),
      String::from_utf8_lossy (&output . stderr) . trim_end () )); }
  let modified : Option<SystemTime> =
    std::fs::metadata (&program) . and_then ( |m| m . modified () ) . ok ();
  tracing::info! ("Built the herald script {}", source . display ());
  Ok ( Built { program, modified } ) }

/// Have the command's process killed when the thread that spawns it
/// ends, as it does when the server exits. Without this, GHC outlived
/// a server stopped mid-build and wrote its build folder back into a
/// run folder already deleted (a test's, say). Only for a process the
/// spawning thread waits on: the script, started by whichever thread
/// first asks for it, instead ends when the server's end of its
/// standard input closes.
fn dies_with_this_thread (
  command : &mut Command,
) {
  let parent : libc::pid_t = std::process::id () as libc::pid_t;
  // SAFETY: the closure runs in the child between fork and exec, and
  // makes only async-signal-safe system calls.
  unsafe {
    command . pre_exec ( move || {
      if libc::prctl ( libc::PR_SET_PDEATHSIG, libc::SIGKILL ) != 0 {
        return Err ( std::io::Error::last_os_error () ); }
      // The server may have died before the prctl took hold.
      if libc::getppid () != parent {
        return Err ( std::io::Error::other ("the server has exited") ); }
      Ok (()) } ); }}

/// Start the built program, its answers read line by line in a thread
/// of their own and its standard error logged.
fn start (
  program : &Path,
) -> Result<RunningScript, String> {
  let mut child : Child = Command::new (program)
    . stdin (Stdio::piped ())
    . stdout (Stdio::piped ())
    . stderr (Stdio::piped ())
    . spawn ()
    . map_err ( |e| format! ( "could not start the herald script {}: {}",
                              program . display (), e )) ?;
  let stdin = child . stdin . take () . unwrap ();
  let stdout = child . stdout . take () . unwrap ();
  let stderr = child . stderr . take () . unwrap ();
  let (sender, lines) = channel::<String> ();
  std::thread::spawn ( move || {
    for line in BufReader::new (stdout) . lines () . map_while (Result::ok) {
      if sender . send (line) . is_err () { break; }}} );
  std::thread::spawn ( move || {
    for line in BufReader::new (stderr) . lines () . map_while (Result::ok) {
      tracing::warn! ("herald script: {}", line); }} );
  Ok ( RunningScript { child, stdin, lines, init : None } ) }

/// Send LINE, and read the one line that answers it.
fn exchange (
  running : &mut RunningScript,
  line    : &str,
) -> Result<String, String> {
  writeln! (running . stdin, "{}", line)
    . and_then ( |()| running . stdin . flush () )
    . map_err ( |e| format! ("could not write to it: {}", e)) ?;
  match running . lines . recv_timeout (SCRIPT_ANSWER_TIMEOUT) {
    Ok (answer) => Ok (answer),
    Err (RecvTimeoutError::Timeout) => Err ( format! (
      "it took more than {} seconds to answer", SCRIPT_ANSWER_TIMEOUT . as_secs () )),
    Err (RecvTimeoutError::Disconnected) => Err ( "it stopped" . to_string () ), }}

/// TEXT as a string on one line of the script's protocol: the
/// backslash, the double quote and the newline escaped.
pub fn quote_for_script (
  text : &str,
) -> String {
  let mut quoted : String = String::with_capacity ( text . len () + 2 );
  quoted . push ('"');
  for ch in text . chars () {
    match ch {
      '\\' => quoted . push_str ("\\\\"),
      '"'  => quoted . push_str ("\\\""),
      '\n' => quoted . push_str ("\\n"),
      '\r' => quoted . push_str ("\\r"),
      _    => quoted . push (ch), }}
  quoted . push ('"');
  quoted }

/// The 'init' line for CONFIG: the files of 'shared/' and the skgrepo
/// labels ('skgrepo_labels_sexp', whose strings hold no newline).
pub fn init_line (
  config : &SkgConfig,
) -> String {
  let shared : Vec<String> = SHARED_FILES . iter ()
    . map ( |(name, text)| format! ( "({} {})", quote_for_script (name),
                                     quote_for_script (text) ))
    . collect ();
  format! ( "(init (sharedData {}) {})",
            shared . join (" "), skgrepo_labels_sexp (config) ) }

#[cfg(test)]
#[path = "../tests/unit/herald_schemes.rs"]
mod tests;
