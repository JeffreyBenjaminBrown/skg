//! The answers to a save request ('docs/api-and-formats.org', "Save
//! buffer"): 'SaveResponse', the save's answer once the pipeline
//! finishes, and the functions that send it, a refusal, or a preview's
//! answer, choosing among the confirmations a save may ask for.

use crate::diff_view::change_leaves::BufferProcessedSummary;
use crate::from_text::strandeds::StrandedRelationship;
use crate::serve::protocol::TcpToClient;
use crate::serve::handlers::telescope_hoist::{
  HoistCandidate,
  confirmation_response as hoist_confirmation_response,
};
use crate::serve::handlers::text_release::{
  TextReleaseDecision, save_rerender_challenge_response};
use crate::serve::util::{
  format_string_list_sexp,
  buffer_response_entries,
  format_fork_confirmation_response_sexp,
  send_response_with_length_prefix,
  sexp_to_client_string,
  string_atom_sexp,
  string_entry_sexp,
  tag_sexp_response };
use crate::types::viewnode::ViewnodeId;
use crate::types::views_state::ViewforestId;
use crate::view_text_delta::{changed_headlines, changed_headlines_entry};
use super::SavePointPosition;

use sexp::{Sexp, Atom};
use std::net::TcpStream;

/// The ordinary terminal message in the save protocol. Hoist, fork, and
/// text-release confirmations are alternative terminal messages.
/// Contains the re-rendered saved buffer and any warnings/errors when sent.
/// See <docs/api-and-formats.org § Save buffer> for the full sequence:
///   save-lock → save-relax-lock → collateral-view* → save-result.
pub struct SaveResponse {
  pub saved_view          : String,
  pub errors              : Vec<String>,
  pub warnings            : Vec<String>,
  pub save_point_position : Option<SavePointPosition>,
  /// Some when this save found fork candidates and was not pre-approved:
  /// nothing was skgsave-committed, 'saved_view' instead holds the write-protected
  /// fork-confirmation buffer, and this holds the one-line minibuffer
  /// prompt. The handler then sends a 'fork-confirmation' message rather
  /// than 'save-result'. None for an ordinary save.
  pub fork_confirmation   : Option<String>,
  /// Some when this save found an overPrivateText current disk telescope without an
  /// exact publication approval. This is checked before fork confirmation;
  /// nothing was skgsave-committed and the response contains no title/body text.
  pub hoist_confirmation  : Option<Vec<HoistCandidate>>,
  /// Fully tagged overPrivateText-telescope-confirmation response produced after the
  /// save's rerenders have been staged but before any text is released.
  /// It names the views whose rerender was withheld, which a "rerender
  /// views" request releases ('rerender_views.rs').
  pub text_release_confirmation : Option<String>,
  /// Some when a home skgrepo move would strand relationships and the request
  /// carried no review of them: nothing was skgsave-committed, and the
  /// handler sends a 'strandeds-confirmation' listing these. Checked
  /// before every other confirmation.
  pub strandeds_confirmation : Option<Vec<StrandedRelationship>>,
  /// Some when the save's deletes would strip records the skgrepo
  /// restriction keeps out and the request carried no
  /// '(delete-from ...)': nothing was skgsave-committed, and the
  /// handler sends a 'delete-from-confirmation' naming this count of
  /// such records. Checked before every other confirmation.
  pub delete_from_confirmation : Option<usize>,
  /// Some when the saved buffer is one of the diff view's: the
  /// processed summary the client shows after the save.
  pub processed_summary   : Option<BufferProcessedSummary>,
  /// The redraw delta from the saved buffer's text to 'saved_view'
  /// ('changed_headlines'): Some on a save-result whose texts differ
  /// only in headline lines, None otherwise.
  pub changed_headlines   : Option<Vec<ViewnodeId>>,
  /// What the save hid and stopped hiding, and each removal from a
  /// forker that hid nothing ('hide_report_lines' in
  /// 'server/from_text/hide_report.rs'). Sent as '(hides ...)' when
  /// not empty.
  pub hides               : Vec<String>,
  /// True for the answer to a save sent with '(preview . "true")',
  /// which wrote nothing: the handler sends it as 'save-preview'.
  pub preview             : bool,
}

impl SaveResponse {
  /// The response of a save that skgsave-committed and rerendered
  /// 'saved_buffer_text' as 'saved_view'.
  pub fn saved (
    saved_buffer_text  : &str,
    saved_view         : String,
    errors             : Vec<String>,
    warnings           : Vec<String>,
    processed_summary  : Option<BufferProcessedSummary>,
  ) -> SaveResponse {
    let changed_headlines : Option<Vec<ViewnodeId>> =
      changed_headlines (saved_buffer_text, &saved_view);
    SaveResponse { saved_view, errors, warnings, processed_summary,
                   changed_headlines,
                   .. SaveResponse::empty () } }

  /// A save that skgsave-committed nothing, asking to review the
  /// relationships its home skgrepo moves would strand.
  pub fn strandeds_confirmation (
    warnings  : Vec<String>,
    strandeds : Vec<StrandedRelationship>,
  ) -> SaveResponse {
    SaveResponse { warnings,
                   strandeds_confirmation : Some (strandeds),
                   .. SaveResponse::empty () } }

  /// A save that skgsave-committed nothing, asking where its deletes
  /// may strip the deleted IDs: 'count' records the skgrepo restriction
  /// keeps out name a deleted graphnode.
  pub fn delete_from_confirmation (
    warnings : Vec<String>,
    count    : usize,
  ) -> SaveResponse {
    SaveResponse { warnings,
                   delete_from_confirmation : Some (count),
                   .. SaveResponse::empty () } }

  /// A save that skgsave-committed nothing, asking to approve
  /// publishing overPrivateText telescopes.
  pub fn hoist_confirmation (
    warnings   : Vec<String>,
    candidates : Vec<HoistCandidate>,
  ) -> SaveResponse {
    SaveResponse { warnings,
                   hoist_confirmation : Some (candidates),
                   .. SaveResponse::empty () } }

  /// A save that skgsave-committed nothing, holding the fork-confirmation
  /// buffer and its prompt.
  pub fn fork_confirmation (
    warnings : Vec<String>,
    buffer   : String,
    prompt   : String,
  ) -> SaveResponse {
    SaveResponse { saved_view : buffer, warnings,
                   fork_confirmation : Some (prompt),
                   .. SaveResponse::empty () } }

  /// The answer to a save sent as a preview, which wrote nothing: what
  /// the save would hide and stop hiding.
  pub fn preview (
    warnings : Vec<String>,
    hides    : Vec<String>,
  ) -> SaveResponse {
    SaveResponse { warnings, hides, preview : true,
                   .. SaveResponse::empty () } }

  /// A save whose rerender holds text the skgrepo restriction may not
  /// release without approval: the challenge, naming the views whose
  /// rerender is withheld, and no text.
  pub fn text_release_challenge (
    decision                : &TextReleaseDecision,
    withheld_viewforest_ids : &[ViewforestId],
  ) -> SaveResponse {
    SaveResponse { text_release_confirmation :
                     save_rerender_challenge_response (
                       decision, withheld_viewforest_ids ),
                   .. SaveResponse::empty () } }

  fn empty (
  ) -> SaveResponse {
    SaveResponse {
      saved_view                : String::new (),
      errors                    : Vec::new (),
      warnings                  : Vec::new (),
      save_point_position       : None,
      fork_confirmation         : None,
      hoist_confirmation        : None,
      text_release_confirmation : None,
      strandeds_confirmation    : None,
      delete_from_confirmation  : None,
      processed_summary         : None,
      changed_headlines         : None,
      hides                     : Vec::new (),
      preview                   : false, } }

  /// Format: ((content "...") (errors (...)) (warnings (...))
  /// POINT... (processed-summary ...) (hides ("..." ...))
  /// (changed-headlines (V...))), where the point entries, the
  /// processed summary, the hides and the redraw delta are there when
  /// the save has them.
  fn to_sexp_string (&self) -> String {
    let mut items : Vec<Sexp> = buffer_response_entries (
      & self . saved_view, & self . errors, & self . warnings );
    if let Some (point_position) = &self . save_point_position {
      push_save_point_position_to_sexp_items (&mut items, point_position); }
    if let Some (processed_summary) = &self . processed_summary {
      items . push (processed_summary . to_sexp ()); }
    if ! self . hides . is_empty () {
      items . push ( format_string_list_sexp ("hides", & self . hides) ); }
    if let Some (changed_headlines) = &self . changed_headlines {
      items . push (changed_headlines_entry (changed_headlines)); }
    sexp_to_client_string (&Sexp::List (items)) }

  /// Format: ((hides ("..." ...)) (errors (...)) (warnings (...))):
  /// the answer to a preview, whose hides are there even when empty.
  fn to_preview_sexp_string (&self) -> String {
    sexp_to_client_string ( &Sexp::List ( vec! [
      format_string_list_sexp ("hides", & self . hides),
      format_string_list_sexp ("errors", & self . errors),
      format_string_list_sexp ("warnings", & self . warnings) ] )) }}

/// Send the answer to a save the pipeline finished: a preview's,
/// a confirmation the save asks for (each checked in this order),
/// or else its save-result.
pub(super) fn send_save_response (
  stream        : &mut TcpStream,
  save_response : &SaveResponse,
) {
  if save_response . preview {
    send_response_with_length_prefix (
      stream,
      & tag_sexp_response (
        TcpToClient::SavePreview,
        & save_response . to_preview_sexp_string () ));
    return; }
  if let Some (count) = save_response . delete_from_confirmation {
    send_response_with_length_prefix (
      stream,
      & tag_sexp_response (
        TcpToClient::DeleteFromConfirmation,
        & delete_from_confirmation_response (count) ));
    return; }
  if let Some (strandeds) = &save_response . strandeds_confirmation {
    send_response_with_length_prefix (
      stream,
      & tag_sexp_response (
        TcpToClient::StrandedsConfirmation,
        & strandeds_confirmation_response (strandeds) ));
    return; }
  match (&save_response . hoist_confirmation,
         &save_response . fork_confirmation,
         &save_response . text_release_confirmation) {
    (Some (candidates), _, _) =>
      send_response_with_length_prefix (
        stream,
        & tag_sexp_response (
          TcpToClient::TelescopeHoistConfirmation,
          &hoist_confirmation_response (candidates) )),
    (None, Some (to_minibuffer), _) =>
      // A save that found forks and was not approved: nothing
      // skgsave-committed; send the confirmation buffer instead of a
      // save-result.
      send_response_with_length_prefix (
        stream,
        & tag_sexp_response (
          TcpToClient::ForkConfirmation,
          & format_fork_confirmation_response_sexp (
            & save_response . saved_view, to_minibuffer ))),
    (None, None, Some (confirmation)) =>
      send_response_with_length_prefix (stream, confirmation),
    (None, None, None) =>
      send_response_with_length_prefix (
        stream,
        & tag_sexp_response (
          TcpToClient::SaveResult,
          & save_response . to_sexp_string () )), } }

/// Answer a refused save: 'save-result' with no content, the refusal
/// as its one error, and the request's point position.
pub(super) fn send_save_refusal (
  stream              : &mut TcpStream,
  error               : &str,
  warnings            : &[String],
  save_point_position : &Option<SavePointPosition>,
) {
  send_response_with_length_prefix (
    stream,
    & tag_sexp_response (
      TcpToClient::SaveResult,
      & sexp_to_client_string ( &empty_response_sexp (
        error, warnings, save_point_position )) )); }

/// Create an s-expression with nil content and an error message.
fn empty_response_sexp (
  error_buffer_content : &str,
  warnings             : &[String],
  save_point_position   : &Option<SavePointPosition>,
) -> Sexp {
  let mut items : Vec<Sexp> = vec! [
    Sexp::List ( vec! [
      Sexp::Atom ( Atom::S ( "content" . to_string () )),
      Sexp::Atom ( Atom::S ( "nil" . to_string () )) ] ),
    Sexp::List ( vec! [
      Sexp::Atom ( Atom::S ( "errors" . to_string () )),
      Sexp::List ( vec! [
        Sexp::Atom ( Atom::S (
          error_buffer_content . to_string () )) ] ) ] ),
    Sexp::List ( vec! [
      Sexp::Atom ( Atom::S ( "warnings" . to_string () )),
      Sexp::List (
        warnings . iter ()
          . map ( |warning| Sexp::Atom (
            Atom::S ( warning . clone () )) )
          . collect () ) ] ) ];
  if let Some (point_position) = save_point_position {
    push_save_point_position_to_sexp_items (
      &mut items, point_position ); }
  Sexp::List (items) }

fn push_save_point_position_to_sexp_items (
  items          : &mut Vec<Sexp>,
  point_position : &SavePointPosition,
) {
  items . push (
    Sexp::List ( vec! [
      Sexp::Atom ( Atom::S (
        "point-lines-below-focused-headline" . to_string () )),
      Sexp::Atom ( Atom::I (
        point_position . point_lines_below_focused_headline
        as i64 )), ] ));
  items . push (
    Sexp::List ( vec! [
      Sexp::Atom ( Atom::S (
        "point-column" . to_string () )),
      Sexp::Atom ( Atom::I (
        point_position . point_column
        as i64 )), ] ));
  items . push (
    Sexp::List ( vec! [
      Sexp::Atom ( Atom::S (
        "point-screen-lines-below-window-start" . to_string () )),
      Sexp::Atom ( Atom::I (
        point_position . point_screen_lines_below_window_start
        as i64 )), ] )); }

/// The strandeds-confirmation payload: each stranded relationship (its
/// relation, recorder and member IDs, where the save would leave it
/// and its new default), and a prompt. IDs only, no titles: the
/// response precedes any text-release decision.
fn strandeds_confirmation_response (
  strandeds : &[StrandedRelationship],
) -> String {
  let entries : Vec<Sexp> = strandeds . iter ()
    . map ( |stranded| Sexp::List ( vec! [
      string_entry_sexp ("relation", stranded . relationship . relation . relation_name ()),
      string_entry_sexp ("recorder", stranded . relationship . recorder . as_str ()),
      string_entry_sexp ("member",   stranded . relationship . member . as_str ()),
      string_entry_sexp ("relRepo",  stranded . relRepo . as_str ()),
      string_entry_sexp ("default",  stranded . new_default . as_str ()), ] ))
    . collect ();
  let count : usize = strandeds . len ();
  let prompt : String = format! (
    "This move would leave {} relationship{} in {} old, more private skgrepo{}. Nothing was saved. Reset them to their new defaults?",
    count, if count == 1 { "" } else { "s" },
    if count == 1 { "its" } else { "their" },
    if count == 1 { "" } else { "s" } );
  Sexp::List ( vec! [
    Sexp::List ( vec! [ string_atom_sexp ("strandeds"), Sexp::List (entries) ] ),
    string_entry_sexp ("prompt", &prompt), ] ) . to_string () }

/// The delete-from-confirmation payload: how many records the
/// skgrepo restriction keeps out name a graphnode the save deletes,
/// and a prompt, after which the clients ask "Delete from: (c)ancel,
/// (v)isible records only, (a)ll owned records". No IDs: the user
/// could not see these records.
fn delete_from_confirmation_response (
  count : usize,
) -> String {
  let prompt : String = format! (
    "{} record{} in skgrepos the skgrepo restriction keeps out name{} a graphnode this save deletes. Nothing was saved.",
    count, if count == 1 { "" } else { "s" }, if count == 1 { "s" } else { "" } );
  Sexp::List ( vec! [
    Sexp::List ( vec! [ string_atom_sexp ("count"), Sexp::Atom ( Atom::I (count as i64) ) ] ),
    Sexp::List ( vec! [ string_atom_sexp ("prompt"), string_atom_sexp (&prompt) ] ), ] ) . to_string () }

/// Answer a preview whose save would be refused: 'save-preview' with
/// no hides and the refusal's errors and warnings.
pub(super) fn send_preview_refusal (
  stream   : &mut TcpStream,
  errors   : Vec<String>,
  warnings : Vec<String>,
) {
  send_response_with_length_prefix (
    stream,
    & tag_sexp_response (
      TcpToClient::SavePreview,
      & SaveResponse { errors, warnings,
                       .. SaveResponse::preview (Vec::new (), Vec::new ()) }
        . to_preview_sexp_string () )); }

