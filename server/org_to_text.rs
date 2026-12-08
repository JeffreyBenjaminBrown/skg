//! Rendering a viewforest as the Org text a client shows
//! ('viewforest_to_string'): each viewnode's stars, its '(skg ...)'
//! metadata ('viewnode_to_string'), title and body. Reading that text
//! back is 'uninterpreted.rs' and 'parse_metadata_sexp.rs', in
//! 'from_text/buffer_to_viewnodes/'.

use crate::refresh::ancestry::parent_reads_claims;
use crate::attribution::AttributedSkgrepo;
use crate::serve::util::sexp_to_client_string;
use crate::types::misc::SkgrepoName;
use crate::types::tree::forest::ViewForest;
use crate::types::viewnode::{
  FoldAndFocus, Viewnode, ViewnodeKind, Vognode, PropertyMember,
  Occurrence, Ghost, GnidOnlyVognode, NodeEditRequest,
  RelationshipEditRequest, ViewnodeStats, Warrant};
use crate::types::viewnode::folder::Folder;
use crate::types::viewnode::diff::{
  ChangeFacts, ProcessedRequest, ChangeViewnode};

use ego_tree::{NodeRef, Tree};
use sexp::{Atom, Sexp};
use std::error::Error;
use std::iter::once;

/// Render a metadata value as one S-expression atom. Most IDs and skgrepo
/// names print in the familiar bare form; values containing whitespace or
/// other S-expression syntax are quoted and escaped by the `sexp` crate.
pub(crate) fn metadata_value_atom (
  value : &str,
) -> String {
  sexp_to_client_string ( &Sexp::Atom ( Atom::S (value . to_string ()) )) }

/// PURPOSE: Render a view forest to org-mode text.
/// Each forest root starts at level 1.
///
/// ASSUMES: the refresh's tail has computed the derived facts.
pub trait ViewForestRenderRoots {
  fn render_roots<'a> (
    &'a self,
  ) -> Result<Box<dyn Iterator<Item = NodeRef<'a, Viewnode>> + 'a>,
              Box<dyn Error>>;
}

impl ViewForestRenderRoots for ViewForest {
  fn render_roots<'a> (
    &'a self,
  ) -> Result<Box<dyn Iterator<Item = NodeRef<'a, Viewnode>> + 'a>,
              Box<dyn Error>> {
    Ok (Box::new (self . roots ())) }
}

impl ViewForestRenderRoots for Tree<Viewnode> {
  fn render_roots<'a> (
    &'a self,
  ) -> Result<Box<dyn Iterator<Item = NodeRef<'a, Viewnode>> + 'a>,
              Box<dyn Error>> {
    let root_ref : NodeRef<Viewnode> = self . root ();
    let is_viewforest_root : bool =
      matches! (
        & root_ref . value () . kind,
        ViewnodeKind::BufferRoot);
    if ! is_viewforest_root {
      return Err (
        "viewforest_to_string: root is not a BufferRoot" . into() ); }
    Ok (Box::new (root_ref . children ())) }
}

pub fn viewforest_to_string <R> (
  viewforest : &R,
) -> Result < String, Box<dyn Error> >
where R : ViewForestRenderRoots + ?Sized {
  render_view_roots_to_string (
    viewforest . render_roots () ? ) }

fn render_view_roots_to_string <'a> (
  roots  : impl Iterator<Item = NodeRef<'a, Viewnode>>,
) -> Result < String, Box<dyn Error> > {
  fn render_node_subtree_to_org (
    node_ref : NodeRef < Viewnode >,
    level    : usize,
  ) -> Result < String, Box<dyn Error> > {
    let claims_are_read : bool = // under any other parent no child claims
      node_ref . parent () . is_some_and ( |parent|
        parent_reads_claims ( node_ref . tree (), parent . id () ));
    let in_a_flock_folder : bool =
      node_ref . parent () . is_some_and ( |parent| matches! (
        parent . value () . kind, ViewnodeKind::Folder (Folder::Follows) ));
    let mut out : String =
      viewnode_to_text_where_it_stands (
        level, node_ref . value (), claims_are_read, in_a_flock_folder )?;
    for child in node_ref . children () {
      out . push_str (
        & render_node_subtree_to_org (
          child,
          level + 1 )? ); }
    Ok (out) }
  let mut result : String =
    String::new ();
  for child in roots {
    result . push_str (
      & render_node_subtree_to_org ( child, 1 )? ); }
  Ok (result) }

/// A headline of a view as a herald scheme reads it
/// ('heralds/Skg/Herald/View.hs'): its viewnode ID, its parent's, and
/// its metadata as the client's buffer shows it, '(skg ...)'.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct OutlineRow {
  pub vnid     : String,
  pub parent   : Option<String>,
  pub metadata : String,
}

/// The headlines of VIEWFOREST in buffer order, each with the metadata
/// 'viewforest_to_string' gives it. A headline without a viewnode ID
/// is left out, and its children hang from its nearest ancestor that
/// has one.
pub fn viewforest_outline <R> (
  viewforest : &R,
) -> Result < Vec<OutlineRow>, Box<dyn Error> >
where R : ViewForestRenderRoots + ?Sized {
  fn walk (
    node_ref : NodeRef < Viewnode >,
    parent   : Option<&str>,
    rows     : &mut Vec<OutlineRow>,
  ) -> Result < (), Box<dyn Error> > {
    let claims_are_read : bool =
      node_ref . parent () . is_some_and ( |parent|
        parent_reads_claims ( node_ref . tree (), parent . id () ));
    let in_a_flock_folder : bool =
      node_ref . parent () . is_some_and ( |parent| matches! (
        parent . value () . kind, ViewnodeKind::Folder (Folder::Follows) ));
    let vnid : Option<String> =
      node_ref . value () . viewnode_id . as_ref () . map ( |id| id . 0 . clone () );
    if let Some (vnid) = &vnid {
      let metadata_str : String = viewnode_to_string_where_it_stands (
        node_ref . value (), claims_are_read, in_a_flock_folder ) ?;
      rows . push ( OutlineRow {
        vnid     : vnid . clone (),
        parent   : parent . map ( str::to_string ),
        metadata : format! ("(skg {})", metadata_str), } ); }
    let parent_of_children : Option<&str> = vnid . as_deref () . or (parent);
    for child in node_ref . children () {
      walk ( child, parent_of_children, rows ) ?; }
    Ok (( )) }
  let mut rows : Vec<OutlineRow> = Vec::new ();
  for root in viewforest . render_roots () ? {
    walk ( root, None, &mut rows ) ?; }
  Ok (rows) }

/// Renders an Viewnode as org-mode formatted text.
/// Not recursive -- just stars, metadata, title, and maybe a body.
/// Standing alone, it is read as standing where its claim is read,
/// in no flock folder.
/// ERRORS: If viewnode is a BufferRoot.
pub fn viewnode_to_text (
  level    : usize,
  viewnode : &Viewnode,
) -> Result < String, Box<dyn Error> > {
  viewnode_to_text_where_it_stands (level, viewnode, true, false) }

/// 'viewnode_to_text' for a viewnode whose viewparent reads its
/// claim ('parent_reads_claims') when 'claims_are_read'. Elsewhere it
/// carries no 'noClaim': no child there claims, whatever it carries.
/// 'in_a_flock_folder': its viewparent is a flock folder.
fn viewnode_to_text_where_it_stands (
  level             : usize,
  viewnode          : &Viewnode,
  claims_are_read   : bool,
  in_a_flock_folder : bool,
) -> Result < String, Box<dyn Error> > {
  let metadata_str : String =
    viewnode_to_string_where_it_stands (
      viewnode, claims_are_read, in_a_flock_folder )?;
  let title : &str = viewnode . title ();
  let body : Option < &String > = viewnode . body ();
  if metadata_str . is_empty () && title . is_empty () {
    panic! (
      "viewnode_to_text called with both empty metadata and empty title"
    ); }
  let mut result : String =
    String::new ();
  result . push_str (
    &org_bullet (level));
  if ! metadata_str . is_empty () {
    result . push (' ');
    result . push_str ("(skg ");
    result . push_str (&metadata_str);
    result . push (')'); }
  if ! title . is_empty () {
    result . push (' ');
    result . push_str (title); }
  result . push ('\n');
  if let Some (body_text) = body {
    if ! body_text . is_empty () {
      result . push_str (&crate::body_view_escape::encode_body_for_view (body_text));
      if ! body_text . ends_with ('\n') {
        result . push ('\n'); }} }
  Ok (result) }

/// The parts of a viewnode's '(skg ...)' wrapper, its viewnode ID
/// first:
///   (vnid X) [focused] [folded] [bodyFolded] KIND DECLARED...
///            [(view FACT...)] [(diff FACT...)]
/// every part standing at the top level, the derived facts gathered
/// in '(view ...)' and '(diff ...)'.
/// Standing alone, the viewnode is read as standing where its claim is
/// read, in no flock folder.
pub fn viewnode_to_string (
  viewnode : &Viewnode,
) -> Result < String, Box<dyn Error> > {
  viewnode_to_string_where_it_stands (viewnode, true, false) }

/// 'viewnode_to_string' for a viewnode whose claim is read where it
/// stands when 'claims_are_read'; otherwise it carries no 'noClaim'.
/// 'in_a_flock_folder': its viewparent is a flock folder.
fn viewnode_to_string_where_it_stands (
  viewnode          : &Viewnode,
  claims_are_read   : bool,
  in_a_flock_folder : bool,
) -> Result < String, Box<dyn Error> > {
  let parts_but_the_viewnode_id : String =
    viewnode_to_string_without_viewnode_id (
      viewnode, claims_are_read, in_a_flock_folder ) ?;
  Ok ( match &viewnode . viewnode_id {
    None      => parts_but_the_viewnode_id,
    Some (viewnode_id) => format! ("(vnid {}) {}", viewnode_id, parts_but_the_viewnode_id), } ) }

fn viewnode_to_string_without_viewnode_id (
  viewnode          : &Viewnode,
  claims_are_read   : bool,
  in_a_flock_folder : bool,
) -> Result < String, Box<dyn Error> > {
  let change_facts : &ChangeFacts = &viewnode . change_facts;
  let request : &Option<ProcessedRequest> = &viewnode . processed_request;
  match &viewnode . kind {
    ViewnodeKind::Folder (folder) =>
      Ok ( non_vognode_atom_metadata_to_string (
        viewnode . foldAndFocus, folder . repr_in_client () )),
    ViewnodeKind::PropertyMember (member) =>
      Ok ( propertyMember_metadata_to_string (
        viewnode . foldAndFocus, member, claims_are_read, change_facts, request )),
    ViewnodeKind::ChangeViewnode (change) =>
      Ok ( changeViewnode_metadata_to_string (
        viewnode . foldAndFocus, change, change_facts, request )),
    ViewnodeKind::BufferRoot =>
      Err ( "viewnode_to_string: BufferRoot should never be rendered" . into () ),
    ViewnodeKind::Tombstone =>
      Ok ( tombstone_metadata_to_string (
        viewnode . foldAndFocus )),
    ViewnodeKind::Vognode (Vognode::Occurrence (occurrence)) =>
      Ok ( occurrence_metadata_to_string (
        viewnode . foldAndFocus, occurrence, claims_are_read,
        in_a_flock_folder, change_facts, request )),
    ViewnodeKind::Vognode (Vognode::GnidOnly (gnid_only)) =>
      Ok ( gnid_only_vognode_metadata_to_string (
        viewnode . foldAndFocus, gnid_only,
        claims_are_read, change_facts, request )),
    ViewnodeKind::Vognode (Vognode::Ghost (ghost)) =>
      Ok ( ghost_metadata_to_string (
        viewnode . foldAndFocus, ghost, claims_are_read, change_facts, request )), } }

/// The position atoms a headline carries, in their order on the wire.
fn foldAndFocus_atoms (
  foldAndFocus : FoldAndFocus,
) -> Vec < String > {
  carried_atoms ( [ (foldAndFocus . focused,    "focused"),
                    (foldAndFocus . folded,     "folded"),
                    (foldAndFocus . bodyFolded, "bodyFolded") ] ) }

/// Each atom whose flag is true, in the order given.
fn carried_atoms (
  atoms : impl IntoIterator < Item = (bool, &'static str) >,
) -> Vec < String > {
  atoms . into_iter ()
  . filter ( |(carried, _)| *carried )
  . map ( |(_, atom)| atom . to_string () )
  . collect () }

fn non_vognode_atom_metadata_to_string (
  foldAndFocus    : FoldAndFocus,
  atom            : &str,
) -> String {
  let mut parts : Vec < String > = foldAndFocus_atoms (foldAndFocus);
  parts . push (atom . to_string ());
  parts . join (" ") }

fn propertyMember_metadata_to_string (
  foldAndFocus    : FoldAndFocus,
  member          : &PropertyMember,
  claims_are_read : bool,
  change_facts    : &ChangeFacts,
  request         : &Option<ProcessedRequest>,
) -> String {
  let mut parts : Vec < String > = foldAndFocus_atoms (foldAndFocus);
  let warrant : Warrant = match member {
    PropertyMember::Alias { warrant, .. }
      | PropertyMember::ID { warrant, .. }
      | PropertyMember::Flag { warrant, .. } => *warrant, };
  match member {
    PropertyMember::Alias { relRepo, relationshipEditRequest,
                            claimsMembership, .. } => {
      parts . push ( "alias" . to_string () );
      parts . extend ( skgRepos_form ( None, relRepo . as_ref () ));
      parts . extend ( noClaim_atom (*claimsMembership, claims_are_read) );
      parts . extend ( editRequest_form (
        relationshipEditRequest . as_ref () . map (relationshipEditRequest_element),
        request )); }
    PropertyMember::ID { claimsMembership, .. } => {
      parts . push ( "id" . to_string () );
      parts . extend ( noClaim_atom (*claimsMembership, claims_are_read) );
      parts . extend ( editRequest_form ( None, request )); }
    PropertyMember::Flag { flag, .. } => {
      parts . push ( format! ("(flag {})", flag . wire_name ()) );
      parts . extend ( editRequest_form ( None, request )); } }
  parts . extend ( view_form ( carried_atoms ( [
    ( warrant == Warrant::ByHead, "ghostWarrant" ),
    ( warrant == Warrant::No,     "noWarrant" ) ] )));
  parts . extend ( diff_form (change_facts) );
  parts . join (" ") }

fn changeViewnode_metadata_to_string (
  foldAndFocus    : FoldAndFocus,
  change          : &ChangeViewnode,
  change_facts    : &ChangeFacts,
  request         : &Option<ProcessedRequest>,
) -> String {
  let mut parts : Vec < String > = foldAndFocus_atoms (foldAndFocus);
  match change {
    ChangeViewnode::OldText { title, body } =>
      parts . push ( format! ( "(oldText {})",
        match (title . is_some (), body . is_some ()) {
          (true, true)  => "titleAndBody",
          (true, false) => "title",
          _             => "body", } )),
    ChangeViewnode::BodyDiff { .. } => {
      parts . push ( "bodyDiff" . to_string () );
      return parts . join (" "); }
    ChangeViewnode::HomeSkgrepoMove { skgrepo_change }
      | ChangeViewnode::RelRepoMove { skgrepo_change } =>
      parts . push ( format! ( "({} (old {}) (new {}))",
        change . repr_in_client (),
        metadata_value_atom (&skgrepo_change . old),
        metadata_value_atom (&skgrepo_change . new) )),
    ChangeViewnode::ChangesetMarker { kind } =>
      parts . push ( format! ( "(changesetMarker {})", kind . wire_name () )),
    ChangeViewnode::OtherChanges { changes, .. } =>
      parts . push ( sexp_form ( change . repr_in_client (),
        changes . iter () . map ( |change| change . wire_name () ) . collect () )), }
  parts . extend ( editRequest_form ( None, request ));
  parts . extend ( diff_form (change_facts) );
  parts . join (" ") }

/// '(skgRepos [(nodeRepo R)] [(relRepo R)])': the home skgrepo of the
/// node a headline stands for, and the skgrepo recording its
/// relationship to its viewparent, which is written only when it
/// differs from the default ('default_relRepo'). None when both are
/// absent.
pub(crate) fn skgRepos_form (
  nodeRepo : Option<&SkgrepoName>,
  relRepo  : Option<&SkgrepoName>,
) -> Option<String> {
  let repos : Vec<String> =
    nodeRepo . map ( |skgrepo| format! (
      "(nodeRepo {})", metadata_value_atom (skgrepo) ))
    . into_iter ()
    . chain ( relRepo . map ( |skgrepo| format! (
      "(relRepo {})", metadata_value_atom (skgrepo) )) )
    . collect ();
  if repos . is_empty () { None }
  else { Some ( format! ( "(skgRepos {})", repos . join (" ") )) } }

/// 'noClaim' for a child that claims no membership where its claim is
/// read; a claiming child, and any child where no claim is read,
/// carries nothing.
fn noClaim_atom (
  claimsMembership : bool,
  claims_are_read  : bool,
) -> Option<String> {
  ( claims_are_read && ! claimsMembership ) . then ( || "noClaim" . to_string () ) }

/// '(relRepo R)' or 'restoreRel', inside '(editRequest ...)'.
fn relationshipEditRequest_element (
  request : &RelationshipEditRequest,
) -> String {
  match request {
    RelationshipEditRequest::RelRepo (skgrepo) => format! (
      "(relRepo {})", metadata_value_atom (skgrepo) ),
    RelationshipEditRequest::RestoreRel =>
      "restoreRel" . to_string (), } }

/// '(editRequest [REQUEST] [(processed OBJECT...) | (unprocessed OBJECT...)])':
/// the headline's one edit request, if any, then its processed
/// request, if any. None when it has neither.
fn editRequest_form (
  edit_request : Option<String>,
  processed    : &Option<ProcessedRequest>,
) -> Option<String> {
  let elements : Vec<String> =
    edit_request . into_iter ()
    . chain ( processed . as_ref () . map ( |request| sexp_form (
      request . form_head (),
      request . objects . iter () . map ( |object| object . wire_name () )
      . collect () )))
    . collect ();
  ( ! elements . is_empty () ) . then ( || format! (
    "(editRequest {})", elements . join (" ") )) }

/// '(HEAD ATOM...)', or '(HEAD)' when there are no atoms.
fn sexp_form (
  head  : &str,
  atoms : Vec<&str>,
) -> String {
  if atoms . is_empty () { format! ("({})", head) }
  else { format! ("({} {})", head, atoms . join (" ")) } }

/// '(view FACT...)', the derived facts of a headline's position, or
/// None when there are none: '(view)' is never written.
fn view_form (
  facts : Vec<String>,
) -> Option<String> {
  ( ! facts . is_empty () ) . then ( || format! (
    "(view {})", facts . join (" ") )) }

/// The diff view's change facts for a viewnode, '(diff (node
/// added|removed) (rel added|removed) (properties changed) (leaves N
/// OBJECT...) (processed OBJECT...) (homeSkgrepoMove (old R) (new R))
/// (movedLikeAncestor X))', each part present only when it has
/// something to say (the first three only when true). None outside
/// the diff view, and wherever no part has: '(diff)' is never
/// written.
fn diff_form (
  change_facts : &ChangeFacts,
) -> Option<String> {
  let mut parts : Vec<String> = Vec::new ();
  parts . extend ( change_facts . change . forms () );
  if let Some (leaves) = &change_facts . leaves {
    let count : String = leaves . count . to_string ();
    parts . push ( sexp_form ( "leaves",
      once ( count . as_str () )
      . chain ( leaves . objects . iter () . map ( |object| object . wire_name () ))
      . collect () )); }
  if let Some (objects) = &change_facts . processed {
    parts . push ( sexp_form ( "processed",
      objects . iter () . map ( |object| object . wire_name () ) . collect () )); }
  if let Some (home_skgrepo_move) = &change_facts . home_skgrepo_move {
    parts . push ( format! (
      "(homeSkgrepoMove (old {}) (new {}))",
      metadata_value_atom (&home_skgrepo_move . skgrepo_change . old),
      metadata_value_atom (&home_skgrepo_move . skgrepo_change . new) ));
    if let Some (letter) = &home_skgrepo_move . moved_like_ancestor {
      parts . push ( format! (
        "(movedLikeAncestor {})", metadata_value_atom (letter) )); }}
  ( ! parts . is_empty () ) . then ( || format! (
    "(diff {})", parts . join (" ") )) }

/// Render metadata for an Occurrence:
///   [focused] [folded] [bodyFolded] node (gnid X)
///   (skgRepos (nodeRepo R) [(relRepo R)]) [noClaim] [writeProtected]
///   [contentInPart] [(inPlaceOf X)] [(editRequest ...)] [(viewRequests ...)]
///   [(view [omittedBody] [(rels ...)] [(props ...)] [(birth ...)]
///          [noWarrant] [cycle] [(attribution NAME [unverified])]
///          [repoBoundary] [(echoed [title] [body] [unreachable])])]
///   [(diff ...)]
fn occurrence_metadata_to_string (
  foldAndFocus    : FoldAndFocus,
  occurrence : & Occurrence,
  claims_are_read     : bool,
  in_a_flock_folder   : bool,
  change_facts        : & ChangeFacts,
  request             : & Option<ProcessedRequest>,
) -> String {
  fn node_parts (
    occurrence : & Occurrence,
    claims_are_read     : bool,
    in_a_flock_folder   : bool,
    change_facts : & ChangeFacts,
    request   : & Option<ProcessedRequest>,
  ) -> Vec < String > {
    fn view_facts (
      occurrence : & Occurrence,
    ) -> Vec < String > {
      let stats = &occurrence . viewStats;
      [ // The rendering is hiding a body (herald "B" on the ☮).
        carried_atoms ( [ ( occurrence . is_writeProtected ()
                            && stats . omitted_body, "omittedBody" ) ] ),
        // The semantic (rels ...), (props ...) and (birth ...) sexps,
        // assembled in the viewnodestats pass
        // (server/herald_tokens.rs); emitted verbatim.
        stats . rel_heralds . forms () . cloned () . collect (),
        carried_atoms ( [ ( stats . warrant == Warrant::ByHead, "ghostWarrant" ),
                          ( stats . warrant == Warrant::No, "noWarrant" ),
                          ( stats . cycle,                       "cycle" ) ] ),
        stats . attribution . iter () . map ( |attributed| match attributed {
          AttributedSkgrepo::Loaded (name) => format! (
            "(attribution {})", metadata_value_atom (&name . 0) ),
          AttributedSkgrepo::Unverified (name) => format! (
            "(attribution {} unverified)", metadata_value_atom (&name . 0) ), } )
          . collect (),
        carried_atoms ( [ ( stats . repoBoundary,                "repoBoundary" ) ] ),
        echoed_form (stats) . into_iter () . collect () ]
        . concat () }
    // The fields the node follows, and whether their text is
    // unreachable here (herald "≡", or "≡?"); None for a node that
    // echoes neither.
    fn echoed_form (
      stats : & ViewnodeStats,
    ) -> Option < String > {
      if stats . echoed_fields . is_none () { return None; }
      let parts : Vec<&str> =
        [ ( stats . echoed_fields . title,     "title" ),
          ( stats . echoed_fields . body,      "body" ),
          ( stats . echoed_text_unreachable,   "unreachable" ) ]
        . into_iter () . filter ( |(applies, _)| *applies )
        . map ( |(_, atom)| atom ) . collect ();
      Some ( format! ( "(echoed {})", parts . join (" ") )) }
    fn edit_request ( occurrence : & Occurrence
                    ) -> Option < String > {
      if let Some (request) = &occurrence . relationshipEditRequest {
        return Some ( relationshipEditRequest_element (request) ); }
      occurrence . edit_request () . map ( | edit_req | {
        match edit_req {
          NodeEditRequest::NodeMerge (gnid) => format! ( "(merge {})", gnid . 0 ),
          NodeEditRequest::Delete => "delete" . to_string (),
          NodeEditRequest::SetFlag { flag, value } =>
            format! ( "(flag {} {})",
              flag . wire_name (), value ),
          NodeEditRequest::StripAttribution =>
            "stripAttribution" . to_string () } } ) }
    fn view_requests ( occurrence : & Occurrence
                     ) -> Option < String > {
      if occurrence . view_requests . is_empty () { return None; }
      let mut request_strings : Vec < String > =
        occurrence . view_requests . iter ()
          . map ( | req | req . to_string () )
          . collect ();
      request_strings . sort ();
      Some ( format! ( "(viewRequests {})",
                       request_strings . join (" ") )) }
    let mut parts : Vec < String > =
      vec! [ "node" . to_string () ];
    parts . push ( format! ( "(gnid {})", occurrence . gnid . 0 ));
    parts . extend ( skgRepos_form (
      Some (&occurrence . home_skgrepo),
      occurrence . viewStats . relRepo . as_ref () ));
    parts . extend ( noClaim_atom (occurrence . claimsMembership, claims_are_read) );
    if occurrence . is_writeProtected () {
      // `writeProtected` means "write-protected" -- a view of a node that
      // cannot be edited (see Editability in types/viewnode.rs). The metadata
      // sexp uses only this short form on both emission and parsing.
      parts . push ( "writeProtected" . to_string () ); }
    if in_a_flock_folder && ! occurrence . is_writeProtected () {
      // An editable member as such shows its content in part
      // ('Occurrence::shows_content_in_part'); the atom goes with
      // the headline wherever it is moved.
      parts . push ( "contentInPart" . to_string () ); }
    if let Some (ref original) =
      occurrence . in_place_of {
      parts . push ( format! ("(inPlaceOf {})",
                               original . 0 )); }
    parts . extend ( editRequest_form (
      edit_request (occurrence), request ));
    parts . extend ( view_requests (occurrence) );
    parts . extend ( view_form ( view_facts (occurrence) ));
    parts . extend ( diff_form (change_facts) );
    parts }
  let mut parts : Vec < String > = foldAndFocus_atoms (foldAndFocus);
  parts . extend ( node_parts (
    occurrence, claims_are_read, in_a_flock_folder, change_facts, request ));
  parts . join (" ") }

/// Render metadata for a ghost:
///   [focused] [folded] [bodyFolded] ghost (gnid X)
///   (skgRepos (nodeRepo R)) [noClaim]
///   [(editRequest [restoreNode] [PROCESSED])]
///   [(view noWarrant)] [(diff ...)]
fn ghost_metadata_to_string (
  foldAndFocus    : FoldAndFocus,
  ghost           : &Ghost,
  claims_are_read : bool,
  change_facts    : &ChangeFacts,
  request         : &Option<ProcessedRequest>,
) -> String {
  let mut parts : Vec < String > = foldAndFocus_atoms (foldAndFocus);
  parts . extend (
    [ "ghost" . to_string (),
      format! ("(gnid {})", ghost . gnid . 0) ]
    . into_iter ()
    . chain ( skgRepos_form ( Some (&ghost . home_skgrepo), None ))
    . chain ( noClaim_atom (ghost . claimsMembership, claims_are_read) )
    . chain ( editRequest_form (
      ghost . restoreNode_request . then ( || "restoreNode" . to_string () ),
      request ))
    . chain ( view_form (
      ( ghost . warrant == Warrant::No ) . then ( || "noWarrant" . to_string () )
      . into_iter () . collect () ))
    . chain ( diff_form (change_facts) ) );
  parts . join (" ") }

/// Render metadata for a gnid-only vognode, KIND being 'unknown' or
/// 'restricted':
///   [focused] [folded] [bodyFolded] KIND (gnid X)
///   [(skgRepos (relRepo R))] [noClaim]
///   [(editRequest [(relRepo R)] [PROCESSED])] [(diff ...)]
/// An unknown stands where a referenced ID resolved to nothing in any
/// db; a restricted viewnode, where a visible record names a node the
/// skgrepo restriction keeps out.
fn gnid_only_vognode_metadata_to_string (
  foldAndFocus    : FoldAndFocus,
  vognode         : &GnidOnlyVognode,
  claims_are_read : bool,
  change_facts    : &ChangeFacts,
  request         : &Option<ProcessedRequest>,
) -> String {
  let mut parts : Vec < String > = foldAndFocus_atoms (foldAndFocus);
  parts . push ( vognode . kind . wire_atom () . to_string () );
  parts . push ( format! ("(gnid {})", vognode . gnid . 0) );
  parts . extend ( skgRepos_form ( None, vognode . relRepo . as_ref () ));
  parts . extend ( noClaim_atom (vognode . claimsMembership, claims_are_read) );
  parts . extend ( editRequest_form (
    vognode . relationshipEditRequest . as_ref () . map (relationshipEditRequest_element),
    request ));
  parts . extend ( diff_form (change_facts) );
  parts . join (" ") }

/// Render metadata for a tombstone:
///   (skg [focused] [folded] tombstone)
fn tombstone_metadata_to_string (
  foldAndFocus    : FoldAndFocus,
) -> String {
  let mut parts : Vec < String > = foldAndFocus_atoms (foldAndFocus);
  parts . push ( "tombstone" . to_string () );
  parts . join (" ") }

fn org_bullet ( level: usize ) -> String {
  "*" . repeat ( level . max (1)) }
