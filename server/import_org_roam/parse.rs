//! Parse an org-roam `.org` file into a flat Vec of Graphnodes.
//!
//! # Strategy
//!
//! 1. **Extract OrgSections.** Scan the file line by line. Each org
//!    headline (`*`, `**`, …) becomes an `OrgSection`; the file-level
//!    preamble (`:PROPERTIES:` block + `#+title:`) becomes a level-0
//!    section. An `OrgSection` records the headline text, its nesting
//!    level, any `:ID:` and `:ROAM_ALIASES:` from its property drawer,
//!    and the line range of its body text.
//!
//! 2. **Build a section viewforest.** Push sections onto a stack, popping
//!    whenever a same-or-shallower headline arrives, to produce a tree
//!    of `SectionTree` nodes that mirrors the org outline.
//!
//! 3. **Insert super-indentation groups.**
//!    (This is described in more detail in ./super-indentation-rules.org .)
//!    And the test 'test_super_indentation_creates_grouping_nodes'
//!    might be clearer than any explanation.)
//!    Org-roam allows "super-indentation": a headline like `*** c`
//!    as a child of `* a`, skipping level 2. When a node's children span
//!    more than one headline level, we wrap them in **synthetic
//!    grouping nodes** — `SectionTree` nodes that do not correspond
//!    to any line in the file. They carry an `override_body` instead
//!    of a line range, and their `:ID:` is filled in later by
//!    `assign_missing_ids`. The two groups are:
//!      - "These are special!" — the most-indented children.
//!      - "These are normal." — the rest (recursively grouped if
//!        they still span multiple levels).
//!
//! 4. **Assign missing IDs.** Any section (original or synthetic)
//!    that lacks an `:ID:` gets a fresh UUID.
//!
//! 5. **Emit Graphnodes.** Walk the viewforest depth-first, converting each
//!    `SectionTree` into a flat `Graphnode` whose `contains` field lists
//!    its children by ID.

use crate::types::misc::{
  ID, MSV, RelPartner, SkgrepoName, rel_partners_at_relRepo, rel_partners_at_relRepo_msv};
use crate::types::nodes::complete::{Flag, FollowedFields, Graphnode};

use std::path::Path;
use uuid::Uuid;

//
// Intermediate data structures
//

struct OrgSection {
  level         : usize,          // 0 = file-level, 1 = *, 2 = **, ...
  headline_line : usize,          // line index of the headline (0 for file-level)
  headline      : String,         // text after "* ", or #+title: value
  id            : Option<String>,
  had_id        : bool,           // true if section already had an :ID: property
  roam_aliases  : Option<Vec<String>>,
  body_start    : usize,          // first line of body (after headline + props)
  override_body : Option<String>, // synthetic nodes (like "This is special!", described in the header comment) can't derive body from file lines
}

struct SectionTree {
  section    : OrgSection,
  extent_end : usize,             // exclusive end of this section's extent
  children   : Vec<SectionTree>,
}

//
// Public API
//

pub fn parse_org_file (
  path : &Path,
) -> Vec<Graphnode> {
  let contents : String = match std::fs::read_to_string (path) {
    Ok (s) => s,
    Err (_) => return vec![], };
  if contents . is_empty() { return vec![]; }
  let lines : Vec<String> =
    contents . lines() . map (|l| l . to_string() ) . collect();
  let sections : Vec<OrgSection> =
    extract_sections (&lines, path);
  if sections . is_empty() { return vec![]; }
  // The file-level section must have an :ID:.
  if sections[0] . id . is_none() { return vec![]; }
  let mut viewforest : Vec<SectionTree> =
    build_section_viewforest (sections, lines . len());
  for st in &mut viewforest {
    insert_super_indentation_groups (st);
    assign_missing_gnids (st); }
  let mut nodes : Vec<Graphnode> = Vec::new();
  for st in &viewforest {
    collect_graphnodes (st, &lines, &mut nodes); }
  nodes }

//
// Section extraction
//

fn extract_sections (
  lines : &[String],
  path  : &Path,
) -> Vec<OrgSection> {
  let mut sections : Vec<OrgSection> = Vec::new();
  // File-level section (level 0)
  let (file_id, file_aliases, props_end)
    : (Option<String>, Option<Vec<String>>, usize)
    = parse_properties_block (lines, 0);
  let (file_title, title_line_end)
    : (String, usize)
    = find_title (lines, props_end, path);
  let file_had_id : bool = file_id . is_some ();
  sections . push ( OrgSection {
    level         : 0,
    headline_line : 0,
    headline      : file_title,
    id            : file_id,
    had_id        : file_had_id,
    roam_aliases  : file_aliases,
    body_start    : title_line_end,
    override_body : None, });
  // Headline sections
  for (i, line) in lines . iter() . enumerate() {
    if ! is_headline (line) { continue; }
    let level : usize = headline_level (line);
    let headline_text : String = headline_title (line);
    let (hl_id, hl_aliases, hl_props_end)
      : (Option<String>, Option<Vec<String>>, usize)
      = parse_properties_block (lines, i + 1);
    let hl_had_id : bool = hl_id . is_some ();
    let body_start : usize =
      if hl_props_end > i + 1 { hl_props_end }
      else { i + 1 };
    sections . push ( OrgSection {
      level,
      headline_line : i,
      headline      : headline_text,
      id            : hl_id,
      had_id        : hl_had_id,
      roam_aliases  : hl_aliases,
      body_start,
      override_body : None, }); }
  sections }

//
// Section tree building
//

fn build_section_viewforest (
  sections  : Vec<OrgSection>,
  num_lines : usize,
) -> Vec<SectionTree> {
  // Build the tree using a stack. Each stack entry is a partially
  // built SectionTree whose extent_end is not yet known.
  // When a section at same-or-higher level arrives, we pop and
  // finalize the extent_end of everything deeper.
  let mut viewforest : Vec<SectionTree> = Vec::new();
  let mut stack : Vec<SectionTree> = Vec::new();
  for (idx, section) in sections . into_iter() . enumerate() {
    let level : usize = section . level;
    let _ : usize = idx; // suppress unused warning
    // Pop everything at same or deeper level
    loop {
      let should_pop : bool =
        match stack . last() {
          Some (top) => top . section . level >= level,
          None       => false, };
      if ! should_pop { break; }
      let mut popped : SectionTree = stack . pop() . unwrap();
      // The popped node's extent ends at this section's headline_line
      popped . extent_end = section . headline_line;
      if let Some (parent) = stack . last_mut() {
        parent . children . push (popped); }
      else {
        viewforest . push (popped); }}
    stack . push ( SectionTree {
      section,
      extent_end : num_lines, // default; will be updated when popped
      children   : Vec::new(), }); }
  // Drain remaining stack — their extent goes to EOF
  while let Some (popped) = stack . pop() {
    // extent_end is already num_lines (set at creation)
    if let Some (parent) = stack . last_mut() {
      parent . children . push (popped); }
    else {
      viewforest . push (popped); }}
  viewforest }

//
// Super-indentation grouping
//

/// Walk a SectionTree bottom-up, inserting synthetic grouping nodes
/// wherever a node's children span more than one headline level.
fn insert_super_indentation_groups (
  tree : &mut SectionTree,
) {
  // Recurse into children first (bottom-up).
  for child in &mut tree . children {
    insert_super_indentation_groups (child); }
  // Collect distinct levels of children.
  let mut levels : Vec<usize> = tree . children . iter()
    . map (|c| c . section . level)
    . collect::<Vec<_>>();
  levels . sort();
  levels . dedup();
  if levels . len() <= 1 { return; }
  // More than one distinct level → group.
  tree . children =
    group_children_by_level (tree . children . drain (..) . collect()); }

/// Partition children into at most two synthetic group nodes:
/// one for the highest (most-indented) level ("special"),
/// one for the rest ("normal"). Recurse on "rest" if it still
/// spans multiple levels.
fn group_children_by_level (
  children : Vec<SectionTree>,
) -> Vec<SectionTree> {
  let mut levels : Vec<usize> = children . iter()
    . map (|c| c . section . level)
    . collect::<Vec<_>>();
  levels . sort();
  levels . dedup();
  if levels . len() <= 1 { return children; }
  let highest_level : usize = *levels . last() . unwrap();
  let (special, rest) : (Vec<SectionTree>, Vec<SectionTree>) =
    children . into_iter()
      . partition (|c| c . section . level == highest_level);
  let special_node : SectionTree = SectionTree {
    section : OrgSection {
      level         : 0,
      headline_line : 0,
      headline      : "These are special!" . to_string(),
      id            : None,
      had_id        : false,
      roam_aliases  : None,
      body_start    : 0,
      override_body : Some (
        "They were super-indented in org-roam." . to_string() ), },
    extent_end : 0,
    children   : special, };
  let normal_children : Vec<SectionTree> =
    group_children_by_level (rest);
  let normal_node : SectionTree = SectionTree {
    section : OrgSection {
      level         : 0,
      headline_line : 0,
      headline      : "These are normal." . to_string(),
      id            : None,
      had_id        : false,
      roam_aliases  : None,
      body_start    : 0,
      override_body : Some (
        "They have been buried to encourage reading the node(s)\n\
         that were super-indented in org-roam." . to_string() ), },
    extent_end : 0,
    children   : normal_children, };
  vec![ special_node, normal_node ] }

//
// Graphnode collection
//

fn assign_missing_gnids (
  tree : &mut SectionTree,
) {
  if tree . section . id . is_none() {
    tree . section . id = Some (Uuid::new_v4() . to_string()); }
  for child in &mut tree . children {
    assign_missing_gnids (child); }}

fn collect_graphnodes (
  tree  : &SectionTree,
  lines : &[String],
  out   : &mut Vec<Graphnode>,
) {
  let node : Graphnode = graphnode_from_section_tree (tree, lines);
  out . push (node);
  for child in &tree . children {
    collect_graphnodes (child, lines, out); }}

fn graphnode_from_section_tree (
  tree  : &SectionTree,
  lines : &[String],
) -> Graphnode {
  // All sections have IDs after the phase that assigns missing IDs
  // ('assign_missing_gnids').
  let id_str : &str =
    tree . section . id . as_ref() . unwrap();
  let contained_gnids : Vec<ID> =
    tree . children . iter() . map (|child| {
      let cid : &str =
        child . section . id . as_ref() . unwrap();
      ID::new (cid)
    }) . collect();
  // Body: lines from body_start to first child's headline (or extent_end).
  let body_end : usize =
    tree . children . first()
      . map (|c| c . section . headline_line)
      . unwrap_or (tree . extent_end);
  let body : Option<String> =
    tree . section . override_body . clone()
      . or_else (|| collect_body (lines, tree . section . body_start, body_end));
  // The real skgrepo is not known here; the caller (import_org_roam.rs)
  // overwrites 'repo' after parsing. Tag members with this
  // placeholder skgrepo, matching the node's own skgrepo at
  // construction time -- degenerate, and dropped at the FS boundary.
  let skgrepo     : SkgrepoName = SkgrepoName::default();
  let aliases_msv : MSV<String> =
    match tree . section . roam_aliases . clone() {
      None    => MSV::Unspecified,
      Some(v) => MSV::Specified(v) };
  let aliases : MSV<RelPartner<String>> =
    rel_partners_at_relRepo_msv (&skgrepo, aliases_msv);
  let contains : Vec<RelPartner<ID>> =
    rel_partners_at_relRepo (&skgrepo, contained_gnids);
  Graphnode {
    title    : tree . section . headline . clone(),
    followed_fields : FollowedFields::default (),
    overPrivateText_telescope : false,
    aliases,
    home_skgrepo: skgrepo,
    pid      : ID::new (id_str),
    extra_ids: vec![],
    body,
    contains,
    forks                        : MSV::Unspecified,
    hides                        : MSV::Unspecified,
    flags                        :
      if tree . section . had_id {
        vec![Flag::Had_ID_Before_Import] }
      else { Vec::new () },
    attribution                  : None, }}

fn collect_body (
  lines : &[String],
  start : usize,
  end   : usize,
) -> Option<String> {
  let mut body_lines : Vec<&str> = Vec::new();
  for i in start .. end . min (lines . len()) {
    body_lines . push (&lines[i]); }
  // Trim trailing empty lines
  while body_lines . last() . map_or (false, |l| l . trim() . is_empty() ) {
    body_lines . pop(); }
  if body_lines . is_empty() { None }
  else { Some ( normalize_body_whitespace (&body_lines) ) }}

/// Strip common leading whitespace from body lines,
/// then left-pad with 2 spaces if any result line
/// would be confusible with an org headline.
fn normalize_body_whitespace (
  body_lines : &[&str],
) -> String {
  let min_indent : usize = // minimum leading-whitespace byte width across non-blank lines
    body_lines . iter ()
      . filter ( |l| ! l . trim () . is_empty () )
      . map ( |l| l . chars ()
               . take_while (|c| c . is_whitespace ())
               . map (|c| c . len_utf8 ()) // sum bytes, not chars,
               // because min_indent is used as a byte index below
               . sum::<usize> () )
      . min () . unwrap_or (0);
  let stripped : Vec<&str> =
    body_lines . iter ()
      . map ( |l| {
        if l . len () >= min_indent { &l[min_indent ..] }
        else { "" }} ) // blank or shorter-than-indent lines
      . collect ();
  let has_false_headline : bool =
    stripped . iter ()
      . any ( |l| is_headline (l) );
  if has_false_headline { // left-pad with 2 spaces
    stripped . iter ()
      . map ( |l| {
        if l . is_empty () { l . to_string () }
        else { format! ("  {}", l) }} )
      . collect::<Vec<String>> ()
      . join ("\n") }
  else { stripped . join ("\n") }}

//
// Properties parsing
//

fn parse_properties_block (
  lines : &[String],
  start : usize,
) -> (Option<String>, Option<Vec<String>>, usize) {
  // Look for :PROPERTIES: at or after start (allowing leading whitespace)
  let mut i : usize = start;
  if i >= lines . len() { return (None, None, start); }
  if ! lines[i] . trim() . eq_ignore_ascii_case (":PROPERTIES:") {
    return (None, None, start); }
  i += 1; // skip :PROPERTIES: line
  let mut id : Option<String> = None;
  let mut aliases : Option<Vec<String>> = None;
  while i < lines . len() {
    let trimmed : &str = lines[i] . trim();
    if trimmed . eq_ignore_ascii_case (":END:") {
      return (id, aliases, i + 1); }
    if let Some (value) = extract_property (trimmed, ":ID:") {
      id = Some (value . trim() . to_string()); }
    if let Some (value) = extract_property (trimmed, ":ROAM_ALIASES:") {
      aliases = Some (parse_roam_aliases (value . trim() )); }
    i += 1; }
  (id, aliases, i) }

fn extract_property <'a> (
  line   : &'a str,
  prefix : &str,
) -> Option<&'a str> {
  let line_trimmed : &str = line . trim();
  if line_trimmed . len() < prefix . len() { return None; }
  if line_trimmed[ .. prefix . len() ]
      . eq_ignore_ascii_case (prefix) {
    Some ( &line_trimmed[ prefix . len() .. ] ) }
  else { None }}

/// Parse :ROAM_ALIASES: value.
/// Format: space-separated tokens; multi-word aliases are double-quoted.
/// Example: "machine learning" energy "dark matter"
/// Produces: ["machine learning", "energy", "dark matter"]
/// Inside the quotes a backslash before a quotation mark or a backslash
/// gives that character, as org-roam writes an alias that holds one
/// (Emacs's 'combine-and-quote-strings'): "AMI (\"an image\")" is the
/// one alias 'AMI ("an image")'. Any other backslash is kept.
pub fn parse_roam_aliases (
  value : &str,
) -> Vec<String> {
  let mut aliases : Vec<String> = Vec::new();
  let mut chars : std::iter::Peekable<std::str::Chars> =
    value . chars() . peekable();
  loop {
    // Skip whitespace
    while chars . peek() == Some (&' ')
      || chars . peek() == Some (&'\t') {
      chars . next(); }
    if chars . peek() . is_none() { break; }
    if chars . peek() == Some (&'"') {
      // Quoted alias
      chars . next(); // consume opening quote
      let mut alias : String = String::new();
      loop {
        match chars . next() {
          Some ('"')  => break,
          Some ('\\') => match chars . peek() {
            Some (&'"') | Some (&'\\') =>
              alias . push (chars . next() . unwrap() ),
            _ => alias . push ('\\'), },
          Some (c)    => alias . push (c),
          None        => break, }}
      if ! alias . is_empty() {
        aliases . push (alias); }}
    else {
      // Unquoted alias — runs to next whitespace
      let mut alias : String = String::new();
      loop {
        match chars . peek() {
          Some (&' ') | Some (&'\t') | None => break,
          _ => alias . push (chars . next() . unwrap() ), }}
      if ! alias . is_empty() {
        aliases . push (alias); }}}
  aliases }

//
// Headline parsing
//

pub fn is_headline (
  line : &str,
) -> bool {
  // A headline starts with one or more '*' followed by a space.
  // Do not trim leading whitespace — org headlines must start at column 0.
  if ! line . starts_with ('*') { return false; }
  let stars : usize =
    line . chars() . take_while (|c| *c == '*') . count();
  line . len() > stars && line . as_bytes()[stars] == b' ' }

pub fn headline_level (
  line : &str,
) -> usize {
  line . chars()
    . take_while (|c| *c == '*')
    . count() }

pub fn headline_title (
  line : &str,
) -> String {
  let stars : usize =
    line . chars() . take_while (|c| *c == '*') . count();
  line[stars ..] . trim_start() . to_string() }

/// Find #+title: line (case-insensitive) in the file-level section.
/// Returns (title, line after title).
/// If not found, uses filename stem as title.
fn find_title (
  lines     : &[String],
  props_end : usize,
  path      : &Path,
) -> (String, usize) {
  for i in props_end .. lines . len() {
    let trimmed : &str = lines[i] . trim();
    if trimmed . to_lowercase() . starts_with ("#+title:") {
      let title : String =
        trimmed["#+title:" . len() ..] . trim() . to_string();
      return (title, i + 1); }
    // Stop looking if we hit a headline
    if is_headline (&lines[i]) { break; }}
  // No title found — use filename stem
  let stem : String = path
    . file_stem()
    . map (|s| s . to_string_lossy() . to_string() )
    . unwrap_or_else (|| "untitled" . to_string() );
  (stem, props_end) }
