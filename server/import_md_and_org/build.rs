//! Convert parsed document outlines into additive graphnodes.

use crate::export_org::EXPORT_MARKER_ID;
use crate::types::misc::{
  ID, MSV, SkgrepoName, rel_partners_at_relRepo,
  rel_partners_at_relRepo_msv,
};
use crate::types::nodes::complete::{
  Flag, FollowedFields, Graphnode, normalize_body,
};
use super::parse::{ParsedDocument, ParsedSection, rendered_range};
use std::path::{Component, Path, PathBuf};
use std::collections::HashMap;

#[derive(Clone, Debug)]
struct OutlineNode {
  node : Graphnode,
  original_level : usize,
  children : Vec<usize>,
}

pub struct BuiltDocument {
  pub nodes : Vec<Graphnode>,
  pub root_gnid : ID,
  pub export_target : String,
  pub footnote_node_indices : HashMap<String, usize>,
}

pub fn build_document (
  document : &ParsedDocument,
  skgrepo : &SkgrepoName,
  new_id : &mut impl FnMut () -> ID,
) -> Result<BuiltDocument, String> {
  let export_target : String = export_target (&document . path)?;
  let mut outline : Vec<OutlineNode> = document . sections . iter ()
    . map (|section| OutlineNode {
      node : node_for_section (document, section, skgrepo, new_id),
      original_level : section . level,
      children : Vec::new (),
    }) . collect ();
  let mut ancestors : Vec<usize> = vec![0];
  for index in 1..outline . len () {
    let level : usize = outline [index] . original_level;
    while ancestors . len () > 1 &&
      outline [*ancestors . last () . unwrap ()] . original_level >= level {
      ancestors . pop (); }
    let parent : usize = *ancestors . last () . unwrap ();
    outline [parent] . children . push (index);
    ancestors . push (index); }
  group_super_indentation (0, &mut outline, skgrepo, new_id);
  let root_is_a_heading : bool = // else the root is titled after the file
    ! document . sections [0] . heading . is_empty ();
  let marker       : Graphnode = export_marker (
    &export_target, root_is_a_heading, skgrepo, new_id)?;
  let marker_index : usize = outline . len ();
  outline . push (OutlineNode {
    node : marker,
    original_level : 0,
    children : Vec::new (),
  });
  outline [0] . children . push (marker_index);
  let mut footnote_node_indices : HashMap<String, usize> = HashMap::new ();
  let definitions : Vec<_> = document . footnote_definitions . iter ()
    .filter (|definition| ! definition . ambiguous) . collect ();
  if ! definitions . is_empty () {
    let footnotes_index : usize = outline . len ();
    outline . push (OutlineNode {
      node : synthetic_node ("Footnotes", "", skgrepo, new_id),
      original_level : 0,
      children : Vec::new (),
    });
    outline [footnotes_index] . node . body = None;
    for definition in definitions {
      let child_index : usize = outline . len ();
      outline . push (OutlineNode {
        node : synthetic_node (&format! ("Footnote {}", definition . name),
          &document . text [definition . range . clone ()], skgrepo, new_id),
        original_level : 0,
        children : Vec::new (),
      });
      footnote_node_indices . insert (definition . name . clone (), child_index);
      outline [footnotes_index] . children . push (child_index); }
    outline [0] . children . push (footnotes_index); }
  let gnids : Vec<ID> = outline . iter () . map (|entry| entry . node . pid . clone ())
    . collect ();
  for entry in &mut outline {
    entry . node . contains = rel_partners_at_relRepo (
      skgrepo,
      entry . children . iter () . map (|index| gnids [*index] . clone ())
        . collect ()); }
  let root_gnid : ID = gnids [0] . clone ();
  let nodes : Vec<Graphnode> = outline . into_iter () . map (|entry| entry . node)
    . collect ();
  Ok (BuiltDocument { nodes, root_gnid, export_target, footnote_node_indices })
}

fn node_for_section (
  document : &ParsedDocument,
  section : &ParsedSection,
  skgrepo : &SkgrepoName,
  new_id : &mut impl FnMut () -> ID,
) -> Graphnode {
  let gnid : ID = section . explicit_id . as_ref ()
    . map (|value| ID::new (value)) . unwrap_or_else (new_id);
  let body : String = rendered_range (document, section . body . clone ());
  Graphnode {
    title : section . title . clone (),
    followed_fields : FollowedFields::default (),
    overPrivateText_telescope : false,
    aliases : rel_partners_at_relRepo_msv (
      skgrepo, MSV::Specified (section . aliases . clone ())),
    home_skgrepo : skgrepo . clone (),
    pid : gnid,
    extra_ids : Vec::new (),
    body : normalize_body (Some (body)),
    contains : Vec::new (),
    forks : MSV::Unspecified,
    hides : MSV::Unspecified,
    flags : if section . explicit_id . is_some () {
      vec![Flag::Had_ID_Before_Import]
    } else { Vec::new () },
    attribution : None,
  }
}

fn group_super_indentation (
  index : usize,
  outline : &mut Vec<OutlineNode>,
  skgrepo : &SkgrepoName,
  new_id : &mut impl FnMut () -> ID,
) {
  let children : Vec<usize> = outline [index] . children . clone ();
  for child in children {
    group_super_indentation (child, outline, skgrepo, new_id); }
  let children : Vec<usize> = outline [index] . children . clone ();
  outline [index] . children =
    group_children (children, outline, skgrepo, new_id);
}

fn group_children (
  children : Vec<usize>,
  outline : &mut Vec<OutlineNode>,
  skgrepo : &SkgrepoName,
  new_id : &mut impl FnMut () -> ID,
) -> Vec<usize> {
  let mut levels : Vec<usize> = children . iter ()
    . map (|index| outline [*index] . original_level) . collect ();
  levels . sort ();
  levels . dedup ();
  if levels . len () <= 1 { return children; }
  let deepest : usize = *levels . last () . unwrap ();
  let (special, normal) : (Vec<usize>, Vec<usize>) = children . into_iter ()
    . partition (|index| outline [*index] . original_level == deepest);
  let special_index : usize = outline . len ();
  outline . push (OutlineNode {
    node : synthetic_node (
      "These are special!",
      "They were super-indented in the original document.",
      skgrepo, new_id),
    original_level : 0,
    children : special,
  });
  let normal       : Vec<usize> = group_children (normal, outline, skgrepo, new_id);
  let normal_index : usize = outline . len ();
  outline . push (OutlineNode {
    node : synthetic_node (
      "These are normal.",
      "They have been buried to encourage reading the nodes that were super-indented in the original document.",
      skgrepo, new_id),
    original_level : 0,
    children : normal,
  });
  vec![special_index, normal_index]
}

fn synthetic_node (
  title : &str,
  body : &str,
  skgrepo : &SkgrepoName,
  new_id : &mut impl FnMut () -> ID,
) -> Graphnode {
  let mut node : Graphnode =
    crate::types::nodes::complete::empty_graphnode ();
  node . pid = new_id ();
  node . title = title . to_string ();
  node . body = Some (body . to_string ());
  node . home_skgrepo = skgrepo . clone ();
  node
}

/// A root titled after its file, rather than taken from a heading, is
/// not a headline in the file; its marker says so, so that the file
/// exports with its original outline.
fn export_marker (
  target : &str,
  root_is_a_heading : bool,
  skgrepo : &SkgrepoName,
  new_id : &mut impl FnMut () -> ID,
) -> Result<Graphnode, String> {
  let quote : char = if ! target . contains ('"') { '"' }
    else if ! target . contains ('\'') { '\'' }
    else { return Err (format! (
      "Export target {:?} contains both quote styles", target)); };
  let mut node : Graphnode = crate::types::nodes::complete::empty_graphnode ();
  node . pid = new_id ();
  node . title = format! ("[[id:{}][Skg exports this document to org.]]", EXPORT_MARKER_ID);
  node . body = Some (format! ("target_filepath = {}{}{}{}", quote, target, quote,
    if root_is_a_heading { "" } else { "\nroot_headline = false" }));
  node . home_skgrepo = skgrepo . clone ();
  Ok (node)
}

fn export_target (
  relative_path : &Path,
) -> Result<String, String> {
  let target : PathBuf = relative_path . with_extension ("");
  let components : Vec<String> = target . components () . map (|component| {
    match component {
      Component::Normal (name) => Ok (name . to_string_lossy () . into_owned ()),
      _ => Err (format! ("Unsafe import path {}", relative_path . display ())),
    }
  }) . collect::<Result<_, _>> ()?;
  if components . is_empty () || components . iter () . any (|part|
    part . is_empty () || part . contains ('\n') || part . contains ('\r')) {
    return Err (format! ("Unsafe export target for {}", relative_path . display ())); }
  Ok (components . join ("/"))
}

#[cfg(test)]
mod tests {
  use super::*;
  use super::super::parse::parse_document;

  #[test]
  fn grouping_keeps_parent_body_and_adds_marker () {
    let document : ParsedDocument = parse_document (
      Path::new ("tutorials/start.md"),
      "Introduction\n# A\nA body\n### Deep\nDeep body\n## Normal\nNormal body\n" . to_string ());
    let skgrepo     : SkgrepoName = SkgrepoName::from ("owned");
    let mut counter : usize = 0;
    let mut next = || { counter += 1; ID::new (&format! ("generated-{}", counter)) };
    let built : BuiltDocument = build_document (&document, &skgrepo, &mut next) . unwrap ();
    assert_eq! (built . export_target, "tutorials/start");
    assert_eq! (built . nodes [0] . title, "start");
    assert_eq! (built . nodes [1] . body . as_deref (), Some ("A body"));
    let first_child : &ID = &built . nodes [1] . contains [0] . member;
    let special : &Graphnode = built . nodes . iter ()
      . find (|node| &node . pid == first_child) . unwrap ();
    assert_eq! (special . title, "These are special!");
    assert! (built . nodes [0] . contains . iter () . any (|child|
      built . nodes . iter () . any (|node|
        node . pid == child . member && node . title . contains ("Skg exports this document to org."))));
  }

  #[test]
  fn the_marker_says_whether_the_root_is_a_headline () {
    // A root titled after its file is not a headline in it.
    let marker_body = |path : &str, text : &str| -> String {
      let document : ParsedDocument =
        parse_document (Path::new (path), text . to_string ());
      let skgrepo : SkgrepoName = SkgrepoName::from ("owned");
      let mut next = || ID::new (&uuid::Uuid::new_v4 () . to_string ());
      let built : BuiltDocument =
        build_document (&document, &skgrepo, &mut next) . unwrap ();
      built . nodes . iter ()
        . find (|node| node . title . contains (EXPORT_MARKER_ID))
        . and_then (|node| node . body . clone ()) . unwrap () };
    assert_eq! (marker_body ("doc.org", "* Only\nbody\n"),
      "target_filepath = \"doc\"");
    for text in ["Preamble\n* One\n", "* One\n* Two\n", "No headings\n", ""] {
      assert_eq! (marker_body ("doc.org", text),
        "target_filepath = \"doc\"\nroot_headline = false", "{:?}", text); }
    assert_eq! (marker_body ("doc.md", "Intro\n# One\n"),
      "target_filepath = \"doc\"\nroot_headline = false");
  }

  #[test]
  fn markdown_hard_breaks_become_org_breaks_outside_literal_blocks () {
    let document : ParsedDocument = parse_document (
      Path::new ("line-breaks.md"),
      "First  \nSecond\\\nThird\n\n```\nLiteral  \n```\n" . to_string ());
    let skgrepo : SkgrepoName = SkgrepoName::from ("owned");
    let mut next = || ID::new (&uuid::Uuid::new_v4 () . to_string ());
    let built : BuiltDocument = build_document (&document, &skgrepo, &mut next) . unwrap ();
    let body : &str = built . nodes [0] . body . as_deref () . unwrap ();
    assert_eq! (body, "First\\\\\nSecond\\\\\nThird\n\n```\nLiteral  \n```");
  }
}
