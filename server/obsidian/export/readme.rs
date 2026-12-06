//! The vault's README: the format and the skgrepo's git facts as
//! its properties, and an explanation of the format.

use super::SkgrepoGitFacts;
use super::properties::{PropertyValue, render_frontmatter};
use crate::obsidian::dialect::*;

/// The README: its properties describe the vault (the format, and
/// for each skgrepo folder its skgrepo, remote hash and commit, which
/// attribute a responder's followers); its text explains the format.
pub(super) fn render_readme (
  folder    : &str,
  git_facts : &SkgrepoGitFacts,
) -> String {
  let one = |text : &str| -> PropertyValue { PropertyValue::List (vec! [ text . to_string () ]) };
  let properties : Vec<(String, PropertyValue)> = vec! [
    (KEY_FORMAT . to_string (), PropertyValue::Text (VAULT_FORMAT . to_string ())),
    (KEY_FOLDERS . to_string (), one (folder)),
    (KEY_SKGREPOS . to_string (), one (folder)),
    (KEY_REMOTE_HASHES . to_string (), one (git_facts . remote_hash . as_deref () . unwrap_or (""))),
    (KEY_COMMITS . to_string (), one (git_facts . commit . as_deref () . unwrap_or (""))) ];
  format! (
"{frontmatter}# About this vault
This vault was exported from skg, a knowledge-graph editor whose notes live in '.skg' files. Each folder holds one *skgrepo*, a set of notes at one privacy level; this export holds the skgrepo `{folder}`. The properties above say which version of the format this is, and for each folder which skgrepo it holds and the Git commit it was exported from.

Each file is a *document*: a note that no other note in the skgrepo contains (or one that follows another note), with everything it contains. Its title is the heading at the top, and its ID and other metadata are the properties above it.

Every other note is a bullet. The bullet ends with the note's ID as a block ID (`^...`), its body is indented beneath it, and the notes it contains are nested beneath that. A note contained in several places is written once, where it is first reached, and shown elsewhere as an embed (`![[...]]`), which stays current.

Links are written as `[[File#^ID|label]]`, so they survive renamed files. Metadata Obsidian has no place for (extra IDs, flags, attributions, hidden notes) rides in comments, `%%skg {{...}}%%`, which Reading view hides.

The notes are written in Org, and their markup is shown as Markdown where that can be undone exactly: Org's bold and italic, verbatim and code, links to web pages, source and example blocks (as code blocks fenced by tildes, whose first line says what they were), fixed-width lines, and the rule under a table's first row. Other Org markup shows as the note has it. A backslash before a character keeps it from being read as Markdown; the character itself is what the note says.

Please do not edit these files in place: the next export overwrites them, and removes those it no longer writes. Files of your own, and copies of exported files, are left alone.

## {heading}
A link that points here leads to a note that is not in this vault, usually because it is private. The link keeps its label, and the comment after it (`%%skg-id ...%%`) keeps the note's ID.
",
    frontmatter = render_frontmatter (&properties),
    folder = folder,
    heading = OUTSIDE_VAULT_HEADING ) }
