//! GraphnodeInTantivy: what Tantivy indexes.
//!
//! Title, aliases, and body for full-text search. No relations. A
//! followed title is indexed as the empty string, and a followed body
//! is not indexed: a following fork is found by its kept text only.
//! Includes node flags because 'Had_ID_Before_Import' feeds the
//! context-ranking score multiplier and 'NoSearchMatching' feeds Tantivy's
//! mandatory direct-match exclusion.

use crate::types::misc::{ID, MSV, RelPartner, SkgrepoName};
use crate::types::nodes::complete::{Flag, Graphnode};

#[derive(Clone, Debug, Eq, Hash, PartialEq)]
pub struct GraphnodeInTantivy {
  pub pid          : ID,
  pub home_skgrepo : SkgrepoName, // the home; each alias doc instead
                            // carries its own level (see 'aliases')
  pub title   : String,
  pub overPrivateText_telescope : bool,
  // Aliases keep their privacy levels: each alias document's
  // repo field is the alias's relRepo, not the node's home, so a
  // restricted search cannot match a private alias of a public
  // node ('docs/api-and-formats.org', "Text search").
  pub aliases : MSV<RelPartner<String>>,
  pub body    : Option<String>,
  pub flags   : Vec<Flag>,
}

impl From<&Graphnode> for GraphnodeInTantivy {
  /// Keep title, aliases (with relRepos), body, flags (Tantivy indexes
  /// these). Drop relations. A followed title becomes "", so that no
  /// following fork matches the words of the unreachable-text
  /// placeholder it holds.
  fn from (c: &Graphnode) -> Self {
    GraphnodeInTantivy {
      pid     : c . pid . clone (),
      home_skgrepo  : c . home_skgrepo . clone (),
      title   :
        if c . followed_fields . title { String::new () }
        else { c . title . clone () },
      overPrivateText_telescope : c . overPrivateText_telescope,
      aliases : c . aliases . clone (),
      body    : c . body . clone (),
      flags    : c . flags . clone (),
    }
  }
}
