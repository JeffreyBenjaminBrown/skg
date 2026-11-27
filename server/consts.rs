//! Tuning numbers: Tantivy's search and write limits, the search
//! ranking's multipliers and coverage exponent, the search's default
//! title-length threshold, the default port and
//! initial node limit, and the startup busy signal's timing. Also the
//! unreachable-text placeholder ('UNREACHABLE_FOLLOWED_TITLE').

/// Tantivy returns at most this many raw results per search.
/// Context-based reranking can reorder results arbitrarily,
/// so this must be large enough to capture every match.
/// In practice, typical queries return tens to low hundreds of matches,
/// so this limit is rarely hit.
pub const TANTIVY_SEARCH_LIMIT : usize = 100_000;

/// How many unique-ID search results to show the user.
pub const SEARCH_DISPLAY_LIMIT : usize = 1000;

/// The default title-length threshold of a search: it leaves out a
/// hit whose title (or alias) has at least this many words more than
/// the search terms have ('serve/handlers/text_search/long_titles.rs').
pub const SEARCH_TITLE_LENGTH_THRESHOLD : u64 = 8;

/// Tantivy IndexWriter heap buffer size in bytes.
pub const TANTIVY_WRITER_BUFFER_BYTES : usize = 50_000_000;

/// Max documents to retrieve when looking up a single ID
/// in Tantivy (e.g. during prominence source updates).
pub const TANTIVY_PER_ID_LOOKUP_LIMIT : usize = 100;

/// The unreachable-text placeholder: the title a node holds for a
/// title it follows ('FollowedFields'), and the title shown where the
/// followed title cannot be read. Its words are reserved: a save
/// refuses them as the title of a note that does not follow its title,
/// and the writer refuses them as a kept title.
pub const UNREACHABLE_FOLLOWED_TITLE : &str =
  "The title this note follows cannot be read here";

/// Default TCP port for Rust-Emacs communication.
pub const DEFAULT_PORT : u16 = 1730;

/// Max nodes to render in initial content views.
pub const DEFAULT_INITIAL_NODE_LIMIT : usize = 1000;

/// Milliseconds read timeout for busysignal connections during init.
pub const BUSYSIGNAL_READ_TIMEOUT_MS : u64 = 500;

/// Milliseconds sleep between busysignal accept attempts.
pub const BUSYSIGNAL_POLL_INTERVAL_MS : u64 = 100;

/// Context-based search score multipliers by origin type.
/// REASONING:
/// These are in approximate logarithmic order.
/// (3.2 is approximately the square root of 10.)
pub const MULTIPLIER_ROOT             : f32 = 100.0;
pub const MULTIPLIER_CYCLE_MEMBER     : f32 =  32.0;
pub const MULTIPLIER_MENTIONED           : f32 =  10.0;
pub const MULTIPLIER_HAD_ID           : f32 =  10.0;
pub const MULTIPLIER_MULTI_CONTAINED  : f32 =   3.2;

/// Exponent applied to (matched_query_terms / total_query_terms)
/// when computing the per-hit coverage multiplier for search.
/// Bigger -> missing terms hurt more.
/// k=2 (current): 4/5 of terms matched -> 0.64x, 1/5 -> 0.04x.
/// Applied in literal and regex search modes; skipped in
/// operators mode (where MUST/MUSTNOT semantics make "fraction
/// matched" ill-defined).
pub const SEARCH_COVERAGE_EXPONENT    : f32 =   2.0;
