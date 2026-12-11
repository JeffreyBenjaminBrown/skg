# Build TAGS file for Emacs navigation.
#
# Uses custom regexes for Rust because the built-in etags Rust support
# includes trailing characters (like `(` or `<'a,`) in tag names,
# which breaks M-. lookups.

# Rust regexes - capture just the identifier name
RUST_REGEXES=(
  --regex='/^[ \t]*pub[ \t]+fn[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub([a-z]+)[ \t]+fn[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*fn[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub[ \t]+async[ \t]+fn[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub([a-z]+)[ \t]+async[ \t]+fn[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*async[ \t]+fn[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub[ \t]+struct[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub([a-z]+)[ \t]+struct[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*struct[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub[ \t]+enum[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub([a-z]+)[ \t]+enum[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*enum[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub[ \t]+type[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub([a-z]+)[ \t]+type[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*type[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub[ \t]+trait[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub([a-z]+)[ \t]+trait[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*trait[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub[ \t]+const[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub([a-z]+)[ \t]+const[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*const[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub[ \t]+static[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub([a-z]+)[ \t]+static[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*static[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*mod[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub[ \t]+mod[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^[ \t]*pub([a-z]+)[ \t]+mod[ \t]+\([a-zA-Z0-9_]+\)/\1/'
  --regex='/^macro_rules![ \t]+\([a-zA-Z0-9_]+\)/\1/'
  # Struct fields and enum variants are not regex-matchable without
  # false-positives on function arguments, so they are emitted by
  # tools/rust-field-tags (a syn-based AST walker) and appended at the
  # end of this script.
)

# Haskell regexes (for dsl/ and heralds/; see below), as etags has no
# Haskell support. In double quotes, since a Haskell name may hold a
# prime ('). They tag:
# - a module;
# - a type ('data', 'newtype', 'type') or class (after any context);
# - an operator, '(==>) :: ...', by its signature, tagged without
#   its parentheses;
# - a top-level function or value, by its type signature, so one tag
#   per function, not one per equation (every top-level definition in
#   heralds/ has a signature; one without is not tagged);
# - a class method, an instance method, or a GADT constructor, by its
#   signature indented two spaces (a local 'where' signature, indented
#   further, is not tagged);
# - a record field, at the start of a line after '{' or ',';
# - a constructor: the first after a type's '=', the last of a type
#   declared on one line, and any opening a line after '=' or '|'. That
#   last is followed by nothing, an argument type, or a comment, so a
#   pattern guard ('| Just x <- ...', a variable next) is not tagged.
HS_ID="[A-Za-z0-9_']*"
HASKELL_REGEXES=(
  --regex="/^module[ \t]+\([A-Z][A-Za-z0-9_.']*\)/\1/"
  --regex="/^data[ \t]+\(family[ \t]+\)?\([A-Z]${HS_ID}\)/\2/"
  --regex="/^newtype[ \t]+\([A-Z]${HS_ID}\)/\1/"
  --regex="/^type[ \t]+\(family[ \t]+\)?\([A-Z]${HS_ID}\)/\2/"
  --regex="/^class[ \t]+\(.*=>[ \t]*\)?\([A-Z]${HS_ID}\)/\2/"
  --regex="/^\([a-z_]${HS_ID}\)[ \t]*::/\1/"
  --regex="/^(\([^ \t()]+\))[ \t]*::/\1/"
  --regex="/^  \([a-z_]${HS_ID}\)[ \t]*::/\1/"
  --regex="/^  \([A-Z]${HS_ID}\)[ \t]*::/\1/"
  --regex="/^[ \t]+[{,][ \t]*\([a-z_]${HS_ID}\)[ \t]*::/\1/"
  --regex="/^\(data\|newtype\)[ \t]+[A-Z][^=]*=[ \t]*\([A-Z]${HS_ID}\)/\2/"
  --regex="/^data[ \t][^=]*=.*|[ \t]*\([A-Z]${HS_ID}\)/\1/"
  --regex="/^[ \t]+[=|][ \t]*\([A-Z]${HS_ID}\)\([ \t]*$\|[ \t]+[-A-Z[({!]\)/\1/"
)

# Directory names to skip wherever they appear in the tree.
PRUNE_DIRS=(
  .cache
  .claude
  .config
  .cargo
  .codex
  .emacs.d
  .git
  .local
  .npm
  .worktrees
  _burying
  my-dot-claude
  abandoned
  data
  example-data
  target
  temp
  tools
)

# Build a find -name ... -o -name ... expression from PRUNE_DIRS.
PRUNE_NAMES=()
for d in "${PRUNE_DIRS[@]}"; do
  [[ ${#PRUNE_NAMES[@]} -gt 0 ]] && PRUNE_NAMES+=(-o)
  PRUNE_NAMES+=(-name "$d")
done

# Process .el files with default elisp support
find . '(' -type d '(' "${PRUNE_NAMES[@]}" ')' -prune ')' -o \
       -type f -name "*.el" -print0 \
  | xargs -0 etags

# Process .rs files with custom regexes (--language=none disables built-in Rust)
find . '(' -type d '(' "${PRUNE_NAMES[@]}" ')' -prune ')' -o \
       -type f -name "*.rs" -print0 \
  | xargs -0 etags --append --language=none "${RUST_REGEXES[@]}"

# Haskell gets no place in this TAGS. Each Haskell project (dsl/,
# heralds/) gets a TAGS of its own, holding only its names: Emacs uses
# the TAGS nearest above a file, so M-. in one finds that project's
# definitions, not the server's Rust of the same name ('Folder'). No
# Rust or elisp refers to them, so this TAGS loses nothing.
for project in dsl heralds; do
  [[ -d "$project" ]] || continue
  rm -f "$project/TAGS"
  ( cd "$project" \
      && find . '(' -type d '(' -name dist-newstyle -o -name .git ')' -prune ')' -o \
              -type f -name "*.hs" -print0 \
      | xargs -0 --no-run-if-empty etags --language=none "${HASKELL_REGEXES[@]}" )
done

# Append struct-field / enum-variant entries, produced by a syn-based
# AST walker so function arguments never sneak in as false positives.
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"
cargo build --release -p rust-field-tags --manifest-path "$PROJECT_ROOT/Cargo.toml" 2>/dev/null
FIELD_TAGS="$PROJECT_ROOT/target/release/rust-field-tags"
if [[ -x "$FIELD_TAGS" ]]; then
  find . '(' -type d '(' "${PRUNE_NAMES[@]}" ')' -prune ')' -o \
         -type f -name "*.rs" -print0 \
    | xargs -0 "$FIELD_TAGS" >> TAGS
else
  echo "WARN: rust-field-tags binary not found; struct fields and enum variants will be missing from TAGS." >&2
fi
