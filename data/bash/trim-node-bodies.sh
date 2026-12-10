read -r -p "Folder to recurse for .skg files: " folder
if [ -z "$folder" ] || [ ! -d "$folder" ]; then
  echo "Not a directory: $folder" >&2
  exit 1
fi
# Run from the repo root so cargo finds the workspace.
cd "$(git -C "$folder" rev-parse --show-toplevel 2>/dev/null || pwd)"
cargo run --quiet --bin trim-node-bodies -- "$folder"
