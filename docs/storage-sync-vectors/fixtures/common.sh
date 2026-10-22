# Shared by generate-ge.sh and generate-graphkit.sh (sourced, not run).

# Copies the graph directory $1 to $2 (which must not exist) as a fixture:
# its blobs, and its database checkpointed into one file (no -wal or -shm),
# in rollback mode, with pages of 512 bytes so that the file stays small.
# Both implementations switch a database to WAL when they open it. The rows,
# the schema and user_version are kept as written; sync.lock is left out.
compact_graph() {
  local src=$1 dest=$2
  mkdir -p "$dest"
  cp -R "$src/blobs" "$dest/blobs"
  sqlite3 -cmd '.timeout 5000' "$src/graph.sqlite3" \
    "VACUUM INTO '$dest/graph.sqlite3'"
  sqlite3 "$dest/graph.sqlite3" \
    "PRAGMA journal_mode = DELETE; PRAGMA page_size = 512; VACUUM;" >/dev/null
  [[ "$(sqlite3 "$dest/graph.sqlite3" 'PRAGMA integrity_check')" == ok ]]
}

# Puts the freshly generated directory $1 in place of $2, keeping the
# previous one (if any) at $3 for comparison.
replace_dir() {
  local new=$1 target=$2 previous=$3
  if [[ -e $target ]]; then mv "$target" "$previous"; fi
  mv "$new" "$target"
}
