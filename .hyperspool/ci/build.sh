#!/usr/bin/env bash
# Builds what nixcache.9000.dev doesn't have yet of world's hosts and packages
# for SYSTEM, so a run with nothing new builds and downloads nothing. With the
# nixcache-upload and nixcache-signing-key connections, which only main gets,
# it uploads what it built and the flake's inputs, so runners fetch those from
# the cache and not from GitHub's rate-limited API.
set -euo pipefail
system=${1:?usage: build.sh x86_64-linux|aarch64-darwin}
cache=https://nixcache.9000.dev
# Unpacking big sources opens many files at once, past the low soft limit some
# runners start steps with.
ulimit -n "$(ulimit -Hn)" 2>/dev/null || ulimit -n 10240 2>/dev/null || true
export NIX_CONFIG="accept-flake-config = true
extra-substituters = $cache
extra-trusted-public-keys = nixcache.9000.dev:MNr2kidQv9GfkQKUarqdpaufX7JMMSixX/cdlS5i5i0=
${NIX_CONFIG:-}"

attrs=() paths=()
total=0
while read -r attr path; do
  total=$((total + 1))
  hash=$(basename "$path" | cut -d- -f1)
  if ! curl -fso /dev/null "$cache/$hash.narinfo"; then
    attrs+=(".#$attr") paths+=("$path")
  fi
done < <(nix eval --impure --raw --expr \
  "import $PWD/.hyperspool/ci/wanted.nix \"$system\" (builtins.getFlake \"$PWD\")")
echo "${#attrs[@]} of $total outputs aren't in the cache"

# --keep-going, and the failure held until after the upload: one package that
# fails mustn't keep the others out of the cache. A few outputs at a time, as
# Nix holds a lock file open per store path it fetches, and one build of all
# of them runs past the open file limit of a hosted runner.
echo "open files: soft $(ulimit -Sn), hard $(ulimit -Hn)"
# Diagnostics for the open file failures on hosted runners: every 20s, the open
# fds and limit of each nix process and the guest's file counts.
if [ "$(uname)" = Linux ]; then
  (
    nixes() { grep -l "^nix" /proc/[0-9]*/comm 2>/dev/null | cut -d/ -f3; }
    for p in $(nixes); do
      echo "fds: $p $(cat "/proc/$p/comm") $(grep 'open files' "/proc/$p/limits" 2>/dev/null)"
    done
    echo "fds: nr_open $(cat /proc/sys/fs/nr_open) file-max $(cat /proc/sys/fs/file-max)"
    while sleep 20; do
      line="file-nr $(tr '\t' ' ' < /proc/sys/fs/file-nr)"
      for p in $(nixes); do
        n=$(ls "/proc/$p/fd" 2>/dev/null | wc -l)
        lim=$(awk '/open files/ {print $4}' "/proc/$p/limits" 2>/dev/null)
        line+=" | $p $(tr -d '\0' < "/proc/$p/comm" 2>/dev/null) $n/$lim"
      done
      echo "fds: $line"
    done
  ) &
  diag=$!
fi
status=0
for ((i = 0; i < ${#attrs[@]}; i += 3)); do
  nix build --no-link --keep-going --log-format raw --option log-lines 200 "${attrs[@]:i:3}" ||
    status=$?
done
[ -n "${diag:-}" ] && kill "$diag" 2>/dev/null || true

if [ -n "${HYPERSPOOL_CONNECTION_NIXCACHE_UPLOAD:-}" ]; then
  dir=$(mktemp -d)
  trap 'rm -rf "$dir"' EXIT
  jq -r .value "$HYPERSPOOL_CONNECTION_NIXCACHE_SIGNING_KEY" > "$dir/key"
  jq -r '"machine nixcache.9000.dev login \(.value.username) password \(.value.password)"' \
    "$HYPERSPOOL_CONNECTION_NIXCACHE_UPLOAD" > "$dir/netrc"
  # ncps takes uploads under /upload, and skips paths it already has.
  to="$cache/upload?secret-key=$dir/key&compression=zstd"
  nix flake archive --option netrc-file "$dir/netrc" --to "$to"
  built=()
  for p in "${paths[@]}"; do
    if [ -e "$p" ]; then built+=("$p"); fi
  done
  echo "uploading ${#built[@]} outputs and their closures"
  if ((${#built[@]})); then
    nix copy --option netrc-file "$dir/netrc" --to "$to" "${built[@]}"
  fi
fi
exit "$status"
