#!/usr/bin/env bash
set -euo pipefail

tag="${1:?usage: verify_packaged_assets.sh <tag> [dist_dir]}"
dist_dir="${2:-dist}"

platform="$(uname -s | tr '[:upper:]' '[:lower:]')"
arch="$(uname -m)"
case "$arch" in
  x86_64|amd64) arch="x86_64" ;;
  arm64|aarch64) arch="arm64" ;;
esac

archive="${dist_dir}/ixtty-${tag}-${platform}-${arch}.tar.gz"
checksum="${archive}.sha256"

test -f "$archive"
test -f "$checksum"

(
  cd "$dist_dir"
  checksum_name="$(basename "$checksum")"
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum -c "$checksum_name"
  else
    shasum -a 256 -c "$checksum_name"
  fi
)

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
tar -xzf "$archive" -C "$tmp"
pkg="${tmp}/ixtty-${tag}-${platform}-${arch}"
test -x "${pkg}/bin/ixtty"
test -f "${pkg}/share/ixtty/skills/ixtty/SKILL.md"
"${pkg}/bin/ixtty" --version | grep -q '"ok":true'

if [[ "$platform" == "darwin" ]]; then
  if otool -L "${pkg}/bin/ixtty" | grep -E 'homebrew|opt/local|libvterm'; then
    echo "ERROR: macOS release binary must not depend on non-system dylibs" >&2
    exit 1
  fi
else
  if ldd "${pkg}/bin/ixtty" | grep -q 'libvterm'; then
    echo "ERROR: Linux release binary must statically link libvterm.a" >&2
    exit 1
  fi
fi
