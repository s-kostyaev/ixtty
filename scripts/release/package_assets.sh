#!/usr/bin/env bash
set -euo pipefail

tag="${1:?usage: package_assets.sh <tag> [install_root] [dist_dir]}"
install_root="${2:-_build/install/default}"
dist_dir="${3:-dist}"

binary_path="${install_root}/bin/ixtty"
test -x "$binary_path"

platform="$(uname -s | tr '[:upper:]' '[:lower:]')"
arch="$(uname -m)"
case "$arch" in
  x86_64|amd64) arch="x86_64" ;;
  arm64|aarch64) arch="arm64" ;;
esac

package_root="ixtty-${tag}-${platform}-${arch}"
archive_name="${package_root}.tar.gz"
payload_dir="${dist_dir}/${package_root}"
archive="${dist_dir}/${archive_name}"
checksum="${archive}.sha256"

rm -rf "$payload_dir" "$archive" "$checksum"
mkdir -p "${payload_dir}/bin" "${payload_dir}/share/ixtty"

cp -L "$binary_path" "${payload_dir}/bin/ixtty"
cp -RL "${install_root}/share/ixtty/skills" "${payload_dir}/share/ixtty/skills"
cp README.md LICENSE "$payload_dir/"

tar -czf "$archive" -C "$dist_dir" "$package_root"
(
  cd "$dist_dir"
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$archive_name" > "${archive_name}.sha256"
  else
    shasum -a 256 "$archive_name" > "${archive_name}.sha256"
  fi
)
