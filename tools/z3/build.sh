#!/usr/bin/env bash
# Build the static library of Z3 that lask links (doc/development.md),
# at the version lask pins, as .z3/lib/libz3-<os>.a at the root of the
# repository (libz3-darwin.a or libz3-linux.a), which package.yaml links
# by that name: one checkout serves the host and a Linux container both,
# and neither linker sees the other's library. A build already there at
# this version is kept.
#
# Z3 is built from its source release with CMake, Python 3, make and a
# C++20 compiler with <format> (GCC 13, or a recent Clang). Where there
# is no CMake, a pinned release of it is fetched for the build alone;
# where there is no Python and apt-get can install it, as root, it is
# installed.
set -euo pipefail

version=5.3.3
sha256=6cc8c5d6e3387f6eeaef249e0383299566b2501cf7b7fff6d5836e8dea9011aa

cmake_version=4.4.5
cmake_sha256_x86_64=ed85135c5a5135b45e50423cb406dea04ca3338da0b8ef3c9ede963559680be0
cmake_sha256_aarch64=301d5063ab259577c1b57ce5490b1aab9ea5c56dc4c822f73499553dab94925f

root=$(cd "$(dirname "$0")/../.." && pwd)
os=$(uname -s | tr '[:upper:]' '[:lower:]')
prefix="$root/.z3"
lib="$prefix/lib/libz3-$os.a"
stamp="$prefix/version-$os"

if [[ -f "$stamp" && "$(cat "$stamp")" == "$version" && -f "$lib" ]]; then
  echo "Z3 $version is already built in $lib"
  exit 0
fi

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

# Download a URL to a file and check its sha256.
fetch() {
  local url=$1 file=$2 want=$3 got
  curl -fsSL -o "$file" "$url"
  if command -v sha256sum >/dev/null; then
    got=$(sha256sum "$file" | cut -d' ' -f1)
  else
    got=$(shasum -a 256 "$file" | cut -d' ' -f1)
  fi
  if [[ "$got" != "$want" ]]; then
    echo "$url has sha256 $got, not $want" >&2
    exit 1
  fi
}

if ! command -v python3 >/dev/null; then
  if command -v apt-get >/dev/null && [[ "$(id -u)" == 0 ]]; then
    apt-get update -qq
    apt-get install -y -qq --no-install-recommends python3 >/dev/null
  else
    echo "Building Z3 needs Python 3: install one" >&2
    exit 1
  fi
fi

cmake=cmake
if ! command -v cmake >/dev/null; then
  arch=$(uname -m)
  case "$os-$arch" in
    linux-x86_64) cmake_sha256=$cmake_sha256_x86_64 ;;
    linux-aarch64 | linux-arm64) arch=aarch64 cmake_sha256=$cmake_sha256_aarch64 ;;
    *)
      echo "There is no CMake here, and none is fetched for $os-$arch: install one" >&2
      exit 1
      ;;
  esac
  fetch "https://github.com/Kitware/CMake/releases/download/v$cmake_version/cmake-$cmake_version-linux-$arch.tar.gz" "$work/cmake.tar.gz" "$cmake_sha256"
  tar -xzf "$work/cmake.tar.gz" -C "$work"
  cmake="$work/cmake-$cmake_version-linux-$arch/bin/cmake"
fi

fetch "https://github.com/Z3Prover/z3/releases/download/z3-$version/z3-$version-source.tar.gz" "$work/z3.tar.gz" "$sha256"
mkdir "$work/src"
tar -xzf "$work/z3.tar.gz" -C "$work/src" --strip-components=1

jobs=$(getconf _NPROCESSORS_ONLN 2>/dev/null || echo 2)
"$cmake" -S "$work/src" -B "$work/build" \
  -DCMAKE_BUILD_TYPE=Release \
  -DZ3_BUILD_LIBZ3_SHARED=OFF \
  -DZ3_BUILD_EXECUTABLE=OFF \
  -DZ3_BUILD_TEST_EXECUTABLES=OFF \
  -DZ3_ENABLE_EXAMPLE_TARGETS=OFF \
  -DCMAKE_POSITION_INDEPENDENT_CODE=ON
"$cmake" --build "$work/build" --target libz3 -j "$jobs"

mkdir -p "$prefix/lib" "$prefix/include"
rm -f "$stamp"
cp "$work/build/libz3.a" "$lib"
cp "$work"/src/src/api/z3*.h "$prefix/include/"
echo "$version" >"$stamp"
echo "Built Z3 $version into $lib"
