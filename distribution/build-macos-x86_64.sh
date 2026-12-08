#!/usr/bin/env bash
set -ex                                                   # Be verbose and exit immediately on error instead of trying to continue

source "common.sh"
os="macos"
arch="x86_64"

buildTag="lamdera-$version-$os-$arch"
dist=distribution/dist
mkdir -p $dist
bin=$dist/$buildTag
scriptDir=$( cd -- "$( dirname -- "${BASH_SOURCE[0]}" )" &> /dev/null && pwd )

# @LAMDERA on an Apple Silicon Mac, run the whole build under Rosetta, so stack, GHC and
# the cc/ld/strip it calls are all x86_64 (universal tools otherwise pick arm64).
if [ "$(uname -m)" == "arm64" ]; then
  exec arch -x86_64 /bin/bash "${BASH_SOURCE[0]}" "$@"
fi





# 2.11.1 can no longer read Hackage's index: it rejects the current root.json signing keys.
stackVersion=3.7.1
isolate=~/.ghcup/$os-$arch-stack-$stackVersion
mkdir -p $isolate
stack="$isolate/stack"

                                                          # Ensure correct arch toolchain is installed, or install it
                                                          # Hopefully in future ghcup has better multi-arch support
if [ ! -f "$stack" ]; then
  ghcup install stack "$stackVersion" --isolate "$isolate" --force -p x86_64-apple-darwin
fi

cd "$scriptDir/.."                                        # Move into the project root
git submodule init && git submodule update
excludeBuildLeftovers
gitTreeReport
useMacos15Sdk                                             # see common.sh

# @LAMDERA GITHUB_ACTIONS=true makes Lamdera.Repl's TH embed the committed
# extra/dist/repl-worker.js, as every CI build does. Without it the TH re-minifies the
# worker with whatever esbuild is on PATH, rewriting that tracked file (a different
# esbuild version gives different output) and shipping a worker CI never built.
GITHUB_ACTIONS=true $stack install --local-bin-path $dist

cp $dist/lamdera $bin                                     # Copy built binary to dist
strip $bin                                                # Strip symbols to reduce binary size (90M -> 56M)
checkVersionStamp $bin
file $bin
ls -alh $bin
uploadNext "$bin" "lamdera-next-$os-$arch"                    # CI only, see common.sh
