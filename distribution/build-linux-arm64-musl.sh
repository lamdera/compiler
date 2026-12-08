#!/usr/bin/env bash
set -ex                                                   # Be verbose and exit immediately on error instead of trying to continue

source "common.sh"
os="linux"
arch="arm64"

buildTag="lamdera-$version-$os-$arch"
dist=distribution/dist
bin=$dist/$buildTag

scriptDir=$( cd -- "$( dirname -- "${BASH_SOURCE[0]}" )" &> /dev/null && pwd )
compilerRoot="$scriptDir/.."

if [ "$GITHUB_ACTIONS" == "true" ]; then
    mountRoot="$compilerRoot"
    cacheRoot="$GITHUB_WORKSPACE/user-build-cache/linux-arm64"
    rsyncCompilerPath=""
    dockerHost=""
# @LAMDERA an arm64 host (an Apple Silicon Mac's Docker, e.g. OrbStack) builds arm64
# natively, so it uses its local Docker like LOCAL_DOCKER=true rather than the remote
# build host below.
elif [ "$LOCAL_DOCKER" == "true" ] || [ "$(uname -m)" == "arm64" ] || [ "$(uname -m)" == "aarch64" ]; then
    mountRoot="$compilerRoot"
    cacheRoot="$HOME/.docker/user-build-cache/linux-arm64"
    rsyncCompilerPath=""
    dockerHost=""
else
    mountRoot="/root/compiler"
    cacheRoot="/home/github/user-build-cache/linux-arm64"
    rsyncCompilerPath="root@lamdera-community-build-arm64:$mountRoot"
    dockerHost="-H ssh://root@lamdera-community-build-arm64"
fi

cd "$compilerRoot"                                                   # Move into the project root
git submodule init && git submodule update
excludeBuildLeftovers
# Fetch origin/master in package-replacement submodules so the TH code can diff against it.
# Docker has no SSH so this must happen on the host where git+ssh works.
for dir in extra/package-replacements/*/*; do
    [ -d "$dir" ] && git -C "$dir" fetch origin master:refs/remotes/origin/master
done

if [ -z "$rsyncCompilerPath" ]; then
    echo "rsyncCompilerPath is empty, skipping"
else
    # GOAL: syncronise all relevant files to the remote host
    rsync -avz \
        --exclude=".stack-work" \
        --exclude="ext-package-cache" \
        --exclude="distribution/dist" \
        --exclude="dist-newstyle" \
        --exclude="extra/npm" \
        --exclude="node_modules" \
        --exclude="elm-stuff" \
        ./ $rsyncCompilerPath

    ssh root@lamdera-community-build-arm64 "mkdir -p $cacheRoot || true"
fi


build_binary_docker() {
    set -ex
    local bin="$1"
    local actions="$2"
    local userId="$3"
    local groupId="$4"
    local compilerRoot="/root/compiler"
    cd $compilerRoot
    # @LAMDERA always true in here, also for local builds ($actions still says whether we
    # are on CI, for the chown below): it makes Lamdera.Repl's TH embed the committed
    # extra/dist/repl-worker.js, as CI does, rather than re-minify it with the image's
    # esbuild, which rewrites that tracked file and ships a worker CI never built.
    export GITHUB_ACTIONS=true

    cleanup() {
        echo "trap cleanup: build failed with exit code $?"
        # Work around ownership issues that prevent GH actions from managing the files later
        [ "$actions" == "true" ] && chown -R "$userId:$groupId" ./* || true
    }
    trap cleanup EXIT

    git config --global --add safe.directory /root/compiler
    # Also mark submodule directories as safe (they're mounted from the host with different ownership)
    for submodule in $(git -C /root/compiler submodule foreach --quiet 'echo $toplevel/$sm_path'); do
        git config --global --add safe.directory "$submodule"
    done

    # GOAL: get the cabal caches into the mounted folder so they persist outside the Docker run lifetime and we don't needlessly rebuild hundreds of super expensive deps repeatedly forever
    # This is documented but doesn't seem to work https://cabal.readthedocs.io/en/3.6/installing-packages.html#environment-variables
    export CABAL_DIR=/root/cache/cabal
    export STACK_ROOT=/root/cache/stack
    export STACK_WORK=/root/cache/stack-work

    mkdir -p /root/cache/cabal || true
    ln -sf /root/cache/cabal ~/.cabal

    cabal update

    # GOAL: pin our dependencies so we can build them one by one
    # We do this once outside of the build script, see distribution/sync-cabal-freeze.sh
    # We have to freeze the deps to get a cohesive deps set, otherwise `cabal build <dep>` will install the latest version instead of the one we need

    # Our options required for static linking
    CABALOPTS="--allow-newer -f-export-dynamic -fembed_data_files --enable-executable-static -j4"
    # -optl-lgcc: aarch64/gcc uses outline-atomics helpers (__aarch64_*_sync) that live in
    # libgcc; the static musl exe link doesn't pull it by default → undefined refs from the
    # RTS (NonMoving.c). Link libgcc explicitly.
    GHCOPTS="-j4 +RTS -A256m -RTS -split-sections -optc-Os -optl=-pthread -optl-lgcc"
    # @LAMDERA The lamdera package must be GHC -j1: its reactor + elm-repl-worker TH each
    # run an elm compile at build time and download elm packages into ELM_HOME; under -j
    # the two splices download the same packages concurrently and deadlock on the package
    # file lock (0% CPU hang). Deps have no such TH, so they stay -j4.
    GHCOPTS_LAMDERA="-j1 +RTS -A256m -RTS -split-sections -optc-Os -optl=-pthread -optl-lgcc"
    # @LAMDERA snap-server's foreign import calls sendfile64, which musl >= 1.2.4 (the
    # ghc-musl base's alpine) no longer offers to static links. The base image adds it
    # back to libc.a (distribution/docker/ghc-musl-base.dockerfile).

    # GOAL: build non-elm/elm-format deps first to save time and cut out baseline issues
    # cabal build --dry-run | grep ' - ' | grep -v 'elm-' | grep -v 'avh4' | cut -d' ' -f3 | sed 's/-[^-]*$//' | xargs -I{} cabal build {} --only-dependencies $CABALOPTS --ghc-options="$GHCOPTS"
    cabal build --only-dependencies $CABALOPTS --ghc-options="$GHCOPTS"

    # GOAL: show the tree githash is about to stamp; anything listed makes the version -dirty
    gitTreeReport

    # GOAL: build the Lamdera binary statically
    cabal build $CABALOPTS --ghc-options="$GHCOPTS_LAMDERA" || true

    # GOAL: catch silly cache failures that work on a second build
    cabal build $CABALOPTS --ghc-options="$GHCOPTS_LAMDERA"

    cp "$(cabal list-bin exe:lamdera)" "$bin"
    strip "$bin"

    # Work around ownership issues that prevent GH actions from managing the files later
    [ "$actions" == "true" ] && chown -R "$userId:$groupId" ./* || true
}
declare -f build_binary_docker

# GOAL: get a suitable build environment with GHC & Cabal build for arm64 in an Alpine container using MUSL instead of GLIBC, so we can build portable static binaries

# For manual testing drop a `bash` line wherever you'd like within build_binary_docker and re-run this script

mkdir -p $dist

# @LAMDERA build our own alpine 3.17 base rather than the external ghc-musl:9.8.4 image.
# 3.17 is the sweet spot: musl 1.2.3 still has sendfile64 (snap-server hard-codes it) AND
# gcc 12 libgcc has the aarch64 outline-atomics the GHC RTS needs; it also bakes in
# esbuild/node for the reactor/repl-worker TH. See distribution/docker/arm64-musl-base.dockerfile.
# (Previously used glcr.b-data.ch/ghc/ghc-musl:9.8.4, but its newer alpine dropped sendfile64.)
# @LAMDERA back on ghc-musl:9.8.4 after 1.5.0: the alpine 3.17 base's ghcup GHC has boot
# libraries without split sections, which more than doubled the binary (28.6MB in 1.4.0,
# built on ghc-musl:9.2.8, to 74MB). sendfile64 is now aliased at link time instead, see
# distribution/docker/ghc-musl-base.dockerfile.
docker $dockerHost build --progress=plain \
    -t lamdera-arm64-musl-base:latest \
    -f distribution/docker/ghc-musl-base.dockerfile .

runMode="$(dockerRunMode)"                                # see common.sh
docker $dockerHost run \
    -v "$mountRoot:/root/compiler" \
    -v "$cacheRoot:/root/cache" \
    $runMode lamdera-arm64-musl-base:latest \
    bash -c "$(declare -f build_binary_docker gitTreeReport); build_binary_docker '$bin' '$GITHUB_ACTIONS' '$(id -u)' '$(id -g)'"

if [ -z "$rsyncCompilerPath" ]; then
    echo "rsyncCompilerPath is empty, skipping"
else
    # GOAL: get the remote binary locally
    scp $rsyncCompilerPath/"$bin" "$bin"
fi

ls -alh "$bin"
chmod a+x "$bin"
file "$bin"
# @LAMDERA the release must stay a static musl binary so it runs on any distro, however
# old its libc. Fail here rather than ship a dynamic one after a toolchain change.
file "$bin" | grep -qE 'statically linked|static-pie linked' || { echo "$bin is not statically linked"; exit 1; }
checkVersionStamp "$bin"
ls -alh "$bin"
uploadNext "$bin" "lamdera-next-$os-$arch"                    # CI only, see common.sh
