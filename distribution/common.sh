#!/usr/bin/env bash

# Parse version from the canonical source in Version.hs
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"
export version=$(grep -E '^raw = \(' "$REPO_ROOT/extra/Lamdera/Version.hs" | sed 's/raw = (\([0-9]*\),\([0-9]*\),\([0-9]*\))/\1.\2.\3/')


# @LAMDERA `lamdera --version-full` ends in "-dirty" when `git status --porcelain` lists
# anything at the moment extra/Lamdera/Version.hs compiles (githash's giDirty). That
# counts untracked files, and a submodule with untracked files shows up as modified,
# so build leftovers dirty every release binary. What the main repo's build leaves
# behind is in .gitignore; what lands inside a submodule can't be ignored from here,
# so it goes in that submodule's own info/exclude (local to the clone, never committed).
#
# vendor/elm-format: its library stanza lists its Main module, and building the library
# (stack or cabal) links a stray executable at vendor/elm-format/src/Main (.exe on
# Windows). Upstream elm-format's .gitignore doesn't cover it.
excludeBuildLeftovers() {
    local root exclude
    root="$(git rev-parse --show-toplevel)"
    [ -e "$root/vendor/elm-format/.git" ] || return 0
    exclude="$(cd "$root/vendor/elm-format" && cd "$(git rev-parse --git-dir)" && pwd)/info/exclude"
    mkdir -p "$(dirname "$exclude")"
    for pattern in /src/Main /src/Main.exe; do
        grep -qxF "$pattern" "$exclude" 2>/dev/null || echo "$pattern" >> "$exclude"
    done
}

# Print what githash will see. Anything listed here makes the binary's version -dirty.
gitTreeReport() {
    echo "== git status --porcelain (anything listed here stamps the version -dirty)"
    git status --porcelain
    git submodule foreach --quiet --recursive 'echo "== submodule $sm_path"; git status --porcelain'
    echo "== end of git status"
}

# @LAMDERA only CI uploads. The sftp below logs in as the github user with CI's own key
# (GH_USER_SCP_KEY). Run on a dev machine it would try that user with your key, and
# apps.lamdera.com is common-1, whose fail2ban bans a host for 24h after failed logins.
# Locally the binary stays in distribution/dist; set UPLOAD_NEXT=true to upload anyway
# from a machine whose ~/.ssh/id_ed25519 is the github user's key.
uploadNext() {
    local bin="$1" name="$2"
    if [ "$GITHUB_ACTIONS" == "true" ] || [ "$UPLOAD_NEXT" == "true" ]; then
        echo "put $bin next/$name" | sftp -i ~/.ssh/id_ed25519 -P 22 github@apps.lamdera.com
    else
        echo "Not uploading $bin as next/$name: not on CI (UPLOAD_NEXT=true to force)"
    fi
}

# @LAMDERA `docker run -it` fails without a terminal ("the input device is not a TTY"),
# e.g. when a script or an agent runs the build. CI has none and uses --rm -i.
dockerRunMode() {
    if [ "$GITHUB_ACTIONS" == "true" ] || [ ! -t 0 ]; then
        echo "--rm -i"
    else
        echo "-it"
    fi
}

# @LAMDERA the macOS workflows run on macos-15 because GHC 9.8.4's link step can't read
# the macOS 26 SDK's .tbd stubs (arm64e.x1). A local Mac with Xcode 26 has that SDK as
# its default, so point the build at a macOS 15 SDK when one is installed (the Command
# Line Tools ship several). SDKROOT is honoured by the xcrun cc/ld GHC calls.
useMacos15Sdk() {
    [ "$GITHUB_ACTIONS" == "true" ] && return 0
    [ -n "$SDKROOT" ] && { echo "SDKROOT already set: $SDKROOT"; return 0; }
    local major sdk
    major="$(xcrun --show-sdk-version 2>/dev/null | cut -d. -f1)"
    [ -n "$major" ] && [ "$major" -lt 26 ] && return 0
    for sdk in /Library/Developer/CommandLineTools/SDKs/MacOSX15.sdk \
               "$(xcode-select -p)/Platforms/MacOSX.platform/Developer/SDKs/MacOSX15.sdk"; do
        if [ -d "$sdk" ]; then
            export SDKROOT="$sdk"
            echo "Default SDK is macOS $major, building against $SDKROOT as CI's macos-15 does"
            return 0
        fi
    done
    echo "WARNING: default SDK is macOS $major and no MacOSX15.sdk was found; GHC 9.8.4's link may fail"
}

# After the build: show the stamp, and flag a -dirty one as a GitHub Actions warning.
checkVersionStamp() {
    local bin="$1" stamp
    stamp="$("$bin" --version-full 2>/dev/null)" || return 0   # e.g. a Linux binary on a macOS host
    echo "$stamp"
    case "$stamp" in
        *-dirty*) echo "::warning::$bin is stamped -dirty: the tree had changes when Version.hs compiled, see the git status printed before the build" ;;
    esac
}
