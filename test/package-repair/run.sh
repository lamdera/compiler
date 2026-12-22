#!/bin/sh
# Packages that are only partly in ELM_HOME, as versions up to 1.5.1 and an interrupted
# `lamdera reset` could leave them: `lamdera make` must notice, download them again and
# build. Each case damages one package of a complete cache in a scratch ELM_HOME.
#
#   LAMDERA=<lamdera binary> test/package-repair/run.sh
#
# Needs the network (package.elm-lang.org and GitHub). Exit status 0 = all pass.
# KEEP=1 keeps the scratch directory.
set -u

here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
L=${LAMDERA:-lamdera}
work=$(mktemp -d "${TMPDIR:-/tmp}/lamdera-package-repair.XXXXXX")
[ -n "${KEEP:-}" ] || trap 'rm -rf "$work"' EXIT
unset LAMDERA_APP_NAME
fail=0

echo "lamdera: $("$L" --version-full)"
mkdir "$work/app"
cp -R "$root/test/scenario-empty-elm-init/elm.json" "$root/test/scenario-empty-elm-init/src" "$work/app/"

# make <elm home>: a first build of the app, as after `lamdera reset`
make_app() {
  rm -rf "$work/app/elm-stuff"
  (cd "$work/app" && ELM_HOME="$1" "$L" make src/Main.elm --output=main.js) > "$work/make.log" 2>&1
}

make_app "$work/whole" || { echo "the first build failed"; cat "$work/make.log"; exit 1; }
packages=$(cd "$work/whole" && echo */packages)
find "$work/whole" -name 'artifacts.*' -delete

# check <name> <package> <expect: repaired|kept|failed> <command run in the package>
check() {
  name=$1 pkg=$2 expect=$3 damage=$4
  rm -rf "$work/home"; cp -R "$work/whole" "$work/home"
  dir="$work/home/$packages/$pkg"
  (cd "$dir" && eval "$damage")
  make_app "$work/home"; status=$?
  repaired=no; grep -q "was incomplete" "$work/make.log" && repaired=yes
  same=no; diff -r -x 'artifacts.*' -x docs.json "$work/whole/$packages/$pkg" "$dir" > "$work/diff.log" && same=yes
  got="exit $status, message $repaired, restored $same"
  case $expect in
    repaired) want="exit 0, message yes, restored yes" ;;
    restored) want="exit 0, message no, restored yes" ;;
    kept)     want="exit 0, message no, restored no" ;;
    failed)   want="exit 1, message no, restored no" ;;
  esac
  if [ "$got" = "$want" ]; then
    echo "ok    $name"
  else
    echo "FAIL  $name: $got (expected: $want)"; cat "$work/make.log" "$work/diff.log"; fail=1
  fi
}

check "whole package"                 elm/url/1.0.0         restored ':'
check "an exposed module is missing"  elm/url/1.0.0         repaired 'rm src/Url/Parser.elm'
check "an internal module is missing" elm/url/1.0.0         repaired 'rm src/Url/Parser/Internal.elm'
check "only an empty src is left"     elm/time/1.0.0        repaired 'rm -r src; mkdir src'
check "a module is cut short"         elm/html/1.0.0        repaired 'head -c 2000 src/Html.elm > x; mv x src/Html.elm'
check "a module lost its contents"    elm/html/1.0.0        repaired 'head -c 2000 /dev/zero > src/Html.elm'
check "a kernel file is missing"      elm/browser/1.0.2     repaired 'rm src/Elm/Kernel/Browser.js'
check "elm/core lost a kernel file"   elm/core/1.0.5        repaired 'rm src/Elm/Kernel/List.js'
check "src is missing"                elm/json/1.1.3        restored 'rm -r src'
check "elm.json is cut short"         elm/json/1.1.3        restored 'head -c 40 elm.json > x; mv x elm.json'
check "an edit that compiles stays"   elm/url/1.0.0         kept     'echo "-- edited" >> src/Url.elm'
check "an edit that fails stays"      elm/url/1.0.0         failed   'echo "oops = nope" >> src/Url.elm'

# A whole cache must not be downloaded again to find that out. elm/core imports a kernel
# module of elm/json without depending on it, so it looks incomplete at first. The proxy
# refuses every request and counts them.
rm -rf "$work/home"; cp -R "$work/whole" "$work/home"
${NODE:-node} -e 'require("net").createServer(s => {
  s.once("data", d => { require("fs").appendFileSync(process.argv[1], String(d).split("\r\n")[0] + "\n"); s.end("HTTP/1.1 503 no\r\n\r\n") })
  s.on("error", () => {})
}).listen(process.argv[2])' "$work/requests" "${PORT:-8741}" & proxy=$!
sleep 1
https_proxy="http://127.0.0.1:${PORT:-8741}" http_proxy="http://127.0.0.1:${PORT:-8741}" make_app "$work/home"; status=$?
kill $proxy; wait $proxy 2>/dev/null
requests=$(cat "$work/requests" 2>/dev/null | wc -l | tr -d ' ')
if [ $status = 0 ] && [ "$requests" = 0 ]; then
  echo "ok    a whole cache needs no downloads"
else
  echo "FAIL  a whole cache needs no downloads: exit $status, $requests requests"; cat "$work/make.log"; fail=1
fi

[ $fail = 0 ] && echo "PACKAGE REPAIR OK" || echo "PACKAGE REPAIR FAILED"
exit $fail
