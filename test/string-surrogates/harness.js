// Runs the compiled test/string-surrogates program under node: strings with lone
// surrogates through elm/core's Char by Char String functions.
//
//   node harness.js <compiled.js>
//
// elm/core 1.0.5 reads past the start of a string that begins with a low surrogate and,
// its index being -1, never stops: `String.any` and friends pass undefined as a Char
// under --optimize (a TypeError in Char.toCode), and loop forever in a dev build. The
// caller runs this with a time limit, as that loop can't be interrupted from in here.

'use strict';

const path = require('path');
const { Elm } = require(path.resolve(process.argv[2]));

const HI = '\uD83D', LO = '\uDCC4'; // together: a page emoji, U+1F4C4
const cases = [
  '', 'abc', 'a' + HI + LO + 'b', HI + LO + HI + LO,
  '\uDC00', '\uDC00abc', LO, LO + LO, 'a' + LO, LO + HI, LO + HI + LO,
  HI, 'a' + HI, HI + 'a', HI + HI + LO, HI + LO + HI, 'ab' + LO + 'cd' + HI + 'ef',
  'report ' + HI + LO + ' caf\u00e9.txt',
];
const hex = s => JSON.stringify(s.split('').map(c => c.charCodeAt(0).toString(16)).join(' '));

const failures = [];
const eq = (actual, expected, what) => {
  if (JSON.stringify(actual) !== JSON.stringify(expected)) {
    failures.push(what + ': expected ' + JSON.stringify(expected) + ', got ' + JSON.stringify(actual));
  }
};

const app = Elm.Main.init();
let got = null;
app.ports.output.subscribe(r => { got = r; });
const sleep = ms => new Promise(r => setTimeout(r, ms));

(async () => {
  await sleep(10);
  for (const s of cases) {
    got = null;
    try { app.ports.input.send(s); } catch (e) { failures.push(hex(s) + ' threw ' + e.message); break; }
    // An outgoing port delivers its next value a timer tick later
    for (let i = 0; got === null && i < 100; i++) { await sleep(1); }
    if (got === null) { failures.push(hex(s) + ' gave no result'); break; }
    // A JS string iterates the way Elm's Chars should go: pairs together, lone halves alone
    const expected = Array.from(s).map(c => c.codePointAt(0));
    ['toList', 'foldr', 'foldl', 'uncons'].forEach((f, i) => eq(got.codes[i], expected, f + ' ' + hex(s)));
    ['map', 'filter', 'fromList'].forEach((f, i) => eq(hex(got.strings[i]), hex(s), f + ' ' + hex(s)));
    eq(hex(got.strings[3]), hex(Array.from(s).reverse().join('')), 'reverse ' + hex(s));
    eq(hex(got.strings[4]), hex(s.toLowerCase()), 'Regex.replace with String.any and all ' + hex(s));
    ['any', 'all', 'any toCode', 'all toCode'].forEach((f, i) => eq(got.bools[i], false, f + ' ' + hex(s)));
  }
  if (failures.length > 0) {
    console.error('FAIL\n  ' + failures.slice(0, 20).join('\n  '));
    process.exit(1);
  }
  console.log('OK ' + cases.length + ' strings');
})();
