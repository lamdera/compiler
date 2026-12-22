// Runs a compiled test/draw-order app under node and checks that effects run after drawing.
// Exit code 0 = all checks passed.
//
//   node harness.js <compiled.js> <dev|prod>

'use strict';

const fs = require('node:fs');
const assert = require('node:assert/strict');
const [, , jsFile, mode] = process.argv;

// Just enough of a browser for a Browser.application whose view has an empty body. The title
// shows what is drawn, and the only element there is has the title as its id.
let title = '';
let onDraw = null;
const document = {
  get title() { return title; },
  set title(next) { title = next; if (onDraw) { onDraw(next); } },
  location: { href: 'http://localhost/' },
  body: { nodeType: 1, localName: 'body', namespaceURI: 'http://www.w3.org/1999/xhtml', attributes: [], childNodes: [] },
  getElementById: (id) => id === title ? { focus() {} } : null,
};

// Callbacks run in the order they were requested in, and those requested in a frame wait for
// the next one, as in a browser.
let frames = [];
global.requestAnimationFrame = (callback) => frames.push(callback);
const frame = () => { const now = frames; frames = []; now.forEach((callback) => callback()); };

const window = Object.assign({ addEventListener() {}, removeEventListener() {} }, { document, navigator: { userAgent: 'node' } });
Object.assign(globalThis, { window, document });

const load = () => { const scope = {}; new Function(fs.readFileSync(jsFile, 'utf8')).call(scope); return scope; };
const settle = async () => {
  for (let i = 0; i < 4; i++) {
    await new Promise((resolve) => setTimeout(resolve, 5));
    frame();
  }
};

(async () => {
  const { Elm } = load();
  const app = Elm.Main.init();
  const sent = []; // what the port got, in order
  const seen = []; // the same, a frame later, with what was drawn by then
  app.ports.out.subscribe((value) => {
    sent.push(value);
    if (/^n\d/.test(value)) { requestAnimationFrame(() => seen.push(value + ' sees ' + title)); }
  });

  const check = async (n) => {
    app.ports.set.send(n);
    await settle();
    assert.deepEqual(seen.splice(0), ['n' + n + ' sees n' + n], 'a port that waits a frame');
    assert.deepEqual(sent.splice(0), ['n' + n, 'focused'], 'Browser.Dom.focus on what the update drew');
  };

  await settle();
  assert.deepEqual(seen.splice(0), ['n0 sees n0'], 'the Cmd from init');
  sent.splice(0);
  await check(1);
  await check(2);

  // An update from within a draw, as from connectedCallback of a custom element: 21 is sent
  // while 20 is being drawn, and the Cmds of 20 come first.
  onDraw = (drawn) => { if (drawn === 'n20') { app.ports.set.send(21); } };
  app.ports.set.send(10);
  await settle();
  onDraw = null;
  assert.deepEqual(sent.splice(0), ['n10', 'n20', 'n21', 'focused'], 'Cmds of an update nested in a draw come after');
  assert.deepEqual(seen.splice(0).slice(-1), ['n21 sees n21']);
  assert.equal(title, 'n21');
  await check(3);

  if (mode === 'dev') {
    Elm.hot.reload(load());
    await settle();
    assert.deepEqual(sent.splice(0), [], 'a hot reload runs no Cmds');
    await check(4);
  }
})().catch((error) => { console.error(mode, error); process.exit(1); });
