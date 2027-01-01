// node harness.js PAGE
//
// Two tabs of the app in this directory, driven through its real updates, and what `lamdera
// timeline` says about it (see Test.LiveTimeline). PAGE: the app compiled for `lamdera live`.

const assert = require('assert');
const fs = require('fs');
const path = require('path');
const { T, c, load, world } = require('./tab.js');

const page = process.argv[2];
const checks = [];
const check = (name, run) => checks.push({ name, run });

const app = world(load(page));
const a = app.open('a', true);
a.be(c('ClientConnected', ['session-a', 'client-a']));
const b = app.open('b', false);
a.be(c('ClientConnected', ['session-b', 'client-b']));
a.during('input', a.element('draft'), c('Typed', ['milk']));
a.during('click', a.element('add'), c('Submitted', []));
a.be(c('Added', ['client-a', 'milk', c('Posix', [1000])]));
for (let i = 0; i < 3; i++) a.fe(c('GotText', [c('Ok', ['x'])]));
b.fe(c('Toggled', [c('Id', [1])]));

const names = app.names();
const ask = (tab, query) => tab.timeline.ask({ names, limit: 30, ...query });
const text = (tab, query) => {
  const answer = ask(tab, query);
  return (answer.text || answer.error || answer.rows.map(row => row.text).join('\n')).replace(/\d\d:\d\d:\d\d(\.\d\d\d)?/g, 'TIME');
};
const says = (name, tab, query, expected) => check(name, () => assert.strictEqual(text(tab, query), expected));


says('list: each event with what it changed and what it sent', a, { cmd: 'list' }, `
a1 TIME be ClientConnected <session a> <client a>  ~ be.clients[<client a>]  → ToFrontend <client a> AllTodos [], broadcast ClientCount 1
a2 TIME toFrontend AllTodos []
a3 TIME toFrontend ClientCount 1  ~ fe.clients
a4 TIME be ClientConnected <session b> <client b>  ~ be.clients[<client b>]  → ToFrontend <client b> AllTodos [], broadcast ClientCount 2
a5 TIME toFrontend ClientCount 2  ~ fe.clients
a6 TIME fe Typed "milk"  ~ fe.draft
a7 TIME fe Submitted  ~ fe.draft  → ToBackend AddTodo "milk"
a8 TIME toBackend AddTodo "milk"  from client a  → Task
a9 TIME be Added <client a> "milk" (Posix 1000)  ~ be.log, be.tags["m"], be.todos[Id 1], be.nextId  → broadcast AllTodos [( Id 1, { done = False, title = "milk" } )]
a10 TIME toFrontend AllTodos [( Id 1, { done = False, title = "milk" } )]  ~ fe.todos
a11…a13 TIME…TIME fe GotText.Ok ×3  (last: GotText (Ok "x"))
a14 TIME toBackend ToggleTodo (Id 1)  from client b  ~ be.todos[Id 1]  → broadcast AllTodos [( Id 1, { done = True, title = "milk" } )]
a15 TIME toFrontend AllTodos [( Id 1, { done = True, title = "milk" } )]  ~ fe.todos[0]`.trim());

says('list: by msg, after an event', a, { cmd: 'list', msg: 'todo', since: 'a9' }, `
a10 TIME toFrontend AllTodos [( Id 1, { done = False, title = "milk" } )]  ~ fe.todos
a14 TIME toBackend ToggleTodo (Id 1)  from client b  ~ be.todos[Id 1]  → broadcast AllTodos [( Id 1, { done = True, title = "milk" } )]
a15 TIME toFrontend AllTodos [( Id 1, { done = True, title = "milk" } )]  ~ fe.todos[0]`.trim());

// (a lamdera live that was restarted knows none of the runs before it)
says('list: a page names its own client itself', a, { cmd: 'list', kind: 'toBackend', limit: 1, since: 'a7', msg: 'add', names: {} },
  'a8 TIME toBackend AddTodo "milk"  from client a  → Task');

says('list: by kind, the last ones', a, { cmd: 'list', kind: 'backend', limit: 1 },
  'a14 TIME toBackend ToggleTodo (Id 1)  from client b  ~ be.todos[Id 1]  → broadcast AllTodos [( Id 1, { done = True, title = "milk" } )]');

says('list: the tab without the backend only has its own', b, { cmd: 'list', msg: 'toggle' },
  'b4 TIME fe Toggled (Id 1)  → ToBackend ToggleTodo (Id 1)');

says('show', a, { cmd: 'show', id: 'a7' }, `
a7 TIME fe Submitted  from click on #add
  ~ fe.draft: "milk" → ""
  → ToBackend AddTodo "milk"`.trim());

says('model: a part of it, after an event and now', a, { cmd: 'model', id: 'a9', path: 'be.todos[Id 1]' }, 'be.todos[Id 1] after a9\ndone = False\ntitle = "milk"');
says('model: now', a, { cmd: 'model', path: 'be.todos[Id 1].done' }, 'be.todos[Id 1].done after a15\nTrue');

says('an event that has not happened', a, { cmd: 'show', id: 'a99' }, 'no event a99 yet, the last one is a15');

says('show: the start of a run', a, { cmd: 'show', id: 'a0' }, 'a0 the start of run a\n  fe: from init\n  be: from init');

check('the others know the time of an event', () => {
  const { at } = ask(a, { cmd: 'at', id: 'a5' });
  assert.strictEqual(text(a, { cmd: 'list', since: 'b1', sinceAt: at, limit: 1 }).slice(0, 4), 'a15 ');
  assert.strictEqual(text(a, { cmd: 'list', since: 'b1', sinceAt: at }), text(a, { cmd: 'list', since: 'a5' }));
});

check('more than 5 changes in one place are one path', () => {
  const inside = count => Array.from({ length: count }, (_, i) => ({ path: ['be', 'todos', { key: i }, 'title'] }));
  const nextId = { path: ['be', 'nextId'] };
  assert.deepStrictEqual(T.changedPaths([...inside(2), nextId]), ['be.todos[0]', 'be.todos[1]', 'be.nextId']);
  assert.deepStrictEqual(T.changedPaths([...inside(20000), nextId]), ['be.todos[…] ×20000', 'be.nextId']);
  const fields = ['a', 'b', 'c', 'd', 'e', 'f'].map(name => ({ path: ['fe', 'form', name] }));
  assert.strictEqual(T.changedPaths(fields).length, 6);
});

check('bounded: the oldest go, all of the last 500 are known', () => {
  for (let i = 0; i < 600; i++) a.fe(c('Typed', ['t' + i]));
  assert.strictEqual(text(a, { cmd: 'show', id: 'a5' }), 'a5 is no longer kept, the oldest one is a116');
  assert.strictEqual(text(a, { cmd: 'model', id: 'a116', path: 'fe.draft' }), 'fe.draft after a116\n"t100"');
  assert.strictEqual(text(a, { cmd: 'show', id: 'a116' }), 'a116 TIME fe Typed "t100"\n  ~ fe.draft: "t99" → "t100"');
  assert.strictEqual(ask(a, { cmd: 'list' }).run.oldest, 116);
});

check('an update that throws is recorded, and the next ones go on', () => {
  a.fe(c('Crashed', []));
  a.fe(c('Typed', ['after']));
  assert.match(text(a, { cmd: 'list', limit: 2 }), /^a\d+ TIME fe Crashed  !! .*mod 0.*\na\d+ TIME fe Typed "after"  ~ fe.draft$/);
});

check('a timer is one line, whatever is in between, and does not push out the rest', () => {
  const from = Number(/^a(\d+) /.exec(text(a, { cmd: 'list', limit: 1 }))[1]);
  const id = n => 'a' + (from + n);
  // Two timers, and a click in between
  for (let i = 0; i < 40; i++) {
    a.at(1000000 + i * 1000 + i % 3);
    a.fe(c('Typed', ['second ' + i]));
    a.at(1000000 + i * 1000 + 400);
    a.fe(c('GotText', [c('Ok', ['tick ' + i])]));
    if (i === 20) {
      a.at(1000000 + i * 1000 + 500);
      a.during('click', a.element('add'), c('Submitted', []));
      a.at(1000000 + i * 1000 + 510);
      a.be(c('Added', ['client-a', 'bread', c('Posix', [2000])]));
    }
  }
  const lines = (text(a, { cmd: 'list', since: id(0), limit: 6 })).split('\n').map(line => line.split('  ')[0]);
  assert.deepStrictEqual(lines.sort(), [
    id(1) + '…' + id(83) + ' TIME…TIME fe Typed ×40',
    id(2) + '…' + id(84) + ' TIME…TIME fe GotText.Ok ×40',
    id(43) + ' TIME fe Submitted',
    id(44) + ' TIME toBackend AddTodo "second 20"',
    id(45) + ' TIME be Added <client a> "bread" (Posix 2000)',
    id(46) + ' TIME toFrontend AllTodos [( Id 1, { done = True, title = "milk" } ), ( Id 2, { done = False, title = "bread" } )]'
  ].sort());
  assert.strictEqual(text(a, { cmd: 'list', since: id(0), not: 'typed,GotText,all', kind: 'frontend' }), id(43) + ' TIME fe Submitted  ~ fe.draft  → ToBackend AddTodo "second 20"');
  // The same msgs as often, but typed by the user: only those in a row are one line
  const typed = from + 84;
  for (let i = 0; i < 12; i++) {
    a.at(2000000 + i * 1000);
    a.during('input', a.element('draft'), c('Typed', ['t' + i]));
    if (i % 6 === 5) { a.at(2000000 + i * 1000 + 500); a.fe(c('Submitted', [])) }
  }
  assert.strictEqual(text(a, { cmd: 'list', since: 'a' + typed, kind: 'fe' }), [
    `a${typed + 1}…a${typed + 6} TIME…TIME fe Typed ×6  ~ fe.draft  (last: Typed "t5")`,
    `a${typed + 7} TIME fe Submitted  ~ fe.draft  → ToBackend AddTodo "t5"`,
    `a${typed + 9}…a${typed + 14} TIME…TIME fe Typed ×6  ~ fe.draft  (last: Typed "t11")`,
    `a${typed + 15} TIME fe Submitted  ~ fe.draft  → ToBackend AddTodo "t11"`
  ].join('\n'));
});

check('the DOM event a msg comes from, only with an id, and only for the msg of its handler', () => {
  const { tab, text } = alone();
  const typed = text => c('Typed', [text]);
  tab.during('click', tab.element('add'), typed('its own'), typed('of a Cmd'));
  tab.during('click', tab.element(null), typed('no id'));
  tab.during('keydown', { nodeType: 9 }, typed('document'));
  tab.during('message', { url: 'ws://localhost' }, typed('socket'));
  tab.fe(typed('no event'));
  assert.deepStrictEqual([1, 2, 3, 4, 5, 6].map(n => (/"  (from .*)/.exec(text({ cmd: 'show', id: 'a' + n })) || [])[1]),
    ['from click on #add', undefined, undefined, undefined, undefined, undefined]);
});

// Another page of the app, for what must not depend on the events above
function alone() {
  const code = load(page);
  const app = world(code);
  const tab = app.open('a', true);
  return { code, app, tab, text: query => text(tab, { names: app.names(), ...query }), ask: query => ask(tab, { names: app.names(), ...query }) };
}

check('a model that lamdera live replaced is an event like the others, however long ago', () => {
  const { tab, text } = alone();
  for (let i = 0; i < 5; i++) tab.fe(c('Typed', ['x' + i]));
  tab.harness(c('ResetDebugStoreFE'));
  for (let i = 0; i < 60; i++) tab.fe(c('Typed', ['y' + i]));
  assert.strictEqual(text({ cmd: 'model', id: 'a10', path: 'fe.draft' }), 'fe.draft after a10\n"y3"');
  assert.strictEqual(text({ cmd: 'show', id: 'a6' }), 'a6 TIME set ResetDebugStoreFE\n  ~ fe.draft: "x4" → ""');
});

check('a hot reload: the models and msgs of before it are still those there were', () => {
  const { code, tab, text } = alone();
  tab.be(c('Added', ['client-a', 'milk', c('Posix', [1000])]));
  for (let i = 0; i < 60; i++) tab.fe(c('Typed', ['old' + i]));
  tab.timeline.codeReloads();
  tab.timeline.code(js => /w3_unsafe_decode_ToFrontend/.test(js) ? () => { throw new Error('the types are others now') } : code(js));
  for (let i = 0; i < 60; i++) tab.fe(c('GotText', [c('Ok', ['z'])]));
  assert.strictEqual(text({ cmd: 'model', id: 'a67', path: 'fe.draft' }), 'fe.draft after a67\n"old59"');
  assert.match(text({ cmd: 'show', id: 'a2' }), /^a2 TIME toFrontend AllTodos \[\( Id 1, /);
});

check('an app that throws as it starts, and a page where it has not started', () => {
  const code = load(page);
  const timeline = T.page(window);
  const problem = () => timeline.ask({ cmd: 'model' }).error;
  assert.strictEqual(problem(), 'The app has not started in this page yet.');
  window.__lamdera_timeline = timeline;
  const start = (flags, init) => () => code('_Platform_initialize')(code('_Json_decodeInt'), { flags }, null, null, null, null, { init });
  const todo = new Error('TODO in module `Backend` on line 12\n\nlater');
  // the page gets the error as before
  assert.throws(start(1, () => { throw todo }), error => error === todo);
  assert.strictEqual(problem(), 'The app did not start in this page: Error: TODO in module `Backend` on line 12 later');
  assert.throws(start('x'.repeat(5000)));
  assert.match(problem(), /^The app did not start in this page: Error: .*flags/);
  assert.ok(problem().length < 1100);
  // the app runs, only the recording does not
  const { error } = console;
  console.error = () => {};
  timeline.attach({ getModel: () => null });
  console.error = error;
  assert.match(problem(), /^This page could not start to record: TypeError/);
});

// extra/dist/live.js in a page whose app throws as it starts, up to what it sends then
function livePage() {
  const sent = [];
  let socket;
  function WebSocket() { socket = this; this.send = text => sent.push(JSON.parse(text)) }
  const window = { addEventListener() {}, location: { host: 'localhost' }, __lamdera_timeline_page: T.page, __lamdera_eval: load(page) };
  const document = { cookie: '', addEventListener() {}, getElementById: () => null };
  const Elm = { Lamdera: { Live: { init() { throw new Error('TODO') } } } };
  new Function('window', 'document', 'WebSocket', 'localStorage', 'Elm', fs.readFileSync(path.join(__dirname, '../../extra/dist/live.js'), 'utf8'))(window, document, WebSocket, { getItem: () => null }, Elm);
  window.setupApp('Lamdera.Live', 'app');
  assert.throws(() => socket.onmessage({ data: '{"t":"s","c":"client-a","l":"client-a","n":"a"}' }), /TODO/);
  return { socket, sent };
}

check('live.js: a page is connected also when the app throws as it starts, and answers only with its key', () => {
  const { socket, sent } = livePage();
  const [{ t, n, k: key }] = sent;
  assert.deepStrictEqual([t, n, key.length >= 16], ['tlrun', 'a', true]);
  [key, 'another'].forEach((k, q) => socket.onmessage({ data: JSON.stringify({ t: 'tl', k, q, r: { cmd: 'model' } }) }));
  assert.deepStrictEqual(sent.slice(1), [{ t: 'tla', q: 0, a: { error: 'The app has not started in this page yet.' } }]);
});

check('a msg with what is not an Elm value (a File)', () => {
  const { tab, text } = alone();
  tab.fe(c('GotText', [c('Ok', [new Blob(['x'])])]));
  assert.strictEqual(text({ cmd: 'list' }), 'a1 TIME fe GotText (Ok <internals>)');
});

check('bounded: by the size of the msgs too, whatever they came from', () => {
  const { tab, ask } = alone();
  for (let i = 0; i < 100; i++) tab.fe(c('GotText', [c('Ok', ['x'.repeat(1000000) + i])]));
  assert.strictEqual(ask({ cmd: 'list', limit: 1 }).run.oldest, 72);
});

check('bounded: by the models too, when each msg changes all of a large one', () => {
  const run = T.newRun(() => null);
  const models = i => ({ fe: { items: T.listOf(Array.from({ length: 3000 }, (_, id) => ({ id, age: i }))) } });
  run.begin(models(0), { from: 'restored' });
  for (let i = 1; i <= 300; i++) run.push({ kind: 'fe', at: i, msg: 0 }, models(i));
  assert.deepStrictEqual([run.count(), run.events.length], [300, 50]);
});

check('print: strings that are names in JS, and what a terminal would act on', () => {
  assert.strictEqual(T.print({ word: 'constructor', b: 'toString' }, 200, {}), '{ word = "constructor", b = "toString" }');
  assert.strictEqual(T.print('\x1b[2Jhi\x9b1m\u202e'), '"\\u{001B}[2Jhi\\u{009B}1m\\u{202E}"');
  assert.strictEqual(T.print({ $: 0, a: ['\x9b1m'] }), '<json ["\\u{009B}1m"]>');
  // (half of an emoji is not text)
  assert.strictEqual(T.print('x'.repeat(19) + '\u{1F95B}\u{1F95B}', 20), '"' + 'x'.repeat(19) + '\\u{D83E}"…+3');
  const { tab, text } = alone();
  tab.fe(c('Typed', ['constructor']));
  assert.strictEqual(text({ cmd: 'list', names: {} }), 'a1 TIME fe Typed "constructor"  ~ fe.draft');
  assert.match(text({ cmd: 'model', path: 'fe.constructor' }), /^nothing at fe\.constructor/);
});

check('print: a short value stays whole next to a large one', () => {
  const item = (qty, name, price) => ({ qty, name, price });
  const cart = size => Array.from({ length: size }, (_, i) => item(i + 1, i % 2 ? 'bread' : 'milk', 10 + i))
    .reduceRight((after, item) => ({ $: 'RBNode_elm_builtin', a: c('Black'), b: item.qty, c: item, d: c('RBEmpty_elm_builtin'), e: after }), c('RBEmpty_elm_builtin'));
  // As in the list: `CartIs (Dict Int Item) Int`
  const line = msg => T.eventText({ kind: 'toFrontend', msg }, 100, {});
  const two = '( 1, { qty = 1, name = "milk", price = 10 } ), ( 2, { qty = 2, name = "bread", price = 11 } )';
  assert.strictEqual(line(c('CartIs', [cart(2), 35])), `toFrontend CartIs (Dict.fromList [${two}]) 35`);
  assert.strictEqual(line(c('CartIs', [cart(500), 35])), `toFrontend CartIs (Dict.fromList [${two}, …+498]) 35`);
  // Fields of a record, items of a tuple, and what is inside of another
  const ids = T.listOf(Array.from({ length: 100 }, (_, i) => i + 1));
  assert.strictEqual(T.print({ ids, note: 'x'.repeat(50), total: 35, by: c('Id', [3]) }, 60),
    '{ ids = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, …+90], …, total = 35, by = Id 3 }');
  assert.strictEqual(T.print(c('#2', [ids, true]), 44), '( [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, …+88], True )');
  assert.strictEqual(T.print(c('Got', [c('Ok', [{ ids, count: 100 }]), c('Nothing', [])]), 60),
    'Got (Ok { ids = [1, 2, 3, 4, 5, 6, 7, 8, 9, …+91], count = 100 }) Nothing');
  // Many short ones do not make the line long, nor take long
  const wide = T.print(Object.fromEntries(Array.from({ length: 30 }, (_, i) => ['field' + i, i])), 100);
  assert.ok(wide.length < 135 && wide.endsWith(', …+20 }'), wide);
  const deep = T.print(Array.from({ length: 1000 }).reduce(inner => c('Next', [inner]), c('End', [])), 100);
  assert.ok(deep.startsWith('Next (Next (') && deep.includes('…') && !deep.includes('End'), deep);
});

check('the backend, in the page that does not run it and in one that just got it', () => {
  const { app } = alone();
  const b = app.open('b', false);
  for (let i = 0; i < 20; i++) b.fe(c('Typed', ['x' + i]));
  assert.strictEqual(text(b, { cmd: 'model', run: 'b', path: 'be.nextId' }), 'the backend does not run in b but in another tab: leave out --run');
  assert.strictEqual(text(b, { cmd: 'model', id: 'b3', path: 'be.nextId' }), 'the backend does not run in b but in another tab: leave out the event, or use one of that tab');
  b.model = { ...b.model, bem: { ...b.model.bem, nextId: 77 }, nodeType: { $: 'Leader' } };
  assert.strictEqual(text(b, { cmd: 'model', run: 'b', path: 'be.nextId' }), 'be.nextId after b20\n77');
  assert.strictEqual(text(b, { cmd: 'model', id: 'b10', path: 'be.nextId' }), 'be.nextId after b10\n77');
});


let failed = 0;
for (const { name, run } of checks) {
  try {
    run();
    console.log('ok   ' + name);
  } catch (error) {
    failed++;
    console.log('FAIL ' + name + '\n' + error.message);
  }
}
process.exit(failed === 0 ? 0 : 1);
