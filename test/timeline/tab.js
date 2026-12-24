// A page of `lamdera live` without a browser: the app's compiled JS under node, with
// extra/timeline.js recording it as in extra/live.js.

const fs = require('fs');
const path = require('path');
const T = require(path.join(__dirname, '../../extra/timeline.js'));


// An Elm value: c('Ok', ['x'])
const c = (name, args = []) => Object.assign({ $: name }, ...args.map((arg, i) => ({ ['abc'[i]]: arg })));


// The JS of a page, or the page: what evaluates code in its scope
function load(file) {
  let js = fs.readFileSync(file, 'utf8');
  const start = js.indexOf('\n// lamdera-elm-js-start');
  if (start >= 0) js = js.slice(start, js.indexOf('\n// lamdera-elm-js-end', start));
  else if (/^\s*</.test(js)) throw new Error('the app did not compile:\n' + js.slice(0, 4000));
  const storage = { length: 0, key() { return null }, getItem() { return null }, setItem() {}, removeItem() {} };
  globalThis.window = { localStorage: storage, sessionStorage: storage, location: { protocol: 'http:', host: 'localhost' }, performance, setTimeout, clearTimeout };
  const scope = {};
  T.quietly(() => new Function(js).call(scope));
  if (!scope.__lamdera_eval) throw new Error('no __lamdera_eval: see extra/Lamdera/Injection.hs');
  return scope.__lamdera_eval;
}


// `flags`: { run, clientId, sessionId, leader }. `send(to, type, bytes)` gets what the app
// sends: to is 'backend', or a client or session id or 'b' for a ToFrontend.
function openTab(code, flags, send) {
  const elm = name => T.lookup(code, name);
  const window = globalThis.window; // load puts another one there
  const timeline = T.page(window);
  const url = { protocol: { $: 'Http' }, host: 'localhost', port_: { $: 'Just', a: 8000 }, path: '/', query: { $: 'Nothing' }, fragment: { $: 'Nothing' } };
  const nothing = { $: 'Nothing' };
  const encode = (type, value) => T.call(elm('$lamdera$codecs$Lamdera$Wire3$bytesEncode'), T.call(elm('$author$project$Types$w3_encode_' + type), value));

  timeline.code(code);
  timeline.named(flags.run, flags.clientId, flags.sessionId);
  const start = T.quietly(() => T.call(elm('$author$project$Lamdera$Live$init'), { s: flags.sessionId, c: flags.clientId, nt: flags.leader ? 'l' : 'f', b: nothing, f: nothing }, url, { $: 0 }));

  const tab = { timeline, model: start.a };
  const update = T.lookup(code, '_Lamdera_update');

  // An update of the harness, as sendToApp in Platform.js
  tab.harness = msg => {
    let pair;
    globalThis.window.__lamdera_timeline = timeline;
    try {
      pair = T.quietly(() => update(elm('$author$project$Lamdera$Live$update'), msg, tab.model));
    } catch (error) {
      return; // the timeline has it
    } finally {
      delete globalThis.window.__lamdera_timeline;
    }
    tab.model = pair.a;
    T.cmdsOf(pair.b).forEach(cmd => {
      if (cmd.cmd === 'ToBackend') send('backend', 'ToBackend', encode('ToBackend', cmd.msg));
      if (cmd.cmd === 'ToFrontend') send(cmd.to, 'ToFrontend', encode('ToFrontend', cmd.msg));
    });
  };
  timeline.attach({ getModel: () => tab.model });

  tab.fe = msg => tab.harness({ $: 'FEMsg', a: msg });
  // Msgs sent while the browser is in a listener: the one of the handler, then those of its Cmds
  tab.during = (type, listener, ...msgs) => {
    window.event = { type, currentTarget: listener };
    msgs.forEach(msg => tab.fe(msg));
    delete window.event;
  };
  tab.at = at => { window.performance = { timeOrigin: 1, now: () => at } };
  tab.element = id => ({ nodeType: 1, getAttribute: name => name === 'id' ? id : null });
  tab.be = msg => tab.harness({ $: 'BEMsg', a: msg });
  tab.toBackend = (sessionId, clientId, bytes) => tab.harness({ $: 'ReceivedToBackend', a: { $: '#3', a: sessionId, b: clientId, c: bytes } });
  tab.toFrontend = bytes => tab.harness({ $: 'ReceivedToFrontend', a: { t: 'ToFrontend', s: flags.sessionId, c: flags.clientId, b: bytes } });
  return tab;
}


// Several tabs of one app: what they send arrives, in order, once the update that sent it is done
function world(code) {
  const tabs = [];
  const queue = [];
  let busy = false;
  function drain() {
    if (busy) return;
    busy = true;
    while (queue.length > 0) queue.shift()();
    busy = false;
  }
  return {
    open(run, leader) {
      const flags = { run, clientId: 'client-' + run, sessionId: 'session-' + run, leader };
      const tab = openTab(code, flags, (to, type, bytes) => {
        queue.push(() => {
          if (to === 'backend') return tabs[0].toBackend(flags.sessionId, flags.clientId, bytes);
          tabs.filter(other => to === 'b' || to === other.flags.clientId || to === other.flags.sessionId).forEach(other => other.toFrontend(bytes));
        });
      });
      tab.flags = flags;
      tabs.push(tab);
      ['fe', 'be'].forEach(side => {
        const run = tab[side];
        tab[side] = msg => { run(msg); drain() };
      });
      return tab;
    },
    names() {
      return Object.fromEntries(tabs.flatMap(tab => [[tab.flags.clientId, 'client ' + tab.flags.run], [tab.flags.sessionId, 'session ' + tab.flags.run]]));
    }
  };
}

module.exports = { T, c, load, world };
