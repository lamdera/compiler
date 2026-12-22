// Runs a compiled test/backend-crash backend (LBR) under node the way the Lamdera runtime
// does, or the same program compiled as a frontend (LFR), makes user code throw, and checks
// that the app keeps going: the Time.every ticks and later msgs still run, and the error is
// still reported.
//
//   node harness.js <compiled.js> <where the user code throws>
//
// direct         update, called from a port's send (ToBackend, RPC)
// later          update, for the msg of a Cmd
// sync           the same, while effects are being dispatched
// tick           update, for a Time.every msg (inside elm/time's own process)
// task           a Task callback
// port           the JS subscriber of an outgoing port
// subscriptions  subscriptions, after an update
//
// Without the guards an exception inside the kernel's scheduler leaves it marked as
// working, or dispatching, for good: nothing is ever run again (Lamdera/Injection.hs).

'use strict';

const path = require('path');
const [, , jsFile, where] = process.argv;

const crashes = [];   // what lamderaUpdateCrashed got
const handled = [];   // what the errorHandler passed to init got
const uncaught = [];  // what reached the process's handler
const out = [];

let nextId = 1;
global.isLamdera = true;
global.loggingEnabled = false;
global.config = { version: 7 };
global.insertEvent = () => {};
global.lamderaMsgBegin = () => nextId++;
global.lamderaUpdateCrashed = (version, tipe) => { crashes.push(tipe); };

const { Elm } = require(path.resolve(jsFile));
// From here only: a bundle that doesn't load must fail the run
process.on('uncaughtException', e => uncaught.push(e.message));
let thrown = false;
const flags = { get crash() { if (thrown) { return 0; } thrown = true; throw new Error('user code: ' + where); } };
const isBackend = Elm.LBR !== undefined;
const app = (Elm.LBR || Elm.LFR).init({ flags, errorHandler: e => { handled.push(e.message); } });
app.ports.out.subscribe(v => {
  if (v === 'throw') { throw new Error('user code: ' + where); }
  out.push(v);
});

const sleep = ms => new Promise(r => setTimeout(r, ms));
const failures = [];
const check = (cond, what) => { if (!cond) { failures.push(what); } };

process.exitCode = 1; // until every check has passed
(async () => {
  await sleep(60);
  check(out.includes('tick'), 'ticks before the crash');
  app.ports.trigger.send('ok');

  app.ports.trigger.send(where);
  await sleep(60);

  if (where === 'subscriptions') { app.ports.trigger.send('ok'); await sleep(20); }
  out.length = 0;
  await sleep(100);
  check(out.filter(v => v === 'tick').length >= 3, 'keeps ticking after the crash, got ' + JSON.stringify(out));
  app.ports.trigger.send('ok');
  await sleep(20);
  const applied = where === 'subscriptions' ? 'applied:3' : 'applied:2';
  check(out.includes(applied), 'a later msg runs on the unchanged model, and its Cmd too: expected ' + applied + ', got ' + JSON.stringify(out));

  // Reported once, one way or the other
  const inUpdate = ['direct', 'later', 'sync', 'tick'].includes(where);
  check(crashes.length === (isBackend && inUpdate ? 1 : 0), 'lamderaUpdateCrashed calls: ' + crashes.length);
  const viaHandler = inUpdate || where === 'subscriptions';
  check(handled.length === (viaHandler ? 1 : 0), 'errorHandler calls: ' + JSON.stringify(handled));
  check(uncaught.length === (viaHandler ? 0 : 1), 'uncaught exceptions: ' + JSON.stringify(uncaught));
  check(global.lamderaCtx === undefined || global.lamderaCtx === null, 'log context restored');

  if (failures.length > 0) {
    console.error('FAIL ' + where + '\n  ' + failures.join('\n  '));
    process.exit(1);
  }
  console.log('OK ' + where);
  process.exit(0);
})();
