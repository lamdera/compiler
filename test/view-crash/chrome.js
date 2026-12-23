// The same checks as harness.js, in a real Chrome instead of on a fake DOM. By hand, not part
// of the test suite. Needs Node 22 and Playwright's headless Chromium, from
// `npx playwright install chromium-headless-shell` (or CHROME=<path>). Not the Mac's installed
// Google Chrome: macOS leaves a copy of the app, gigabytes each, behind every time it's launched.
//
//   node chrome.js <compiled.js> <dev|prod>

'use strict';

const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const { spawn } = require('node:child_process');
const [, , jsFile, mode] = process.argv;

// The newest one Playwright has installed. userInfo, as $HOME may be a temporary one.
const playwrightChromes = () => {
  const cache = path.join(os.userInfo().homedir, 'Library/Caches/ms-playwright');
  const builds = fs.existsSync(cache) ? fs.readdirSync(cache).filter((name) => /^chromium_headless_shell-\d+$/.test(name)) : [];
  return builds
    .sort((a, b) => b.split('-')[1] - a.split('-')[1])
    .map((name) => path.join(cache, name, `chrome-headless-shell-mac-${process.arch}`, 'chrome-headless-shell'));
};
const chrome = [process.env.CHROME, ...playwrightChromes(), '/usr/bin/google-chrome', '/usr/bin/chromium']
  .find((bin) => bin && fs.existsSync(bin));
if (!chrome) { throw new Error('no headless Chromium found: npx playwright install chromium-headless-shell, or set CHROME'); }

const page = (handler) => `<!DOCTYPE html><html><head><meta charset="utf-8"></head><body></body><script>
window.uncaughtErrors = [];
window.addEventListener('error', (event) => { uncaughtErrors.push(event.error); });
${fs.readFileSync(path.join(__dirname, 'checks.js'), 'utf8')}
const source = ${JSON.stringify(fs.readFileSync(jsFile, 'utf8')).replace(/</g, '\\u003c')};
const load = () => { const scope = {}; new Function(source).call(scope); return scope; };
window.result = new Promise((resolve) => window.addEventListener('load', () => {
  // Chrome puts the scripts after </body> into it
  document.body.replaceChildren();
  viewCrashChecks(load, ${JSON.stringify(mode)}, ${handler}).then(() => resolve('ok'), (error) => resolve(String(error.stack)));
}));
</script></html>`;

(async () => {
  const profile = fs.mkdtempSync(path.join(os.tmpdir(), 'view-crash-'));
  const server = require('node:http').createServer((request, response) => {
    response.setHeader('content-type', 'text/html');
    response.end(page(request.url === '/true'));
  });
  await new Promise((resolve) => server.listen(0, '127.0.0.1', resolve));
  const proc = spawn(chrome, ['--headless=new', '--remote-debugging-port=0', '--user-data-dir=' + profile, '--no-first-run', 'about:blank'], { stdio: ['ignore', 'ignore', 'pipe'] });
  const devTools = await new Promise((resolve) => {
    let out = '';
    proc.stderr.on('data', (data) => { out += data; const found = out.match(/DevTools listening on ws:\/\/([^/]+)/); if (found) { resolve(found[1]); } });
  });
  let failed = false;
  for (const handler of [false, true]) {
    const url = `http://127.0.0.1:${server.address().port}/${handler}`;
    const tab = await (await fetch(`http://${devTools}/json/new?${encodeURIComponent(url)}`, { method: 'PUT' })).json();
    const socket = new WebSocket(tab.webSocketDebuggerUrl);
    await new Promise((resolve) => { socket.onopen = resolve; });
    await new Promise((resolve) => setTimeout(resolve, 500));
    const result = await new Promise((resolve) => {
      setTimeout(() => resolve('no answer in 30 seconds'), 30000).unref();
      socket.onmessage = (message) => { const data = JSON.parse(message.data); if (data.id === 1) { resolve(data.result.result.value); } };
      socket.send(JSON.stringify({ id: 1, method: 'Runtime.evaluate', params: { expression: 'window.result', awaitPromise: true, returnByValue: true } }));
    });
    console.log(`${mode}, ${handler ? 'with' : 'without'} an errorHandler: ${result}`);
    failed = failed || result !== 'ok';
    socket.close();
  }
  proc.kill();
  server.close();
  await new Promise((resolve) => proc.on('exit', resolve));
  fs.rmSync(profile, { recursive: true, force: true, maxRetries: 5, retryDelay: 200 });
  process.exit(failed ? 1 : 0);
})();
