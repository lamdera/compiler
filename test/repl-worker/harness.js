// Drives the REPL worker of a running `lamdera live` the way its UI does
// (extra/elm-pkg-js/repl.js): load /_c/_repl-worker.js, start it with the same
// flags, send each input line, and evaluate the JavaScript it asks for.
//
//   node harness.js <live base URL> <inputs.json> [out.json]
//
// inputs.json is a list of input strings, sent one at a time. Each result is
// { input, running, prefillOrError, messages, ms }. Every URL the worker
// requested is recorded too. Node has no XMLHttpRequest (elm/http needs one), so a
// minimal one is built on fetch.
const fs = require('fs')
const vm = require('vm')

const [base, inputsFile, outFile] = process.argv.slice(2)
const inputs = JSON.parse(fs.readFileSync(inputsFile, 'utf8'))
const requested = []

class XMLHttpRequest {
  constructor() { this.listeners = {}; this.headers = {}; this.responseType = ''; this.status = 0 }
  addEventListener(type, f) { (this.listeners[type] = this.listeners[type] || []).push(f) }
  open(method, url) { this.method = method; this.url = new URL(url, base).toString() }
  setRequestHeader(k, v) { this.headers[k] = v }
  getAllResponseHeaders() { return this.rawHeaders || '' }
  abort() { this.aborted = true }
  fire(type) { (this.listeners[type] || []).forEach((f) => f()) }
  send(body) {
    requested.push(this.method + ' ' + decodeURIComponent(new URL(this.url).pathname))
    fetch(this.url, { method: this.method, headers: this.headers, body: body == null ? undefined : body })
      .then(async (r) => {
        this.status = r.status
        this.statusText = r.statusText
        this.responseURL = r.url
        this.rawHeaders = [...r.headers].map(([k, v]) => k + ': ' + v).join('\r\n')
        this.response = this.responseType === 'arraybuffer' ? await r.arrayBuffer() : await r.text()
        if (!this.aborted) this.fire('load')
      })
      .catch((e) => {
        // the worker runs inside fire('load'): a crash there is not a failed request
        if (this.response !== undefined) { console.error('WORKER CRASHED', e); process.exit(3) }
        if (!this.aborted) this.fire('error')
      })
  }
}
globalThis.XMLHttpRequest = XMLHttpRequest

let worker = null
let pending = null

// What the live page has in scope for Lamdera.Repl.Interface (fem, capture, ...)
let captures = Object.create(null)
const app = { fns: { getModel: () => ({ fem: { message: 'the frontend model' }, bem: { message: 'the backend model' }, nodeType: { $: 'Leader' } }) } }

// Not from inside the worker's request: when that follows a file it fetched, the worker
// does not listen for the answer until it is done, and would wait for it forever.
function respond(answer) {
  Promise.resolve().then(() => worker.ports.receiveFromJavaScriptPort.send(answer))
}

// As in extra/elm-pkg-js/repl.js, including its direct eval.
function interpret(code) {
  code = code.replace(
    /\$author\$project\$Lamdera\$Repl\$Interface\$jsImpl\('(.*)'\);$/gm,
    (_, p) => p.replace(/\\/g, '') + ';'
  )
  try {
    const evalResult = eval(code + '\n_result;')
    respond([true, evalResult])
  } catch (error) {
    respond([false, error.message])
  }
}

function send(input) {
  return new Promise((resolve) => {
    const t0 = Date.now()
    pending = (data) => resolve({ input, running: data[0], prefillOrError: data[1], messages: data[2], ms: Date.now() - t0 })
    if (worker) worker.ports.receiveFromClientPort.send(input)
    else start(input)
  })
}

function start(payload) {
  worker = globalThis.Elm.Repl.Worker.init({
    flags:
      [ ['mountPrefix', '/_c/', '']
      , ['mountLocal', '.', '.']
      , ['mountLocal', '~/.elm', '<elm-home>']
      , ['srcDir', 'elm-stuff/lamdera', '']
      , ['start', payload, '']
      ],
    errorHandler: (error) => pending && pending([false, error.message, []]),
  })
  worker.ports.sendToClientPort.subscribe((data) => pending && pending(data))
  worker.ports.sendToJavaScriptPort.subscribe(interpret)
}

;(async () => {
  const response = await fetch(new URL('/_c/_repl-worker.js', base))
  if (!response.ok) throw new Error('loading the worker: HTTP ' + response.status)
  vm.runInThisContext(await response.text())
  const results = []
  for (const input of inputs) {
    const r = await send(input)
    results.push(r)
    console.log(JSON.stringify({ input: r.input, running: r.running, error: r.prefillOrError, messages: r.messages, ms: r.ms }))
  }
  if (outFile) fs.writeFileSync(outFile, JSON.stringify({ results, requested }, null, 2))
  process.exit(0)
})().catch((e) => { console.error('HARNESS ERROR', e); process.exit(2) })
