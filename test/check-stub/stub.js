// What `lamdera check` asks the Lamdera servers in production, for test/Test/Check.hs:
//
//   node stub.js <requests.jsonl> <app socket>
//
// The dashboard's /_r/configItemsJson, on a free port on 127.0.0.1 (printed as the first
// line of stdout, for LAMDERA_DASHBOARD_URL), and the app's own /_i, on the unix socket the
// compiler looks for before it goes to https://<app>.lamdera.app: an app never deployed
// (v0). Appends every request as {"path", "body"} to requests.jsonl.
const http = require('http')
const fs = require('fs')

const [log, socket] = process.argv.slice(2)

const configItems = [
  { name: 'frontendOnly', value: 'fe-only-from-dashboard', used: true, secret: false },
  { name: 'backendOnly', value: 'be-only-from-dashboard', used: true, secret: true },
  { name: 'both', value: 'both-from-dashboard', used: true, secret: false },
  { name: 'external', value: 'external-from-dashboard', used: true, secret: false },
  { name: 'rpc', value: 'rpc-from-dashboard', used: true, secret: true },
]

const handler = (req, res) => {
  let data = ''
  req.on('data', (c) => { data += c })
  req.on('end', () => {
    let body = null
    try { body = JSON.parse(data) } catch (e) { body = data }
    fs.appendFileSync(log, JSON.stringify({ path: req.url, body }) + '\n')
    res.setHeader('content-type', 'application/json')
    if (req.url === '/_i') {
      res.end(JSON.stringify({ v: 0, h: [] }))
    } else if (req.url === '/_r/configItemsJson') {
      res.end(JSON.stringify(body && body.key === 'test-token' ? configItems : { error: 'invalid token' }))
    } else {
      res.statusCode = 404
      res.end('{}')
    }
  })
}

const dashboard = http.createServer(handler)

http.createServer(handler).listen(socket, () => {
  dashboard.listen(0, '127.0.0.1', () => {
    process.stdout.write(dashboard.address().port + '\n')
  })
})
