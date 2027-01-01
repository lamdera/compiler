// This file needs to be minified into dist for release:
// cd extra
// esbuild live.js --bundle --minify --target=chrome58,firefox57,safari11,edge16 > dist/live.js
// `lamdera live` does this automatically LDEBUG mode

import * as Sockette from 'sockette';
import * as Cookie  from 'js-cookie';

// Custom element that isolates Lamdera's dev overlay from user CSS.
// Elm's vdom patcher calls standard DOM methods (appendChild, childNodes, etc.)
// on parent nodes. By proxying these to a container inside a shadow root, Elm
// renders seamlessly while the shadow boundary blocks external stylesheets.
// Inherited CSS properties are cut off by `all: initial` on the host.
if (typeof customElements !== 'undefined') {
  class LamderaDevbar extends HTMLElement {
    constructor() {
      super();
      var shadow = this.attachShadow({ mode: 'open' });
      var style = document.createElement('style');
      style.textContent = ':host { all: initial; display: block; }';
      shadow.appendChild(style);
      this._c = document.createElement('div');
      shadow.appendChild(this._c);
    }
    appendChild(n) { return this._c.appendChild(n); }
    insertBefore(n, r) { return this._c.insertBefore(n, r); }
    removeChild(n) { return this._c.removeChild(n); }
    replaceChild(n, o) { return this._c.replaceChild(n, o); }
    get childNodes() { return this._c.childNodes; }
    get firstChild() { return this._c.firstChild; }
    get lastChild() { return this._c.lastChild; }
    get children() { return this._c.children; }
    get innerHTML() { return this._c.innerHTML; }
    set innerHTML(v) { this._c.innerHTML = v; }
    get textContent() { return this._c.textContent; }
    set textContent(v) { this._c.textContent = v; }
  }
  customElements.define('lamdera-devbar', LamderaDevbar);
}

var clientId = ""
const sessionId = getSessionId()
var connected = false
var disconnectedTime = null
var bufferOutbound = []
var bufferInbound = []

var leaderId = null
var nodeType = "f"
var freezeMode = false

// What `lamdera timeline` reads, see timeline.js. Only for the developer's own pages: the
// server names the run of a page on this computer (`n` of the setup message), and a visitor
// of --serve, or a device through --bind, gets no name, nor the script it is in
// (Lamdera.Timeline.writePage), and records nothing.
var timeline = null
// Only the server learns it, and questions have to come with it: any client can have a
// message passed on to all the others
const timelineKey = Array.from(crypto.getRandomValues(new Uint8Array(16)), byte => byte.toString(16)).join("")

// Null checking as we might be on an error page, which doesn't initiate an app
// but we still want the livereload to function
var app = null
var initBackendModel = null
var initFrontendModel = null

var msgHandler = function(e) {
  const d = JSON.parse(e.data)
  switch(d.t) {
    case "r":
      document.location.reload()
      break;
    case "css":
      reloadStylesheets(d.p)
      break;
  }
}

// Don't connect if we are inside the error iframe.
const ws = window.location.href === "about:srcdoc" ? null : Sockette.default(((window.location.protocol === "https:") ? "wss://" : "ws://") + window.location.host + "/_w", {
  timeout: 2e3,
  maxAttempts: Infinity,
  onopen: e => {
    if (clientId !== "") {
      connected = true
      // If we've been disconnected longer than 10s, refresh entirely, as it's likely
      // in such a long time we changed live to a new project, or other things may have changed
      if (disconnectedTime !== null && disconnectedTime - new Date() < -10e3) { window.location.reload() }
      disconnectedTime = null
    }
    if (app !== null) { app.ports.setLiveStatus.send(connected) }
    flushOutbound()
  },
  onmessage: e => {
    try {
      msgHandler(e)
    } finally { // also when the app throws as it starts: `lamdera timeline` says so
      if (clientId !== "" && connected === false) {
        connected = true
        flushOutbound()
      }
    }
  },
  onreconnect: e => {}, // Called when connection is already down and a reconnect is attempted
  onmaximum: e => {}, // Will never be hit
  onclose: e => { // Called whenever the connection is terminated
    // console.log(`ws closed`, e)
    connected = false
    disconnectedTime = disconnectedTime || new Date()
    if (app !== null) { app.ports.setLiveStatus.send(connected) }
  },
  onerror: e => { //
    // console.log(`ws error`, e)
    connected = false
    disconnectedTime = disconnectedTime || new Date()
    if (app !== null) { app.ports.setLiveStatus.send(connected) }
  }
})

// Chrome keeps the page a tab showed before for the back button, frozen and with its socket open.
// It must not stay the leader: the backend would be frozen with it.
window.addEventListener("pagehide", e => { if (e.persisted && ws !== null) { ws.close() } })
window.addEventListener("pageshow", e => { if (e.persisted) { document.location.reload() } })

const flushOutbound = function() {
  if (connected) {
    while(bufferOutbound.length > 0) {
      var out = bufferOutbound.pop()
      if (out.t == "ToBackend") { out.c = clientId }
      ws.json(out)
    }
  }
}

const msgEmitter = function(payload) {
  if (connected) {
    ws.json(payload)
  } else {
    bufferOutbound.unshift(payload)
  }
}

const flushInbound = function() {
  if (app !== null) {
    while(bufferInbound.length > 0) {
      var inbound = bufferInbound.pop()
      app.ports[inbound.n].send(inbound.a)
    }
  }
}

const msgInbound = function(portname, arg) {
  if (app !== null) {
    app.ports[portname].send(arg)
  } else {
    bufferInbound.unshift({ n: portname, a: arg })
  }
}

window.setupApp = function(name, elid) {

  function initApp() {
    if (app !== null) { return } // Don't init when already initialised
    // console.log(`booting with`, { c: clientId, s: sessionId, nt: nodeType, b: initBackendModel })

    const elm = name.split('.').reduce((o,i)=> o[i], Elm)
    if (name !== "Lamdera.Live") {
      console.warn('Not a Lamdera app, loading as normal Elm.')
      app = elm.init({ node: document.getElementById(elid) })
      if (document.getElementById(elid)) {
        document.getElementById(elid).innerText = 'This is a headless program, meaning there is nothing to show here.\n\nI started the program anyway though, and you can access it as `app` in the developer console.'
      }
      return;
    }

    const femLsKey = "lamdera-debug-fem"
    const frontendModelString = localStorage.getItem(femLsKey)
    initFrontendModel = frontendModelString === null ? null : base64ToBytes(frontendModelString)

    if (timeline !== null) {
      timeline.code(window.__lamdera_eval)
      timeline.restoredFrontend = initFrontendModel !== null
      window.__lamdera_timeline = timeline
    }

    app = elm.init({
      node: document.getElementById(elid),
      flags: { c: clientId, s: sessionId, nt: nodeType, b: initBackendModel, f: initFrontendModel },
      // An update that throws (frontend or backend, both run in here) is skipped, with the
      // models as they were, rather than thrown through Elm's scheduler, which would leave
      // the page frozen until a reload. The error is still uncaught in the console. See the
      // crash guards in extra/Lamdera/Injection.hs.
      errorHandler: err => { setTimeout(() => { throw err }, 0) }
    })
    if (document.getElementById(elid)) {
      document.getElementById(elid).innerText = 'This is a headless program, meaning there is nothing to show here.\n\nI started the program anyway though, and you can access it as `app` in the developer console.'
    }
    // window.app = app
    if (timeline !== null) { timeline.attach(app.fns) }
    app.ports.send_ToFrontend.subscribe(function (payload) {
      if (payload.b !== null) {
        payload.b = bytesToBase64(payload.b)
      }
      // console.log(`[S] ToFrontend`, payload)
      msgEmitter(payload)
    })

    app.ports.save_BackendModel.subscribe(function (payload) {
      initBackendModel = payload.b
      payload.b = bytesToBase64(payload.b)
      payload.f = (payload.f) ? "force" : ""
      msgEmitter(payload)
    })

    app.ports.save_FrontendModel.subscribe(function (bytes) {
      initFrontendModel = bytes
      localStorage.setItem(femLsKey, bytesToBase64(bytes))
    })

    app.ports.send_EnvMode.subscribe(function (payload) {
      msgEmitter(payload)
    })

    app.ports.send_ToBackend.subscribe(function (bytes) {
      var b64 = bytesToBase64(bytes)
      // console.log(`[S] ToBackend`, { t:"ToBackend", s: sessionId, c: clientId, b: b64 })
      msgEmitter({ t:"ToBackend", s: sessionId, c: clientId, b: b64 })
    })

    app.ports.setFreezeMode.subscribe(function (freeze) {
      freezeMode = freeze
    })

    // Auto-generated by extra/Lamdera/Injection.hs
    if (typeof elmPkgJsIncludes !== "undefined") elmPkgJsIncludes.init(app)

    flushInbound()
  }

  // Upgrade the msg handler now that the app is binding
  msgHandler = function(e) {

    // console.log(`got message`,e)
    let d = null;
    try {
      d = JSON.parse(e.data)
    } catch(err) {
      console.log(err, e.data);
      return;
    }

    switch(d.t) {
      case "r":
        if (app !== null && freezeMode) {
          hotReload().then(() => {
            tellTimeline()
            if (initBackendModel !== null) {
              app.ports.verifyBackendModelDecodableAfterHotReload.send(initBackendModel)
            }
            if (initFrontendModel !== null) {
              app.ports.verifyFrontendModelDecodableAfterHotReload.send(initFrontendModel)
            }
          })
        } else {
          document.location.reload()
        }
        break;

      case "css": // only stylesheets changed, swap them in place, see Lamdera.CLI.Live.stylesheetOnlyChange
        reloadStylesheets(d.p)
        break;

      case "s": // setup message, will get called again if websocket drops and reconnects
        clientId = d.c
        if (app !== null) { app.ports.setClientId.send(clientId) }

        leaderId = d.l
        if (clientId == leaderId) {
          nodeType = "l"
          if (app !== null) { app.ports.setNodeTypeLeader.send(true) }
        } else {
          nodeType = "f"
          if (app !== null) { app.ports.setNodeTypeLeader.send(false) }
        }

        if (d.n !== undefined && window.__lamdera_timeline_page && typeof window.__lamdera_eval === "function") {
          if (timeline === null && app === null) { timeline = window.__lamdera_timeline_page(window) }
          // After a reconnect the server is told the name this page already has
          if (timeline !== null) {
            timeline.named(d.n, clientId, sessionId)
            tellTimeline()
          }
        }

        initApp()
        break;

      case "tl": // a command of `lamdera timeline`, see Lamdera.Timeline
        if (timeline !== null && d.k === timelineKey) {
          msgEmitter({ t: "tla", q: d.q, a: timeline.ask(d.r) })
        }
        break;

      case "e": // leader has been elected
        leaderId = d.l
        if (clientId == leaderId) {
          nodeType = "l"
          if (app !== null) { app.ports.setNodeTypeLeader.send(true) }
        } else {
          nodeType = "f"
          if (app !== null) { app.ports.setNodeTypeLeader.send(false) }
        }
        break;

      case "ToBackend":
        // console.log(`[R] ToBackend`, d)
        app.ports.receive_ToBackend.send([d.s, d.c, base64ToBytes(d.b)])
        break;

      case "ToFrontend":
        // Only process messages for our clientId, or a broadcast
        if (d.c == clientId || d.c == sessionId || d.c == "b") {
          // console.log(`[R] ToFrontend`, d)
          d.c = clientId
          if (d.b !== null) {
            d.b = base64ToBytes(d.b)
          }
          app.ports.receive_ToFrontend.send(d)
        } else {
          // console.log(`dropped message`, d)
        }
        break;

      case "p":
        if (app === null) {
          // We're being given a backend state to boot up with
          initBackendModel = base64ToBytes(d.b)
        } else {
          // We're already live and being given a new backend state
          // @TODO this isn't used currently but needs to adapt for state restore functions?
          app.ports.receive_BackendModel.send(base64ToBytes(d.b))
        }
        break;

      case "q":
        // RPC Query

        try {
          // console.log("got rpc req", d)

          var done = false
          var response = null

          const returnHandler = function(payload) {
            if (payload.r === d.r) {
              // console.log("got rpc resp:", payload)
              response = payload
              done = true
            }
          }

          app.ports.rpcOut.subscribe(returnHandler)

          if (d.i) { d.i = JSON.parse(d.i); }
          if (d.j) { d.j = JSON.parse(d.j); }

          app.ports.rpcIn.send(d)

          // Is there a nicer way to do this?
          waitUntil(() => {
            return done
          }, 10000)
          .then((result) => {
            app.ports.rpcOut.unsubscribe(returnHandler)
            // Serialised here with JSON.stringify, as production's res.json does, so the
            // number formatting matches exactly (aeson would print 1.5e300 as 301 digits)
            if (response.v !== undefined) {
              response.vj = JSON.stringify(response.v)
              delete response.v
            }
            msgEmitter(response)
          })
          .catch((error) => {
            console.log(error)
            app.ports.rpcOut.unsubscribe(returnHandler)
          });

        } catch (error) {
          console.log(error)
          console.log(d)
        }

        break;

      // case "qr":
      //   break;

      case "c":
        msgInbound("onConnection", { s: d.s, c: d.c })
        break;

      case "d":
        msgInbound("onDisconnection", { s: d.s, c: d.c })
        break;

      case "x":
        // Dummy msg to ignore, i.e. for initial backendModel state which is empty
        break;

      default:
        console.warn(`unexpected msg`, d)
    }
  }
}

function getRandomInt(max, min=0) {
  return Math.abs(Math.floor(Math.random() * Math.floor(max)) - min)
}

function getSessionId() {
  let sid = Cookie.get('sid')
  if (typeof sid == 'undefined') {
    // Make the cid look similar to production sec-websocket-key clientIds
    const newSid = getRandomInt(1000000,10000).toString().padEnd(40,"c04b8f7b594cdeedebc2a8029b82943b0a620815")
    Cookie.set('sid', newSid, { sameSite: 'lax' })
    return newSid
  } else {
    return sid
  }
}

var DEFAULT_INTERVAL = 50;
var DEFAULT_TIMEOUT = 5000;

function waitUntil(
  predicate,
  timeout,
  interval
) {
  var timerInterval = interval || DEFAULT_INTERVAL;
  var timerTimeout = timeout || DEFAULT_TIMEOUT;

  return new Promise(function promiseCallback(resolve, reject) {
    var timer;
    var timeoutTimer;
    var clearTimers;
    var doStep;

    clearTimers = function clearWaitTimers() {
      clearTimeout(timeoutTimer);
      clearInterval(timer);
    };

    doStep = function doTimerStep() {
      var result;

      try {
        result = predicate();

        if (result) {
          clearTimers();
          resolve(result);
        } else {
          timer = setTimeout(doStep, timerInterval);
        }
      } catch (e) {
        clearTimers();
        reject(e);
      }
    };

    timer = setTimeout(doStep, timerInterval);
    timeoutTimer = setTimeout(function onTimeout() {
      clearTimers();
      reject(new Error('Timed out after waiting for ' + timerTimeout + 'ms'));
    }, timerTimeout);
  });
}


function bytesToBase64(bytes_) {
  let base64 = '';
  const encodings = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/';

  const bytes = new Uint8Array(bytes_.buffer);
  const byteLength = bytes.byteLength;
  const byteRemainder = byteLength % 3;
  const mainLength = byteLength - byteRemainder;

  let a;
  let b;
  let c;
  let d;
  let chunk;

  // Main loop deals with bytes in chunks of 3
  for (let i = 0; i < mainLength; i += 3) {
    // Combine the three bytes into a single integer
    chunk = (bytes[i] << 16) | (bytes[i + 1] << 8) | bytes[i + 2];

    // Use bitmasks to extract 6-bit segments from the triplet
    a = (chunk & 16515072) >> 18; // 16515072 = (2^6 - 1) << 18
    b = (chunk & 258048) >> 12; // 258048   = (2^6 - 1) << 12
    c = (chunk & 4032) >> 6; // 4032     = (2^6 - 1) << 6
    d = chunk & 63;        // 63       = 2^6 - 1

    // Convert the raw binary segments to the appropriate ASCII encoding
    base64 += encodings[a] + encodings[b] + encodings[c] + encodings[d];
  }

  // Deal with the remaining bytes and padding
  if (byteRemainder === 1) {
    chunk = bytes[mainLength];

    a = (chunk & 252) >> 2; // 252 = (2^6 - 1) << 2

    // Set the 4 least significant bits to zero
    b = (chunk & 3) << 4; // 3   = 2^2 - 1

    base64 += `${encodings[a]}${encodings[b]}==`;
  } else if (byteRemainder === 2) {
    chunk = (bytes[mainLength] << 8) | bytes[mainLength + 1];

    a = (chunk & 64512) >> 10; // 64512 = (2^6 - 1) << 10
    b = (chunk & 1008) >> 4; // 1008  = (2^6 - 1) << 4

    // Set the 2 least significant bits to zero
    c = (chunk & 15) << 2; // 15    = 2^4 - 1

    base64 += `${encodings[a]}${encodings[b]}${encodings[c]}=`;
  }

  return base64;
}

function base64ToBytes(b64) {
  return new DataView(Base64Binary.decodeArrayBuffer(b64))
}

var Base64Binary = {
	_keyStr : "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/=",

	/* will return a  Uint8Array type */
  decodeArrayBuffer: function(input) {
    input = this.removePaddingChars(input);
    var bytes = (input.length/4) * 3;
    var ab = new ArrayBuffer(bytes);
    this.decode(input, ab);
    return ab;
  },

  removePaddingChars: function(input){
    var lkey = this._keyStr.indexOf(input.charAt(input.length - 1));
		var lkey2 = this._keyStr.indexOf(input.charAt(input.length - 2));
		if(lkey2 == 64 && lkey == 64){
      return input.substring(0,input.length - 2);
		} else if(lkey == 64){
      return input.substring(0,input.length - 1);
    }
    return input;
  },

	decode: function (input, arrayBuffer) {

		var bytes = parseInt((input.length / 4) * 3, 10);

		var uarray;
		var chr1, chr2, chr3;
		var enc1, enc2, enc3, enc4;
		var i = 0;
		var j = 0;

		if (arrayBuffer)
			uarray = new Uint8Array(arrayBuffer);
		else
			uarray = new Uint8Array(bytes);

		input = input.replace(/[^A-Za-z0-9\+\/\=]/g, "");

		for (i=0; i<bytes; i+=3) {
			//get the 3 octects in 4 ascii chars
			enc1 = this._keyStr.indexOf(input.charAt(j++));
			enc2 = this._keyStr.indexOf(input.charAt(j++));
			enc3 = this._keyStr.indexOf(input.charAt(j++));
			enc4 = this._keyStr.indexOf(input.charAt(j++));

			chr1 = (enc1 << 2) | (enc2 >> 4);
			chr2 = ((enc2 & 15) << 4) | (enc3 >> 2);
			chr3 = ((enc3 & 3) << 6) | enc4;

			uarray[i] = chr1;
			if (enc3 != 64) uarray[i+1] = chr2;
			if (enc4 != 64) uarray[i+2] = chr3;
		}

		return uarray;
	}
}

let errorDialog = null

// The build the page runs is part of it, for an answer to say when that is not the last one
function tellTimeline() {
  if (timeline !== null) { msgEmitter({ t: "tlrun", n: timeline.name, k: timelineKey, v: window.__lamderaJsVersion }) }
}

function hotReload() {
  return hotPatch().then(patched => patched ? null : fullHotReload())
}

// @LAMDERA `lamdera live` (either mode): ask for just what changed since the build this page
// runs (see extra/Lamdera/HotPatch.hs) and run it in the page's scope. Resolves to false
// when the whole page has to be hot reloaded instead.
function hotPatch() {
  const version = window.__lamderaJsVersion
  if (typeof window.__lamdera_patch !== "function" || typeof version !== "number") {
    return Promise.resolve(false)
  }
  return fetch("/_patch?from=" + version)
    .then(response => response.ok ? response.text() : "full " + response.status)
    .then(text => {
      if (!text.startsWith("patch ")) {
        console.info("[lamdera] hot reloading the whole page: " + text.slice(5))
        return false
      }
      const newline = text.indexOf("\n")
      const latest = parseInt(text.slice(6, newline), 10)
      const code = text.slice(newline + 1)
      if (code.length > 0) {
        if (timeline !== null) { timeline.codeReloads() }
        window.__lamdera_patch(code)
      }
      window.__lamderaJsVersion = latest
      if (timeline !== null) { timeline.code(window.__lamdera_eval) }
      if (errorDialog) {
        errorDialog.remove()
        errorDialog = null
      }
      return true
    })
    .catch(error => {
      console.error(error)
      return false
    })
}

function fullHotReload() {
  return fetch("/")
    .then(response => response.text())
    .then(html => {
      if (errorDialog) {
        errorDialog.remove()
        errorDialog = null
      }
      const index1 = html.indexOf("\n// lamdera-elm-js-start")
      const index2 = html.indexOf("\n// lamdera-elm-js-end", index1)
      if (index1 === -1 || index2 === -1) {
        const dialog = document.createElement("dialog")
        const iframe = document.createElement("iframe")
        iframe.srcdoc = html
        dialog.style.all = "initial"
        iframe.style.all = "initial"
        iframe.style.position = "fixed"
        iframe.style.inset = "0"
        iframe.style.width = "100%"
        iframe.style.height = "100%"
        dialog.appendChild(iframe)
        document.documentElement.appendChild(dialog)
        dialog.showModal()
        errorDialog = dialog
      } else {
        const compiledElmJs = html.slice(index1, index2)
        const f = new Function(compiledElmJs)
        const newScope = {}
        f.call(newScope)
        if (timeline !== null) { timeline.codeReloads() }
        Elm.hot.reload(newScope)
        // @LAMDERA the app now runs the new scope's definitions: patch those from now on
        if (typeof newScope.__lamdera_patch === "function") {
          window.__lamdera_patch = newScope.__lamdera_patch
          window.__lamderaJsVersion = newScope.__lamderaJsVersion
        }
        if (typeof newScope.__lamdera_eval === "function") {
          window.__lamdera_eval = newScope.__lamdera_eval
          if (timeline !== null) { timeline.code(window.__lamdera_eval) }
        }
      }
    })
    .catch(error => {
      console.error(error)
    })
}


// @LAMDERA `lamdera live`: swap changed stylesheets in place, without a page reload or a
// hot reload, so DOM-only state (an open <dialog>, scroll, focus, typed input) survives.
// `paths` are the URL paths of the changed files, e.g. ["/style.css"].
//
// A <link rel=stylesheet> for a changed path is reloaded with a cache-busting query. The
// link element itself is kept (Elm's virtual DOM may own it): a copy with the new URL is
// added first and the original only switched once the copy has loaded, so the page never
// shows unstyled. An @import of a changed path is re-imported with a cache-busting URL.
// When nothing on the page refers to a changed path (an @import inside an @import, a
// stylesheet the server knows by another path), every same-origin stylesheet is reloaded.
function reloadStylesheets(paths) {
  const changed = new Set(paths)
  const stamp = Date.now()

  const sameOrigin = href => {
    try {
      const url = new URL(href, document.baseURI)
      return url.origin === window.location.origin ? url : null
    } catch (err) {
      return null
    }
  }

  const bust = url => {
    url.searchParams.set("lamdera-css", stamp)
    return url.href
  }

  const links = Array.from(document.querySelectorAll('link[rel~="stylesheet"][href]'))
    .filter(link => !link.dataset.lamderaCssSwap && sameOrigin(link.href) !== null)

  const matching = links.filter(link => changed.has(sameOrigin(link.href).pathname))

  let imports = 0
  const reimport = sheet => {
    let rules = null
    try { rules = sheet.cssRules } catch (err) { return } // cross-origin
    for (let i = rules.length - 1; i >= 0; i--) {
      const rule = rules[i]
      if (typeof CSSImportRule === "undefined" || !(rule instanceof CSSImportRule)) { continue }
      const url = sameOrigin(new URL(rule.href, sheet.href || document.baseURI).href)
      if (url !== null && changed.has(url.pathname)) {
        const text = rule.cssText.split(rule.href).join(bust(url))
        try {
          sheet.deleteRule(i)
          sheet.insertRule(text, i)
          imports++
        } catch (err) {
          console.error(err)
        }
      } else if (rule.styleSheet) {
        reimport(rule.styleSheet)
      }
    }
  }
  Array.from(document.styleSheets).forEach(reimport)

  const toSwap = matching.length + imports > 0 ? matching : links
  if (toSwap.length === 0) {
    console.info("[lamdera] stylesheets changed but none are on this page: " + paths.join(", "))
    return
  }
  console.info("[lamdera] reloading stylesheets: " + paths.join(", "))
  toSwap.forEach(link => swapStylesheet(link, bust(sameOrigin(link.href))))
}

function swapStylesheet(link, href) {
  // Saves in quick succession: only the latest swap switches the original link over
  link.lamderaCssHref = href
  const copy = link.cloneNode(false)
  copy.dataset.lamderaCssSwap = "true"
  copy.href = href
  const done = () => { copy.remove() }
  copy.addEventListener("error", done)
  copy.addEventListener("load", () => {
    if (link.lamderaCssHref !== href) { done(); return }
    link.addEventListener("load", done, { once: true })
    link.addEventListener("error", done, { once: true })
    link.href = href
  })
  // Next to a link in the <head>; a link in the <body> belongs to Elm, whose virtual DOM
  // finds its nodes by position, so its copy goes to the end of the <head> instead.
  if (link.parentNode === document.head) {
    link.after(copy)
  } else {
    document.head.appendChild(copy)
  }
}
