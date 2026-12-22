// Runs test/view-crash/checks.js under node, on just enough of a DOM.
// Exit code 0 = all checks passed.
//
//   node harness.js <compiled.js> <dev|prod>

'use strict';

const fs = require('node:fs');
const [, , jsFile, mode] = process.argv;

class Node {
  constructor(nodeType) { this.nodeType = nodeType; this.parentNode = null; this.childNodes = []; this.listeners = {}; }
  get nextSibling() { const all = this.parentNode ? this.parentNode.childNodes : []; return all[all.indexOf(this) + 1] || null; }
  get previousSibling() { const all = this.parentNode ? this.parentNode.childNodes : []; return all[all.indexOf(this) - 1] || null; }
  get firstChild() { return this.childNodes[0] || null; }
  get ownerDocument() { return document; }
  appendChild(node) { return this.insertBefore(node, null); }
  insertBefore(node, reference) {
    if (reference && reference.parentNode !== this) { throw new Error('NotFoundError: insertBefore'); }
    if (reference === node) { reference = node.nextSibling; }
    if (node.parentNode) { node.parentNode.removeChild(node); }
    this.childNodes.splice(reference ? this.childNodes.indexOf(reference) : this.childNodes.length, 0, node);
    node.parentNode = this;
    return node;
  }
  removeChild(node) {
    if (node.parentNode !== this) { throw new Error('NotFoundError: removeChild'); }
    this.childNodes.splice(this.childNodes.indexOf(node), 1);
    node.parentNode = null;
    return node;
  }
  replaceChild(node, old) { this.insertBefore(node, old); return this.removeChild(old); }
  addEventListener(name, listener) { (this.listeners[name] = this.listeners[name] || new Set()).add(listener); }
  removeEventListener(name, listener) { this.listeners[name] && this.listeners[name].delete(listener); }
  click() {
    const event = { type: 'click', target: this, button: 0, preventDefault() {}, stopPropagation() {} };
    for (const listener of [...(this.listeners.click || [])]) {
      typeof listener === 'function' ? listener.call(this, event) : listener.handleEvent(event);
    }
  }
}

class Text extends Node {
  constructor(data) { super(3); this.data = data; }
  get outerHTML() { return this.data; }
}

const checkName = (name) => { if (/[\s<>]/.test(name)) { throw new Error('InvalidCharacterError: ' + name); } };

class Element extends Node {
  constructor(tag) { super(1); checkName(tag); this.localName = tag; this.tagName = tag.toUpperCase(); this.namespaceURI = 'http://www.w3.org/1999/xhtml'; this.attrs = new Map(); this.style = {}; }
  get attributes() { return [...this.attrs].map(([name, value]) => ({ name, value, localName: name, namespaceURI: null })); }
  setAttribute(name, value) { checkName(name); this.attrs.set(name, String(value)); }
  getAttribute(name) { return this.attrs.has(name) ? this.attrs.get(name) : null; }
  hasAttribute(name) { return this.attrs.has(name); }
  removeAttribute(name) { this.attrs.delete(name); }
  get id() { return this.getAttribute('id') || ''; }
  set id(id) { this.setAttribute('id', id); }
  get className() { return this.getAttribute('class') || ''; }
  set className(name) { this.setAttribute('class', name); }
  get title() { return this.getAttribute('title') || ''; }
  set title(title) { this.setAttribute('title', title); }
  get innerHTML() { return this.childNodes.map((node) => node.outerHTML).join(''); }
  get outerHTML() { return `<${this.localName}${[...this.attrs].map(([name, value]) => ` ${name}="${value}"`).join('')}>${this.innerHTML}</${this.localName}>`; }
}

const find = (node, id) => node.id === id ? node : node.childNodes.reduce((found, child) => found || find(child, id), null);
let body = new Element('body');
const document = {
  title: '',
  location: { href: 'http://localhost/' },
  get body() { return body; },
  createElement: (tag) => new Element(tag),
  createElementNS: (_, tag) => new Element(tag),
  createTextNode: (data) => new Text(data),
  getElementById: (id) => find(body, id),
};

// Callbacks requested in a frame wait for the next one, as in a browser, and one that throws
// doesn't stop the others.
let frames = [];
const requestAnimationFrame = (callback) => {
  if (frames.push(callback) === 1) {
    setTimeout(() => { const now = frames; frames = []; now.forEach((run) => { try { run(0); } catch (error) { uncaughtErrors.push(error); } }); }, 3);
  }
};
const uncaughtErrors = [];
process.on('uncaughtException', (error) => uncaughtErrors.push(error));

const window = { addEventListener() {}, removeEventListener() {}, document, navigator: { userAgent: 'node' } };
Object.assign(globalThis, { window, document, requestAnimationFrame, uncaughtErrors });

require('./checks.js');
const load = () => { const scope = {}; new Function(fs.readFileSync(jsFile, 'utf8')).call(scope); return scope; };

(async () => {
  for (const handler of [false, true]) {
    body = new Element('body');
    await viewCrashChecks(load, mode, handler);
  }
  process.exit(0);
})().catch((error) => { console.error(mode, error); process.exit(1); });
