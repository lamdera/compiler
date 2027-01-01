// The timeline of `lamdera live`: what happened in the app and why, for `lamdera timeline`
// (extra/Lamdera/CLI/Timeline.hs).
//
// Recording has to cost nothing when nobody reads it. Every update of the harness
// (extra/LocalDev/runtime-src/Lamdera/Live.elm) goes through the injection's callUpdate
// (extra/Lamdera/Injection.hs), which hands `record` the msg, the model and what the update
// returned. Elm values never change, so keeping references to them is the recording: no
// copy, no encoding, no printing. Everything else here only runs when a command asks.
//
// It is bounded: the last MOST_EVENTS events of the page, and less when they take more than
// about MOST_BYTES. The model after each of them is kept: it shares with the one before what
// the update did not change.
//
// `code` below is a function that evaluates JS in the scope of the compiled Elm, see
// `__lamdera_eval` in the injection. It relies on dev mode output, where constructors and
// fields have their names.

var MOST_EVENTS = 500
var MOST_BYTES = 30000000


// VALUES


function classOf(v) {
  return Object.prototype.toString.call(v).slice(8, -1)
}

// What a value is: number, string, boolean, char, unit, list, record, tuple, ctor, dict, set,
// seqdict, seqset, array, bytes, floats, json, key or opaque.
function typeOf(v) {
  switch (typeof v) {
    case 'number':
    case 'string':
    case 'boolean':
      return typeof v
    case 'object':
      break
    default:
      return 'opaque'
  }
  if (v === null) { return 'opaque' }
  var tag = v.$
  if (tag === undefined) {
    switch (classOf(v)) {
      case 'Object': return 'record'
      case 'String': return 'char'
      case 'DataView': return 'bytes'
      case 'Float64Array':
      case 'Float32Array': return 'floats'
      default: return 'opaque'
    }
  }
  if (typeof tag !== 'string') {
    // Json.Value is { $: 0, a: value }, Browser.Navigation.Key { $: 0 }
    return tag !== 0 ? 'opaque' : 'a' in v ? 'json' : 'key'
  }
  switch (tag) {
    case '::':
    case '[]': return 'list'
    case '#0': return 'unit'
    case '#2':
    case '#3': return 'tuple'
    case 'RBNode_elm_builtin':
    case 'RBEmpty_elm_builtin': return 'dict'
    case 'Set_elm_builtin': return 'set'
    case 'SeqDict_elm_builtin': return 'seqdict'
    case 'SeqSet_elm_builtin': return 'seqset'
    case 'Array_elm_builtin': return 'array'
    default: return 'ctor'
  }
}

// The arguments of a constructor, or the items of a tuple
function argsOf(v) {
  var args = []
  for (var key in v) {
    if (key !== '$') { args.push(v[key]) }
  }
  return args
}

function listItems(list) {
  var items = []
  for (; list.b; list = list.b) { items.push(list.a) }
  return items
}

function arrayItems(array) {
  var items = []
  function go(nodes) {
    for (var i = 0; i < nodes.length; i++) {
      if (nodes[i].$ === 'SubTree') { go(nodes[i].a) } else { pushAll(items, nodes[i].a) }
    }
  }
  go(array.c)
  pushAll(items, array.d)
  return items
}

function pushAll(target, items) {
  for (var i = 0; i < items.length; i++) { target.push(items[i]) }
}

// The [key, value] pairs of a dict, in order. The entries of a set have the value null.
function entriesOf(v) {
  var pairs = []
  switch (v.$) {
    case 'Set_elm_builtin':
      return entriesOf(v.a).map(function(pair) { return [pair[0], null] })
    case 'SeqSet_elm_builtin':
      return entriesOf(v.a).map(function(pair) { return [pair[0], null] })
    case 'SeqDict_elm_builtin':
      arrayItems(v.c.array).forEach(function(maybe) {
        if (maybe.$ === 'Just') { pairs.push([maybe.a.b, maybe.a.c]) }
      })
      return pairs
    default: {
      // color key value left right
      var stack = []
      while (stack.length > 0 || v.$ === 'RBNode_elm_builtin') {
        if (v.$ === 'RBNode_elm_builtin') {
          stack.push(v)
          v = v.d
        } else {
          v = stack.pop()
          pairs.push([v.b, v.c])
          v = v.e
        }
      }
      return pairs
    }
  }
}

function bytesOf(view) {
  return Array.from(new Uint8Array(view.buffer, view.byteOffset, view.byteLength))
}

function sizeOf(v) {
  switch (typeOf(v)) {
    case 'list': return listItems(v).length
    case 'array': return v.a
    case 'seqdict': return v.c.size
    case 'seqset': return v.a.c.size
    case 'dict':
    case 'set': return entriesOf(v).length
    default: return null
  }
}

function isSet(type) {
  return type === 'set' || type === 'seqset'
}

function listOf(items) {
  var list = { $: '[]' }
  for (var i = items.length - 1; i >= 0; i--) { list = { $: '::', a: items[i], b: list } }
  return list
}

// The order of keys in a Dict, as _Utils_cmp
function compareKeys(a, b) {
  if (typeof a !== 'object') { return a === b ? 0 : a < b ? -1 : 1 }
  if (classOf(a) === 'String') { return compareKeys(String(a), String(b)) }
  if (a.$ === '#2' || a.$ === '#3') {
    return compareKeys(a.a, b.a) || compareKeys(a.b, b.b) || (a.$ === '#3' ? compareKeys(a.c, b.c) : 0)
  }
  for (; a.b && b.b; a = a.b, b = b.b) {
    var order = compareKeys(a.a, b.a)
    if (order) { return order }
  }
  return a.b ? 1 : b.b ? -1 : 0
}



// PRINTING


// A value as Elm, like Debug.toString. `limit` is about how long it may get: past it, what is
// left out shows as "…". The large values are cut, the short ones next to them stay whole.
// `names` gives ids that mean nothing to a reader a short name.
function print(v, limit, names) {
  var left = limit === undefined ? Infinity : limit

  function put(s) {
    left -= s.length
    return s
  }

  // `aside`: see setAside
  function items(open, all, close, one, aside) {
    var out = put(open)
    var cut = 0
    for (var i = 0; i < all.length; i++) {
      var own = (aside && aside[i]) || 0
      left += own
      if (left <= 0 && own === 0) { cut++ } else { out += dots() + (i > 0 ? put(', ') : '') + one(all[i]) }
    }
    return out + dots() + close

    function dots() {
      var text = cut === 0 ? '' : (cut < i ? ', ' : '') + '…' + (cut > 1 ? '+' + cut : '')
      cut = 0
      return put(text)
    }
  }

  // Takes the room of the short ones among the parts of a value before a large one can use it
  // up. Each gets its own back when it is its turn: 0 for the others, and for all after the first
  // that has no room. They can go 20 past the limit in all, for those of the last record to be
  // there. `extra` is what is printed around one.
  function setAside(parts, extra) {
    var isFull = limit === undefined
    return isFull ? [] : parts.map(function(part, i) {
      var size = !isFull && isShort(part) ? print(part, undefined, names).length + extra(i) : 0
      if (left - size < -20) { isFull = true }
      if (isFull) { return 0 }
      left -= size
      return size
    })
  }

  // A number, a constructor, a short string..., or a constructor with one of those: Id 3
  function isShort(value, inside) {
    switch (typeOf(value)) {
      case 'number':
      case 'boolean':
      case 'char':
      case 'unit':
      case 'key': return true
      case 'string': return value.length <= 20 || isNamed(value)
      case 'ctor': {
        var args = argsOf(value)
        return args.length === 0 || (args.length === 1 && !inside && isShort(args[0], true))
      }
      default: return false
    }
  }

  function isNamed(s) { return Boolean(names) && Object.prototype.hasOwnProperty.call(names, s) }

  function string(s, quote) {
    if (isNamed(s) && quote === '"') { return put('<' + names[s] + '>') }
    var most = Math.max(20, Math.min(left, limit === undefined ? Infinity : 80))
    var shown = s.length > most ? s.slice(0, most) : s
    return put(quote + escaped(shown, quote) + quote + (s.length > most ? '…+' + (s.length - most) : ''))
  }

  // `atom`: an argument, so with parentheses when it has arguments itself
  function go(value, atom) {
    if (left <= 0 && !isShort(value)) { return '…' }
    var type = typeOf(value)
    switch (type) {
      case 'number': return put(atom && value < 0 ? '(' + value + ')' : String(value))
      case 'boolean': return put(value ? 'True' : 'False')
      case 'string': return string(value, '"')
      case 'char': return string(String(value), "'")
      case 'unit': return put('()')
      case 'key': return put('<Key>')
      case 'bytes': return put('<' + value.byteLength + ' bytes>')
      case 'floats': return put('<' + Array.prototype.join.call(value, ' ') + '>')
      case 'json': return put('<json ' + jsonText(value.a, limit === undefined ? Infinity : Math.max(20, left)) + '>')
      case 'opaque': return put(typeof value === 'function' ? '<function>' : '<internals>')
      case 'list': return items('[', listItems(value), ']', go)
      case 'tuple': return items('( ', argsOf(value), ' )', go, setAside(argsOf(value), function() { return 2 }))
      case 'record': {
        var fields = Object.keys(value)
        return fields.length === 0 ? put('{}') : items('{ ', fields, ' }', function(name) {
          return put(name + ' = ') + go(value[name])
        }, setAside(Object.values(value), function(i) { return fields[i].length + 5 }))
      }
      case 'ctor': {
        var args = argsOf(value)
        if (args.length === 0) { return put(value.$) }
        var out = put(value.$)
        var aside = setAside(args, function() { return 1 })
        for (var i = 0; i < args.length; i++) {
          left += aside[i] || 0
          out += put(' ') + go(args[i], true)
        }
        return atom ? '(' + out + ')' : out
      }
      default: {
        var name = { array: 'Array', dict: 'Dict', set: 'Set', seqdict: 'SeqDict', seqset: 'SeqSet' }[type]
        var text = type === 'array' ? items(name + '.fromList [', arrayItems(value), ']', go)
          : isSet(type) ? items(name + '.fromList [', entriesOf(value), ']', function(pair) { return go(pair[0]) })
          : items(name + '.fromList [', entriesOf(value), ']', function(pair) {
              return put('( ') + go(pair[0]) + put(', ') + go(pair[1]) + ' )'
            })
        return atom ? '(' + text + ')' : text
      }
    }
  }

  return go(v)
}

function escaped(s, quote) {
  return s.replace(/\\/g, '\\\\').replace(/\n/g, '\\n').replace(/\t/g, '\\t').replace(/\r/g, '\\r')
    .replace(quote === '"' ? /"/g : /'/g, '\\' + quote).replace(CONTROLS, codeOf)
}

// What a terminal takes for commands, or shows as nothing or in another order: a string of the
// app can be a stranger's. And half of an emoji, which is no text for `lamdera live`
var CONTROLS = /[\u0000-\u001f\u007f-\u009f\u2028-\u202e\u2066-\u2069\ud800-\udfff]/gu

// The error of a decoder has all of what it got in it
function errorText(error) {
  var text = String(error).replace(/\s+/g, ' ')
  return text.slice(0, 1000).replace(CONTROLS, codeOf) + (text.length > 1000 ? '…' : '')
}

function codeOf(c) {
  return '\\u{' + ('000' + c.charCodeAt(0).toString(16)).slice(-4).toUpperCase() + '}'
}

function jsonText(value, limit) {
  var text
  try { text = JSON.stringify(value) } catch (error) { text = undefined }
  if (text === undefined) { return classOf(value) }
  return text.slice(0, limit).replace(CONTROLS, codeOf) + (text.length > limit ? '…+' + (text.length - limit) : '')
}

// The constructors a msg starts with: "LoginMsg.Typed" for LoginMsg (Typed "a")
function msgName(msg) {
  var names = []
  while (msg && typeOf(msg) === 'ctor' && msg.$ !== 'Posix') {
    names.push(msg.$)
    msg = argsOf(msg).length === 1 ? msg.a : undefined
  }
  return names.join('.')
}



// CHANGES


// What to do to `before` to get `after`, as a list of
//
//   { path, from, to }       another value
//   { path, added, to }      added to a dict, or without `to` to a set
//   { path, removed, from }  removed from one
//   { path, at, from, to }   in a list or an array: the items `from`, at the index `at`, made way for `to`
//
// A step of a path is the name of a field, an index, { arg } for an argument of a constructor
// or { key } in a dict or a set. What the two share is not looked at, so after an update this
// costs about as much as the update changed.
function diff(before, after, path, changes) {
  path = path || []
  changes = changes || []
  if (before === after) { return changes }

  function set() {
    changes.push({ path: path, from: before, to: after })
    return changes
  }
  function into(step, a, b) { diff(a, b, path.concat([step]), changes) }

  var type = typeOf(after)
  if (type !== typeOf(before)) { return set() }
  switch (type) {
    case 'unit':
    case 'key':
      return changes
    case 'number':
      return Object.is(before, after) ? changes : set()
    case 'char':
      return String(before) === String(after) ? changes : set()
    case 'bytes':
      return bytesOf(before).join() === bytesOf(after).join() ? changes : set()
    case 'floats':
      return Array.prototype.join.call(before) === Array.prototype.join.call(after) ? changes : set()
    case 'json':
      return jsonText(before.a, Infinity) === jsonText(after.a, Infinity) ? changes : set()

    case 'record': {
      var names = Object.keys(after)
      if (names.length !== Object.keys(before).length || !names.every(function(name) { return name in before })) { return set() }
      names.forEach(function(name) { into(name, before[name], after[name]) })
      return changes
    }

    case 'tuple':
    case 'ctor': {
      var a = argsOf(before)
      var b = argsOf(after)
      if (before.$ !== after.$ || a.length !== b.length) { return set() }
      b.forEach(function(arg, i) { into({ arg: i }, a[i], arg) })
      return changes
    }

    case 'list':
    case 'array': {
      var olds = type === 'list' ? listItems(before) : arrayItems(before)
      var news = type === 'list' ? listItems(after) : arrayItems(after)
      if (olds.length === news.length) {
        news.forEach(function(item, i) { into(i, olds[i], item) })
        return changes
      }
      var shorter = Math.min(olds.length, news.length)
      var start = 0
      while (start < shorter && same(olds[start], news[start])) { start++ }
      var end = 0
      while (end < shorter - start && same(olds[olds.length - 1 - end], news[news.length - 1 - end])) { end++ }
      changes.push({ path: path, at: start, from: olds.slice(start, olds.length - end), to: news.slice(start, news.length - end) })
      return changes
    }

    case 'dict':
      return diffDicts(before, after, path, changes, false)
    case 'set':
      return diffDicts(before.a, after.a, path, changes, true)

    case 'seqdict':
    case 'seqset':
      return diffSeqs(before, after, path, changes, isSet(type)) ? changes : set()

    default: // number, string, boolean, opaque
      return set()
  }
}

function same(a, b) {
  return a === b || diff(a, b).length === 0
}

function added(path, key, value, isMember) {
  var change = { path: path.concat([{ key: key }]), added: true }
  return isMember ? change : Object.assign(change, { to: value })
}

function removed(path, key, value, isMember) {
  var change = { path: path.concat([{ key: key }]), removed: true }
  return isMember ? change : Object.assign(change, { from: value })
}

// Both trees in order side by side, leaving out the subtrees they share: an insert into a
// large dict only makes new nodes on the way to it.
function diffDicts(before, after, path, changes, isMember) {
  var olds = [before]
  var news = [after]
  function isTree(v) { return v !== undefined && v.$ === 'RBNode_elm_builtin' }
  function open(stack) {
    var tree = stack.pop()
    stack.push(tree.e, { entry: true, key: tree.b, value: tree.c }, tree.d)
  }
  for (;;) {
    while (olds.length > 0 && olds[olds.length - 1].$ === 'RBEmpty_elm_builtin') { olds.pop() }
    while (news.length > 0 && news[news.length - 1].$ === 'RBEmpty_elm_builtin') { news.pop() }
    var old = olds[olds.length - 1]
    var new_ = news[news.length - 1]
    if (old === undefined && new_ === undefined) { return changes }
    if (old === new_) {
      olds.pop()
      news.pop()
    } else if (isTree(old) && isTree(new_)) {
      // the one that has the other in it first, so they meet
      if (new_.d === old) { open(news) } else if (old.d === new_) { open(olds) } else { open(olds); open(news) }
    } else if (isTree(old)) {
      open(olds)
    } else if (isTree(new_)) {
      open(news)
    } else {
      var order = old === undefined ? 1 : new_ === undefined ? -1 : compareKeys(old.key, new_.key)
      if (order <= 0) { olds.pop() }
      if (order >= 0) { news.pop() }
      if (order < 0) {
        changes.push(removed(path, old.key, old.value, isMember))
      } else if (order > 0) {
        changes.push(added(path, new_.key, new_.value, isMember))
      } else if (!isMember) {
        diff(old.value, new_.value, path.concat([{ key: old.key }]), changes)
      }
    }
  }
}

// False when only the order changed, or something was added elsewhere than at the end
function diffSeqs(before, after, path, changes, isMember) {
  var olds = entriesOf(before)
  var news = entriesOf(after)
  var i = 0
  var found = []
  while (i < olds.length && i < news.length && (olds[i][0] === news[i][0] || same(olds[i][0], news[i][0]))) {
    if (!isMember) { diff(olds[i][1], news[i][1], path.concat([{ key: olds[i][0] }]), found) }
    i++
  }
  if (i < olds.length) {
    var at = {}
    news.slice(i).forEach(function(pair, j) { at[print(pair[0])] = i + j })
    var next = i
    for (var o = i; o < olds.length; o++) {
      var n = at[print(olds[o][0])]
      if (n === undefined) {
        found.push(removed(path, olds[o][0], olds[o][1], isMember))
      } else if (n !== next) {
        return false
      } else {
        if (!isMember) { diff(olds[o][1], news[n][1], path.concat([{ key: olds[o][0] }]), found) }
        next++
      }
    }
    i = next
  }
  news.slice(i).forEach(function(pair) { found.push(added(path, pair[0], pair[1], isMember)) })
  pushAll(changes, found)
  return true
}

// be.todos[Id 3].title, fe.page.0 (the first argument of a constructor), fe.list[2]
function pathText(path, names) {
  return path.map(function(step, i) {
    return typeof step === 'string' ? (i > 0 ? '.' : '') + step
      : typeof step === 'number' ? '[' + step + ']'
      : 'arg' in step ? '.' + step.arg
      : '[' + print(step.key, 60, names) + ']'
  }).join('')
}

function changeText(change, limit, names) {
  function short(v) { return print(v, limit, names) }
  function several(vs) { return vs.length === 1 ? short(vs[0]) : vs.length + ' items ' + short(listOf(vs)) }
  var path = pathText(change.path, names) + ': '
  return change.added ? path + 'added' + ('to' in change ? ' ' + short(change.to) : '')
    : change.removed ? path + 'removed' + ('from' in change ? ', was ' + short(change.from) : '')
    : change.at === undefined ? path + short(change.from) + ' → ' + short(change.to)
    : path + 'at ' + change.at + ' ' + [
        change.from.length > 0 ? 'removed ' + several(change.from) : '',
        change.to.length > 0 ? 'inserted ' + several(change.to) : ''
      ].filter(Boolean).join(', ')
}

// The value at a path someone typed, one step at a time. A key is matched by how it prints.
function valueAt(value, text, names) {
  var rest = text
  var walked = ''
  while (rest !== '') {
    var step
    var next
    if (rest[0] === '[') {
      step = bracket(rest)
      if (step === null) { throw new Error('no ] for the [ in ' + text) }
      rest = rest.slice(step.length + 2)
      next = entry(value, step.trim(), names)
      step = '[' + step + ']'
    } else {
      step = /^\.?([^.[]*)/.exec(rest)
      rest = rest.slice(step[0].length)
      step = step[1]
      next = field(value, step)
      if (walked !== '') { step = '.' + step }
    }
    if (next === undefined) {
      throw new Error('nothing at ' + walked + step + (walked === '' ? '' : ': ' + walked + ' is ' + outline(value, names)))
    }
    walked += step
    value = next
  }
  return value
}

// What is between the [ a text starts with and its ], strings and brackets inside it included
function bracket(text) {
  var depth = 0
  for (var i = 0; i < text.length; i++) {
    if (text[i] === '"') {
      for (i++; i < text.length && text[i] !== '"'; i++) { if (text[i] === '\\') { i++ } }
    } else if (text[i] === '[') {
      depth++
    } else if (text[i] === ']' && --depth === 0) {
      return text.slice(1, i)
    }
  }
  return null
}

function field(value, name) {
  var type = typeOf(value)
  return type === 'record' ? (Object.prototype.hasOwnProperty.call(value, name) ? value[name] : undefined)
    : type === 'tuple' || type === 'ctor' ? argsOf(value)[Number(name)]
    : undefined
}

function entry(value, text, names) {
  switch (typeOf(value)) {
    case 'list': return listItems(value)[Number(text)]
    case 'array': return arrayItems(value)[Number(text)]
    case 'dict':
    case 'set':
    case 'seqdict':
    case 'seqset': {
      var pair = entriesOf(value).filter(function(p) {
        return print(p[0]) === text || print(p[0], 60, names) === text || p[0] === text
      })[0]
      return pair && (pair[1] === null ? pair[0] : pair[1])
    }
    default: return undefined
  }
}

// What there is inside a value, for when a path leads nowhere
function outline(value, names) {
  switch (typeOf(value)) {
    case 'record': return 'a record with ' + Object.keys(value).join(', ')
    case 'list':
    case 'array': return 'a list of ' + sizeOf(value)
    case 'dict':
    case 'set':
    case 'seqdict':
    case 'seqset': {
      var keys = entriesOf(value).map(function(pair) { return pair[0] })
      return 'one of ' + keys.length + ', with the keys ' + print(listOf(keys), 200, names)
    }
    default: return print(value, 200, names)
  }
}

// A model or a part of one: its fields or entries a line each, or all of it with `full`
function printLines(value, full, names) {
  if (full) { return print(value, undefined, names) }
  var type = typeOf(value)
  if (type === 'record') {
    return Object.keys(value).map(function(name) {
      var size = sizeOf(value[name])
      return name + (size === null ? '' : ' (' + size + ')') + ' = ' + print(value[name], 100, names)
    }).join('\n')
  }
  if (type === 'list' || type === 'array' || sizeOf(value) !== null) {
    var rows = type === 'list' || type === 'array'
      ? (type === 'list' ? listItems(value) : arrayItems(value)).map(function(item, i) { return '[' + i + '] ' + print(item, 100, names) })
      : entriesOf(value).map(function(pair) {
          return '[' + print(pair[0], 60, names) + ']' + (pair[1] === null ? '' : ' ' + print(pair[1], 100, names))
        })
    return rows.length === 0 ? print(value)
      : rows.slice(0, 40).join('\n') + (rows.length > 40 ? '\n… ' + (rows.length - 40) + ' more (--full shows all)' : '')
  }
  return print(value, 2000, names)
}



// CMDS


// The harness's own ports, see Live.elm
var HARNESS_PORTS = ['save_BackendModel', 'save_FrontendModel', 'send_EnvMode', 'send_ToFrontend',
  'send_ToBackend', 'rpcOut', 'setFreezeMode', 'sendToWorkerPort']

// What a Cmd asks for: [{ cmd, msg?, to?, name?, text? }]
function cmdsOf(cmd) {
  var cmds = []
  eachLeaf(cmd, function(home, value) {
    var one = cmdOf(home, value)
    if (one) { cmds.push(one) }
  })
  return cmds
}

// A Cmd is { $: 1, home, value }, { $: 2, list } or { $: 3, tagger, cmd } (_Platform_leaf,
// batch and map in elm/core's Platform.js), under generated field names: read by position.
function eachLeaf(cmd, found) {
  var fields = Object.keys(cmd)
  if (cmd.$ === 1) {
    found(cmd[fields[1]], cmd[fields[2]])
  } else if (cmd.$ === 2) {
    for (var list = cmd[fields[1]]; list.b; list = list.b) { eachLeaf(list.a, found) }
  } else {
    eachLeaf(cmd[fields[2]], found)
  }
}

function cmdOf(home, value) {
  switch (home) {
    case 'Lamdera.Effect':
      return value.$ === 'SendToBackend' ? { cmd: 'ToBackend', msg: value.a }
        : value.$ === 'SendToFrontend' ? { cmd: 'ToFrontend', to: value.a, msg: value.b }
        : null
    case 'Http':
      return value.$ === 'Request' ? { cmd: 'Http', text: value.a.method + ' ' + value.a.url.replace(CONTROLS, codeOf) } : { cmd: 'Http', text: value.$ }
    default:
      // An effect module is named like a module, a port like a value
      return home[0] !== home[0].toLowerCase() ? { cmd: home }
        : HARNESS_PORTS.indexOf(home) >= 0 ? null
        : { cmd: 'port', name: home, msg: value }
  }
}

function cmdText(cmd, limit, names) {
  switch (cmd.cmd) {
    case 'ToBackend': return 'ToBackend ' + print(cmd.msg, limit, names)
    case 'ToFrontend': return (cmd.to === 'b' ? 'broadcast ' : 'ToFrontend <' + ((names && names[cmd.to]) || cmd.to) + '> ') + print(cmd.msg, limit, names)
    case 'port': return 'port ' + cmd.name + ' ' + (typeOf(cmd.msg) === 'opaque' ? jsonText(cmd.msg, limit) : print(cmd.msg, limit, names))
    default: return cmd.cmd + (cmd.text ? ' ' + cmd.text : '')
  }
}



// RUNNING THE APP'S CODE


function lookup(code, name) {
  return code('typeof ' + name + ' === "undefined" ? undefined : ' + name)
}

// An Elm function on its arguments, however it was compiled
function call(f) {
  var args = Array.prototype.slice.call(arguments, 1)
  return f.a === args.length && f.f ? f.f.apply(null, args) : args.reduce(function(g, arg) { return g(arg) }, f)
}

// Debug.log in the app would print everything a second time
function quietly(run) {
  var log = console.log
  console.log = function() {}
  try { return run() } finally { console.log = log }
}



// RUNS
//
// A run is one page load: its start, and its events in order.
//
//   { n, at, kind, msg | bytes, sessionId?, clientId?, dom?, what?, error?, models }
//
// `models` are those after it, { fe, be, cmd }, with the Cmd its update returned.


function eventId(run, event) {
  return run.name + event.n
}

// The kinds only the backend has
function isBackend(kind) {
  return kind === 'be' || kind === 'toBackend' || kind === 'rpc'
}

function diffModels(before, after, ranBackend) {
  var changes = diff(before.fe, after.fe, ['fe'])
  return ranBackend ? diff(before.be, after.be, ['be'], changes) : changes
}


function newRun(code) {
  var run = {
    name: '?',
    clientId: '',
    sessionId: '',
    fe: null, // the start: { from: 'init' or 'restored', url, at }
    be: null, // only once this page runs the backend: { from }
    leads: false, // whether it does now
    dropped: 0,
    events: []
  }
  var first = { fe: undefined, be: undefined } // the models before the first event
  var size = 0
  var changed = 0 // about how many bytes of the model an update made anew

  run.count = function() { return run.dropped + run.events.length }

  run.event = function(n) {
    if (n > run.count()) { throw new Error('no event ' + run.name + n + ' yet, the last one is ' + run.name + run.count()) }
    if (n <= run.dropped) { throw new Error(run.name + n + ' is no longer kept, the oldest one is ' + run.name + (run.dropped + 1)) }
    return run.events[n - 1 - run.dropped]
  }

  // After event n. 0 is the start
  run.models = function(n) { return n === run.dropped ? first : run.event(n).models }

  // Msgs that came over the network are kept as they came, which is small: they are decoded
  // for each look at them
  run.readable = function(event) {
    return event.bytes ? Object.assign({}, event, { msg: decoded(event), bytes: undefined }) : event
  }
  function decoded(event) {
    var decoder = lookup(code, '$author$project$Types$' + (event.kind === 'toBackend' ? 'w3_decode_ToBackend' : 'w3_unsafe_decode_ToFrontend'))
    var msg = call(lookup(code, '$lamdera$codecs$Lamdera$Wire3$bytesDecode'), decoder, event.bytes)
    return msg.$ === 'Just' ? msg.a : { $: '<undecodable>' }
  }

  run.changes = function(event) {
    return diffModels(run.models(event.n - 1), event.models, run.be !== null)
  }

  run.cmds = function(event) {
    return event.kind === 'set' || event.error !== undefined ? [] : cmdsOf(event.models.cmd)
  }

  // The Cmds of the app's init, for `fe` or `be` when that is where this run started from
  run.initCmds = function(side) {
    var start = run[side]
    if (start.from === 'init' && !start.cmds) {
      var init = lookup(code, side === 'fe' ? '$author$project$Frontend$app' : '$author$project$Backend$app').init
      start.cmds = cmdsOf(side === 'fe' ? quietly(function() { return call(init, start.url, { $: 0 }).b }) : init.b)
    }
    return start.cmds || []
  }

  run.begin = function(models, fe) {
    first = models
    run.fe = fe
  }

  // `be` was not this page's to run before now, and nothing in it touched that model until now
  run.beginBackend = function(be, from) {
    run.be = { from: from }
    first = { fe: first.fe, be: be }
    run.events.forEach(function(event) { event.models = { fe: event.models.fe, be: be, cmd: event.models.cmd } })
  }

  run.push = function(event, models) {
    event.n = run.count() + 1
    event.models = models
    run.events.push(event)
    // An update can make all of a large model anew each time. This takes as long as that is
    // large, so only now and then
    if (event.n % 47 === 0) { changed = Math.min(1000000, 200 * run.changes(event).length) }
    event.size = changed + (event.bytes ? event.bytes.byteLength : sizeInMemory(event.msg))
    size += event.size
    while (run.events.length > MOST_EVENTS || (size > MOST_BYTES && run.events.length > 1)) {
      var oldest = run.events.shift()
      size -= oldest.size
      first = oldest.models
      run.dropped++
    }
  }

  // Before a hot reload replaces the code: what still needs the code there is now. The last
  // msgs first, for a tenth of a second
  run.codeReloads = function() {
    ;['fe', 'be'].forEach(function(side) { if (run[side]) { run.initCmds(side) } })
    var begun = Date.now()
    run.events.slice().reverse().forEach(function(event) {
      if (!event.bytes) { return }
      event.msg = Date.now() - begun < 100 ? decoded(event) : { $: '<from before the code was reloaded>' }
      delete event.bytes
    })
  }

  return run
}

// About how many bytes a msg holds: what an Http request got can be large. It looks at 2000
// values at most, and takes the rest for 1 MB. Only at Elm values and JSON: a DOM event leads
// to the whole page.
function sizeInMemory(msg) {
  var bytes = 0
  var values = [msg]
  for (var i = 0; i < values.length; i++) {
    var v = values[i]
    if (typeof v === 'string') { bytes += v.length }
    else if (ArrayBuffer.isView(v)) { bytes += v.byteLength }
    else if (Array.isArray(v) || (v && Object.getPrototypeOf(v) === Object.prototype)) {
      bytes += 50
      var names = Object.keys(v)
      if (values.length + names.length > 2000) { return bytes + 1000000 }
      for (var j = 0; j < names.length; j++) { values.push(v[names[j]]) }
    }
  }
  return bytes
}



// COMMANDS


// One line for an event: a12 23:01:02.120 fe Typed "milk"  ~ fe.draft  → ToBackend ...
function eventLine(run, event, names) {
  event = run.readable(event)
  return [eventId(run, event), clock(event.at), eventText(event, 100, names)].join(' ')
    + (event.error !== undefined ? '  !! ' + event.error : '')
    + effects(run, event, names)
}

function effects(run, event, names) {
  var paths = changedPaths(run.changes(event), names)
  var cmds = run.cmds(event)
  return (paths.length > 0 ? '  ~ ' + some(paths, 5) : '')
    + (cmds.length > 0 ? '  → ' + some(cmds.map(function(cmd) { return cmdText(cmd, 60, names) }), 3) : '')
}

function eventText(event, limit, names) {
  return event.kind === 'set' ? 'set ' + event.what
    : event.kind + ' ' + print(event.msg, limit, names)
      + (event.kind === 'toBackend' ? '  from ' + ((names && names[event.clientId]) || 'client ' + event.clientId) : '')
}

function some(texts, most) {
  return texts.slice(0, most).join(', ') + (texts.length > most ? ', +' + (texts.length - most) : '')
}

// be.todos[Id 1].title and be.todos[Id 1].done are be.todos[Id 1] here, and more than 5 of
// be.todos are be.todos[…] ×20
function changedPaths(changes, names) {
  var parents = {}
  changes.forEach(function(change) {
    var parent = pathText(change.path.slice(0, 2), names)
    var inside = parents[parent] || (parents[parent] = {})
    inside[pathText(change.path.slice(0, 3), names)] = true
  })
  return Object.keys(parents).reduce(function(paths, parent) {
    var inside = Object.keys(parents[parent])
    var isMany = inside.length > 5 && inside[1].charAt(parent.length) === '['
    return paths.concat(isMany ? [parent + '[…] ×' + inside.length] : inside)
  }, [])
}

function clock(at) {
  var date = new Date(at)
  function pad(n, size) { return ('00' + n).slice(-size) }
  return pad(date.getHours(), 2) + ':' + pad(date.getMinutes(), 2) + ':' + pad(date.getSeconds(), 2) + '.' + pad(date.getMilliseconds(), 3)
}

// `msg` and `not` are parts of the constructors' names, in any case. `kind` can also be a side:
// fe or be alone are only that kind, frontend and backend both of theirs.
function matches(run, event, query) {
  if (query.kind && query.kind !== event.kind
    && !(query.kind === 'frontend' && (event.kind === 'fe' || event.kind === 'toFrontend'))
    && !(query.kind === 'backend' && isBackend(event.kind))) { return false }
  if (!query.msg && !query.not) { return true }
  var name = nameOf(run, event).toLowerCase()
  function isIn(text) { return name.indexOf(text.toLowerCase()) >= 0 }
  return (!query.msg || isIn(query.msg)) && (!query.not || !query.not.split(',').some(isIn))
}

// The n of an event of this run, or null
function numberOf(run, id) {
  var parts = /^([a-z]+)(\d+)$/.exec(id)
  return parts && parts[1] === run.name ? Number(parts[2]) : null
}

// What a page answers to a command: { text }, or what the server puts together with the other
// pages'. It only asks for what is about this page. `query.names` are short names for client and
// session ids.
function answer(run, query) {
  var names = Object.assign(Object.create(null), query.names)
  // the server only knows the runs since it started
  if (run.clientId && !names[run.clientId]) { names[run.clientId] = 'client ' + run.name }
  if (run.sessionId && !names[run.sessionId]) { names[run.sessionId] = 'session ' + run.name }
  switch (query.cmd) {
    case 'list': return answerList(run, query, names)
    case 'at': return answerAt(run, query)
    case 'show': return { text: showEvent(run, query, names) }
    case 'model': return { text: showModel(run, query, names) }
    default: throw new Error('unknown command ' + query.cmd)
  }
}

// When an event was, for the pages that do not have it. One that is not kept anymore is before
// all that are.
function answerAt(run, query) {
  var n = numberOf(run, query.id)
  return { at: n <= run.dropped ? 0 : run.event(n).at }
}

// Rows with their time, for the server to merge with those of the other pages. A row is one
// event, or several alike.
function answerList(run, query, names) {
  var since = query.since ? numberOf(run, query.since) : 0
  var events = run.events.filter(function(e) {
    return (since === null ? e.at > query.sinceAt : e.n > since) && matches(run, e, query)
  })
  return {
    rows: foldedRows(run, events, query.limit, names),
    run: { run: run.name, backend: run.leads, since: clock(run.fe.at), oldest: run.dropped + 1 }
  }
}

function nameOf(run, event) {
  return event.kind === 'set' ? event.what : msgName(run.readable(event).msg)
}

// The lines of a list. A timer must not push out what matters: what comes back regularly is
// one line, with whatever is in between, and so are 3 or more in a row that do the same.
function foldedRows(run, events, limit, names) {
  var rows = []
  groupsOf(run, events).forEach(function(group) {
    if (group.length > 2) { return rows.push({ at: group[group.length - 1].at, group: group }) }
    group.forEach(function(event) { rows.push({ at: event.at, event: event }) })
  })
  return rows.sort(function(a, b) { return a.at - b.at }).slice(-limit).map(function(row) {
    return { at: row.at, text: row.group ? foldedLine(run, row.group, names, row.group.isTimer) : eventLine(run, row.event, names) }
  })
}

function groupsOf(run, events) {
  var bySignature = {}
  var acts = 0 // what the user did so far
  events.forEach(function(event) {
    if (event.byUser) { acts++ }
    var key = signature(run, event)
    var same = bySignature[key] || (bySignature[key] = { events: [], acts: [] })
    same.events.push(event)
    same.acts.push(acts)
  })
  Object.keys(bySignature).forEach(function(key) {
    if (isTimer(bySignature[key])) { bySignature[key].group = [] }
  })
  var groups = []
  var last = null
  events.forEach(function(event) {
    var key = signature(run, event)
    var timer = bySignature[key].group
    if (timer) {
      if (timer.length === 0) {
        timer.isTimer = true
        groups.push(timer)
      }
      timer.push(event)
    } else if (last !== null && last.key === key) {
      last.group.push(event)
    } else {
      last = { key: key, group: [event] }
      groups.push(last.group)
    }
  })
  return groups
}

// What two events have in common that are one line: all but the values
function signature(run, event) {
  if (event.signature === undefined) {
    event.signature = event.kind === 'set' ? 'set ' + event.n : [event.kind, nameOf(run, event), event.error || '']
      .concat(changedPaths(run.changes(event)), '', run.cmds(event).map(function(cmd) { return cmd.cmd + ' ' + (cmd.msg ? msgName(cmd.msg) : '') }))
      .join('\n')
  }
  return event.signature
}

// Time.every, onAnimationFrame, and what they lead to: 5 times or more, most of them about as
// far apart, and mostly without something the user did since the time before
function isTimer(same) {
  if (same.events.length < 5) { return false }
  var gaps = same.events.slice(1).map(function(event, i) { return event.at - same.events[i].at })
  var gap = gaps.slice().sort(function(a, b) { return a - b })[Math.floor(gaps.length / 2)]
  function count(test) { return gaps.filter(test).length }
  return gap >= 10
    && count(function(g) { return Math.abs(g - gap) <= gap / 4 }) >= gaps.length * 3 / 4
    && count(function(_, i) { return same.acts[i + 1] > same.acts[i] }) <= gaps.length / 2
}

// a3…a8 05:04:08…05:04:13 fe SecondPassed ×6  ~ fe.secondsOnline
function foldedLine(run, group, names, isTimer) {
  var first = group[0]
  var last = run.readable(group[group.length - 1])
  var text = print(last.msg, 60, names)
  return eventId(run, first) + '…' + eventId(run, last) + ' ' + clock(first.at).slice(0, 8) + '…' + clock(last.at).slice(0, 8)
    + ' ' + last.kind + ' ' + nameOf(run, last) + ' ×' + group.length
    + (last.error !== undefined ? '  !! ' + last.error : '')
    + effects(run, last, names)
    + (isTimer || text === nameOf(run, last) ? '' : '  (last: ' + text + ')')
}

function showEvent(run, query, names) {
  var n = numberOf(run, query.id)
  if (n === 0) { return showStart(run, names) }
  var event = run.readable(run.event(n))
  var changes = run.changes(event)
  var limit = query.full ? undefined : 200
  return [eventId(run, event) + ' ' + clock(event.at) + ' ' + eventText(event, query.full ? undefined : 1000, names)
    + (event.dom ? '  from ' + event.dom.event + ' on #' + event.dom.id : '')]
    .concat(event.error !== undefined ? ['The update threw: ' + event.error] : [])
    .concat(changes.length > 0 ? listed(changes, query.full, function(change) { return '  ~ ' + changeText(change, limit, names) }) : ['  no change to the model'])
    .concat(run.cmds(event).map(function(cmd) { return '  → ' + cmdText(cmd, limit, names) }))
    .join('\n')
}

function showStart(run, names) {
  if (run.dropped > 0) { run.event(0) }
  return [run.name + '0 the start of run ' + run.name]
    .concat(['fe', 'be'].filter(function(side) { return run[side] }).map(function(side) {
      return '  ' + side + ': ' + (run[side].from === 'init' ? 'from init' : 'a model from before')
        + run.initCmds(side).map(function(cmd) { return '\n  → ' + cmdText(cmd, 200, names) }).join('')
    }))
    .join('\n')
}

function listed(all, full, one) {
  var most = full ? all.length : 40
  return all.slice(0, most).map(one).concat(all.length > most ? ['  … ' + (all.length - most) + ' more (--full shows all)'] : [])
}

function showModel(run, query, names) {
  var n = query.id ? numberOf(run, query.id) : run.count() // without an event it is the model now
  if (run.be === null && /^be\b/.test(query.path)) {
    throw new Error('the backend does not run in ' + run.name + ' but in another tab: leave out ' + (query.id ? 'the event, or use one of that tab' : '--run'))
  }
  var models = run.models(n)
  var sides = run.be === null ? { fe: models.fe } : { fe: models.fe, be: models.be }
  var value = valueAt(sides, query.path || '', names)
  return (query.path || (run.be === null ? 'fe' : 'fe and be')) + ' after ' + run.name + n + '\n'
    + (query.path ? printLines(value, query.full, names)
      : Object.keys(sides).map(function(side) { return side + '\n' + printLines(sides[side], query.full, names).replace(/^/gm, '  ') }).join('\n'))
}



// THE PAGE


// What live.js uses. `window` is given for the tests.
function page(window) {
  var run = null
  var app = null // app.fns of the injection
  var evaluate = null
  var problem = 'The app has not started in this page yet.' // why there is nothing to tell. null once there is
  var last = null // the models after the last event
  var handled = new WeakMap() // DOM events, and the element whose handler was last seen in them

  // The definitions as they are now: a full hot reload brings a new scope
  function code(js) { return evaluate(js) }

  function now() {
    var clock = window.performance
    return clock && clock.timeOrigin ? Math.round((clock.timeOrigin + clock.now()) * 10) / 10 : Date.now()
  }

  function isLeader(model) { return model.nodeType.$ === 'Leader' }

  function watchBackend(model) {
    if (run.be === null && isLeader(model)) {
      var init = lookup(code, '$author$project$Backend$app').init
      run.beginBackend(model.bem, model.bem === init.a ? 'init' : 'restored')
      last = { fe: last.fe, be: model.bem }
    }
  }

  // The DOM event a msg of the frontend comes from, and the id of the element whose handler it
  // is. null without one. Elm calls update from inside the handler, where the browser still says
  // which event it is in. A msg a Cmd sends right away (Task.succeed) is in there too, but is not
  // the first of that handler.
  function domEvent() {
    var event = window.event
    if (!event) { return null }
    var element = event.currentTarget
    if (!element || element.nodeType !== 1) { return null } // a socket, a request, the document
    if (handled.get(event) === element) { return null }
    handled.set(event, element)
    return { event: event.type, id: element.getAttribute('id') }
  }

  // The harness's msgs that are something of the app's. The others (its dev bar, saving the
  // model) are left out, unless they replaced a model.
  function eventOf(msg, model) {
    switch (msg.$) {
      case 'FEMsg': return { kind: 'fe', msg: msg.a }
      case 'FENewUrl': return { kind: 'fe', msg: lookup(code, '$author$project$Frontend$app').onUrlChange(msg.a) }
      case 'ReceivedToFrontend': return { kind: 'toFrontend', bytes: msg.a.b }
      case 'BEMsg': return isLeader(model) ? { kind: 'be', msg: msg.a } : null
      case 'ReceivedToBackend': return isLeader(model) ? { kind: 'toBackend', sessionId: msg.a.a, clientId: msg.a.b, bytes: msg.a.c } : null
      case 'RPCIn': return { kind: 'rpc', msg: msg.a }
      default: return null
    }
  }

  var timeline = {
    // `__lamdera_eval` of the app, before it runs, and again after every hot reload
    code: function(evaluate_) { evaluate = evaluate_ },

    // Before every hot reload
    codeReloads: function() {
      try { if (run !== null) { run.codeReloads() } } catch (own) { console.error('lamdera timeline', own) }
    },

    // The injection calls this with every update of the harness: this is all that runs when
    // nobody looks. `pair` is what the update returned, or null with the error it threw. A
    // mistake in here must not become one of the app.
    record: function(msg, model, pair, error) {
      try { record(msg, model, pair, error) } catch (own) { console.error('lamdera timeline', own) }
    },

    // The injection calls this when the app throws as it starts: a Debug.todo in init, flags that
    // do not decode, a first view
    failed: function(error) {
      problem = 'The app did not start in this page: ' + errorText(error)
    },

    // Once the app runs. `fns` is app.fns of the injection
    attach: function(fns) {
      app = fns
      problem = null
      try {
        if (run === null) { begin(fns.getModel()) }
      } catch (own) {
        problem = 'This page could not start to record: ' + errorText(own)
        console.error('lamdera timeline', own)
      }
    },

    restoredFrontend: false, // whether the app got a frontend model to start from

    // The server gives every page load a name. Reconnecting, it keeps the one it has.
    named: function(name, clientId, sessionId) {
      timeline.clientId = clientId
      timeline.sessionId = sessionId
      if (timeline.name === undefined) { timeline.name = name }
      if (run !== null) { identify() }
      return timeline.name
    },

    // What to answer to a command of `lamdera timeline`, see `answer`
    ask: function(query) {
      try {
        if (problem !== null) { throw new Error(problem) }
        var model = app.getModel()
        watchBackend(model) // it may just have got it
        run.leads = isLeader(model)
        return answer(run, query)
      } catch (error) {
        return { error: String((error && error.message) || error) }
      }
    }
  }

  function record(msg, model, pair, error) {
    if (run === null) { begin(model) }
    watchBackend(model)
    var event = eventOf(msg, model)
    var after = pair === null ? last : { fe: pair.a.fem, be: pair.a.bem, cmd: pair.b }
    if (event === null) {
      if (pair === null || (after.fe === last.fe && (run.be === null || after.be === last.be))) { return }
      event = { kind: 'set', what: msg.$ }
    }
    event.at = now()
    if (event.kind === 'fe') {
      var dom = domEvent()
      if (dom !== null) { event.byUser = true }
      if (dom !== null && dom.id) { event.dom = dom }
    }
    if (pair === null) { event.error = errorText(error) }
    run.push(event, after)
    last = after
  }

  function begin(model) {
    run = newRun(code)
    last = { fe: model.fem, be: model.bem }
    var restored = timeline.restoredFrontend && model.devbar.freeze && listItems(model.resetModelNames).indexOf('FrontendModel') < 0
    run.begin(last, { from: restored ? 'restored' : 'init', url: model.originalUrl, at: now() })
    identify()
    watchBackend(model)
  }

  function identify() {
    run.name = timeline.name || '?'
    run.clientId = timeline.clientId
    run.sessionId = timeline.sessionId
  }

  return timeline
}


module.exports = {
  page: page,
  // for the tests
  newRun: newRun, print: print, changedPaths: changedPaths, eventText: eventText, listOf: listOf,
  cmdsOf: cmdsOf, lookup: lookup, call: call, quietly: quietly
}
