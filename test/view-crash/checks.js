// What test/view-crash must do, given a DOM: a fake one under node (harness.js), or a real
// page's (chrome.js).
//
//   checks(load, mode, handler): load() evaluates the compiled app and gives its scope,
//   mode is dev, prod or debug, handler is whether init gets an errorHandler, as Lamdera's does

globalThis.viewCrashChecks = async (load, mode, handler) => {
  const equal = (got, want, what) => {
    if (JSON.stringify(got) !== JSON.stringify(want)) {
      throw new Error(`${what}\n  got:  ${JSON.stringify(got)}\n  want: ${JSON.stringify(want)}`);
    }
  };

  const errors = globalThis.uncaughtErrors; // what the page's error event got
  const handled = [];
  const args = (flags) => Object.assign({ flags }, handler ? { errorHandler: (error) => handled.push(error) } : {});
  const reported = () => (handler ? handled : errors).splice(0).length;
  const settle = async () => {
    for (let i = 0; i < 3; i++) {
      await new Promise((resolve) => requestAnimationFrame(() => setTimeout(resolve, 2)));
    }
  };

  // Something in <body> that isn't ours
  const foreign = document.createElement('aside');
  document.body.appendChild(foreign);

  const { Elm } = load();

  // The first draw throws: there is no last good view
  if (!handler) {
    let thrown = null;
    try { Elm.Main.init(args('lazy')); } catch (error) { thrown = error; }
    equal(thrown !== null, true, 'init throws when the first draw does, without an errorHandler');
    return;
  }

  const app = Elm.Main.init(args('lazy'));
  await settle();
  equal(reported(), 1, 'the first draw threw, and that is reported');
  app.ports.show.send('good');
  await settle();
  equal(reported(), 0, 'the next one is fine');

  const byId = (id) => document.getElementById(id);
  const html = () => document.body.innerHTML + ' ' + document.title;
  const expected = (n) => {
    const keyed = n % 2 === 0 ? [1, 2, 3, 4] : [4, 2, 5, 1];
    return [String(n), 'lazy' + n, 'add' + n, ...keyed.map((key) => key + ':' + n), 'end'].join(' ');
  };
  const texts = (node) => node.nodeType === 3 ? (node.data === '' ? [] : [node.data]) : [...node.childNodes].flatMap(texts);
  const good = (n, what) => {
    // --debug puts the debugger's corner last in <body>
    const nodes = [...document.body.childNodes].slice(0, mode === 'debug' ? -1 : undefined);
    equal(nodes.flatMap(texts).join(' '), expected(n), what);
    equal(document.title, 'n' + n, what + ': title');
    equal(byId('n').getAttribute('class'), 'c' + n, what + ': class');
  };
  good(1, 'drawn');

  let n = 1;
  const show = async (what) => { app.ports.show.send(what); n++; await settle(); };

  for (const place of ['title', 'lazy', 'nested', 'keyed', 'new', 'attribute', 'tag']) {
    // The browser finds out about these in the middle of changing the DOM. For the others
    // nothing may have been touched: the very same nodes, so focus and scrolling stay too.
    const midway = place === 'attribute' || place === 'tag';
    const last = n;
    const before = html();
    const input = byId('input');

    await show(place);
    equal(html(), before, place + ': the last good view stays');
    equal(reported(), 1, place + ': reported once');
    equal(byId('input') === input, !midway, place + ': the same nodes');
    good(last, place);

    // The page still answers: a click is an update, though the view keeps throwing
    byId('add').click();
    n += 10;
    await settle();
    equal(html(), before, place + ': the last good view stays after another draw');
    equal(reported(), 1, place + ': reported again');

    await show('good');
    good(n, 'after ' + place);
    equal(reported(), 0, 'good view after ' + place);
    byId('add').click();
    n += 10;
    await settle();
    good(n, 'a click after ' + place);
    equal(foreign.parentNode === document.body, true, place + ': what is not ours stays in <body>');
    equal(document.body.childNodes.length > 5, true, 'the page has content');
  }

  if (mode !== 'prod') {
    // Hot reloading, while the view throws and after
    await show('lazy');
    equal(reported(), 1, 'throwing before the hot reload');
    const before = html();
    Elm.hot.reload(load());
    await settle();
    equal(html(), before, 'hot reload: the last good view stays');
    equal(reported(), 1, 'hot reload: reported');
    await show('good');
    good(n, 'after a hot reload');
    await show('nested');
    equal(reported(), 1, 'throwing in the reloaded code');
    await show('good');
    good(n, 'after throwing in the reloaded code');
  }

  // Animation frames keep coming while every one of them draws a view that throws
  const frames = [];
  app.ports.frames.subscribe((count) => frames.push(count));
  const last = html();
  await show('frames');
  await settle();
  equal(frames.length > 3, true, 'animation frames keep coming, got ' + frames);
  equal(reported() > 3, true, 'each draw is reported');
  equal(html(), last, 'the last good view stays');
  await show('good');
  good(n, 'after animation frames');

  // Stopping an app whose view throws
  await show('attribute');
  let root = null;
  app.stop((node) => { root = node; });
  await settle();
  equal(root === document.body, true, 'it stops');
  equal(reported(), 2, 'the draw, and the last one when stopping');

  // Browser.element, whose root node is ours to replace
  const place = document.createElement('div');
  document.body.appendChild(place);
  const element = Elm.Element.init({ node: place, errorHandler: (error) => handled.push(error) });
  await settle();
  let m = 0;
  const showElement = async (what) => { element.ports.showElement.send(what); m++; await settle(); };
  const outer = () => byId('element').outerHTML;
  const drawn = (what) => {
    equal([byId('element').getAttribute('class'), byId('add-element').childNodes[0].data], ['c' + m, String(m)], what);
    equal(byId('element').childNodes.length, 2, what + ': kids');
  };
  drawn('element');
  for (const where of ['root', 'kid', 'redraw', 'kid']) {
    const before = outer();
    await showElement(where);
    equal(outer(), before, 'element, ' + where + ': the last good view stays');
    equal(reported(), 1, 'element, ' + where + ': reported once');
    byId('add-element').click();
    m += 10;
    await settle();
    equal(outer(), before, 'element, ' + where + ': still');
    equal(reported(), 1, 'element, ' + where + ': reported again');
    await showElement('good');
    drawn('element, after ' + where);
    byId('add-element').click();
    m += 10;
    await settle();
    drawn('element, a click after ' + where);
    equal(reported(), 0, 'element, after ' + where);
  }
};
