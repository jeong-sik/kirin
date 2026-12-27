// examples/shopping_list with htmx and without it, and what htmx makes of the header
// fields that kirin_htmx writes, and of answers that are no HTML.
//
//   dune build ./examples/shopping_list/main.exe ./test/browser/htmx_page.exe
//   node test/browser/htmx.mjs
import { eventually, startServer, withBrowser } from './browser.mjs';

const nasty = '"><script>alert(1)</script>';
const letters = '가é🏀"</script>';  // the same as in htmx_page.ml

// htmx needs a moment after an answer until it knows the new elements.
const busy = '.htmx-request, .htmx-swapping, .htmx-settling, .htmx-added';

async function visit(browser, url) {
  const { run } = await browser.open(url);
  const see = expression => run(`document.querySelector('${busy}') ? 'busy' : ${expression}`);
  await eventually(`${url} is there`, () => see('document.readyState + typeof htmx'), 'completeobject');
  return {
    run,
    see,
    click: selector => run(`document.querySelector('${selector}').click()`),
    textOf: selector => () => see(`document.querySelector('${selector}')?.textContent`),
  };
}

async function shoppingList(browser) {
  const { url } = await startServer('examples/shopping_list/main.exe');
  const page = await visit(browser, url);
  const send = (address, fields, how = 'requestSubmit') => page.run(`{
    const form = document.querySelector('form[action="${address}"]');
    for (const [name, value] of Object.entries(${JSON.stringify(fields)}))
      form.elements[name].value = value;
    form.${how}();
  }`);
  // An item that is being changed is a form, and has no text.
  const items = () => page.see(`[...document.querySelectorAll('li')].map(li => li.firstChild)
    .filter(node => node.nodeType === Node.TEXT_NODE).map(node => node.data)`);
  const fields = () => page.see(`[...document.querySelectorAll('input')].map(input => input.value)`);
  const messages = `document.querySelectorAll('[role=alert]').length`;

  await page.run(`window.firstPage = true;
    window.asked = [];
    window.confirm = question => { asked.push(question); return agreed; };`);
  await send('/items', { name: 'Milk', amount: '2' });
  await eventually('an item is added', items, ['2 × Milk']);
  await send('/items', { name: nasty, amount: 'a few' });
  await eventually('a mistake has a message', () => page.see(messages), 1);
  await eventually('and the texts are still there', fields, [nasty, 'a few']);
  await send('/items', { amount: '1' });
  await eventually('without it, the item is added', items, ['2 × Milk', `1 × ${nasty}`]);
  await page.click('a[href="/items/1/edit"]');
  await eventually('an item becomes a form', fields, ['Milk', '2', '', '1']);
  await send('/items/1', { name: 'Oat milk', amount: '3' });
  await eventually('it is changed', items, ['3 × Oat milk', `1 × ${nasty}`]);

  await page.run('window.agreed = false');
  await send('/items/1/delete', {});
  await page.run('window.agreed = true');
  await send('/items/2/delete', {});
  await eventually('only the one with a yes is deleted', items, ['3 × Oat milk']);
  await eventually('both were asked for', () => page.see('asked'),
    ['Delete Oat milk?', `Delete ${nasty}?`]);
  await eventually('all of that was one page with one script',
    () => page.see('[firstPage, document.scripts.length]'), [true, 1]);

  // [submit] tells no script, so this is the way without htmx.
  await send('/items', { name: nasty, amount: 'a few' }, 'submit');
  await eventually('without htmx, a mistake is on another page',
    () => page.see(`[typeof firstPage, ${messages}]`), ['undefined', 1]);
  await eventually('with the texts', fields, [nasty, 'a few']);
  await send('/items', { amount: '1' }, 'submit');
  await eventually('and the item is added', items, ['3 × Oat milk', `1 × ${nasty}`]);
  await eventually('on the page with the list', () => page.see('location.pathname'), '/');
}

async function headerFields(browser) {
  const { url } = await startServer('test/browser/htmx_page.exe');
  const page = await visit(browser, url);
  await page.run(`window.prompt = () => ${JSON.stringify(letters)};
    document.querySelector('#답').addEventListener('echo', event => window.heard = event.detail.text);`);
  await page.click('#물음');
  await eventually('the server gets all letters, and says where the answer goes', page.textOf('#답'),
    ['답', '물음', '이름', letters, letters].join(' | '));
  await eventually('a row of a table goes to its place', page.textOf('#row'), 'after');
  await eventually('an event comes with a text', () => page.see('heard'), letters);
  await eventually('the page has another address', () => page.see('decodeURI(location.pathname)'), '/가');

  await page.click('#elsewhere');
  await eventually('htmx goes to another address', page.textOf('#답'), letters);
  await eventually('and shows it', () => page.see('decodeURIComponent(location.pathname)'),
    `/places/${letters}`);
  await page.click('#leave');
  await eventually('a redirect leaves the page', page.textOf('#login'), 'Log in');

  // The browser has the page and the part of it under one address.
  const other = await visit(browser, url);
  await other.run(`document.querySelector('#part').old = true`);
  await other.click('#again');
  await eventually('htmx gets the part', () => other.see(`document.querySelector('#part').old ?? 'new'`), 'new');
  await other.click('#leave');
  await eventually('somebody leaves', other.textOf('#login'), 'Log in');
  await other.run('history.back()');
  await eventually('and finds the whole page again',
    () => other.see(`[document.title, document.querySelectorAll('#part').length]`), ['Page', 1]);
}

async function otherAnswers(browser) {
  const { url } = await startServer('test/browser/htmx_page.exe');
  const { url: otherSite } = await startServer('test/browser/htmx_page.exe');
  const address = path => new URL(path, url).href;
  const login = encodeURIComponent(new URL('/login', otherSite));
  const openFiles = () => visit(browser, address(`/files?to=${login}`));
  const hostile = await (await fetch(address('/files/text'))).text();

  // From now on the browser has the text. For htmx it asks only whether that has changed.
  const textIn = page => () => page.run('[document.contentType, document.body.textContent]');
  const direct = await browser.open(address('/files/text'));
  await eventually('without htmx, a text is a text', textIn(direct), ['text/plain', hostile]);
  const links = await openFiles();
  await links.click('#text');
  await eventually('a boosted link leads to the same', textIn(links), ['text/plain', hostile]);

  const page = await openFiles();
  await page.click('#read-text');
  await eventually('htmx shows a text as it is', page.textOf('#answer'), hostile);
  await page.click('#read-json');
  await eventually('and JSON',
    () => page.see(`JSON.parse(document.querySelector('#answer').textContent)`), hostile);
  await page.click('#read-comment');
  await eventually('HTML from others stays where it is',
    () => page.see(`[...document.querySelectorAll('#mine')].map(p => p.textContent)`),
    ['mine', 'a stranger']);
  // The link waits for an end of its request, so [see] would, too.
  await page.click('#file');
  await eventually('the browser saves a file', async () => browser.downloads, ['가.html']);
  await eventually('and nobody else was in the page',
    () => page.run(`[document.title, document.querySelectorAll('#stranger').length,
      location.pathname]`),
    ['Page', 0, '/files']);

  const leaving = await openFiles();
  await leaving.click('#away');
  await eventually('a redirect leads to another site',
    () => leaving.run(`[location.origin, document.querySelector('#login')?.textContent]`),
    [new URL(otherSite).origin, 'Log in']);
}

// The way back has to load the page. Otherwise the browser shows it as it was.
await withBrowser(['--disable-features=BackForwardCache'], async browser => {
  await shoppingList(browser);
  await headerFields(browser);
  await otherAnswers(browser);
});
