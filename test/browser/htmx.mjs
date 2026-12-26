// examples/shopping_list with htmx and without it, and what htmx makes of the header
// fields that kirin_htmx writes.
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

// The way back has to load the page. Otherwise the browser shows it as it was.
await withBrowser(['--disable-features=BackForwardCache'], async browser => {
  await shoppingList(browser);
  await headerFields(browser);
});
