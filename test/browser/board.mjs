// Two pages of examples/board. What somebody does on one of them, the other one shows.
//
//   dune build ./examples/board/main.exe
//   node test/browser/board.mjs
import { eventually, startServer, withBrowser } from './browser.mjs';

await withBrowser([], async ({ open }) => {
  const { url } = await startServer('examples/board/main.exe', { DATABASE: 'sqlite3::memory:' });
  const send = ({ run }, form, name, value) => run(`{
    const form = document.querySelector('${form}');
    form.elements.${name}.value = ${JSON.stringify(value)};
    form.requestSubmit();
  }`);
  const heading = ({ run }) => () => run(`document.querySelector('h1').textContent`);
  const tasks = ({ run }) => () => run(`[...document.querySelectorAll('#tasks li')]
    .map(({ firstChild }) => firstChild.nodeName + ' ' + firstChild.textContent.trim())`);
  const typed = ({ run }) => () => run(`document.querySelector('[name=text]').value`);

  const first = await open(url);
  await eventually('a stranger is asked who it is', heading(first), 'Who are you?');
  await send(first, 'form', 'name', 'Ann');
  await eventually('and is on the board then', heading(first), 'Board');

  const second = await open(url);
  await eventually('the second page is there', tasks(second), []);
  await second.run(`document.querySelector('[name=text]').value = 'Feed the'`);
  await send(first, 'form[action="/tasks"]', 'text', 'Water the plants');
  await eventually('a task is on the page', tasks(first), ['#text Water the plants (Ann)']);
  await eventually('and on the other one', tasks(second), ['#text Water the plants (Ann)']);
  await eventually('where somebody can go on writing', typed(second), 'Feed the');

  await first.run(`document.querySelector('form[action="/tasks/done"]').requestSubmit()`);
  await eventually('the other page also sees that it is done', tasks(second), ['S Water the plants']);

  // The second change comes while the page asks because of the first one. The answer to that
  // question may be too old for it.
  await second.run(`{
    window.story = [];
    const tell = (type, what) =>
      document.body.addEventListener(type, () => story.push(what), { capture: true });
    tell('changed', 'a change');
    tell('htmx:beforeRequest', 'a question');
    htmx.trigger('#tasks', 'changed');
    htmx.trigger('#tasks', 'changed');
  }`);
  await eventually('after the last change, the page asks', () => second.run('story.at(-1)'), 'a question');
});
