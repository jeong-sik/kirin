// The page of examples/api shows every route of its document, and its Content-Security-Policy
// keeps out nothing that the viewer needs. docs/API.md has the same page.
//
//   dune build ./examples/api/main.exe
//   node test/browser/api.mjs
import assert from 'node:assert/strict';
import { eventually, startServer, withBrowser } from './browser.mjs';

await withBrowser([], async ({ open, errors }) => {
  const { url } = await startServer('examples/api/main.exe');
  const { run } = await open(url);
  const routes = () => run(`[...document.querySelectorAll('.opblock')].map(({ id }) => id).sort()`);
  await eventually('the viewer shows the routes', routes, [
    'operations-default-delete_tasks_by_id',
    'operations-default-get_tasks',
    'operations-default-get_tasks_by_id',
    'operations-default-patch_tasks_by_id',
    'operations-default-post_tasks',
  ]);
  assert.deepEqual(errors, []);

  // Otherwise the line above would say nothing.
  await run(`{ new Image().src = 'https://example.com/picture.png'; }`);
  const keptOut = async () => errors.splice(0).map(({ source }) => source);
  await eventually('the policy keeps out what it does not name', keptOut, ['security']);
});
