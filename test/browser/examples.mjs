// Pages of the examples in a browser. Needs Node 22, Chrome and a build of the examples:
//
//   dune build ./examples/webrtc_chat/main.exe ./examples/api/main.exe
//   node test/browser/examples.mjs
//
// CHROME is the name or the path of the browser (default: google-chrome).
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as sleep } from 'node:timers/promises';
import { fileURLToPath } from 'node:url';
import { isDeepStrictEqual } from 'node:util';

const root = fileURLToPath(new URL('../..', import.meta.url));
const patience = 15_000;  // for each thing that has to happen, in ms

const programs = [];

// Starts a program and waits until it has printed [pattern], with the URL in it.
async function start(command, args, { env, says: pattern }) {
  const program = spawn(command, args, { env: { ...process.env, ...env } });
  let output = '';
  const url = await new Promise((resolve, reject) => {
    const giveUp = why => reject(new Error(`${command} ${why}: ${output}`));
    const read = data => {
      output += data;
      const match = output.match(pattern);
      if (match) resolve(match[1]);
    };
    program.on('spawn', () => programs.push(program));
    program.on('error', reject);
    program.on('exit', code => giveUp(`has ended with ${code}`));
    program.stdout.on('data', read);
    program.stderr.on('data', read);
    setTimeout(giveUp, patience, `does not say ${pattern}`).unref();
  });
  return { program, url };
}

const example = name =>
  start(join(root, `_build/default/examples/${name}/main.exe`), [], {
    env: { PORT: '0' },
    says: /running on (http:[^\s"]+)/,
  });

// https://chromedevtools.github.io/devtools-protocol/
async function devtools(url) {
  const socket = new WebSocket(url);
  await once(socket, 'open');
  const waiting = new Map();
  const errors = [];
  let last = 0;
  socket.onmessage = ({ data }) => {
    const { id, method, params, result, error } = JSON.parse(data);
    if (method === 'Runtime.exceptionThrown') errors.push(params.exceptionDetails);
    // What a Content-Security-Policy or the hash of a file has kept out.
    if (method === 'Log.entryAdded' && params.entry.source === 'security') errors.push(params.entry);
    if (id === undefined) return;
    const { resolve, reject } = waiting.get(id);
    waiting.delete(id);
    if (error) reject(new Error(error.message)); else resolve(result);
  };
  const send = (method, params = {}, sessionId) =>
    new Promise((resolve, reject) => {
      waiting.set(++last, { resolve, reject });
      socket.send(JSON.stringify({ id: last, method, params, sessionId }));
    });
  return { send, errors };
}

// Opens pages that share nothing with those of another call, such as cookies.
async function pagesOf(browser) {
  const { browserContextId } = await browser.send('Target.createBrowserContext');
  return async url => {
    const { targetId } = await browser.send('Target.createTarget', { url, browserContextId });
    const { sessionId } = await browser.send('Target.attachToTarget', { targetId, flatten: true });
    await browser.send('Runtime.enable', {}, sessionId);
    await browser.send('Log.enable', {}, sessionId);
    const run = async expression => {
      const { result, exceptionDetails } =
        await browser.send('Runtime.evaluate', { expression, returnByValue: true }, sessionId);
      if (exceptionDetails) throw new Error(JSON.stringify(exceptionDetails));
      return result.value;
    };
    return { run, close: () => browser.send('Target.closeTarget', { targetId }) };
  };
}

async function eventually(what, read, expected) {
  const end = Date.now() + patience;
  let value = await read();
  while (!isDeepStrictEqual(value, expected) && Date.now() < end) {
    await sleep(50);
    value = await read();
  }
  assert.deepEqual(value, expected, `${what}: ${JSON.stringify(value)}`);
  console.log(`ok: ${what}`);
}

// Three pages find each other through the server, talk without it, and go on when it has
// gone.
async function webrtcChat(browser) {
  const server = await example('webrtc_chat');
  const open = await pagesOf(browser);
  const visit = async name => {
    const { run, close } = await open(`${server.url}/?name=${name}`);
    const list = id => run(`[...document.querySelectorAll('#${id} li')].map(li => li.textContent)`);
    return {
      names: async () => (await list('names')).sort(),
      texts: () => list('texts'),
      say: text => run(`{
        const form = document.querySelector('form');
        form.elements.text.value = ${JSON.stringify(text)};
        form.requestSubmit();
      }`),
      close,
    };
  };
  const ann = await visit('ann');
  const bob = await visit('bob');
  const eve = await visit('eve');
  await eventually('ann is connected', ann.names, ['bob', 'eve']);
  await eventually('bob is connected', bob.names, ['ann', 'eve']);
  await eventually('eve is connected', eve.names, ['ann', 'bob']);

  await bob.say('hello');
  await eventually('ann hears bob', ann.texts, ['bob: hello']);
  await eventually('eve hears bob', eve.texts, ['bob: hello']);

  await bob.close();
  await eventually('ann sees that bob has gone', ann.names, ['eve']);
  await eventually('eve sees that bob has gone', eve.names, ['ann']);

  server.program.kill('SIGTERM');
  assert.deepEqual(await once(server.program, 'exit'), [0, null]);
  await ann.say('still here');
  await eventually('they need no server any more', eve.texts, ['bob: hello', 'ann: still here']);
}

// The page for people shows every route of the document, and its Content-Security-Policy
// keeps out nothing that the viewer needs. docs/API.md has the same page.
async function apiPage(browser) {
  const { url } = await example('api');
  const { run } = await (await pagesOf(browser))(url);
  const routes = () => run(`[...document.querySelectorAll('.opblock')].map(({ id }) => id).sort()`);
  await eventually('the viewer shows the routes', routes, [
    'operations-default-delete_tasks_by_id',
    'operations-default-get_tasks',
    'operations-default-get_tasks_by_id',
    'operations-default-patch_tasks_by_id',
    'operations-default-post_tasks',
  ]);
  assert.deepEqual(browser.errors, []);

  // Otherwise the line above would say nothing.
  await run(`{ new Image().src = 'https://example.com/picture.png'; }`);
  const keptOut = () => browser.errors.splice(0).map(({ source }) => source);
  await eventually('the policy keeps out what it does not name', keptOut, ['security']);
}

const profile = await mkdtemp(join(tmpdir(), 'kirin-browser-'));
try {
  const chrome = await start(
    process.env.CHROME ?? 'google-chrome',
    [
      '--headless=new', '--no-first-run', '--remote-debugging-port=0', `--user-data-dir=${profile}`,
      // The names that hide the addresses of the machine need multicast.
      '--disable-features=WebRtcHideLocalIpsWithMdns',
      'about:blank',
    ],
    { says: /DevTools listening on (ws:\S+)/ },
  );

  const browser = await devtools(chrome.url);
  for (const scenario of [webrtcChat, apiPage]) {
    await scenario(browser);
    assert.deepEqual(browser.errors, []);
  }
} finally {
  for (const program of programs) {
    if (program.exitCode === null && program.signalCode === null) {
      program.kill();
      await once(program, 'exit');
    }
  }
  await rm(profile, { recursive: true, force: true, maxRetries: 5 });
}
