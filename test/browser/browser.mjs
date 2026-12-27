// Programs and pages for the tests beside this file. They need Node 22, Chrome and a
// build of the servers that they start. CHROME is the name or the path of the browser
// (default: google-chrome).
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as sleep } from 'node:timers/promises';
import { fileURLToPath } from 'node:url';
import { isDeepStrictEqual } from 'node:util';

const build = fileURLToPath(new URL('../../_build/default', import.meta.url));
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

// A server of this repository, such as examples/webrtc_chat/main.exe.
export const startServer = (path, env = {}) =>
  start(join(build, path), [], { env: { PORT: '0', ...env }, says: /running on (http:[^\s"]+)/ });

// https://chromedevtools.github.io/devtools-protocol/
async function devtools(url) {
  const socket = new WebSocket(url);
  await once(socket, 'open');
  const waiting = new Map();
  const errors = [];
  const downloads = [];
  let last = 0;
  socket.onmessage = ({ data }) => {
    const { id, method, params, result, error } = JSON.parse(data);
    if (method === 'Runtime.exceptionThrown') errors.push(params.exceptionDetails);
    // What a Content-Security-Policy or the hash of a file has kept out.
    if (method === 'Log.entryAdded' && params.entry.source === 'security') errors.push(params.entry);
    if (method === 'Browser.downloadWillBegin') downloads.push(params.suggestedFilename);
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
  return { send, errors, downloads };
}

// A page in a tab of its own. [run] gives the value of an expression there.
async function open(browser, url) {
  const { targetId } = await browser.send('Target.createTarget', { url });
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
}

// While a page is loading there may be nothing to read. That is not the value, either.
export async function eventually(what, read, expected) {
  const end = Date.now() + patience;
  const attempt = () => read().catch(error => `${error}`);
  let value = await attempt();
  while (!isDeepStrictEqual(value, expected) && Date.now() < end) {
    await sleep(50);
    value = await attempt();
  }
  assert.deepEqual(value, expected, `${what}: ${JSON.stringify(value)}`);
  console.log(`ok: ${what}`);
}

// Runs [test] with a browser, and stops all programs after it. [errors] has the scripts that
// have failed on a page, and what the browser has kept out. It has to be empty in the end.
// [downloads] has the names of the files that the browser has saved.
export async function withBrowser(flags, test) {
  const profile = await mkdtemp(join(tmpdir(), 'kirin-browser-'));
  try {
    const chrome = await start(
      process.env.CHROME ?? 'google-chrome',
      [
        '--headless=new', '--no-first-run', '--remote-debugging-port=0',
        `--user-data-dir=${profile}`, ...flags, 'about:blank',
      ],
      { says: /DevTools listening on (ws:\S+)/ },
    );
    const browser = await devtools(chrome.url);
    await browser.send('Browser.setDownloadBehavior',
      { behavior: 'allow', downloadPath: profile, eventsEnabled: true });
    const { downloads, errors } = browser;
    await test({ open: url => open(browser, url), downloads, errors });
    assert.deepEqual(errors, []);
  } finally {
    for (const program of programs) {
      if (program.exitCode === null && program.signalCode === null) {
        program.kill();
        await once(program, 'exit');
      }
    }
    await rm(profile, { recursive: true, force: true, maxRetries: 5 });
  }
}
