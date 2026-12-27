// HTTP/2 and TLS between Kirin and programs of others: the test suite h2spec
// (https://github.com/summerwind/h2spec), Node, curl and OpenSSL. Needs Node 22, a curl
// that knows HTTP/2, OpenSSL 3, h2spec 2.6.0 and a build of the server:
//
//   dune build ./test/http2/server.exe
//   H2SPEC=path/to/h2spec node test/http2/check.mjs
import assert from 'node:assert/strict';
import { execFile, spawn } from 'node:child_process';
import { randomBytes } from 'node:crypto';
import { once } from 'node:events';
import { mkdtemp, readFile, rm, writeFile } from 'node:fs/promises';
import http2 from 'node:http2';
import net from 'node:net';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { createInterface } from 'node:readline';
import { after, before, test } from 'node:test';
import { setTimeout as sleep } from 'node:timers/promises';
import { fileURLToPath } from 'node:url';
import { promisify } from 'node:util';

const root = fileURLToPath(new URL('../..', import.meta.url));
const program = join(root, '_build/default/test/http2/server.exe');
const { NGHTTP2_CANCEL, NGHTTP2_NO_ERROR } = http2.constants;
const mega = 1_000_000;

let directory;
let server;
let ports;
let ca;

before(async () => {
  directory = await mkdtemp(join(tmpdir(), 'kirin-http2-'));
  server = spawn(program, [directory], { stdio: ['ignore', 'pipe', 'inherit'] });
  const [line] = await once(createInterface(server.stdout), 'line');
  const [, secure, plain] = line.match(/^TLS (\d+), plain (\d+)$/);
  ports = { secure, plain };
  ca = await readFile(join(directory, 'kirin-authority.pem'));
}, { timeout: 10_000 });

after(async () => {
  if (server.exitCode === null) server.kill('SIGKILL');
  await rm(directory, { recursive: true });
});

// -- h2spec -------------------------------------------------------------------

// RFC 7540 had priorities, and a stream that depends on itself was an error (section
// 5.3.1). RFC 9113 has taken them out: Kirin does not look at what a client says about
// them (section 5.3.2).
const priorities = [
  'http2/5.3.1 Sends HEADERS frame that depends on itself',
  'http2/5.3.1 Sends PRIORITY frame that depend on itself',
];

// Without TLS the port speaks HTTP/1.1 as well, so the client gets an answer in HTTP/1.1.
const anotherBeginning = 'http2/3.5 Sends invalid connection preface';

async function h2spec(port, expected, ...options) {
  const report = join(directory, `h2spec-${port}.xml`);
  const args = [
    '--strict', '--host', 'localhost', '--port', port, '--path', '/h2spec',
    '--junit-report', report,
  ];
  const output = await new Promise((resolve, reject) => {
    execFile(process.env.H2SPEC, [...args, ...options], (error, stdout) => {
      // It ends with 1 when a case has failed.
      if (error && error.code !== 1) reject(error); else resolve(stdout);
    });
  });
  const cases = [...(await readFile(report, 'utf8')).matchAll(
    /<testcase package="([^"]*)" classname="([^"]*)"[^>]*>([^]*?)<\/testcase>/g,
  )].map(([, section, name, result]) => ({ name: `${section} ${name}`, result }));
  const failed = cases.filter(({ result }) => /<(failure|error)>/.test(result));
  const skipped = cases.filter(({ result }) => /<skipped>/.test(result));
  assert(cases.length > 140, `only ${cases.length} cases: ${output}`);
  assert.deepEqual(skipped, []);
  assert.deepEqual(failed.map(({ name }) => name).sort(), expected, output);
}

test('h2spec with TLS', { timeout: 120_000 }, () =>
  h2spec(ports.secure, priorities, '--tls', '--insecure'));

test('h2spec without TLS', { timeout: 120_000 }, () =>
  h2spec(ports.plain, [anotherBeginning, ...priorities]));

test('without TLS, another beginning is HTTP/1.1', { timeout: 20_000 }, async () => {
  const socket = net.connect(ports.plain, 'localhost');
  // The text that h2spec sends.
  socket.write('INVALID CONNECTION PREFACE\r\n\r\n');
  let answer = '';
  for await (const piece of socket) answer += piece;
  assert.match(answer, /^HTTP\/1\.1 400 /);
});

// -- Node ---------------------------------------------------------------------

async function connect(options) {
  const session = http2.connect(`https://localhost:${ports.secure}`, { ca, ...options });
  await once(session, 'connect');
  return session;
}

// The status, the header fields and the body of the answer.
async function answer(stream) {
  const [{ ':status': status, ...headers }] = await once(stream, 'response');
  const pieces = [];
  for await (const piece of stream) pieces.push(piece);
  return { status, headers, body: Buffer.concat(pieces) };
}

const get = (session, path) => answer(session.request({ ':path': path }));

function post(session, path, body, headers) {
  const stream = session.request({ ':method': 'POST', ':path': path, ...headers });
  stream.end(body);
  return answer(stream);
}

// [name] with a connection of its own.
function withNode(name, fn, options) {
  test(`Node: ${name}`, { timeout: 20_000 }, async () => {
    const session = await connect(options);
    try {
      await fn(session);
    } finally {
      session.destroy();
    }
  });
}

withNode('a page', async session => {
  assert.equal(session.alpnProtocol, 'h2');
  const { status, headers, body } = await get(session, '/');
  assert.equal(status, 200);
  assert.equal(headers['content-length'], '12');
  assert.equal(body.toString(), 'hello, world');
});

withNode('what the request says', async session => {
  const header = async (name, headers) =>
    (await answer(session.request({ ':path': `/header/${name}`, ...headers }))).body.toString();
  assert.equal(await header('host'), `localhost:${ports.secure}`);
  // They arrive as two fields (RFC 9113, section 8.2.3).
  assert.equal(await header('cookie', { cookie: ['a=1', 'b=2'] }), 'a=1; b=2');
});

withNode('no body', async session => {
  const { status, headers, body } =
    await answer(session.request({ ':method': 'HEAD', ':path': '/long/1000' }));
  assert.equal(status, 200);
  assert.equal(headers['content-length'], '1000');
  assert.equal(body.length, 0);
  assert.equal((await get(session, '/nowhere')).status, 404);
});

// These have handlers in the domain of the connection, and in that of Kirin.Owner.
for (const [where, prefix] of [['', ''], [' at the owner', '/owner']]) {
  // Kirin allows 100 at a time.
  withNode(`300 requests at once${where}`, async session => {
    const numbers = Array.from({ length: 300 }, (_, i) => String(i));
    const answers = await Promise.all(numbers.map(n => get(session, `${prefix}/number/${n}`)));
    assert.deepEqual(answers.map(({ body }) => body.toString()), numbers);
  });

  withNode(`ten bodies at once, there and back${where}`, async session => {
    const bodies = Array.from({ length: 10 }, () => randomBytes(3 * mega));
    const answers = await Promise.all(bodies.map(body => post(session, `${prefix}/echo`, body)));
    answers.forEach(({ body }, i) => assert(body.equals(bodies[i])));
  });

  withNode(`a client that takes little at a time${where}`, async session => {
    const { body } = await get(session, `${prefix}/long/100000`);
    assert.equal(body.length, 100_000);
  }, { settings: { initialWindowSize: 1000 } });

  withNode(`one of two responses is not wanted any more${where}`, async session => {
    const unwanted = session.request({ ':path': `${prefix}/long/${100 * mega}` });
    await once(unwanted, 'data');
    const wanted = get(session, `${prefix}/long/${3 * mega}`);
    unwanted.close(NGHTTP2_CANCEL);
    assert.equal((await wanted).body.length, 3 * mega);
  });

  withNode(`events, until the client has enough${where}`, async session => {
    const events = session.request({ ':path': `${prefix}/events` });
    let text = '';
    events.on('data', piece => { text += piece; });
    while (!text.includes('data: 3\n')) await once(events, 'data');
    events.close(NGHTTP2_CANCEL);
    assert.match(text, /^data: 1\n\ndata: 2\n\ndata: 3\n/);
    while ((await get(session, '/listeners')).body.toString() !== '0') await sleep(10);
  });
}

// One of the streams of a connection waits for the owner, and the others do not.
withNode('an owner that computes', async session => {
  let hasEnded = false;
  const computed = get(session, '/owner/compute').then(answer => { hasEnded = true; return answer; });
  const waits = get(session, '/owner/number/1');
  assert.equal((await get(session, '/number/2')).body.toString(), '2');
  assert(!hasEnded, 'the connection has waited for the owner');
  assert.equal((await computed).body.toString(), 'done');
  assert.equal((await waits).body.toString(), '1');
});

withNode('a body with trailers', async session => {
  const stream =
    session.request({ ':method': 'POST', ':path': '/echo' }, { waitForTrailers: true });
  stream.on('wantTrailers', () => stream.sendTrailers({ 'x-checksum': '1' }));
  stream.end('hello');
  assert.equal((await answer(stream)).body.toString(), 'hello');
});

withNode('a ping', session => promisify(session.ping.bind(session))());

// -- curl ---------------------------------------------------------------------

async function curl(...args) {
  const { stdout } = await promisify(execFile)(
    'curl', ['--silent', '--show-error', '--write-out', ' %{http_version} %{http_code}', ...args]);
  return stdout;
}

const curlSecure = (path, ...args) =>
  curl('--cacert', join(directory, 'kirin-authority.pem'), ...args,
    `https://localhost:${ports.secure}${path}`);

const curlPlain = (path, ...args) => curl(...args, `http://localhost:${ports.plain}${path}`);

test('curl with TLS', { timeout: 20_000 }, async () => {
  assert.equal(await curlSecure('/', '--http2'), 'hello, world 2 200');
  assert.equal(await curlSecure('/', '--http1.1'), 'hello, world 1.1 200');
});

test('curl without TLS', { timeout: 20_000 }, async () => {
  assert.equal(await curlPlain('/', '--http2-prior-knowledge'), 'hello, world 2 200');
  assert.equal(await curlPlain('/', '--http1.1'), 'hello, world 1.1 200');
  // It asks whether the server wants to change to HTTP/2, which RFC 9113 has taken out.
  assert.equal(await curlPlain('/', '--http2'), 'hello, world 1.1 200');
});

test('curl sends a file', { timeout: 20_000 }, async () => {
  const [sent, received] = ['sent', 'received'].map(name => join(directory, name));
  const body = randomBytes(5 * mega);
  await writeFile(sent, body);
  assert.equal(
    await curlSecure('/echo', '--http2', '--data-binary', `@${sent}`, '--output', received),
    ' 2 200');
  assert(body.equals(await readFile(received)));
});

// -- OpenSSL ------------------------------------------------------------------

async function portOf(server) {
  for await (const line of createInterface(server.stdout)) {
    const [, port] = line.match(/^ACCEPT .*:(\d+)$/) ?? [];
    if (port) return port;
  }
  throw new Error('the server has not begun');
}

// A client that has a ticket of another server under the same name sends its request
// together with the hello, for that server to read. Kirin cannot do that and gets the
// request again (RFC 8446, section 4.2.10).
test('OpenSSL: a request in the first message', { timeout: 20_000 }, async () => {
  const file = name => join(directory, name);
  const programs = [];
  const openssl = (...args) => {
    const program = spawn('openssl', args, { stdio: ['pipe', 'pipe', 'ignore'] });
    programs.push(program);
    return program;
  };
  try {
    const other = openssl('s_server', '-accept', '0', '-tls1_3', '-early_data',
      '-cert', file('kirin-certificate.pem'), '-key', file('kirin-key.pem'));
    const session = file('session.pem');
    openssl('s_client', '-connect', `localhost:${await portOf(other)}`, '-tls1_3',
      '-sess_out', session).stdout.resume();
    const ticket = () => readFile(session, 'utf8').catch(() => '');
    while (!(await ticket()).endsWith('-----END SSL SESSION PARAMETERS-----\n')) await sleep(10);

    const request = 'GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n';
    await writeFile(file('request'), request);
    const client = openssl('s_client', '-connect', `localhost:${ports.secure}`, '-tls1_3',
      '-sess_in', session, '-early_data', file('request'), '-ign_eof');
    client.stdin.end(request);
    let said = '';
    for await (const piece of client.stdout) said += piece;
    assert.match(said, /^Early data was rejected$/m);
    assert.equal(said.match(/^HTTP\/1\.1 200 OK/gm)?.length, 1, said);
    assert.match(said, /hello, world/);
  } finally {
    for (const program of programs) program.kill();
  }
});

// -- The end ------------------------------------------------------------------

test('a server that stops finishes what it has begun', { timeout: 20_000 }, async () => {
  const session = await connect();
  const slow = get(session, '/slow');
  await get(session, '/');
  const goaway = once(session, 'goaway');
  const closed = once(session, 'close');
  const exit = once(server, 'exit');
  server.kill('SIGTERM');
  assert.equal((await goaway)[0], NGHTTP2_NO_ERROR);
  assert.equal((await slow).body.toString(), 'done');
  await closed;
  assert.deepEqual(await exit, [0, null]);
});
