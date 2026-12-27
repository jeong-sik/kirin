// Three pages of examples/webrtc_chat find each other through the server, talk
// without it, and go on when it has gone.
//
//   dune build ./examples/webrtc_chat/main.exe
//   node test/browser/webrtc_chat.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { eventually, startServer, withBrowser } from './browser.mjs';

// The names that hide the addresses of the machine need multicast.
const flags = ['--disable-features=WebRtcHideLocalIpsWithMdns'];

await withBrowser(flags, async browser => {
  const server = await startServer('examples/webrtc_chat/main.exe');
  const visit = async name => {
    const { run, close } = await browser.open(`${server.url}/?name=${name}`);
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
});
