(* A chat whose messages go from browser to browser. The server only tells who is
   there, and passes on what the browsers need to find each other.

   dune exec examples/webrtc_chat/main.exe
   Then open http://127.0.0.1:8000/?name=ann, and the same for bob in another window. *)

let relay = Kirin.WebRTC.Signaling.create ~max_peers:8 ()

(* Everybody in the room gets it, so nobody may choose a long one. *)
let name = Kirin.Schema.(field ~default:"somebody" "name" (string ~max_length:40 ()))

(* Browsers in different networks need [~ice_servers] too. *)
let join =
  Kirin.validated_query name (fun name req ->
    Kirin.WebRTC.Signaling.join relay req
      ~room:(Kirin.param "room" req)
      ~about:(`Assoc [ ("name", `String name) ]))

let page =
  {html|<!doctype html>
<html lang="en">
<meta charset="utf-8">
<meta name="viewport" content="width=device-width">
<title>A chat from browser to browser</title>
<h1>A chat from browser to browser</h1>
<h2>Who is here</h2>
<ul id="names"></ul>
<h2>What they say</h2>
<ol id="texts"></ol>
<form>
  <input name="text" aria-label="Text" autocomplete="off" autofocus>
  <button>Say it</button>
</form>
<p id="note"></p>
<script type="module">
const name = new URLSearchParams(location.search).get('name') ?? 'somebody';
const peers = new Map();  // id -> { name, connection, channel }
let iceServers = [];

const address = new URL('/rooms/lobby', location.href);
address.protocol = address.protocol.replace('http', 'ws');
address.searchParams.set('name', name);
const server = new WebSocket(address);

const tell = (id, data) => server.send(JSON.stringify({ to: id, data }));

server.onmessage = ({ data }) => {
  const message = JSON.parse(data);
  switch (message.type) {
    case 'welcome':
      iceServers = message.iceServers;
      for (const { id, about } of message.peers) call(id, about);
      break;
    case 'joined':
      add(message.id, message.about);
      break;
    case 'left':
      peers.get(message.id).connection.close();
      peers.delete(message.id);
      show();
      break;
    case 'signal':
      hear(message.from, message.data);
      break;
  }
};

// The others are still connected, but nobody new can come.
server.onclose = ({ code, reason }) => {
  document.querySelector('#note').textContent = `The server has gone: ${code} ${reason}`;
};

function add(id, about) {
  const connection = new RTCPeerConnection({ iceServers });
  const peer = { name: about.name, connection };
  connection.onicecandidate = ({ candidate }) => { if (candidate) tell(id, { candidate }); };
  connection.ondatachannel = ({ channel }) => use(peer, channel);
  peers.set(id, peer);
  return peer;
}

// Whoever comes calls those who are there.
async function call(id, about) {
  const peer = add(id, about);
  use(peer, peer.connection.createDataChannel('chat'));
  await peer.connection.setLocalDescription();
  tell(id, { description: peer.connection.localDescription });
}

async function hear(id, { description, candidate }) {
  const { connection } = peers.get(id);
  if (candidate) await connection.addIceCandidate(candidate);
  if (description) {
    await connection.setRemoteDescription(description);
    if (description.type === 'offer') {
      await connection.setLocalDescription();
      tell(id, { description: connection.localDescription });
    }
  }
}

function use(peer, channel) {
  peer.channel = channel;
  channel.onopen = show;
  channel.onclose = show;
  channel.onmessage = ({ data }) => addText(peer.name, data);
}

const connected = () => [...peers.values()].filter(({ channel }) => channel?.readyState === 'open');

function item(text) {
  const item = document.createElement('li');
  item.textContent = text;
  return item;
}

function show() {
  document.querySelector('#names').replaceChildren(...connected().map(({ name }) => item(name)));
}

function addText(name, text) {
  document.querySelector('#texts').append(item(`${name}: ${text}`));
}

document.querySelector('form').onsubmit = event => {
  event.preventDefault();
  const { text } = event.target.elements;
  for (const { channel } of connected()) channel.send(text.value);
  addText(name, text.value);
  text.value = '';
};
</script>
|html}

let () =
  Kirin.start ?port:(Option.bind (Sys.getenv_opt "PORT") int_of_string_opt)
  @@ Kirin.logger
  @@ Kirin.router [ Kirin.get "/" (fun _ -> Kirin.html page); Kirin.get "/rooms/:room" join ]
