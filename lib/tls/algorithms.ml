let aes =
  [
    `AES_128_GCM_SHA256;
    `AES_256_GCM_SHA384;
    `ECDHE_ECDSA_WITH_AES_128_GCM_SHA256;
    `ECDHE_RSA_WITH_AES_128_GCM_SHA256;
    `ECDHE_ECDSA_WITH_AES_256_GCM_SHA384;
    `ECDHE_RSA_WITH_AES_256_GCM_SHA384;
  ]

let chacha20 =
  [
    `CHACHA20_POLY1305_SHA256;
    `ECDHE_ECDSA_WITH_CHACHA20_POLY1305_SHA256;
    `ECDHE_RSA_WITH_CHACHA20_POLY1305_SHA256;
  ]

(* Without instructions of the processor for GHASH, mirage-crypto makes a large table for
   each key of AES-GCM, and a connection has four keys. It has no code with such
   instructions for arm64: on an M3 Max, to accept a connection took 4.6 ms with AES and
   0.3 ms with ChaCha20. *)
let ciphers : Tls.Ciphersuite.ciphersuite list =
  if List.mem `GHASH Mirage_crypto.accelerated then aes @ chacha20 else chacha20 @ aes

let groups : Tls.Core.group list = [ `X25519; `P256; `P384 ]
