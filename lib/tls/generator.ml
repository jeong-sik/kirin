(* Keys need random numbers. This generator asks the operating system each time, so
   several domains may use it. An application that has chosen another one keeps
   it.

   A module of a library is part of a program only when something calls it. So
   whoever makes keys calls this, and does not rely on another module. *)
let choose () =
  match Mirage_crypto_rng.default_generator () with
  | (_ : Mirage_crypto_rng.g) -> ()
  | exception Mirage_crypto_rng.No_default_generator -> Mirage_crypto_rng_unix.use_default ()
