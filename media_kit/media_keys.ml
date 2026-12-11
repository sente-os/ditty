type handle = nativeint
type t = { handle : handle; readable : Unix.file_descr }

(* As MediaKeys.h orders them. *)
type key = Toggle | Play | Pause | Stop | Next | Previous

external create_ : Unix.file_descr -> handle = "media_kit_keys_create"
external close_ : handle -> unit = "media_kit_keys_close"
external set_playing_ : handle -> bool -> unit = "media_kit_keys_playing"
external pressed_ : handle -> key option = "media_kit_keys_pressed"

let create ~sw =
  let readable, signal = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock signal;
  let handle = create_ signal in
  Eio.Switch.on_release sw (fun () ->
      close_ handle;
      Unix.close signal;
      Unix.close readable);
  { handle; readable }

let set_playing t playing = set_playing_ t.handle playing

let rec await t =
  match pressed_ t.handle with
  | Some key -> key
  | None ->
      Eio_unix.await_readable t.readable;
      let buffer = Bytes.create 16 in
      ignore (Unix.read t.readable buffer 0 (Bytes.length buffer) : int);
      await t
