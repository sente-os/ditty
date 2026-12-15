type handle = nativeint

type song = {
  title : string option;
  artist : string option;
  album : string option;
  duration : Mtime.Span.t;
  rate : int;
  channels : int;
}

type part = { from : int; until : int option }
type followed = { path : string; part : part option; song : song }

type t = {
  handle : handle;
  listen : Radio.listener -> string -> string;
  sw : Eio.Switch.t;
  happened : Unix.file_descr;
  mutable number : int; (* Of what was last asked to follow. *)
  mutable following : (int * followed) option;
}

type error = [ `Sound of string ]

let error_to_string (`Sound why) = why

external create_ : Unix.file_descr -> handle = "media_kit_create"
external close_ : handle -> unit = "media_kit_close"

(* What is wanted of a file: how many samples to skip and how many to take, as
   gapless.ml says, and from which of a CD's frames to which, -1 for the end. *)
type wanted = int * int * int * int

(* A title, an artist and an album, each "" when not known, a length in
   microseconds, a rate and how many channels. *)
type described = string * string * string * int * int * int

external open__ : handle -> string -> wanted -> (described, string) result
  = "media_kit_open"

external expect_ : handle -> int -> unit = "media_kit_expect"

external follow_ :
  handle -> int -> string -> wanted -> (described, string) result
  = "media_kit_follow"

external read_ : string -> wanted -> (described, string) result
  = "media_kit_read"

external equalize_ : handle -> bool -> float -> float list -> unit
  = "media_kit_equalize"

external play_ : handle -> unit = "media_kit_play"
external pause_ : handle -> unit = "media_kit_pause"
external seek_ : handle -> int -> unit = "media_kit_seek"
external position_ : handle -> int = "media_kit_position"
external levels_ : handle -> float -> float -> unit = "media_kit_levels"
external heard_ : handle -> int -> float array * float array = "media_kit_heard"
external happened_ : handle -> int * string = "media_kit_happened"
external leave_ : handle -> unit = "media_kit_leave"

type station_handle = nativeint

(* What has come of it, shared with the station that reads it. *)
type stream = nativeint

external stream_ : unit -> stream = "media_kit_stream"
external append_ : stream -> string -> bool = "media_kit_stream_append"
external say_ : stream -> string -> unit = "media_kit_stream_say"
external finish_ : stream -> string -> unit = "media_kit_stream_finish"
external stop_stream_ : stream -> unit = "media_kit_stream_stop"
external drop_stream_ : stream -> unit = "media_kit_stream_drop"
external station_ : stream -> station_handle = "media_kit_station"
external connect_ : station_handle -> string = "media_kit_station_connect"
external stop_ : station_handle -> unit = "media_kit_station_stop"
external drop_ : station_handle -> unit = "media_kit_station_drop"

(* Why not, a rate and how many channels. *)
external tune_ : handle -> station_handle -> string * int * int
  = "media_kit_tune"

let span microseconds =
  Mtime.Span.of_uint64_ns
    (Int64.mul (Int64.of_int (Int.max 0 microseconds)) 1000L)

let create ~sw ~net ~mono_clock ~web =
  let happened, signal = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock signal;
  let handle = create_ signal in
  Eio.Switch.on_release sw (fun () ->
      close_ handle;
      Unix.close signal;
      Unix.close happened);
  {
    handle;
    listen = Radio.listen web ~net ~mono_clock;
    sw;
    happened;
    number = 0;
    following = None;
  }

let known text = if String.equal text "" then None else Some text

let is_ogg path =
  List.exists
    (String.equal (String.lowercase_ascii (Filename.extension path)))
    [ ".ogg"; ".oga"; ".opus" ]

(* Where a file's first tags are, its pictures after them. *)
let header = 64 * 1024

let start path =
  match
    In_channel.with_open_bin path (fun file ->
        let buffer = Bytes.create header in
        let n = In_channel.input file buffer 0 header in
        Bytes.sub_string buffer 0 n)
  with
  | exception Sys_error _ -> ""
  | data -> data

let described path = function
  | Error why -> Error (`Sound why)
  | Ok (title, artist, album, length, rate, channels) ->
      let tags = if is_ogg path then Ogg_tags.read (start path) else [] in
      let or_tag text name =
        match known text with
        | Some _ as known -> known
        | None -> List.assoc_opt name tags
      in
      Ok
        {
          title = or_tag title "TITLE";
          artist = or_tag artist "ARTIST";
          album = or_tag album "ALBUM";
          duration = span length;
          rate;
          channels;
        }

let wanted path part =
  let { Gapless.skip; count } = Gapless.read path in
  let first, last =
    match part with
    | None -> (0, -1)
    | Some { from; until } -> (from, Option.value until ~default:(-1))
  in
  (skip, Option.value count ~default:(-1), first, last)

let open_ t ?part path =
  described path (open__ t.handle path (wanted path part))

let leave t = leave_ t.handle

type station = { name : string option; kbps : int option; song : song }

(* Into the stream until the station that reads it is gone. A system thread
   runs to its end whatever becomes of its fiber, so one that waits for room is
   told to end. *)
let fetch t stream listener url =
  Eio.Fiber.fork_daemon ~sw:t.sw (fun () ->
      Fun.protect
        ~finally:(fun () -> drop_stream_ stream)
        (fun () ->
          let over = ref false in
          Eio.Fiber.first
            (fun () ->
              finish_ stream (t.listen listener url);
              over := true)
            (fun () ->
              Fun.protect Eio.Fiber.await_cancel ~finally:(fun () ->
                  if not !over then stop_stream_ stream)));
      `Stop_daemon)

let tune t url =
  let stream = stream_ () in
  let station = station_ stream in
  let name = ref "" and kbps = ref 0 in
  fetch t stream
    {
      named = (fun said -> name := said);
      kbps = (fun said -> kbps := said);
      sound =
        (fun sound ->
          Eio_unix.run_in_systhread (fun () -> append_ stream sound));
      says = say_ stream;
    }
    url;
  (* A system thread runs to its end whatever becomes of its fiber, so it is
     told to end. *)
  let connected = ref false in
  let why =
    match
      let why =
        Eio.Fiber.first
          (fun () ->
            let why = Eio_unix.run_in_systhread (fun () -> connect_ station) in
            connected := true;
            why)
          (fun () ->
            Fun.protect Eio.Fiber.await_cancel ~finally:(fun () ->
                if not !connected then stop_ station))
      in
      Eio.Fiber.check ();
      why
    with
    | why -> why
    | exception (Eio.Cancel.Cancelled _ as e) ->
        drop_ station;
        raise e
  in
  match why with
  | "" -> (
      match tune_ t.handle station with
      | "", rate, channels ->
          Ok
            {
              name = known (Text.utf_8 !name);
              kbps = (if !kbps > 0 then Some !kbps else None);
              song =
                {
                  title = None;
                  artist = None;
                  album = None;
                  duration = Mtime.Span.zero;
                  rate;
                  channels;
                };
            }
      | why, _, _ -> Error (`Sound why))
  | why ->
      drop_ station;
      Error (`Sound why)

let read ?part path =
  described path
    (Eio_unix.run_in_systhread (fun () -> read_ path (wanted path part)))

let follow t next =
  t.number <- t.number + 1;
  expect_ t.handle t.number;
  let number = t.number in
  Option.iter
    (fun (path, part) ->
      match
        described path
          (Eio_unix.run_in_systhread (fun () ->
               follow_ t.handle number path (wanted path part)))
      with
      | Ok song ->
          if t.number = number then
            t.following <- Some (number, { path; part; song })
      (* It says why when it is opened. *)
      | Error (`Sound _) -> ())
    next

let play t = play_ t.handle
let pause t = pause_ t.handle

let seek t place =
  let microseconds = Int64.div (Mtime.Span.to_uint64_ns place) 1000L in
  seek_ t.handle (Int64.to_int microseconds)

let position t = span (position_ t.handle)
let set_levels t ~left ~right = levels_ t.handle left right
let heard t count = heard_ t.handle (Int.max 0 count)
let equalize t ~on ~gain bands = equalize_ t.handle on gain bands

type event = Followed of followed | Said of string | Ended

let rec await t =
  match (happened_ t.handle, t.following) with
  | (0, _), _ ->
      Eio_unix.await_readable t.happened;
      let buffer = Bytes.create 16 in
      ignore (Unix.read t.happened buffer 0 (Bytes.length buffer) : int);
      await t
  | (-1, _), _ -> Ended
  | (-2, said), _ -> Said (Text.utf_8 said)
  | (number, _), Some (known, followed) when number = known -> Followed followed
  | _, _ -> await t
