(** Songs played through Haiku's Media Kit, in the formats its decoders read.
    Decoding has a thread of its own, so sound waits for no fiber. Called in a
    program guitype runs, or another that has a [BApplication]. *)

type t
(** What plays, one song at a time. *)

type song = {
  title : string option;
  artist : string option;
  album : string option;
  duration : Mtime.Span.t;
  rate : int;  (** In samples a second. *)
  channels : int;
}

type error = [ `Sound of string ]

val error_to_string : error -> string

val create :
  sw:Eio.Switch.t ->
  net:_ Eio.Net.t ->
  mono_clock:_ Eio.Time.Mono.t ->
  web:Guitype_web.t ->
  t
(** Silent until a song is opened, and after [sw] ends. *)

type part = { from : int; until : int option }
(** Of a file, from a frame up to another or its end, of which a CD has 75 a
    second. *)

val open_ : t -> ?part:part -> string -> (song, [> error ]) result
(** [open_ t path] opens a song in place of the one before, which stops: it is
    paused at its start. On an error nothing is open. Silence that an encoder
    added is left out. *)

type station = {
  name : string option;  (** What it calls itself. *)
  kbps : int option;
  song : song;  (** Without a title, or an end. *)
}

val tune : t -> string -> (station, [> error ]) result
(** [tune t url] opens a radio station, as {!open_} does a song, at the address
    of its sound. The fiber waits while it is reached, which may take seconds,
    and cancelled it leaves what was open as it was. A station cut off is
    reached again, and one that cannot be ends as a song does. {!seek} is not
    for one. *)

val leave : t -> unit
(** Nothing is open: a station is no longer listened to. *)

val follow : t -> (string * part option) option -> unit
(** What plays when the song open ends, without a gap, in place of what was to.
    The fiber waits while it is opened, and if that fails the song ends as if
    none followed. *)

val read : ?part:part -> string -> (song, [> error ]) result
(** What a song is, unopened. Read on another thread: the fiber waits. *)

val play : t -> unit
val pause : t -> unit

val seek : t -> Mtime.Span.t -> unit
(** Goes on from there, playing or paused as it was. *)

val position : t -> Mtime.Span.t
(** How far into the song what is heard is. *)

val heard : t -> int -> float array * float array
(** The last so many samples heard at the left and at the right, from -1 to 1,
    equalized, whatever the levels: silence where there were none. *)

val set_levels : t -> left:float -> right:float -> unit
(** How loud each side is, from 0 to 1. *)

val equalize : t -> on:bool -> gain:float -> float list -> unit
(** How much louder, in decibels, the whole is and then each of ten bands, at
    60, 170, 310 and 600 hertz and 1, 3, 6, 12, 14 and 16 kilohertz: a band not
    given is as it is. Off, nothing is changed. *)

type followed = { path : string; part : part option; song : song }

type event =
  | Followed of followed  (** It ended, and what {!follow} said plays now. *)
  | Said of string  (** What a station says plays, as its server writes it. *)
  | Ended

val await : t -> event
(** Waits for a song to play to its end. Only one fiber waits at a time. *)
