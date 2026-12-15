(** A radio station: sound that comes over HTTP without an end, reached again
    when it is cut off. *)

module Titles = Titles

type listener = {
  named : string -> unit;  (** What the station calls itself. *)
  kbps : int -> unit;
  sound : string -> bool;
      (** As it comes, the fiber waiting while there is enough of it; false once
          no more is wanted. *)
  says : string -> unit;  (** What plays, as the station writes it. *)
}

val listen :
  Guitype_web.t ->
  net:_ Eio.Net.t ->
  mono_clock:_ Eio.Time.Mono.t ->
  listener ->
  string ->
  string
(** [listen web ~net ~mono_clock listener url] until no more is wanted or there
    is no more: why, in a sentence. *)
