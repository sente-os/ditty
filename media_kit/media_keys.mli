(** The keyboard's media keys, whatever program is in front. The system gives
    each to a program that plays, or else to the one in front, or else to the
    last one started, of those that take them. *)

type t
type key = Toggle | Play | Pause | Stop | Next | Previous

val create : sw:Eio.Switch.t -> t
(** Takes them until [sw] ends, inside [Guitype.App.main] alone: once a program.
*)

val set_playing : t -> bool -> unit
(** Whether this program plays. *)

val await : t -> key
(** Only one fiber waits at a time. *)
