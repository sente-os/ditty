(** A way of seeing sound. *)

type running = Moment.t -> width:int -> height:int -> Look.t
(** Its next frame. *)

type t = {
  name : string;
  start : seed:int -> running option;
      (** From its beginning, chance in it following from [seed]. Nothing if it
          cannot be shown. *)
}
