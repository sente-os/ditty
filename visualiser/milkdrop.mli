(** A preset of MilkDrop's, running: it draws as MilkDrop does where there is no
    graphics processor. *)

type t

val make : seed:int -> Preset.t -> t
(** Chance in it follows from [seed]. A program of it that is not one does
    nothing, as in MilkDrop. *)

val look : t -> Moment.t -> width:int -> height:int -> Look.t
(** The next frame's. *)
