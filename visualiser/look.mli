(** A frame, about to be drawn from the one before: how it moves and fades, what
    is drawn over it, and how it is shown. *)

type t = {
  corners : (float * float) array;  (** As [Surface.corners]. *)
  wrap : bool;
  fade : Surface.color;
  before : strength:float -> Surface.t -> unit;
      (** Draws what moves with the picture, as bright as [strength], from 0 to
          1. *)
  draw : strength:float -> Surface.t -> unit;  (** And what does not. *)
  finish : Surface.finish;
}

val between : t -> t -> float -> t
(** Some of the first and some of the second: all of it at 1. *)
