(** A picture drawn over and over, each frame from the one before. *)

type t

type color = { red : float; green : float; blue : float }
(** A colour, as bright as its parts, from 0 to 1. *)

val black : width:int -> height:int -> t
(** @raise Invalid_argument unless it has a pixel. *)

val width : t -> int
val height : t -> int
val columns : int
val rows : int

val corners : (float -> float -> float * float) -> (float * float) array
(** Where in a picture each corner of a grid, [columns] by [rows], is taken
    from: what it is given is its place, and it answers with another, both from
    0 to 1 across and down, and around the edges past them. *)

val warp : t -> (float * float) array -> wrap:bool -> fade:color -> unit
(** Moves each corner's place there, and what is between them between, with as
    much of each colour left as [fade] says: 1 is all. What is past an edge is
    the other side's when [wrap], and otherwise the edge's own.

    @raise Invalid_argument of other than [corners]. *)

type paint = { color : color; alpha : float; over : bool }
(** What is drawn: added to what is there as light, or [over] it. *)

val light : color -> paint
(** All of it, added. *)

val dot : t -> paint -> float -> float -> unit
(** At a place, in pixels; none past the edges. *)

val line : t -> paint -> float * float -> float * float -> unit
val rectangle : t -> paint -> float * float -> float * float -> unit

type vertex = {
  x : float;
  y : float;
  color : color;
  alpha : float;
  u : float;
  v : float;
}
(** A corner of a shape, at [x] and [y] in pixels, with the colour there. Where
    the shape is textured, it is [u] across and [v] down the texture, from 0 to
    1. *)

(** Colours alone, or with the picture as it was before it was last warped, in
    those colours. *)
type cover = Plain | Textured of { wrap : bool }

val fan : t -> over:bool -> cover:cover -> vertex -> vertex array -> unit
(** The triangles between a vertex and each two beside each other around it. *)

type finish = {
  echo : float;  (** How much of it is itself grown, from 0 to 1. *)
  echo_zoom : float;  (** By so much. *)
  mirrored : bool;  (** The echo is, *)
  upside_down : bool;  (** or is so. *)
  gain : float;  (** How many times as bright. *)
  tints : (color * color * color * color) option;
      (** Its corners' colours, left then right, the top's first. *)
  brighten : bool;
  darken : bool;
  solarize : bool;
  invert : bool;
}
(** What is done to the picture as it is shown, and not to the next. *)

val plain : finish
(** Nothing done. *)

val picture : t -> finish -> Guitype.Picture.t
