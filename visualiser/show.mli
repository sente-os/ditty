(** Styles one after another, each turning into the next. *)

type t

val create : choose:(int -> int) -> Style.t list -> t
(** [choose] gives a number below the one it is given, by which what comes next
    is chosen. Without styles it shows black. *)

val name : t -> string option
(** What is shown, or is turned to. *)

val turn : t -> unit
(** To another style, now rather than in its time. *)

val show : t -> Style.t -> unit
(** To that style, whether it is among those it turns through or not. *)

val among : t -> Style.t list -> unit
(** What it turns through from then on, in place of what it was made with. *)

type heard = {
  rate : int;  (** In samples a second. *)
  left : float array;  (** The last, [Player.Spectrum.window] of them. *)
  right : float array;
}
(** What is heard. *)

val frame :
  t ->
  turns:bool ->
  width:int ->
  height:int ->
  elapsed:Mtime.Span.t ->
  heard ->
  Guitype.Picture.t
(** The next, so long after the one before. With [turns] it turns to another
    style in its time, and otherwise only when asked.

    @raise Invalid_argument
      unless it has a pixel, or of other than a window of samples. *)
