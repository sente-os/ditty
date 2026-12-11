(** What is heard as a frame is drawn. *)

type t = {
  elapsed : Mtime.Span.t;  (** Since the frame before. *)
  levels : Levels.t;
  left : float array;
      (** The last [Player.Spectrum.window] samples, from -1 to 1. *)
  right : float array;
  loudness : float array;  (** [Player.Spectrum.loudness]'s. *)
}
