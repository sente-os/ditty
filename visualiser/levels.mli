(** How loud the low, the middle and the high pitches are, each beside how loud
    it has been: 1 is as usual. *)

type parts = { bass : float; middle : float; treble : float }
type t

val start : t

val next : rate:int -> float array -> t -> t
(** A frame later, [Player.Spectrum.window] samples of so many a second being
    heard.

    @raise Invalid_argument of another count of samples. *)

val now : t -> parts

val smooth : t -> parts
(** Slower to follow. *)

val turned : t -> float
(** What has passed, in seconds, faster while it is loud: what turns with the
    music turns by it. *)
