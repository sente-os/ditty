(** How loud the sound is at each pitch, as the player's display shows it: bars
    from the lowest to the highest, each under a peak that falls slower. *)

val window : int
(** How many samples it is worked out from. *)

val bars : int

val magnitudes : float array -> float array
(** How strong each pitch is in [window] samples, from none up in even steps to
    half as many a second as they are: a whole tone is 1.

    @raise Invalid_argument of another count of samples. *)

val loudness : rate:int -> float array -> float array
(** How loud each bar's pitches are, from 0 to 1, in [window] samples of so many
    a second.

    @raise Invalid_argument of another count of samples. *)

type t

val silent : t

val next : float array -> t -> t
(** A frame later, given what is heard: bars rise at once and fall by steps.
    Once all have fallen it is [t] itself. *)

val bar : t -> int -> float
val peak : t -> int -> float
