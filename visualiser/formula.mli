(** The language MilkDrop's presets are written in: assignments to variables,
    every one a number.

    A preset is anyone's, so nothing in it can fail or run on for ever: what it
    divides by nought is infinite, what it reads past its memory is nought, and
    its loops stop when its {!machine}'s turns run out. *)

type machine
(** What all of a preset's programs share: memory, chance, and how many turns of
    loops are left. *)

val machine : seed:int -> machine

val rest : machine -> unit
(** Gives it turns anew, as each frame does. *)

type scope
(** Variables, all 0 at first, whatever the case of their names, and memory of
    their own. *)

val scope : machine -> scope

type variable

val variable : scope -> string -> variable
(** The one of that name, made if there is none. *)

val get : variable -> float
val set : variable -> float -> unit

type program

val nothing : program
(** A program that does nothing. *)

val compile : scope -> string -> (program, string) result
(** Or why it is not one. *)

val run : program -> unit
