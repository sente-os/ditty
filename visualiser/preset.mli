(** A preset of MilkDrop's, a [.milk] file: numbers and programs, by name. *)

type t

type error =
  | Shaders  (** It is for a graphics processor, which draws it. *)
  | Too_long

val error_to_string : error -> string

val of_string : string -> (t, error) result
(** What a line of it cannot be read as is left out. *)

val number : t -> string -> default:float -> float
val flag : t -> string -> default:bool -> bool

val code : t -> string -> string
(** The program of that name, its lines joined and without comments: what
    ["per_frame_1"], ["per_frame_2"] and on say, for ["per_frame_"]. *)
