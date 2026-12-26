(** Haiku's command [hey], which asks a running program about its windows and
    views, and sends it messages. *)

type t

val create : process_mgr:_ Eio.Process.mgr -> mono_clock:_ Eio.Time.Mono.t -> t

type rect = { left : float; top : float; right : float; bottom : float }

type value =
  | Bool of bool
  | Int of int
  | String of string
  | Rect of rect
  | Other of string  (** Of a type not read here, as [hey] prints it. *)

type error =
  [ `Not_running  (** No program has that name or signature. *)
  | `Unanswered
    (** Not in 5 seconds: a window never shown yet answers nothing. *)
  | `Refused of string  (** The program does not have or do that. *) ]

val error_to_string : error -> string

val ask : t -> string -> string -> (value option, error) result
(** [ask hey program command] is what [program], a signature or a name, answers
    to [command], in [hey]'s words: [ask hey "Deskbar" "get Title of Window 0"].
    [None] is an answer with no value, as a message sent has. No word of
    [command] may have a space in it. *)

val answer_of_string : string -> (value option, [> `Refused of string ]) result
(** What [hey] printed, read. *)
