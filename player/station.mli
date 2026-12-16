(** Radio stations: those of Radio Browser, radio-browser.info, and what they
    say plays. *)

type t = {
  name : string;
  url : string;  (** Where its sound is. *)
  detail : string;  (** Where it is from, what it plays and how well. *)
  logo : string option;  (** The URL of a picture. *)
}

val is_address : string -> bool
(** Whether a path in a playlist is a station's address. *)

val address : string -> string option
(** What was typed or pasted, when it is an address: one starting as a web
    page's does, without a space. *)

val address_name : string -> string
(** A name for one of no known name: where it is. *)

val address_in : string -> string option
(** The first in a [.pls] or [.m3u] file, as some stations give. *)

val is_list : string -> bool
(** Whether an address is of such a file. *)

type error = [ `Station of [ `Unreadable ] ]

val error_to_string : error -> string

val genres : (string * string) list
(** What the genres worth looking through are called, and Radio Browser's tag
    for each: its own tags are anyone's, and thousands. *)

val countries : (string * string) list
(** The countries of many stations, each with its two letters, by name. *)

type question =
  | Popular  (** Those most listened to. *)
  | Genre of string  (** A tag. *)
  | Country of string  (** Two letters. *)
  | Words of string  (** In a name, a style or a country. *)

val ask : question -> page:int -> string list
(** The URLs that ask Radio Browser for a page of the stations, from 0, those
    most listened to first. Of several, the likeliest first. *)

type answer = { stations : t list; last : bool  (** No more come after. *) }

val of_answer : string -> (answer, [> error ]) result
(** What it answers, in CSV: without those whose sound comes in pieces, as HLS
    does. *)

val count_urls : string list
(** The URLs that ask how many stations each country and each tag has. *)

val counts : string -> (string * int) list
(** What either answers: a country's two letters, or a tag, and how many. A few
    of them {!of_answer} leaves out. *)

val to_file : t list -> string
(** To keep them, in CSV of Ditty's own. *)

val of_file : string -> t list
(** Those kept: none of what {!to_file} did not write. *)

val is_among : t list -> t -> bool
(** Stations are the same when their addresses are. *)

val without : t -> t list -> t list

val heard : t -> t list -> t list
(** The stations last listened to, this one now the first. *)

val merged : t list list -> t list
(** All of them, each address once. *)

val said : string -> string option
(** The title, of what a station's stream says plays: [None] where it says
    nothing. *)

val parts : string -> string option * string
(** The artist and the song of a title such as ["Artist - Song"]. *)
