(** Radio stations: those of Radio Browser, radio-browser.info, and what they
    say plays. *)

type t = {
  name : string;
  url : string;  (** Where its sound is. *)
  detail : string;  (** Where it is from, what it plays and how well. *)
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

val search : string -> string list
(** The URLs that ask Radio Browser for the stations of that name, of that style
    and from that country, or with [""] for those most listened to. The
    likeliest first. *)

val of_answer : string -> (t list, [> error ]) result
(** What it answers, in CSV: without those whose sound comes in pieces, as HLS
    does. *)

val merged : t list list -> t list
(** All of them, each address once. *)

val said : string -> string option
(** The title, of what a station's stream says plays: [None] where it says
    nothing. *)

val parts : string -> string option * string
(** The artist and the song of a title such as ["Artist - Song"]. *)
