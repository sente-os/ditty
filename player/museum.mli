(** The Winamp Skin Museum, skins.webamp.org: what to ask it for, and what it
    answers. *)

type skin = private {
  id : string;  (** Its file's MD5, in hexadecimal. *)
  name : string;
}

type page = { skins : skin list; last : bool  (** No more come after. *) }
(** Some of its skins, those it marks as not for everyone left out. *)

type error = [ `Museum of [ `Unreadable ] ]

val error_to_string : error -> string

val page_size : int
(** How many skins a page has, those left out counted. *)

val page : search:string -> int -> string
(** The URL of the page of so many skins on: of those that match [search], or
    with [""] of all, as the museum shows them. *)

val page_of_string : string -> (page, [> error ]) result
(** What it answers, in JSON. *)

val picture : skin -> string
(** The URL of a picture of the skin worn, a PNG, 275 by 348 pixels. *)

val file : skin -> string
(** The URL of the skin. *)
