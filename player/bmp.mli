(** Windows' bitmaps, as a skin's pictures are: uncompressed or run-length
    encoded, of 1, 4, 8, 24 or 32 bits a pixel. *)

type error = [ `Bmp of [ `Unreadable | `Too_large ] ]

val error_to_string : error -> string

val decode : string -> (Guitype.Picture.t, [> error ]) result
(** A picture no larger than 2048 pixels either way. One cut short is black
    where it ends, as Winamp shows it. *)

val encode : Guitype.Picture.t -> string
(** The file of a picture, 24 bits a pixel, which the system can read. *)
