type t = { name : string; gain : float; bands : float list }

let most = 12.

(* A file's, from 0, the loudest, to 63. *)
let last = 63

let decibels byte =
  most -. (2. *. most *. Float.of_int byte /. Float.of_int last)

let byte decibels =
  let along = (most -. decibels) /. (2. *. most) *. Float.of_int last in
  Int.max 0 (Int.min last (Float.to_int (Float.round along)))

(* As Winamp's have been, in decibels. *)
let built_in =
  List.map
    (fun (name, bands) -> { name; gain = 0.; bands })
    [
      ("Flat", [ 0.; 0.; 0.; 0.; 0.; 0.; 0.; 0.; 0.; 0. ]);
      ("Classical", [ 0.; 0.; 0.; 0.; 0.; 0.; -5.; -5.; -5.; -6.5 ]);
      ("Club", [ 0.; 0.; 2.; 3.5; 3.5; 3.5; 2.; 0.; 0.; 0. ]);
      ("Dance", [ 6.; 4.5; 1.5; 0.; 0.; -4.; -5.; -5.; 0.; 0. ]);
      ("Full bass", [ 6.; 6.; 6.; 3.5; 1.; -3.; -6.; -7.; -7.5; -7.5 ]);
      ( "Full bass and treble",
        [ 4.5; 3.5; 0.; -5.; -3.5; 1.; 5.; 6.5; 7.5; 7.5 ] );
      ("Full treble", [ -6.5; -6.5; -6.5; -3.; 1.5; 6.5; 9.5; 9.5; 9.5; 10. ]);
      ("Headphones", [ 3.; 6.5; 3.; -2.5; -2.; 1.; 3.; 6.; 7.5; 9. ]);
      ("Large hall", [ 6.; 6.; 3.5; 3.5; 0.; -3.5; -3.5; -3.5; 0.; 0. ]);
      ("Live", [ -3.5; 0.; 2.5; 3.; 3.5; 3.5; 2.5; 1.5; 1.5; 1. ]);
      ("Party", [ 4.5; 4.5; 0.; 0.; 0.; 0.; 0.; 0.; 4.5; 4.5 ]);
      ("Pop", [ -1.5; 3.; 4.5; 5.; 3.; -1.; -2.; -2.; -1.5; -1.5 ]);
      ("Reggae", [ 0.; 0.; -1.; -4.; 0.; 4.; 4.; 0.; 0.; 0. ]);
      ("Rock", [ 5.; 3.; -4.; -5.5; -2.5; 2.5; 5.5; 7.; 7.; 7. ]);
      ("Ska", [ -2.; -3.5; -3.; -0.5; 2.5; 3.5; 5.5; 6.; 7.; 6. ]);
      ("Soft", [ 3.; 1.; -1.; -2.; -1.; 2.5; 5.5; 6.5; 7.5; 8. ]);
      ("Soft rock", [ 2.5; 2.5; 1.; -0.5; -3.; -4.; -2.5; -0.5; 1.5; 5.5 ]);
      ("Techno", [ 5.; 3.5; 0.; -4.; -3.5; 0.; 5.; 6.; 6.; 5.5 ]);
    ]

let header = "Winamp EQ library file v1.1\x1a!--"
let name_length = 257
let count = 10
let entry_length = name_length + count + 1

let of_eqf data =
  let rec entries at =
    if at + entry_length > String.length data then []
    else
      let name = String.sub data at name_length in
      let name =
        Option.fold (String.index_opt name '\000') ~none:name ~some:(fun stop ->
            String.sub name 0 stop)
      in
      let level i =
        decibels (Int.min last (Char.code data.[at + name_length + i]))
      in
      { name; gain = level count; bands = List.init count level }
      :: entries (at + entry_length)
  in
  if String.starts_with ~prefix:header data then entries (String.length header)
  else []

let to_eqf { name; gain; bands } =
  let name =
    String.sub name 0 (Int.min (String.length name) (name_length - 1))
  in
  let levels =
    List.init count (fun i -> Option.value (List.nth_opt bands i) ~default:0.)
    @ [ gain ]
  in
  let char level = String.make 1 (Char.chr (byte level)) in
  header ^ name
  ^ String.make (name_length - String.length name) '\000'
  ^ String.concat "" (List.map char levels)
