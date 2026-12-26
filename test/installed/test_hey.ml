(* What hey prints, as Haiku R1/beta6 and air/OS had it. *)

let value ppf : Hey.value -> unit = function
  | Bool b -> Format.fprintf ppf "Bool %B" b
  | Int n -> Format.fprintf ppf "Int %d" n
  | String s -> Format.fprintf ppf "String %S" s
  | Rect { left; top; right; bottom } ->
      Format.fprintf ppf "Rect %g %g %g %g" left top right bottom
  | Other s -> Format.fprintf ppf "Other %S" s

let answer =
  let print ppf = function
    | Ok None -> Format.pp_print_string ppf "nothing"
    | Ok (Some v) -> value ppf v
    | Error (`Refused why) -> Format.fprintf ppf "Refused %S" why
  in
  Alcotest.testable print (fun a b ->
      String.equal (Format.asprintf "%a" print a) (Format.asprintf "%a" print b))

let reads name printed expected =
  Alcotest.test_case name `Quick (fun () ->
      Alcotest.check answer name expected (Hey.answer_of_string printed))

let reply type_ printed =
  Printf.sprintf
    "Reply BMessage(B_REPLY):\n\
    \   \"result\" (%s) : %s\n\
    \   \"error\" (B_INT32_TYPE) : 0 (0x00000000)\n\n"
    type_ printed

let () =
  Alcotest.run "hey"
    [
      ( "an answer",
        [
          reads "a yes" (reply "B_BOOL_TYPE" "TRUE") (Ok (Some (Bool true)));
          reads "a no" (reply "B_BOOL_TYPE" "FALSE") (Ok (Some (Bool false)));
          reads "a number"
            (reply "B_INT32_TYPE" "2 (0x00000002)")
            (Ok (Some (Int 2)));
          reads "words"
            (reply "B_STRING_TYPE" "\"New tab\"")
            (Ok (Some (String "New tab")));
          reads "no words"
            (reply "B_STRING_TYPE" "\"\"")
            (Ok (Some (String "")));
          reads "a place"
            (reply "B_RECT_TYPE" "BRect(702.0, 92.0, 1017.0, 425.0)")
            (Ok
               (Some
                  (Rect { left = 702.; top = 92.; right = 1017.; bottom = 425. })));
          reads "what is not read here"
            (reply "B_MESSENGER_TYPE" "0x2B, 0x01")
            (Ok (Some (Other "0x2B, 0x01")));
        ] );
      ( "none",
        [
          reads "nothing printed" "" (Ok None);
          reads "a message taken" "error 0x       0\n" (Ok None);
          reads "a message refused" "error 0x80002008\n"
            (Error (`Refused "error 0x80002008"));
          reads "no such window"
            "Index not in range for the data set (error 0x80000003)\n"
            (Error
               (`Refused
                  "Index not in range for the data set (error 0x80000003)"));
        ] );
    ]
