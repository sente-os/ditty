type t = { run : string list -> string; timeout : Eio.Time.Timeout.t }
type rect = { left : float; top : float; right : float; bottom : float }

type value =
  | Bool of bool
  | Int of int
  | String of string
  | Rect of rect
  | Other of string

type error = [ `Not_running | `Unanswered | `Refused of string ]

let error_to_string : error -> string = function
  | `Not_running -> "it does not run"
  | `Unanswered -> "it did not answer"
  | `Refused why -> why

let create ~process_mgr ~mono_clock =
  let run command =
    let printed = Buffer.create 256 in
    (* It fails for a message that was taken, too: what it printed tells. *)
    Eio.Process.run process_mgr command
      ~is_success:(fun _status -> true)
      ~stdout:(Eio.Flow.buffer_sink printed);
    Buffer.contents printed
  in
  { run; timeout = Eio.Time.Timeout.v mono_clock Mtime.Span.(5 * s) }

let value_of ~type_ printed =
  let read format f = Scanf.sscanf_opt printed format f in
  let value =
    match type_ with
    | "B_BOOL_TYPE" when String.equal printed "TRUE" -> Some (Bool true)
    | "B_BOOL_TYPE" when String.equal printed "FALSE" -> Some (Bool false)
    | "B_INT32_TYPE" -> read "%d" (fun n -> Int n)
    | "B_STRING_TYPE" -> read "\"%s@\"%!" (fun s -> String s)
    | "B_RECT_TYPE" ->
        read "BRect(%f, %f, %f, %f)%!" (fun left top right bottom ->
            Rect { left; top; right; bottom })
    | _ -> None
  in
  Option.value value ~default:(Other printed)

let answer_of_string printed =
  let lines = String.split_on_char '\n' printed |> List.map String.trim in
  let result line =
    Scanf.sscanf_opt line "\"result\" (%s@) : %s@\n" (fun type_ printed ->
        value_of ~type_ printed)
  (* Its words and the error's number, or the number alone, 0 for none. *)
  and refusal line =
    let is_error word = String.starts_with ~prefix:"error" word in
    match String.rindex_opt line '(' with
    | Some i
      when is_error (String.sub line (i + 1) (String.length line - i - 1)) ->
        Some line
    | Some _ | None ->
        Option.join
          (Scanf.sscanf_opt line "error 0x %x%!" (fun n ->
               if n = 0 then None else Some line))
  in
  match List.find_map refusal lines with
  | Some why -> Error (`Refused why)
  | None -> Ok (List.find_map result lines)

let ask t program command =
  let words = "hey" :: program :: String.split_on_char ' ' command in
  match Eio.Time.Timeout.run t.timeout (fun () -> Ok (t.run words)) with
  | Ok "" -> Error `Not_running
  | Ok printed -> answer_of_string printed
  | Error `Timeout -> Error `Unanswered
