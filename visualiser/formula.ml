type variable = { mutable value : float }

(* In blocks, as a preset may touch two places far apart. *)
type memory = float array option array

let block = 65536
let blocks = 16

type machine = {
  random : Random.State.t;
  shared : memory;
  registers : (string, variable) Hashtbl.t;
  mutable turns : int;
}

type scope = {
  machine : machine;
  memory : memory;
  variables : (string, variable) Hashtbl.t;
}

(* More than any preset of MilkDrop's own takes in a frame. *)
let turns = 200_000

let machine ~seed =
  {
    random = Random.State.make [| seed |];
    shared = Array.make blocks None;
    registers = Hashtbl.create 16;
    turns;
  }

let rest machine = machine.turns <- turns

let scope machine =
  { machine; memory = Array.make blocks None; variables = Hashtbl.create 128 }

(* reg00 to reg99 are every scope's. *)
let is_register name =
  String.length name = 5
  && String.starts_with ~prefix:"reg" name
  && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub name 3 2)

let variable scope name =
  let name = String.lowercase_ascii name in
  let table =
    if is_register name then scope.machine.registers else scope.variables
  in
  match Hashtbl.find_opt table name with
  | Some variable -> variable
  | None ->
      let variable = { value = 0. } in
      Hashtbl.add table name variable;
      variable

let get variable = variable.value
let set variable value = variable.value <- value

(* Reading *)

type token = Number of float | Name of string | Symbol of string

exception Wrong of string

let wrong message = raise (Wrong message)

let symbols =
  (* The longer first. *)
  [
    "+="; "-="; "*="; "/="; "%="; "^="; "|="; "&="; "=="; "!="; "<="; ">=";
    "&&"; "||"; "+"; "-"; "*"; "/"; "%"; "^"; "|"; "&"; "="; "<"; ">"; "!";
    "?"; ":"; ","; ";"; "("; ")"; "["; "]";
  ]
[@@ocamlformat "disable"]

let is_digit c = c >= '0' && c <= '9'
let is_name c = (c >= 'a' && c <= 'z') || c = '_' || is_digit c

let tokens text =
  let text = String.lowercase_ascii text in
  let length = String.length text in
  let rec past test i =
    if i < length && test text.[i] then past test (i + 1) else i
  in
  let rec after_comment i =
    if i + 1 >= length then length
    else if text.[i] = '*' && text.[i + 1] = '/' then i + 2
    else after_comment (i + 1)
  in
  let rec from i found =
    if i >= length then List.rev found
    else
      let c = text.[i] in
      if c <= ' ' then from (i + 1) found
      else if c = '/' && i + 1 < length && text.[i + 1] = '*' then
        from (after_comment (i + 2)) found
      else if is_digit c || c = '.' then
        let stop = past (fun c -> is_digit c || c = '.') i in
        let digits = String.sub text i (stop - i) in
        match float_of_string_opt digits with
        | Some number -> from stop (Number number :: found)
        | None -> wrong ("no number: " ^ digits)
      else if is_name c then
        let stop = past is_name i in
        from stop (Name (String.sub text i (stop - i)) :: found)
      else
        let here symbol =
          let n = String.length symbol in
          i + n <= length && String.equal (String.sub text i n) symbol
        in
        match List.find_opt here symbols with
        | Some symbol -> from (i + String.length symbol) (Symbol symbol :: found)
        | None -> wrong (Printf.sprintf "not understood: %C" c)
  in
  from 0 []

type place = Variable of variable | Memory of memory * expression

and expression =
  | Constant of float
  | Place of place
  | Set of place * expression
  | Change of place * (float -> float -> float) * expression
  | One of (float -> float) * expression
  | Two of (float -> float -> float) * expression * expression
  | Random of expression
  | If of expression * expression * expression
  | And of expression * expression
  | Or of expression * expression
  | Loop of expression * expression
  | While of expression
  | Both of expression * expression

(* The least two numbers differ by. *)
let close = 0.00001
let holds x = Float.abs x > close
let truth b = if b then 1. else 0.

(* As a machine's integers are, from whatever a preset works out. *)
let whole x =
  if Float.is_nan x then 0
  else Float.to_int (Float.max (-2147483648.) (Float.min 2147483647. x))

let equal a b = truth (Float.abs (a -. b) < close)

let remainder a b =
  match whole b with 0 -> 0. | b -> Float.of_int (whole a mod b)

let bits_and a b = Float.of_int (whole a land whole b)
let bits_or a b = Float.of_int (whole a lor whole b)
let below a b = truth (Float.compare a b < 0)
let above a b = truth (Float.compare a b > 0)
let at_most a b = truth (Float.compare a b <= 0)
let at_least a b = truth (Float.compare a b >= 0)
let least a b = if Float.compare a b < 0 then a else b
let most a b = if Float.compare a b > 0 then a else b
let inverse x = truth (not (holds x))

let sigmoid x slope =
  let t = 1. +. Float.exp (-.x *. slope) in
  if holds t then 1. /. t else 0.

let one =
  [
    ("sin", Float.sin);
    ("cos", Float.cos);
    ("tan", Float.tan);
    ("asin", Float.asin);
    ("acos", Float.acos);
    ("atan", Float.atan);
    ("sqr", fun x -> x *. x);
    ("sqrt", fun x -> Float.sqrt (Float.abs x));
    ("invsqrt", fun x -> 1. /. Float.sqrt (Float.abs x));
    ("exp", Float.exp);
    ("log", Float.log);
    ("log10", Float.log10);
    ("abs", Float.abs);
    ("sign", fun x -> above x 0. -. below x 0.);
    ("floor", Float.floor);
    ("int", Float.floor);
    ("ceil", Float.ceil);
    ("bnot", inverse);
  ]

let two =
  [
    ("pow", Float.pow);
    ("atan2", Float.atan2);
    ("min", least);
    ("max", most);
    ("sigmoid", sigmoid);
    ("equal", equal);
    ("above", above);
    ("below", below);
    ("band", fun a b -> truth (holds a && holds b));
    ("bor", fun a b -> truth (holds a || holds b));
  ]

let changes =
  [
    ("+=", ( +. ));
    ("-=", ( -. ));
    ("*=", ( *. ));
    ("/=", ( /. ));
    ("%=", remainder);
    ("^=", Float.pow);
    ("|=", bits_or);
    ("&=", bits_and);
  ]

(* From what binds loosest to what binds tightest. *)
let binary =
  let op f a b = Two (f, a, b) in
  [
    [ ("||", fun a b -> Or (a, b)) ];
    [ ("&&", fun a b -> And (a, b)) ];
    [ ("|", op bits_or) ];
    [ ("&", op bits_and) ];
    [
      ("==", op equal);
      ("!=", op (fun a b -> inverse (equal a b)));
      ("<", op below);
      (">", op above);
      ("<=", op at_most);
      (">=", op at_least);
    ];
    [ ("+", op ( +. )); ("-", op ( -. )) ];
    [ ("*", op ( *. )); ("/", op ( /. )); ("%", op remainder) ];
  ]

(* What follows the tokens it read is returned with each expression. *)
let parse scope tokens =
  let lookup table name = List.assoc_opt name table in
  let rec sequence tokens =
    match tokens with
    | Symbol ";" :: rest -> sequence rest
    | [] | Symbol (")" | "," | "]" | ":") :: _ -> (Constant 0., tokens)
    | _ -> (
        let first, rest = expression tokens in
        match rest with
        | Symbol ";" :: rest -> more first rest
        | _ -> (first, rest))
  and more first tokens =
    match tokens with
    | Symbol ";" :: rest -> more first rest
    | [] | Symbol (")" | "," | "]" | ":") :: _ -> (first, tokens)
    | _ -> (
        let next, rest = expression tokens in
        let both = Both (first, next) in
        match rest with
        | Symbol ";" :: rest -> more both rest
        | _ -> (both, rest))
  and expression tokens =
    let left, rest = conditional tokens in
    match rest with
    | Symbol "=" :: rest ->
        let right, rest = expression rest in
        (Set (place left, right), rest)
    | Symbol symbol :: after -> (
        match lookup changes symbol with
        | Some f ->
            let right, rest = expression after in
            (Change (place left, f, right), rest)
        | None -> (left, rest))
    | _ -> (left, rest)
  and place = function
    | Place place -> place
    | Constant _ | Set _ | Change _ | One _ | Two _ | Random _ | If _ | And _
    | Or _ | Loop _ | While _ | Both _ ->
        wrong "nothing to assign to"
  and conditional tokens =
    let test, rest = operators binary tokens in
    match rest with
    | Symbol "?" :: rest -> (
        let yes, rest = expression rest in
        match rest with
        | Symbol ":" :: rest ->
            let no, rest = expression rest in
            (If (test, yes, no), rest)
        | _ -> (If (test, yes, Constant 0.), rest))
    | _ -> (test, rest)
  and operators levels tokens =
    match levels with
    | [] -> power tokens
    | level :: tighter ->
        let rec on left tokens =
          match tokens with
          | Symbol symbol :: rest -> (
              match lookup level symbol with
              | Some join ->
                  let right, rest = operators tighter rest in
                  on (join left right) rest
              | None -> (left, tokens))
          | _ -> (left, tokens)
        in
        let left, rest = operators tighter tokens in
        on left rest
  and power tokens =
    let left, rest = signed tokens in
    let rec on left = function
      | Symbol "^" :: rest ->
          let right, rest = signed rest in
          on (Two (Float.pow, left, right)) rest
      | rest -> (left, rest)
    in
    on left rest
  and signed = function
    | Symbol "-" :: rest -> (
        match signed rest with
        | Constant x, rest -> (Constant (-.x), rest)
        | e, rest -> (One (Float.neg, e), rest))
    | Symbol "+" :: rest -> signed rest
    | Symbol "!" :: rest ->
        let e, rest = signed rest in
        (One (inverse, e), rest)
    | tokens -> indexed tokens
  and indexed tokens =
    let e, rest = simple tokens in
    let rec on e = function
      | Symbol "[" :: rest ->
          let at, rest = sequence rest in
          on
            (Place (Memory (scope.memory, Two (( +. ), e, at))))
            (closed "]" rest)
      | rest -> (e, rest)
    in
    on e rest
  and closed symbol = function
    | Symbol s :: rest when String.equal s symbol -> rest
    | _ -> wrong ("no " ^ symbol)
  and simple = function
    | Number x :: rest -> (Constant x, rest)
    | Symbol "(" :: rest ->
        let e, rest = sequence rest in
        (e, closed ")" rest)
    | Name name :: Symbol "(" :: rest ->
        let given, rest = arguments rest [] in
        (call name given, rest)
    | Name name :: rest -> (Place (Variable (variable scope name)), rest)
    | Symbol s :: _ -> wrong ("out of place: " ^ s)
    | [] -> wrong "ends too soon"
  and arguments tokens given =
    let e, rest = sequence tokens in
    match rest with
    | Symbol "," :: rest -> arguments rest (e :: given)
    | Symbol ")" :: rest -> (List.rev (e :: given), rest)
    | _ -> wrong "no )"
  and call name given =
    match (name, given) with
    | "if", [ test; yes; no ] -> If (test, yes, no)
    | "rand", [ e ] -> Random e
    | "loop", [ count; body ] -> Loop (count, body)
    | "while", [ body ] -> While body
    | "exec2", [ a; b ] -> Both (a, b)
    | "exec3", [ a; b; c ] -> Both (Both (a, b), c)
    | "assign", [ a; b ] -> Set (place a, b)
    | "megabuf", [ at ] -> Place (Memory (scope.memory, at))
    | ("gmegabuf" | "gmem"), [ at ] -> Place (Memory (scope.machine.shared, at))
    | _, [ e ] -> (
        match lookup one name with
        | Some f -> One (f, e)
        | None -> wrong ("no function: " ^ name))
    | _, [ a; b ] -> (
        match lookup two name with
        | Some f -> Two (f, a, b)
        | None -> wrong ("no function: " ^ name))
    | _, _ -> wrong ("no function: " ^ name)
  in
  match sequence tokens with
  | e, [] -> e
  | _, Symbol s :: _ -> wrong ("out of place: " ^ s)
  | _, (Number _ | Name _) :: _ -> wrong "two things beside each other"

(* Running: each expression becomes a function, made once. *)

let cell at =
  let i = whole (at +. close) in
  if i >= 0 && i < block * blocks then i else -1

let read (memory : memory) at =
  match cell at with
  | -1 -> 0.
  | i -> (
      match memory.(i / block) with
      | Some values -> values.(i mod block)
      | None -> 0.)

let write (memory : memory) at value =
  match cell at with
  | -1 -> ()
  | i -> (
      match memory.(i / block) with
      | Some values -> values.(i mod block) <- value
      | None ->
          let values = Array.make block 0. in
          values.(i mod block) <- value;
          memory.(i / block) <- Some values)

let rec prepared machine = function
  | Constant x -> fun () -> x
  | Place (Variable v) -> fun () -> v.value
  | Place (Memory (memory, at)) ->
      let at = prepared machine at in
      fun () -> read memory (at ())
  | Set (Variable v, e) ->
      let e = prepared machine e in
      fun () ->
        let x = e () in
        v.value <- x;
        x
  | Set (Memory (memory, at), e) ->
      let at = prepared machine at and e = prepared machine e in
      fun () ->
        let x = e () in
        write memory (at ()) x;
        x
  | Change (Variable v, f, e) ->
      let e = prepared machine e in
      fun () ->
        let x = f v.value (e ()) in
        v.value <- x;
        x
  | Change (Memory (memory, at), f, e) ->
      let at = prepared machine at and e = prepared machine e in
      fun () ->
        let at = at () in
        let x = f (read memory at) (e ()) in
        write memory at x;
        x
  | One (f, e) ->
      let e = prepared machine e in
      fun () -> f (e ())
  | Two (f, a, b) ->
      let a = prepared machine a and b = prepared machine b in
      fun () ->
        let x = a () in
        f x (b ())
  | Random e ->
      let e = prepared machine e in
      fun () ->
        let most = Int.max 1 (whole (e ())) in
        Float.of_int (Random.State.full_int machine.random most)
  | If (test, yes, no) ->
      let test = prepared machine test
      and yes = prepared machine yes
      and no = prepared machine no in
      fun () -> if holds (test ()) then yes () else no ()
  | And (a, b) ->
      let a = prepared machine a and b = prepared machine b in
      fun () -> truth (holds (a ()) && holds (b ()))
  | Or (a, b) ->
      let a = prepared machine a and b = prepared machine b in
      fun () -> truth (holds (a ()) || holds (b ()))
  | Loop (count, body) ->
      let count = prepared machine count and body = prepared machine body in
      fun () ->
        let left = ref (whole (count ())) in
        while !left > 0 && machine.turns > 0 do
          decr left;
          machine.turns <- machine.turns - 1;
          ignore (body () : float)
        done;
        0.
  | While body ->
      let body = prepared machine body in
      fun () ->
        while machine.turns > 0 && holds (body ()) do
          machine.turns <- machine.turns - 1
        done;
        0.
  | Both (a, b) ->
      let a = prepared machine a and b = prepared machine b in
      fun () ->
        ignore (a () : float);
        b ()

type program = unit -> float

let nothing () = 0.

let compile scope text =
  match parse scope (tokens text) with
  | e -> Ok (prepared scope.machine e)
  | exception Wrong message -> Error message

let run (program : program) = ignore (program () : float)
