type error = [ `Bmp of [ `Unreadable | `Too_large ] ]

let error_to_string : error -> string = function
  | `Bmp `Unreadable -> "the picture is not a bitmap"
  | `Bmp `Too_large -> "the picture is too large"

let max_side = 2048

(* The file is untrusted: past its end is zero. *)
let byte s at = if at >= 0 && at < String.length s then Char.code s.[at] else 0
let u16 s at = byte s at lor (byte s (at + 1) lsl 8)
let u32 s at = u16 s at lor (u16 s (at + 2) lsl 16)

let i32 s at =
  let n = u32 s at in
  if n >= 0x8000_0000 then n - 0x1_0000_0000 else n

type compression = Plain | Runs_of_bytes | Runs_of_nibbles

let put pixels ~at ~blue ~green ~red =
  let set i v = Bytes.set_uint8 pixels (at + i) v in
  set 0 blue;
  set 1 green;
  set 2 red;
  set 3 255

(* Rows of pixels, the first at the bottom, as indices into the palette. *)
let runs s ~data ~nibbles ~height set =
  let rec next at x y =
    if at < String.length s && y < height then
      let count = byte s at and value = byte s (at + 1) in
      let nth ~first i =
        if not nibbles then byte s (first + i)
        else
          let b = byte s (first + (i / 2)) in
          if i land 1 = 0 then b lsr 4 else b land 15
      in
      if count > 0 then (
        for i = 0 to count - 1 do
          let index =
            if not nibbles then value
            else if i land 1 = 0 then value lsr 4
            else value land 15
          in
          set (x + i) y index
        done;
        next (at + 2) (x + count) y)
      else
        match value with
        | 0 -> next (at + 2) 0 (y + 1)
        | 1 -> ()
        | 2 -> next (at + 4) (x + byte s (at + 2)) (y + byte s (at + 3))
        | n ->
            for i = 0 to n - 1 do
              set (x + i) y (nth ~first:(at + 2) i)
            done;
            let bytes = if nibbles then (n + 1) / 2 else n in
            next (at + 2 + bytes + (bytes land 1)) (x + n) y
  in
  next data 0 0

let decode s =
  let data = u32 s 10 and header = u32 s 14 in
  let width = i32 s 18 and height = i32 s 22 in
  let bits = u16 s 28 in
  let bottom_up = height > 0 in
  let height = Int.abs height in
  let compression =
    match (u32 s 30, bits) with
    | 0, (1 | 4 | 8 | 24 | 32) -> Some Plain
    | 1, 8 -> Some Runs_of_bytes
    | 2, 4 -> Some Runs_of_nibbles
    | _ -> None
  in
  let readable =
    String.starts_with ~prefix:"BM" s && header >= 40 && width > 0 && height > 0
  in
  match compression with
  | Some compression when readable ->
      if width > max_side || height > max_side then Error (`Bmp `Too_large)
      else
        let pixels = Bytes.make (width * height * 4) '\000' in
        let at x y =
          ((if bottom_up then height - 1 - y else y) * width * 4) + (x * 4)
        in
        let set x y index =
          if x < width && y < height then
            let color = 14 + header + (index * 4) in
            put pixels ~at:(at x y) ~blue:(byte s color)
              ~green:(byte s (color + 1))
              ~red:(byte s (color + 2))
        in
        (match compression with
        | Runs_of_bytes -> runs s ~data ~nibbles:false ~height set
        | Runs_of_nibbles -> runs s ~data ~nibbles:true ~height set
        | Plain ->
            let row = ((width * bits) + 31) / 32 * 4 in
            for y = 0 to height - 1 do
              let start = data + (y * row) in
              for x = 0 to width - 1 do
                if bits >= 24 then
                  let p = start + (x * (bits / 8)) in
                  put pixels ~at:(at x y) ~blue:(byte s p)
                    ~green:(byte s (p + 1))
                    ~red:(byte s (p + 2))
                else
                  let b = byte s (start + (x * bits / 8)) in
                  let shift = 8 - bits - (x * bits land 7) in
                  set x y ((b lsr shift) land ((1 lsl bits) - 1))
              done
            done);
        Ok (Guitype.Picture.make ~width ~height (Bytes.to_string pixels))
  | Some _ | None -> Error (`Bmp `Unreadable)

let encode (picture : Guitype.Picture.t) =
  let { width; height; pixels; _ } : Guitype.Picture.t = picture in
  let row = ((width * 3) + 3) / 4 * 4 in
  let start = 54 in
  let length = start + (row * height) in
  let b = Bytes.make length '\000' in
  let u16 = Bytes.set_uint16_le b in
  let u32 at n = Bytes.set_int32_le b at (Int32.of_int n) in
  Bytes.blit_string "BM" 0 b 0 2;
  u32 2 length;
  u32 10 start;
  u32 14 40;
  u32 18 width;
  u32 22 height;
  u16 26 1;
  u16 28 24;
  u32 34 (row * height);
  for y = 0 to height - 1 do
    for x = 0 to width - 1 do
      Bytes.blit_string pixels
        (((y * width) + x) * 4)
        b
        (start + ((height - 1 - y) * row) + (x * 3))
        3
    done
  done;
  Bytes.unsafe_to_string b
