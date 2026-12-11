module Canvas = Guitype.Pixel_canvas
module Picture = Guitype.Picture

let window = Face.height ~shaded:false
let width = Face.width
let height = 3 * window

let shown : Face.shown =
  {
    shaded = false;
    status = Stopped;
    title = "Ditty";
    scroll = 0;
    time = None;
    position = None;
    volume = 0.8;
    balance = 0.;
    kbps = None;
    khz = None;
    stereo = None;
    shuffle = false;
    repeat = false;
    equalizer = true;
    playlist = true;
    heard = None;
    pressed = None;
  }

let draw skin =
  let pixels = Bytes.make (width * height * 4) '\000' in
  let put x y color =
    if x >= 0 && x < width && y >= 0 && y < height then
      Bytes.set_int32_le pixels (((y * width) + x) * 4) color
  in
  let over ({ x; y; width; height } : Canvas.box) color =
    for row = 0 to height - 1 do
      for column = 0 to width - 1 do
        Option.iter (put (x + column) (y + row)) (color column row)
      done
    done
  in
  let mark top : Canvas.mark -> unit = function
    | Piece { picture; from; x; y } ->
        over
          { from with x; y = y + top }
          (fun column row ->
            let x = from.x + column and y = from.y + row in
            if x < 0 || x >= picture.width || y < 0 || y >= picture.height then
              None
            else
              Some
                (String.get_int32_le picture.pixels
                   (((y * picture.width) + x) * 4)))
    | Fill (color, box) ->
        let color = Int32.of_int (Guitype.Color.packed color lor 0xff000000) in
        over { box with y = box.y + top } (fun _column _row -> Some color)
    (* A song's name, and here there are none. *)
    | Write _ -> ()
  in
  List.iteri
    (fun i marks -> List.iter (mark (i * window)) marks)
    [
      Face.draw skin shown;
      Equalizer_face.draw skin ~auto:false
        { Equalizer_face.flat with on = true };
      List_face.draw skin Playlist.empty ~elapsed:None
        ~width:List_face.least_width ~height:window ~first:0;
    ];
  Picture.make ~width ~height (Bytes.to_string pixels)
