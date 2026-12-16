open Uigen

let string_of_position (position : Lexing.position) =
  Printf.sprintf "%s:%d:%d" position.Lexing.pos_fname position.Lexing.pos_lnum
    (position.Lexing.pos_cnum - position.Lexing.pos_bol + 1)

let print_span (text : string) (span : Ast.span) =
  let start = span.start_pos in
  let line_start = start.Lexing.pos_bol in
  let text_length = String.length text in
  if line_start >= 0 && line_start <= text_length then begin
    let start_offset = max line_start (min start.Lexing.pos_cnum text_length) in
    let window_start = ref (max line_start (start_offset - 60)) in
    let initial_start = !window_start in
    while !window_start > line_start && initial_start - !window_start < 3 &&
          Char.code text.[!window_start] land 0xc0 = 0x80 do
      decr window_start
    done;
    let window_limit = min text_length (start_offset + 100) in
    let window_end = ref start_offset in
    while !window_end < window_limit && text.[!window_end] <> '\n' do
      incr window_end
    done;
    let initial_end = !window_end in
    while !window_end < text_length && !window_end - initial_end < 3 && text.[!window_end] <> '\n' &&
          Char.code text.[!window_end] land 0xc0 = 0x80 do
      incr window_end
    done;
    let prefix = if !window_start > line_start then "..." else "" in
    let suffix = if !window_end < text_length && text.[!window_end] <> '\n' then "..." else "" in
    let excerpt = Buffer.create 180 in
    Buffer.add_string excerpt prefix;
    let column = ref (2 + String.length prefix) in
    let caret_start = ref None in
    let caret_end = ref None in
    let index = ref !window_start in
    let add_rendered (length : int) (rendered : string) (cells : int) =
      let end_index = !index + length in
      if start_offset < end_index && !caret_start = None then caret_start := Some !column;
      if span.end_pos.Lexing.pos_cnum <= !index && !caret_end = None then caret_end := Some !column;
      Buffer.add_string excerpt rendered;
      column := !column + cells;
      if span.end_pos.Lexing.pos_cnum < end_index && !caret_end = None then caret_end := Some !column;
      index := end_index
    in
    let escaped (code : int) =
      code < 32 || (code >= 127 && code <= 159) || code = 0x061c ||
      code = 0x200e || code = 0x200f || (code >= 0x2028 && code <= 0x202e) ||
      (code >= 0x2066 && code <= 0x2069)
    in
    while !index < !window_end do
      let decoded = String.get_utf_8_uchar text !index in
      let valid = Uchar.utf_decode_is_valid decoded in
      let length = if valid then Uchar.utf_decode_length decoded else 1 in
      let code = Uchar.to_int (Uchar.utf_decode_uchar decoded) in
      if code = 9 && valid then begin
        let width = 8 - !column mod 8 in
        add_rendered length (String.make width ' ') width
      end else if not valid then begin
        let rendered = Printf.sprintf "\\x%02X" (Char.code text.[!index]) in
        add_rendered length rendered (String.length rendered)
      end else if escaped code then begin
        let rendered = if code <= 255 then Printf.sprintf "\\x%02X" code else Printf.sprintf "\\u{%04X}" code in
        add_rendered length rendered (String.length rendered)
      end else begin
        let run_end = ref (!index + length) in
        let scanning = ref true in
        while !run_end < !window_end && !scanning do
          let next = String.get_utf_8_uchar text !run_end in
          let next_code = Uchar.to_int (Uchar.utf_decode_uchar next) in
          if not (Uchar.utf_decode_is_valid next) || escaped next_code then scanning := false
          else run_end := !run_end + Uchar.utf_decode_length next
        done;
        let run = String.sub text !index (!run_end - !index) in
        Uuseg_string.fold_utf_8 `Grapheme_cluster (fun () cluster ->
          let cells = ref 0 in
          let offset = ref 0 in
          while !offset < String.length cluster do
            let decoded = String.get_utf_8_uchar cluster !offset in
            cells := max !cells (max 0 (Uucp.Break.tty_width_hint (Uchar.utf_decode_uchar decoded)));
            offset := !offset + Uchar.utf_decode_length decoded
          done;
          add_rendered (String.length cluster) cluster !cells) () run
      end
    done;
    let caret_start = Option.value !caret_start ~default:!column in
    let caret_end = Option.value !caret_end ~default:!column in
    Printf.eprintf "  %s%s\n%s%s\n" (Buffer.contents excerpt) suffix
      (String.make caret_start ' ') (String.make (max 1 (caret_end - caret_start)) '^')
  end

let print (text : string) (diagnostic : Check.diagnostic) =
  (match diagnostic.span with
   | Some span ->
       Printf.eprintf "%s: type error: %s\n" (string_of_position span.start_pos) diagnostic.message;
       if diagnostic.label <> "" then Printf.eprintf "  %s\n" diagnostic.label;
       print_span text span
   | None -> Printf.eprintf "type error: %s\n" diagnostic.message);
  Option.iter (fun hint -> Printf.eprintf "  help: %s\n" hint) diagnostic.hint;
  List.iter (fun (reference : Check.related) ->
    let span = reference.span and message = reference.label in
    Printf.eprintf "%s: note: %s\n" (string_of_position span.Ast.start_pos) message;
    print_span text span) diagnostic.related
