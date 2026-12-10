(* isara のカード画面(TUI)。カードを縦に並べる、ノートのような画面。

   - カードは複数行の入力。定義のカードは、下のカードから使える。
     式のカードは、パイプラインを段ごとに縦に流して、各段までの値を出す。
   - 状態は「カードを上から並べたもの」だけ。どのカードを直しても、
     そのカードから下を、上から順に評価し直す(隠れた状態はない)。
   - まだ保存はしない。 *)

open Term

type card = {
  mutable lines : string array array;  (* 行ごとの UTF-8 文字の列 *)
  mutable rows : Repl.row list;        (* 評価の結果 *)
  mutable defs_after : string;         (* このカードまでの定義 *)
}

let new_card () = { lines = [| [||] |]; rows = []; defs_after = "" }

let text_of_card c =
  String.concat "\n" (Array.to_list (Array.map (fun l -> String.concat "" (Array.to_list l)) c.lines))

(* ---- 評価 ---- *)

let eval_card (base : string) (text : string) : Repl.row list * string =
  if String.trim text = "" then ([], base)
  else begin
    let s = Repl.make ~defs:base () in
    if Repl.is_definition text then
      match Repl.try_define s text with
      | Ok next -> ([ { Repl.text = "定義した"; out = Repl.Skipped } ], next)
      | Error m -> ([ { Repl.text = "定義できません"; out = Repl.Err m } ], base)
    else (Repl.rows s text, base)
  end

(* i 番目のカードから下を、上から順に評価し直す *)
let recompute (cards : card array) (initial : string) (from : int) =
  for j = from to Array.length cards - 1 do
    let base = if j = 0 then initial else cards.(j - 1).defs_after in
    let rows, after = eval_card base (text_of_card cards.(j)) in
    cards.(j).rows <- rows;
    cards.(j).defs_after <- after
  done

(* ---- 編集 ---- *)

let sub a i n = Array.sub a i n

let insert_char c r col ch =
  let l = c.lines.(r) in
  c.lines.(r) <- Array.concat [ sub l 0 col; [| ch |]; sub l col (Array.length l - col) ]

let split_line c r col =
  let l = c.lines.(r) in
  let a = sub l 0 col and b = sub l col (Array.length l - col) in
  c.lines <-
    Array.concat [ sub c.lines 0 r; [| a; b |]; sub c.lines (r + 1) (Array.length c.lines - r - 1) ]

let join_with_prev c r =
  (* r 行目を r-1 行目の末尾につなぐ。つないだ位置(列)を返す *)
  let a = c.lines.(r - 1) in
  c.lines.(r - 1) <- Array.append a c.lines.(r);
  c.lines <- Array.append (sub c.lines 0 r) (sub c.lines (r + 1) (Array.length c.lines - r - 1));
  Array.length a

let delete_char c r col =
  let l = c.lines.(r) in
  c.lines.(r) <- Array.append (sub l 0 col) (sub l (col + 1) (Array.length l - col - 1))

let card_is_empty c = Array.length c.lines = 1 && Array.length c.lines.(0) = 0

(* ---- 描く ---- *)

let dim = Repl.dim and bold = Repl.bold and reset = Repl.reset

let width_of_chars (a : string array) = Array.fold_left (fun w ch -> w + Repl.width_of_char ch) 0 a

(* 1行を、役割の色を付けて見せる。カーソルの行は、カーソルが見えるように左を削る。ほかの行は右を切る。
   rs はその行の文字ごとの役割。返すのは、色つきの文字列と、カーソルの桁 *)
let show_line ~(room : int) (l : string array) (rs : Hilite.role array) ~(cursor : int option) : string * int =
  let start = ref 0 in
  (match cursor with
   | Some col -> while width_of_chars (sub l !start (col - !start)) > room - 2 do incr start done
   | None -> ());
  let b = Buffer.create 64 in
  let used = ref 0 and cur = ref None in
  let total = width_of_chars (sub l !start (Array.length l - !start)) in
  let limit = if total > room then room - 1 else room in
  (try
     for i = !start to Array.length l - 1 do
       let cw = Repl.width_of_char l.(i) in
       if !used + cw > limit then raise Exit;
       if !cur <> Some rs.(i) then (Buffer.add_string b (reset ^ Hilite.sgr rs.(i)); cur := Some rs.(i));
       Buffer.add_string b l.(i);
       used := !used + cw
     done
   with Exit -> ());
  if !cur <> None then Buffer.add_string b reset;
  if total > room then Buffer.add_string b (dim ^ "…" ^ reset);
  (Buffer.contents b, match cursor with Some col -> width_of_chars (sub l !start (col - !start)) | None -> 0)

type screen = { mutable top : int; mutable rows : int; mutable cols : int }

let draw (sc : screen) (cards : card array) (cur : int) (row : int) (col : int) =
  let cols = sc.cols in
  let room = max 8 (cols - 3) in
  let out_lines = ref [] and cursor_line = ref 0 and cursor_col = ref 2 and card_end = ref 0 in
  let add s = out_lines := s :: !out_lines in
  Array.iteri
    (fun ci c ->
      let active = ci = cur in
      add ((if active then bold else dim) ^ "┌ " ^ string_of_int (ci + 1) ^ reset);
      (* カード全体で役割を決める(複数行のコメントを越えるため)。行ごとに切り分ける *)
      let flat =
        Array.concat (List.concat (List.mapi (fun i l -> if i = 0 then [ l ] else [ [| "\n" |]; l ]) (Array.to_list c.lines)))
      in
      let all_roles = Hilite.roles flat in
      let offset = ref 0 in
      Array.iteri
        (fun r l ->
          let rs = Array.sub all_roles !offset (Array.length l) in
          offset := !offset + Array.length l + 1;
          let cursor = if active && r = row then Some col else None in
          let text, cw = show_line ~room l rs ~cursor in
          if cursor <> None then (cursor_line := List.length !out_lines; cursor_col := 2 + cw);
          add ((if active then bold else dim) ^ "│" ^ reset ^ " " ^ text))
        c.lines;
      if c.rows <> [] then begin
        add (dim ^ "├" ^ reset);
        List.iter (fun t -> add (dim ^ "│" ^ reset ^ " " ^ t))
          (Repl.render ~paint:(Hilite.render_paint ()) ~cols:(cols - 3) c.rows)
      end;
      add ((if active then bold else dim) ^ "└" ^ reset);
      if active then card_end := List.length !out_lines - 1)
    cards;
  let all = Array.of_list (List.rev !out_lines) in
  let h = max 3 (sc.rows - 1) in
  (* カーソルの行が見えるように、上の行を動かす *)
  if !cursor_line >= sc.top + h then sc.top <- !cursor_line - h + 1;
  (* 入っているときは、いまのカードの下(値)まで見えるようにする *)
  if !card_end >= sc.top + h && !card_end - !cursor_line < h then sc.top <- !card_end - h + 1;
  if !cursor_line < sc.top then sc.top <- !cursor_line;
  emit "\027[H";
  for i = 0 to h - 1 do
    let k = sc.top + i in
    emit ((if k < Array.length all then all.(k) else "") ^ "\027[K\r\n")
  done;
  let help = " ↑↓ カードの移動   Ctrl-N 新しいカード   Ctrl-D 空のカードを消す   Ctrl-Q 終わり   (保存はまだ)" in
  emit ("\027[" ^ string_of_int sc.rows ^ ";1H" ^ dim ^ Repl.truncate help (cols - 1) ^ reset ^ "\027[K");
  emit ("\027[" ^ string_of_int (!cursor_line - sc.top + 1) ^ ";" ^ string_of_int (!cursor_col + 1) ^ "H");
  flush_out ()

(* ---- 本体 ---- *)

let run ~(defs : string) =
  let saved = Unix.tcgetattr Unix.stdin in
  let restore () =
    print_string "\027[?1049l"; flush stdout;
    Unix.tcsetattr Unix.stdin Unix.TCSADRAIN saved
  in
  Unix.tcsetattr Unix.stdin Unix.TCSADRAIN
    { saved with Unix.c_icanon = false; c_echo = false; c_isig = false; c_vmin = 1; c_vtime = 0 };
  print_string "\027[?1049h\027[2J"; flush stdout;
  at_exit restore;
  Hilite.dark := detect_dark ();
  let cards = ref [| new_card () |] in
  let cur = ref 0 and row = ref 0 and col = ref 0 in
  let r, c = size () in
  let sc = { top = 0; rows = r; cols = c } in
  let dirty = ref None in  (* 評価し直しが要る、いちばん上のカード *)
  let mark i = dirty := Some (match !dirty with Some j -> min i j | None -> i) in
  let card () = !cards.(!cur) in
  let clamp () =
    row := max 0 (min !row (Array.length (card ()).lines - 1));
    col := max 0 (min !col (Array.length (card ()).lines.(!row)))
  in
  let goto_card i ~last_row =
    cur := i;
    row := (if last_row then Array.length (card ()).lines - 1 else 0);
    clamp ()
  in
  let insert_card_after i =
    let a = !cards in
    cards := Array.concat [ Array.sub a 0 (i + 1); [| new_card () |]; Array.sub a (i + 1) (Array.length a - i - 1) ];
    mark (i + 1);
    goto_card (i + 1) ~last_row:false
  in
  let finish = ref false in
  draw sc !cards !cur !row !col;
  while not !finish do
    if !dirty <> None && not (ready 0.15) then begin
      (match !dirty with Some i -> recompute !cards defs i | None -> ());
      dirty := None;
      let r, c = size () in
      sc.rows <- r; sc.cols <- c;
      draw sc !cards !cur !row !col
    end else
      match read_key () with
      | None -> finish := true
      | Some k ->
        (match k with
         | Char ch -> insert_char (card ()) !row !col ch; incr col; mark !cur
         | Enter -> split_line (card ()) !row !col; incr row; col := 0; mark !cur
         | Back ->
           if !col > 0 then (decr col; delete_char (card ()) !row !col; mark !cur)
           else if !row > 0 then (col := join_with_prev (card ()) !row; decr row; mark !cur)
         | Del ->
           let l = (card ()).lines.(!row) in
           if !col < Array.length l then (delete_char (card ()) !row !col; mark !cur)
           else if !row + 1 < Array.length (card ()).lines then (ignore (join_with_prev (card ()) (!row + 1)); mark !cur)
         | Left ->
           if !col > 0 then decr col
           else if !row > 0 then (decr row; col := Array.length (card ()).lines.(!row))
           else if !cur > 0 then (goto_card (!cur - 1) ~last_row:true; col := Array.length (card ()).lines.(!row))
         | Right ->
           if !col < Array.length (card ()).lines.(!row) then incr col
           else if !row + 1 < Array.length (card ()).lines then (incr row; col := 0)
           else if !cur + 1 < Array.length !cards then (goto_card (!cur + 1) ~last_row:false; col := 0)
         | Up ->
           if !row > 0 then (decr row; clamp ())
           else if !cur > 0 then (goto_card (!cur - 1) ~last_row:true)
         | Down ->
           if !row + 1 < Array.length (card ()).lines then (incr row; clamp ())
           else if !cur + 1 < Array.length !cards then goto_card (!cur + 1) ~last_row:false
           else if not (card_is_empty (card ())) then insert_card_after !cur
         | Home -> col := 0
         | End -> col := Array.length (card ()).lines.(!row)
         | Kill_line -> (card ()).lines.(!row) <- [||]; col := 0; mark !cur
         | New_card -> insert_card_after !cur
         | Eof ->
           if card_is_empty (card ()) && Array.length !cards > 1 then begin
             let a = !cards and i = !cur in
             cards := Array.append (Array.sub a 0 i) (Array.sub a (i + 1) (Array.length a - i - 1));
             mark i;
             goto_card (min i (Array.length !cards - 1)) ~last_row:false
           end
         | Quit | Interrupt -> finish := true
         | Kill_word | Other -> ());
        if not !finish then draw sc !cards !cur !row !col
  done
