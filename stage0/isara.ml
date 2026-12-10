(* 使い方: isara                      対話環境(REPL)に入る
           isara ファイル.sara        main の値を表示する
           isara -i ファイル.sara     ファイルを読み込んでから対話環境に入る
           isara -t [ファイル.sara]   カード画面(TUI)に入る
           isara --core ファイル.sara 展開した Core を S式で表示する

   対話環境は、書いている間に結果が変わる。入力は1行で、その下に、
   パイプラインを段ごとに縦に流した形と、各段までの値を出す。
   端末でなければ(パイプで繋いだときは)、1行ずつ読んで、飾りなしで同じものを出す。 *)

let read_file path = In_channel.with_open_bin path In_channel.input_all

(* ---- ファイルを走らせる ---- *)

let run_file ~show_core path =
  let src = read_file path in
  try
    let defs = Front.compile src in
    if show_core then List.iter (fun d -> print_endline (Core.def_to_string d)) defs
    else
      let env = Core.run defs in
      match Core.Env.find_opt "main" env with
      | Some v -> print_endline ("main = " ^ Core.show v)
      | None -> prerr_endline "main がありません"; exit 1
  with
  | Front.Compile_error m -> prerr_endline ("コンパイルエラー: " ^ m); exit 1
  | Core.Runtime_error m -> prerr_endline ("実行時エラー: " ^ m); exit 1
  | Stack_overflow -> prerr_endline "実行時エラー: スタックがあふれました"; exit 1

(* ---- 端末でないとき ---- *)

let repl_plain (s : Repl.session) =
  (* 括弧などが閉じるまで、次の行を足していく *)
  let rec loop pending =
    match In_channel.input_line stdin with
    | None -> ()
    | Some line ->
      let t = String.trim (if pending = "" then line else pending ^ "\n" ^ line) in
      if t = "" then loop ""
      else if t = ":q" then ()
      else if not (Repl.complete t) then loop t
      else begin
        if Repl.is_definition t then begin
          match Repl.try_define s t with
          | Ok next -> s.defs <- next; print_endline "  定義しました"
          | Error m -> print_endline ("  ! " ^ m)
        end else List.iter print_endline (Repl.render (Repl.rows s t));
        loop ""
      end
  in
  loop ""

(* ---- 端末 ---- *)
(* ---- 端末(キー入力と描画の部品は term.ml) ---- *)
open Term

(* 入力欄: カーソルの左(逆順)と右 *)
type line = { mutable left : string list; mutable right : string list }

let text_of l = String.concat "" (List.rev l.left @ l.right)
let set_text l s = l.left <- List.rev (Repl.chars_of s); l.right <- []

let prompt = "isara> "
let cont_prompt = "   ... "

let repl_tty (s : Repl.session) =
  let saved = Unix.tcgetattr Unix.stdin in
  let restore () = Unix.tcsetattr Unix.stdin Unix.TCSADRAIN saved in
  Unix.tcsetattr Unix.stdin Unix.TCSADRAIN
    { saved with Unix.c_icanon = false; c_echo = false; c_isig = false; c_vmin = 1; c_vtime = 0 };
  at_exit restore;
  Hilite.dark := detect_dark ();
  let history = ref [] and hist_pos = ref (-1) in
  let l = { left = []; right = [] } in
  (* 複数行の入力: 確定した前の行(上から順)と、いま書いている行 l *)
  let prev = ref [] in
  let rows_above = ref 0 in  (* いまのカーソルの行より上にある入力の行数 *)
  let full () = String.concat "\n" (!prev @ [ text_of l ]) in
  let cur_prompt () = if !prev = [] then prompt else cont_prompt in
  let set_multi t =
    match List.rev (String.split_on_char '\n' t) with
    | last :: rest -> prev := List.rev rest; set_text l last
    | [] -> ()
  in
  let cols = ref (columns ()) in
  let shown = ref 0 in  (* 入力欄の下に出している行数 *)
  let place_cursor () =
    (* 入力欄が画面より長いときは、カーソルが見える位置まで左を削って見せる *)
    let before = List.rev l.left in
    let pw = Repl.width prompt in
    let room = max 8 (!cols - pw - 2) in
    let rec drop xs = if Repl.width (String.concat "" xs) > room * 2 / 3 && xs <> [] then drop (List.tl xs) else xs in
    let before_shown = if Repl.width (String.concat "" before) > room - 1 then drop before else before in
    let hidden = List.length before - List.length before_shown in
    let after = Repl.truncate (String.concat "" l.right) (max 2 (room - Repl.width (String.concat "" before_shown))) in
    (String.concat "" before_shown ^ after, pw + Repl.width (String.concat "" before_shown), hidden)
  in
  let draw_input () =
    let shown_text, col, _ = place_cursor () in
    emit ("\r\027[2K" ^ cur_prompt () ^ Hilite.paint shown_text ^ "\r\027[" ^ string_of_int (col + 1) ^ "G")
  in
  (* 下の整形と値を描き直す。入力欄の行に戻って終わる *)
  let draw_all () =
    cols := columns ();
    let rs = Repl.preview s (full ()) in
    let lines = Repl.render ~paint:(Hilite.render_paint ()) ~cols:(!cols - 1) rs in
    let shown_text, col, _ = place_cursor () in
    (* 入力の1行目まで戻って、入力の行をすべて描き直す *)
    if !rows_above > 0 then emit ("\027[" ^ string_of_int !rows_above ^ "A");
    emit "\r\027[J";
    let pw = Repl.width prompt in
    List.iteri
      (fun i t -> emit ((if i = 0 then prompt else cont_prompt) ^ Hilite.paint (Repl.truncate t (max 4 (!cols - pw - 1))) ^ "\n"))
      !prev;
    rows_above := List.length !prev;
    emit (cur_prompt () ^ Hilite.paint shown_text);
    emit "\n\027[J";
    emit (String.concat "\n" (if lines = [] then [ "" ] else lines));
    let up = max 1 (List.length lines) in
    shown := up;
    emit ("\027[" ^ string_of_int up ^ "A\r\027[" ^ string_of_int (col + 1) ^ "G");
    flush_out ()
  in
  let commit () =
    let t = String.trim (full ()) in
    emit ("\027[" ^ string_of_int !shown ^ "B\r\n");
    shown := 0;
    if t <> "" then begin
      history := t :: !history;
      if Repl.is_definition t then begin
        match Repl.try_define s t with
        | Ok next -> s.defs <- next
        | Error _ -> ()
      end
    end;
    hist_pos := -1;
    l.left <- []; l.right <- []; prev := []; rows_above := 0;
    flush_out ()
  in
  let dirty = ref true in
  let force_all = ref false in  (* 入力の行数が変わったので、全部描き直す *)
  let finish = ref false in
  print_string "isara(愛さら)  Ctrl-D で終わり\n\n"; flush stdout;
  draw_all ();
  while not !finish do
    if !dirty && not (ready 0.15) then (draw_all (); dirty := false)
    else
      match read_key () with
      | None -> finish := true
      | Some k ->
        dirty := true;
        (match k with
         | Char c -> l.left <- c :: l.left
         | Back ->
           (match l.left with
            | _ :: t -> l.left <- t
            | [] ->
              (* 行頭で消したら、前の行とつなげる *)
              (match List.rev !prev with
               | last :: rest_rev ->
                 prev := List.rev rest_rev;
                 l.left <- List.rev (Repl.chars_of last);
                 force_all := true
               | [] -> ()))
         | Del -> (match l.right with _ :: t -> l.right <- t | [] -> ())
         | Left -> (match l.left with c :: t -> l.left <- t; l.right <- c :: l.right | [] -> ())
         | Right -> (match l.right with c :: t -> l.right <- t; l.left <- c :: l.left | [] -> ())
         | Home -> l.right <- List.rev_append l.left l.right; l.left <- []
         | End -> l.left <- List.rev_append l.right l.left; l.right <- []
         | Kill_line -> l.left <- []
         | Kill_word ->
           let rec go = function " " :: t -> go t | xs -> let rec w = function c :: t when c <> " " -> w t | xs -> xs in w xs in
           l.left <- go l.left
         | Up ->
           let n = List.length !history in
           if !hist_pos + 1 < n then (incr hist_pos; set_multi (List.nth !history !hist_pos); force_all := true)
         | Down ->
           if !hist_pos > 0 then (decr hist_pos; set_multi (List.nth !history !hist_pos); force_all := true)
           else if !hist_pos = 0 then (hist_pos := -1; set_multi ""; force_all := true)
         | Interrupt -> l.left <- []; l.right <- []; prev := []; hist_pos := -1; force_all := true
         | Eof -> if text_of l = "" && !prev = [] then finish := true
         | Enter ->
           let t = full () in
           if String.trim t <> "" && not (Repl.complete t) then begin
             (* まだ続く: 確定せずに次の行へ進む *)
             prev := !prev @ [ text_of l ];
             l.left <- []; l.right <- [];
             force_all := true
           end else begin
             draw_all ();
             if String.trim t = ":q" then finish := true;
             commit (); draw_all (); dirty := false
           end
         | Other | New_card | Quit -> ());
        if !force_all && not !finish then (force_all := false; draw_all (); dirty := false)
        else if not !finish && !dirty then (draw_input (); flush_out ())
  done;
  emit ("\027[" ^ string_of_int !shown ^ "B\r\n");
  flush_out ();
  restore ()

let repl ~load =
  let defs =
    match load with
    | None -> ""
    | Some path ->
      (try ignore (Front.compile (read_file path)); read_file path
       with Front.Compile_error m -> prerr_endline ("コンパイルエラー: " ^ m); exit 1)
  in
  let s = Repl.make ~defs () in
  if Unix.isatty Unix.stdin && Unix.isatty Unix.stdout then repl_tty s else repl_plain s

let tui ~load =
  let defs =
    match load with
    | None -> ""
    | Some path ->
      (try ignore (Front.compile (read_file path)); read_file path
       with Front.Compile_error m -> prerr_endline ("コンパイルエラー: " ^ m); exit 1)
  in
  if Unix.isatty Unix.stdin && Unix.isatty Unix.stdout then Tui.run ~defs
  else (prerr_endline "カード画面は端末でだけ使えます"; exit 2)

let () =
  match List.tl (Array.to_list Sys.argv) with
  | [] -> repl ~load:None
  | [ "-t" ] -> tui ~load:None
  | [ "-t"; p ] -> tui ~load:(Some p)
  | [ "-i"; p ] -> repl ~load:(Some p)
  | [ "--core"; p ] -> run_file ~show_core:true p
  | [ p ] when String.length p > 0 && p.[0] <> '-' -> run_file ~show_core:false p
  | _ -> prerr_endline "使い方: isara [-i|-t ファイル.sara | [--core] ファイル.sara]"; exit 2
