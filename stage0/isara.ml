(* 使い方: isara                      対話環境(REPL)に入る
           isara ファイル.sara        main の値を表示する
           isara -i ファイル.sara     ファイルを読み込んでから対話環境に入る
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

type key =
  | Char of string | Left | Right | Up | Down | Home | End | Del | Back
  | Enter | Interrupt | Eof | Kill_line | Kill_word | Other

let out = Buffer.create 4096
let emit s = Buffer.add_string out s
let flush_out () = print_string (Buffer.contents out); Buffer.clear out; flush stdout

let columns () =
  try
    let ic = Unix.open_process_in "stty size 2>/dev/null" in
    let l = try input_line ic with End_of_file -> "" in
    ignore (Unix.close_process_in ic);
    match String.split_on_char ' ' (String.trim l) with
    | [ _; c ] -> int_of_string c
    | _ -> 80
  with _ -> 80

let byte_buf = Bytes.create 1
let read_byte () : int option =
  match Unix.read Unix.stdin byte_buf 0 1 with
  | 0 -> None
  | _ -> Some (Char.code (Bytes.get byte_buf 0))
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> Some (-1)

let ready (secs : float) : bool =
  match Unix.select [ Unix.stdin ] [] [] secs with
  | [], _, _ -> false
  | _ -> true
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> false

let read_key () : key option =
  match read_byte () with
  | None -> None
  | Some (-1) -> Some Other
  | Some b ->
    Some
      (match b with
       | 13 | 10 -> Enter
       | 127 | 8 -> Back
       | 3 -> Interrupt
       | 4 -> Eof
       | 1 -> Home
       | 5 -> End
       | 2 -> Left
       | 6 -> Right
       | 21 -> Kill_line
       | 23 -> Kill_word
       | 27 ->
         if not (ready 0.02) then Other
         else begin
           match read_byte () with
           | Some 91 | Some 79 ->
             let rec params acc =
               match read_byte () with
               | Some c when (c >= 48 && c <= 57) || c = 59 -> params (acc ^ String.make 1 (Char.chr c))
               | Some c -> (acc, c)
               | None -> (acc, 0)
             in
             (match params "" with
              | _, 65 -> Up | _, 66 -> Down | _, 67 -> Right | _, 68 -> Left
              | _, 72 -> Home | _, 70 -> End
              | ("3", 126) -> Del
              | (("1" | "7"), 126) -> Home
              | (("4" | "8"), 126) -> End
              | _ -> Other)
           | _ -> Other
         end
       | b when b >= 32 && b < 127 -> Char (String.make 1 (Char.chr b))
       | b when b >= 0xC0 ->
         let extra = if b < 0xE0 then 1 else if b < 0xF0 then 2 else 3 in
         let bs = Buffer.create 4 in
         Buffer.add_char bs (Char.chr b);
         for _ = 1 to extra do
           match read_byte () with Some c when c >= 0 -> Buffer.add_char bs (Char.chr c) | _ -> ()
         done;
         Char (Buffer.contents bs)
       | _ -> Other)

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
    emit ("\r\027[2K" ^ cur_prompt () ^ shown_text ^ "\r\027[" ^ string_of_int (col + 1) ^ "G")
  in
  (* 下の整形と値を描き直す。入力欄の行に戻って終わる *)
  let draw_all () =
    cols := columns ();
    let rs = Repl.preview s (full ()) in
    let lines = Repl.render ~color:true ~cols:(!cols - 1) rs in
    let shown_text, col, _ = place_cursor () in
    (* 入力の1行目まで戻って、入力の行をすべて描き直す *)
    if !rows_above > 0 then emit ("\027[" ^ string_of_int !rows_above ^ "A");
    emit "\r\027[J";
    let pw = Repl.width prompt in
    List.iteri
      (fun i t -> emit ((if i = 0 then prompt else cont_prompt) ^ Repl.truncate t (max 4 (!cols - pw - 1)) ^ "\n"))
      !prev;
    rows_above := List.length !prev;
    emit (cur_prompt () ^ shown_text);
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
         | Other -> ());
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

let () =
  match List.tl (Array.to_list Sys.argv) with
  | [] -> repl ~load:None
  | [ "-i"; p ] -> repl ~load:(Some p)
  | [ "--core"; p ] -> run_file ~show_core:true p
  | [ p ] when String.length p > 0 && p.[0] <> '-' -> run_file ~show_core:false p
  | _ -> prerr_endline "使い方: isara [-i ファイル.sara | [--core] ファイル.sara]"; exit 2
