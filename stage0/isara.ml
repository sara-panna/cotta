(* 使い方: isara                      カード画面(TUI)に入る
           isara -i ファイル.sara     ファイルの定義を土台にして、カード画面に入る
           isara ファイル.sara        main の値を表示する
           isara --core ファイル.sara 展開した Core を sara の順で表示する
           isara --core-sexp ファイル.sara  同じ Core を S式で(機械で比べる用)
           isara --core-data ファイル.sara  Core と core.ml で動かした結果を、core_eval.sara のデータとして
                                            (差分テスト用。比べられないときは何も書かず、終了コード 3)
           isara --check-data ファイル.sara Core、シグネチャ、構成子の表と ccheck.ml の結果を、core/check.sara のデータとして

   カード画面は、入力をノートのようにカードにして縦に並べる(tui.ml)。端末が要る。
   端末でなければ(パイプで繋いだときは)、1行ずつ読んで、飾りなしで同じ表を出す。 *)

let read_file path = In_channel.with_open_bin path In_channel.input_all

(* ---- ファイルを走らせる ---- *)

(* 利用者のシグネチャを、書いたとおりに抜き出す。行の頭の「[rec] 名前 :」から ; まで。
   (名前の列, 文)。名前の列は、先頭の名前と、and の後の名前。Core の書き出しで、定義の前に書き写す *)
let signatures src =
  let lines = String.split_on_char '\n' src in
  let words s =
    String.split_on_char ' ' (String.map (fun c -> if c = '\t' || c = '\n' then ' ' else c) s)
    |> List.filter (( <> ) "")
  in
  let is_sig l =
    l <> "" && l.[0] <> ' ' && l.[0] <> '\t' && l.[0] <> '('
    && (match words l with
        | "rec" :: _ :: ":" :: _ | "rec" :: _ :: ":=" :: _ -> List.nth (words l) 2 = ":"
        | _ :: ":" :: _ -> true
        | _ -> false)
  in
  let names stmt =
    let rec go = function
      | "and" :: n :: rest -> n :: go rest
      | _ :: rest -> go rest
      | [] -> []
    in
    match words stmt with
    | "rec" :: n :: rest | n :: rest -> n :: go rest
    | [] -> []
  in
  let rec collect acc cur = function
    | [] -> List.rev acc
    | l :: rest ->
        (match cur with
         | Some c ->
             let c = c ^ "\n" ^ l in
             if String.contains l ';' then collect ((names c, c) :: acc) None rest
             else collect acc (Some c) rest
         | None when is_sig l ->
             if String.contains l ';' then collect ((names l, l) :: acc) None rest
             else collect acc (Some l) rest
         | None -> collect acc None rest)
  in
  collect [] None lines

(* 利用者の type / typealias 宣言を、書いたとおりに抜き出す(行の頭から ; まで)。
   Core は和を番号で持つが、読み直すときに構成子の名前と番号を同じにするため、Core の前に置く *)
let type_decls src =
  let lines = String.split_on_char '\n' src in
  let starts l = let t = String.trim l in
    List.exists (fun k -> String.length t > String.length k && String.sub t 0 (String.length k) = k)
      [ "type "; "typealias " ] in
  (* 行の中のコメント (* … *) の ; は、宣言の終わりではない *)
  let ends l =
    let n = String.length l in
    let rec scan i depth =
      if i >= n then false
      else if i + 1 < n && l.[i] = '(' && l.[i + 1] = '*' then scan (i + 2) (depth + 1)
      else if i + 1 < n && l.[i] = '*' && l.[i + 1] = ')' && depth > 0 then scan (i + 2) (depth - 1)
      else if l.[i] = ';' && depth = 0 then true
      else scan (i + 1) depth
    in
    scan 0 0
  in
  let rec go acc cur = function
    | [] -> List.rev acc
    | l :: rest ->
        (match cur with
         | Some c ->
             let c = c ^ "\n" ^ l in
             if ends l then go (c :: acc) None rest else go acc (Some c) rest
         | None when starts l ->
             if ends l then go (l :: acc) None rest else go acc (Some l) rest
         | None -> go acc None rest)
  in
  go [] None lines

(* さらりの名前を付け替えたとき(後から同じ名前が定義されて隠れたとき)、シグネチャの中の名前も付け替える。
   語の切れ目は、名前に使える文字(英数字、_、'、?、ASCII の外)の外 *)
let rename_sig renames (names, text) =
  let is_name_char c = c = '_' || c = '\'' || c = '?' || Char.code c >= 128
                       || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') in
  let replace_word text (x, y) =
    let n = String.length x and m = String.length text in
    let rec go i =
      if i + n > m then text
      else if String.sub text i n = x
              && (i = 0 || not (is_name_char text.[i - 1]))
              && (i + n = m || not (is_name_char text.[i + n]))
      then String.sub text 0 i ^ y ^ String.sub text (i + n) (m - i - n)
      else go (i + 1)
    in
    go 0
  in
  let hit = List.filter (fun (x, _) -> List.mem x names) renames in
  (List.map (fun n -> match List.assoc_opt n renames with Some y -> y | None -> n) names,
   List.fold_left replace_word text hit)

let run_file ?(sexp = false) ~show_core path =
  let src = read_file path in
  try
    let defs = Front.compile src in
    Show.brackets := !Front.brackets;
    (* さらり(saralib)から読んだものも、Core に書き出す。書き出した Core はコアのファイルなので、
       読み直すときに std は足されない。型の宣言とシグネチャも、さらりのものを先に置く *)
    let libs = !Front.last_libs in
    let decls = List.concat_map (fun (lb : Front.lib) -> type_decls lb.text) libs @ type_decls src in
    let sigs =
      List.concat_map (fun (lb : Front.lib) -> List.map (rename_sig lb.renames) (signatures lb.text)) libs
      @ signatures src
    in
    if show_core then
      print_endline
        ((if sexp then ""
          else "(*# core #*)\n\n"
               ^ (match decls with [] -> "" | ts -> String.concat "\n" ts ^ "\n\n"))
         ^ String.concat "\n\n"
           (List.map (fun g -> if sexp then Core.group_to_string g else Show.group_to_sara ~sigs g)
              (* 標準の関数(map など)は書かない。書き出した Core を読み直すと、標準からまた足される *)
              (if sexp then defs
               else List.filter (fun (g : Core.group) -> not (List.exists (fun (d : Core.def) -> List.mem d.name !Front.std_library) g.defs)) defs)))
    else
      let env = Core.run defs in
      match Core.Env.find_opt "main" env with
      | Some v -> print_endline ("main = " ^ Core.show v)
      | None -> prerr_endline "main がありません"; exit 1
  with
  | Front.Compile_error m -> prerr_endline ("コンパイルエラー: " ^ m); exit 1
  | Core.Runtime_error m -> prerr_endline ("実行時エラー: " ^ m); exit 1
  | Stack_overflow -> prerr_endline "実行時エラー: スタックがあふれました"; exit 1

(* ---- 端末でないとき: 1行ずつ読む ---- *)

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

(* ---- 入口 ---- *)

let interactive ~load =
  let defs =
    match load with
    | None -> ""
    | Some path ->
      (try ignore (Front.compile (read_file path)); read_file path
       with Front.Compile_error m -> prerr_endline ("コンパイルエラー: " ^ m); exit 1)
  in
  if Unix.isatty Unix.stdin && Unix.isatty Unix.stdout then Tui.run ~defs
  else repl_plain (Repl.make ~defs ())

let () =
  match List.tl (Array.to_list Sys.argv) with
  | [] -> interactive ~load:None
  | [ "-i"; p ] -> interactive ~load:(Some p)
  | [ "--core"; p ] -> run_file ~show_core:true p
  | [ "--core-sexp"; p ] -> run_file ~sexp:true ~show_core:true p
  | [ "--check-data"; p ] ->
      let src = read_file p in
      (match Front.compile ~core_check:false src with
       | defs ->
           let libs = List.map (fun (lb : Front.lib) -> (lb.rel, lb.text, lb.renames)) !Front.last_libs in
           (match Checkdata.differential ~libs src defs with Some s -> print_string s | None -> exit 3)
       | exception Front.Compile_error m -> prerr_endline ("コンパイルエラー: " ^ m); exit 1)
  | [ "--core-data"; p ] ->
      (match Front.compile (read_file p) with
       | defs -> (match Coredata.differential defs with Some s -> print_string s | None -> exit 3)
       | exception Front.Compile_error m -> prerr_endline ("コンパイルエラー: " ^ m); exit 1)
  | [ p ] when String.length p > 0 && p.[0] <> '-' -> run_file ~show_core:false p
  | _ -> prerr_endline "使い方: isara [-i ファイル.sara | [--core] ファイル.sara]"; exit 2
