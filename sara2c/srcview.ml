(* srcview.ml -- 生成する C の関数の上に並べる、元の sara の文。

   sara2c の出力は、sara と C の対訳として読めるようにする: 関数の上に、その関数のもとになった
   シグネチャと定義を、書かれたまま // のコメントで置く。
   文の切れ目は、シグネチャを読むのと同じ字句(Types.tokenize)で決める。読めない文は、黙って並べない(見た目だけのもの)。 *)

type stmt = { text : string; file : string; line : int; mutable shown : bool }

type t = {
  sigs : (string, stmt) Hashtbl.t; (* 定義の名前 → シグネチャの文 *)
  defs : (string, stmt) Hashtbl.t; (* 定義の名前 → 定義の文 *)
  types : (string, stmt) Hashtbl.t; (* 型の名前 → type の文 *)
}

(* これより長い文は、途中までにして、続きの場所を書く *)
let max_lines = 30

let empty () = { sigs = Hashtbl.create 64; defs = Hashtbl.create 64; types = Hashtbl.create 16 }

(* ファイル 1 つぶんの文を読み足す。rename は、隠されて付け替えた名前(さらり)を新しい名前にする *)
let add (t : t) ~file ?(rename = Fun.id) (src : string) =
  match Types.tokenize src with
  | exception _ -> ()
  | toks ->
      List.iter
        (fun (lo, hi) ->
          let st = Types.sub_toks toks lo hi in
          if Array.length st > 0 then begin
            let a = st.(0).a in
            let b = if hi < Array.length toks then toks.(hi).b else st.(Array.length st - 1).b in
            let s = { text = String.sub src a (b - a); file; line = Types.line_of src a; shown = false } in
            let put tbl n = Hashtbl.replace tbl (rename n) s in
            if Types.is_word "type" st.(0) then begin
              if Array.length st > 1 then put t.types st.(1).s
            end
            else begin
              match Types.definitions st with
              | exception _ -> ()
              | [] ->
                  List.iter
                    (fun part ->
                      match (Types.read_sig Types.empty part).sigs with
                      | exception _ -> ()
                      | l -> List.iter (fun (n, _) -> put t.sigs n) l)
                    (Types.sig_parts st)
              | ds -> List.iter (fun (n, _, _, _) -> put t.defs n) ds
            end
          end)
        (Types.statements toks)

(* コンパイラが持っている標準の定義の、ファイルの代わりの名前 *)
let builtin = "標準"

(* Front.compile のあとで呼ぶ(読んださらりは Front.last_libs にある) *)
let of_program ~(file : string) (src : string) : t =
  let t = empty () in
  add t ~file:builtin Stdsrc.source;
  List.iter
    (fun (lb : Front.lib) ->
      add t ~file:lb.rel ~rename:(fun n -> match List.assoc_opt n lb.renames with Some y -> y | None -> n) lb.text)
    !Front.last_libs;
  add t ~file (Front.take_head src).body;
  t

(* // のコメントにしても、C のコンパイラと読み手が迷わないようにする:
   見えない書式文字(右から左への切り替えなど)と制御文字は · に、行の終わりの \ は次の行をのみ込むので全角にする *)
let comment_line s =
  let b = Buffer.create (String.length s + 4) in
  let i = ref 0 in
  while !i < String.length s do
    let d = String.get_utf_8_uchar s !i in
    let len = Uchar.utf_decode_length d in
    let u = Uchar.to_int (Uchar.utf_decode_uchar d) in
    let hidden =
      (not (Uchar.utf_decode_is_valid d))
      || (u < 0x20 && u <> 0x09) || (u >= 0x7F && u <= 0x9F) || u = 0x061C
      || (u >= 0x200B && u <= 0x200F) || (u >= 0x2028 && u <= 0x202E) || (u >= 0x2066 && u <= 0x2069) || u = 0xFEFF
    in
    Buffer.add_string b (if hidden then "·" else String.sub s !i len);
    i := !i + len
  done;
  let s = Buffer.contents b in
  let rec rstrip n = if n > 0 && (s.[n - 1] = ' ' || s.[n - 1] = '\t') then rstrip (n - 1) else n in
  let s = String.sub s 0 (rstrip (String.length s)) in
  let n = String.length s in
  let ends x = String.ends_with ~suffix:x s in
  let s = if ends "\\" then String.sub s 0 (n - 1) ^ "\xEF\xBC\xBC" else if ends "??/" then s ^ " ." else s in
  if s = "" then "//\n" else "// " ^ s ^ "\n"

let show (s : stmt) : string =
  if s.shown then ""
  else begin
    s.shown <- true;
    let ls = String.split_on_char '\n' s.text in
    let ls = List.map (fun l -> if String.ends_with ~suffix:"\r" l then String.sub l 0 (String.length l - 1) else l) ls in
    let n = List.length ls in
    let head = if n > max_lines then List.filteri (fun i _ -> i < max_lines) ls else ls in
    String.concat "" (List.map comment_line head)
    ^ if n > max_lines then Printf.sprintf "// …(あと %d 行。%s の %d 行目から)\n" (n - max_lines) s.file s.line else ""
  end

(* 定義 name の上に置くコメント。同じ文を 2 度は書かない(呼び合う組のシグネチャは、組の最初の定義の上に出る) *)
let def_comment (t : t) name =
  String.concat ""
    (List.filter_map (fun tbl -> Option.map show (Hashtbl.find_opt tbl name)) [ t.sigs; t.defs ])

let type_comment (t : t) name = match Hashtbl.find_opt t.types name with Some s -> show s | None -> ""

(* その定義や型を書いてあるファイル(さらりの相対パス) *)
let file_of_def (t : t) name =
  match Hashtbl.find_opt t.defs name with Some s -> Some s.file | None -> Option.map (fun s -> s.file) (Hashtbl.find_opt t.sigs name)

let file_of_type (t : t) name = Option.map (fun s -> s.file) (Hashtbl.find_opt t.types name)
