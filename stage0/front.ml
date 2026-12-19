(* PN stage0 の前半: PN の一部を読んで Core にする。型の検査は Types.check_source(シグネチャを頼りにした検査)に任せる。

   使える形:
     定義   [rec] 名前 引数... := 式 [and 名前 引数... := 式 ...] ;
     シグネチャ   名前 : 型 ;            (中身は読み飛ばす)
     式     ->、穴 _、①〜⑳、( a | b )、<a, b>、(:)、(:)?、(条件)?、
            { Up(h | t) |-> 式 ; Down |-> 式 }、inU、inD、
            + - * / mod = < >、条件ガード { (条件)? -> 式 ; else -> 式 }、整数、文字列、(* コメント *) *)

open Core

exception Compile_error of string

let error line msg =
  raise (Compile_error (Printf.sprintf "%d行目: %s" line msg))

(* ---- 字句 ---- *)

(* f"…" の部品: 文字列の部分と、{ } の中の式(のソースと、その始まりの行) *)
type fpart = FText of string | FCode of string * int

type token =
  | NAME of string
  | NUM of int64
  | STR of string
  | CHR of int                     (* 'a' *)
  | FSTR of fpart list             (* f"…{式}…" *)
  | HOLE_AT of int
  | SYM of string
  | EOF

let symbols =
  (* 長いものを先に調べる *)
  [ "|->"; "->?"; "->"; ":="; "=>"; "+|"; "("; ")"; "{"; "}"; "<"; ">"; "|"; ";";
    ":"; "?"; "#"; "["; "]"; "++"; "+"; "-"; "*"; "/"; "="; "." ; ","]

(* いま読んだファイルに (*# core #*) の印があったか *)
let core_file = ref false

(* 文字列のエスケープ(改行 n、タブ t、ほかの字はそのまま、u{HEX} は Unicode のスカラ値)。i はバックスラッシュの次の位置。読んだ字を b に足して、次の位置を返す *)
let escape line src i b =
  let n = String.length src in
  match src.[i] with
  | 'n' -> Buffer.add_char b '\n'; i + 1
  | 't' -> Buffer.add_char b '\t'; i + 1
  | 'u' when i + 1 < n && src.[i + 1] = '{' ->
      let close = try String.index_from src (i + 2) '}' with Not_found -> raise (Compile_error (Printf.sprintf "%d行目: %s" line "\\u{ が閉じていません")) in
      let hex = String.sub src (i + 2) (close - i - 2) in
      let bad () = raise (Compile_error (Printf.sprintf "%d行目: %s" line ("\\u{" ^ hex ^ "} は Unicode のスカラ値ではありません"))) in
      if hex = "" || String.length hex > 6
         || not (String.for_all (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')) hex)
      then bad ();
      let cp = int_of_string ("0x" ^ hex) in
      if not (Uchar.is_valid cp) then bad ();
      Buffer.add_utf_8_uchar b (Uchar.of_int cp);
      close + 1
  | ch -> Buffer.add_char b ch; i + 1

let lex ?(line0 = 1) (src : string) : (token * int) array =
  let n = String.length src in
  let out = ref [] and line = ref line0 and i = ref 0 in
  let starts s =
    let k = String.length s in
    !i + k <= n && String.sub src !i k = s
  in
  let push t = out := (t, !line) :: !out in
  (* (*# core #*): コンパイラが書いた Core の印。コードより前にだけ置ける。
     この印があると、コンパイラの付けた名前(%in など)を読める *)
  let core = ref false in
  (* i バイト目の字(UTF-8)を読む: (コードポイント, バイト数, 正しい UTF-8 か) *)
  let decode i =
    let d = String.get_utf_8_uchar src i in
    (Uchar.to_int (Uchar.utf_decode_uchar d), Uchar.utf_decode_length d, Uchar.utf_decode_is_valid d)
  in
  while !i < n do
    let c = src.[!i] in
    if c = '\n' then (incr line; incr i)
    else if c = ' ' || c = '\t' || c = '\r' then incr i
    else if starts "(*#" then begin
      let l0 = !line and j0 = !i + 3 in
      while !i < n && not (starts "#*)") do
        if src.[!i] = '\n' then incr line;
        incr i
      done;
      if !i >= n then error l0 "(*# が #*) で閉じていません";
      let word = String.trim (String.sub src j0 (!i - j0)) in
      i := !i + 3;
      if !out <> [] then error l0 "印(core など)は、ファイルの先頭(コードより前)に置きます";
      if word = "core" then (core := true; core_file := true)
      else error l0 ("知らない印です: " ^ word)
    end
    else if starts "(*" then begin
      i := !i + 2;
      while !i < n && not (starts "*)") do
        if src.[!i] = '\n' then incr line;
        incr i
      done;
      if !i >= n then error !line "コメントが閉じていません";
      i := !i + 2
    end
    else if (let cp, _, ok = decode !i in ok && cp >= 0x2460 && cp <= 0x2473) then begin
      (* ①〜⑳(U+2460〜2473)は、_.1 〜 _.20 の短縮形 *)
      let cp, len, _ = decode !i in
      push (HOLE_AT (cp - 0x245F));
      i := !i + len
    end
    else if starts "f\"" then begin
      (* f"…{式}…": 補間文字列。部品に分けて FSTR にする(パーサーが <"…", 式, "…"> -> concat に展開する)。
         波括弧そのものは {{ と }} と書く。文字列の部分のエスケープは "…" と同じ *)
      let l0 = !line in
      let parts = ref [] and b = Buffer.create 16 in
      let flush () = if Buffer.length b > 0 then (parts := FText (Buffer.contents b) :: !parts; Buffer.clear b) in
      i := !i + 2;
      let closed = ref false in
      while not !closed do
        if !i >= n then error l0 "f\"…\" が閉じていません";
        let c = src.[!i] in
        if c = '"' then (closed := true; incr i)
        else if c = '\\' && !i + 1 < n then i := escape !line src (!i + 1) b
        else if starts "{{" then (Buffer.add_char b '{'; i := !i + 2)
        else if starts "}}" then (Buffer.add_char b '}'; i := !i + 2)
        else if c = '}' then error !line "f\"…\" の中で波括弧そのものを書くときは、}} と 2 つ重ねます"
        else if c = '{' then begin
          (* { から、対になる } まで。中の "…" は読み飛ばす *)
          flush ();
          let cl = !line in
          incr i;
          let start = !i and depth = ref 1 in
          while !depth > 0 do
            if !i >= n then error cl "f\"…\" の { が閉じていません";
            (match src.[!i] with
             | '{' -> incr depth
             | '}' -> decr depth
             | '\n' -> incr line
             | '"' ->
                 incr i;
                 while !i < n && src.[!i] <> '"' do (if src.[!i] = '\\' then incr i); incr i done
             | _ -> ());
            incr i
          done;
          let code = String.sub src start (!i - 1 - start) in
          if String.trim code = "" then error cl "f\"…\" の { } の中に式がありません";
          parts := FCode (code, cl) :: !parts
        end
        else (if c = '\n' then incr line; Buffer.add_char b c; incr i)
      done;
      flush ();
      out := (FSTR (List.rev !parts), l0) :: !out
    end
    else if (let cp, _, ok = decode !i in ok && Unicode_ident.is_start cp) then begin
      (* 名前は、どの言語の字でも書ける(Unicode の XID_Start / XID_Continue)。' も使える *)
      let j = ref !i in
      let go = ref true in
      while !go && !j < n do
        let cp, len, ok = decode !j in
        if (ok && Unicode_ident.is_continue cp) || cp = 0x27 then j := !j + len
        else go := false
      done;
      (* maximumBy? のように、名前の末尾の ? は名前の一部 *)
      if !j < n && src.[!j] = '?' then incr j;
      push (NAME (String.sub src !i (!j - !i)));
      i := !j
    end
    else if !core && c = '%' && !i + 1 < n
            && (let cp, _, ok = decode (!i + 1) in ok && Unicode_ident.is_start cp) then begin
      (* (*# core #*) のあるファイルでは、% で始まる名前(コンパイラの付けた名前)を読む *)
      let j = ref (!i + 1) in
      let go = ref true in
      while !go && !j < n do
        let cp, len, ok = decode !j in
        if (ok && Unicode_ident.is_continue cp) || cp = 0x27 then j := !j + len else go := false
      done;
      (* ' と末尾の ? は、ふつうの名前と同じく名前の一部(さらりの定義を付け替えた名前 %std_list'find? など) *)
      if !j < n && src.[!j] = '?' then incr j;
      push (NAME (String.sub src !i (!j - !i)));
      i := !j
    end
    else if c = '%' && not !core then
      error !line "% で始まる名前は、コンパイラが付けた名前です。ファイルの先頭に core の印があるときだけ書けます"
    else if c >= '0' && c <= '9' then begin
      (* 数字で始まる字句は、くっついた英数字と _ を最後まで読んでから、形で意味を決める。
         42、1_000_000、0xFF、0b1010、0o755(sara-lang の言語仕様「数値とリテラル」)。表にない形はエラー *)
      let j = ref !i in
      let word c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' in
      while !j < n && word src.[!j] do incr j done;
      let w = String.sub src !i (!j - !i) in
      let digits_ok base body =
        body <> "" && body.[0] <> '_'
        && String.for_all
             (fun c ->
               c = '_'
               || (match base with
                   | 2 -> c = '0' || c = '1'
                   | 8 -> c >= '0' && c <= '7'
                   | 10 -> c >= '0' && c <= '9'
                   | _ -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')))
             body
      in
      let base, body =
        if String.length w > 2 && w.[0] = '0' then
          match w.[1] with
          | 'x' -> (16, String.sub w 2 (String.length w - 2))
          | 'b' -> (2, String.sub w 2 (String.length w - 2))
          | 'o' -> (8, String.sub w 2 (String.length w - 2))
          | _ -> (10, w)
        else (10, w)
      in
      if not (digits_ok base body) then
        error !line ("読めない数です: " ^ w ^ "(書ける形は 42、1_000_000、0xFF、0b1010、0o755。幅の接尾辞 42u8 はまだ読めません)");
      (* OCaml の Int64.of_string は 0x の形で int64 の上限を超えると負に回り込むので、符号で確かめる *)
      (match Int64.of_string_opt (if base = 10 then w else "0" ^ String.make 1 w.[1] ^ body) with
       | Some v when Int64.compare v 0L >= 0 -> push (NUM v)
       | _ -> error !line ("整数が大きすぎます: " ^ w));
      i := !j
    end
    else if c = '\'' then begin
      (* 'a' は Char(Unicode のスカラ値 1 つ)。エスケープは文字列と同じ(\n \t \u{HEX} \' \\) *)
      let b = Buffer.create 4 in
      let j =
        if !i + 1 < n && src.[!i + 1] = '\\' && !i + 2 < n then escape !line src (!i + 2) b
        else if !i + 1 < n && src.[!i + 1] <> '\'' && src.[!i + 1] <> '\n' then begin
          let _, len, ok = decode (!i + 1) in
          if not ok then error !line "Char が正しい UTF-8 ではありません";
          Buffer.add_string b (String.sub src (!i + 1) len);
          !i + 1 + len
        end
        else error !line "Char の中身がありません('a' のように 1 字を書きます)"
      in
      let text = Buffer.contents b in
      if j >= n || src.[j] <> '\'' then error !line "Char は 1 字です('a' のように書き、' で閉じます)";
      let d = String.get_utf_8_uchar text 0 in
      if Uchar.utf_decode_length d <> String.length text then error !line "Char は 1 字です('a' のように書き、' で閉じます)";
      push (CHR (Uchar.to_int (Uchar.utf_decode_uchar d)));
      i := j + 1
    end
    else if c = '"' then begin
      let b = Buffer.create 16 in
      incr i;
      while !i < n && src.[!i] <> '"' do
        if src.[!i] = '\\' && !i + 1 < n then i := escape !line src (!i + 1) b
        else begin
          Buffer.add_char b src.[!i];
          incr i
        end
      done;
      if !i >= n then error !line "文字列が閉じていません";
      incr i;
      push (STR (Buffer.contents b))
    end
    else if c = '<' && !i + 1 < n
            && not (List.mem src.[!i + 1] [ ' '; '\t'; '\r'; '\n' ]) then
      (* 比較の < は前後に空白が必要なので、直後に空白がない < はリストの始まり *)
      (push (SYM "<list"); incr i)
    else
      match List.find_opt starts symbols with
      | Some s -> push (SYM s); i := !i + String.length s
      | None ->
          let _, len, ok = decode !i in
          if not ok then error !line "不正な UTF-8 のバイト列があります"
          else error !line ("読めない文字があります: " ^ String.sub src !i len)
  done;
  push EOF;
  Array.of_list (List.rev !out)

(* ---- 構文 ---- *)

type expr =
  | Hole                             (* _ *)
  | Dot of expr * int                (* e.1 は e の 1 番目。① は _.1 と同じ。番号は 1 始まり *)
  | Name of string * int             (* 名前, 行 *)
  | Lit of const
  | Pair of expr list                (* ( a | b ) と () *)
  | ListLit of expr list
  | ConsFn                           (* (:) *)
  | ConcatFn                         (* concat(Str* を 1 つの Str に)。f"…" の展開先 *)
  | ConsTest                         (* (:)? *)
  | Cond of expr * int               (* ( 条件 )? *)
  | Apply of expr * expr             (* f a *)
  | QCall of expr * int
      (* same 1? のように、呼び出しの終わりに ? を書いたもの。? は頭の名前の印(問い)。
         どの名前の印かは、名前の表を見て lower で決める(resolve_q) *)
  | Op of prim * expr * expr
  | Cmp of test * expr * expr        (* 比べる式 a = b、a < b(a > b は b < a)。ガードとセンサーの中だけ *)
  | Pipe of expr * (expr * int) list (* 先頭, 段(式, 行) *)
  | Recv of string list * expr * int  (* (h | t) |-> 本体: 流れてきた値を名前に受ける(束縛)。パイプの段としてだけ書ける *)
  | Ctor of string option * string * int
      (* 構成子。色.Red は Some 色(型を明示)、.Red は None(シグネチャなどの期待型で決める)。行 *)
  | Try of expr * int                (* ->? の段。成功側(Up)だけを進める。パイプの段としてだけ書ける *)
  | Box of bool * expr * int
      (* 箱。fn [ 本体 ] は入力を受ける関数(本体の _ が入力)、[ 本体 ] は札のない箱(() を受けて本体を評価する)。
         矢印に乗せると開ける。fn [ x |-> 本体 ] のように、本体の頭で入力を名前に受けてもよい *)
  | Branch of (bpat * expr) list * (expr * int) option
      (* 枝(パターン, 本体)の列と、最後の else |-> 本体。名前は lower で表を引く *)
  | Guard of (expr * expr * int) list * expr   (* (条件, 式, 行) の列と else *)

(* 枝のパターン。構成子の名前(色.Red のように型を明示してもよい)と、その中身のパターン。
   Up(h | t) の名前は、パース時に本体の Recv(名前を受ける段)に書き換えるので、ここには残らない。
   Down(ParseErr(p))(糖衣 d'ParseErr(p))の内側は sub に入れ子で持つ。パターンは途中で止めてよい(Down) *)
and bpat = { pname : string; pline : int; sub : bpat option }

type definition = {
  dname : string;
  params : string list;
  rhs : expr;
  line : int;
}

type item =
  | Signature of string * string option list * int option
      (* 名前, => で区切った各部分の型(型の名前ひとつのときだけ Some)。最後が結果、それより前が引数。
         一番右を [ データ => 結果 ] と書いたときは、括弧の前の引数(設定)の数 *)
  | Group of bool * definition list  (* rec か, 定義の組 *)
  | Declare of string list * int     (* rec a : 型 and b : 型; の組の宣言(仲間の名前, 行)。仲間は下で定義する *)
  | Sigs of (string * string option list * int option) list * int   (* 読んでいる途中だけ使う。Signature と Declare に分ける *)
  | Type of string * string list     (* type 宣言(登録は読んだ時点で済んでいる) *)
  | Alias of string                  (* 別名の定義(同上) *)
  | Vis of int                       (* この項目から見える宣言の番号(上から下へ) *)

type state = {
  toks : (token * int) array;
  mutable pos : int;
  mutable in_list : bool;          (* リストの中の > は閉じ括弧 *)
}

let peek st = fst st.toks.(st.pos)
let peek2 st = fst st.toks.(min (st.pos + 1) (Array.length st.toks - 1))
let peek3 st = fst st.toks.(min (st.pos + 2) (Array.length st.toks - 1))
let line st = snd st.toks.(st.pos)
let advance st = st.pos <- st.pos + 1

let accept st s =
  if peek st = SYM s then (advance st; true) else false

let expect st s =
  if not (accept st s) then error (line st) ("ここには " ^ s ^ " が必要です")

let name st =
  match peek st with
  | NAME x -> advance st; x
  | _ -> error (line st) "ここには名前が必要です"

(* ( 名前 | 名前 ... ) |-> か 名前 |-> が続くか(流れてきた値を名前に受ける段) *)
let recv_ahead st =
  let n = Array.length st.toks in
  let tok i = if st.pos + i < n then fst st.toks.(st.pos + i) else EOF in
  let rec names i =
    match tok i with
    | NAME _ ->
        (match tok (i + 1) with
         | SYM "|" -> names (i + 2)
         | SYM ")" -> tok (i + 2) = SYM "|->"
         | _ -> false)
    | _ -> false
  in
  (tok 0 = SYM "(" && names 1)
  || (match tok 0, tok 1, tok 2 with
      | NAME _, SYM "|->", _ -> true
      | SYM "(", SYM ")", SYM "|->" -> true   (* () |-> は、() を受ける(名前は付けない) *)
      | _ -> false)

let rec pipeline st =
  let head = comparison st in
  let rec stages acc =
    if peek st = SYM "->?" then begin
      let l = line st in
      advance st;
      let s = comparison st in
      stages ((Try (s, l), l) :: acc)
    end else
    if accept st "->" then begin
      let l = line st in
      (* { の次が「構成子の名前 |->」(か # のメモ)なら、構成子ごとの分岐。
         名前のあとに ( が来る形(Up(h | t) |-> …)は、ガードの (条件)? と見分けがつかないので、
         標準の表にある名前のときだけ分岐とみなす *)
      let two_way =
        peek st = SYM "{"
        && (match peek2 st, peek3 st with
            | NAME n, SYM "#" -> n <> "else"
            | NAME _, SYM "|->" -> true   (* 分岐の else は |->、ガードの else は -> *)
            | NAME n, SYM "(" -> Prelude.find_pattern n <> None || lane_prefix n <> None
            | NAME n, SYM "." -> List.mem n (Prelude.sums ())   (* 色.Red |-> … *)
            | _ -> false)
      in
      let s =
        if recv_ahead st then recv st
        else if two_way then branch st
        else comparison st
      in
      stages ((s, l) :: acc)
    end else List.rev acc
  in
  match stages [] with [] -> head | s -> Pipe (head, s)

and comparison st =
  let a = concatenation st in
  if accept st "=" then Cmp (Eq, a, concatenation st)
  else if accept st "<" then Cmp (Lt, a, concatenation st)
  else if (not st.in_list) && accept st ">" then Cmp (Lt, concatenation st, a)
  else a

(* a ++ b はリストをつなぐ(右結合、+ より弱く、比較より強い)。prelude の std'append の呼び出しにする *)
and concatenation st =
  let a = additive st in
  let l = line st in
  if accept st "++" then Apply (Name ("std'append", l), Pair [ a; concatenation st ]) else a

and additive st =
  let rec go a =
    if accept st "+" then go (Op (Add, a, term st))
    else if accept st "-" then go (Op (Sub, a, term st))
    else a
  in
  go (term st)

and term st =
  let rec go a =
    if accept st "*" then go (Op (Mul, a, application st))
    else if accept st "/" then go (Op (Div, a, application st))
    else if peek st = NAME "mod" then (advance st; go (Op (Mod, a, application st)))
    else a
  in
  go (application st)

and application st =
  let starts_atom () =
    match peek st with
    | NAME ("mod" | "and" | "rec") -> false
    | NAME _ | NUM _ | STR _ | FSTR _ | CHR _ | HOLE_AT _ | SYM "(" -> true
    | SYM "<list" -> true
    | _ -> false
  in
  (* 引数の fn [ ] はカッコで包む。map fn [ … ] は「map fn」に見えるから(sara-lang の持ち主の決定、2026-12-11) *)
  let rec go f =
    if peek st = NAME "fn" && peek2 st = SYM "[" then
      error (line st) "fn [ ] を引数に渡すときは、カッコで包みます。例: map (fn [ x |-> x + 1 ])"
    else if starts_atom () then go (Apply (f, atom st))
    else f
  in
  let l = line st in
  match go (atom st) with
  | Apply _ as e when peek st = SYM "?" ->
      (* 呼び出しの終わりの ?(x -> same 1?、xs -> in <1, 2>?)。問いの名前の印(sara-lang、2026-12-12) *)
      advance st; QCall (e, l)
  | e -> e

(* 後ろに .1 と付けて、組の何番目かを取れる: _.1、(a | b).2。
   つなげて書くのは許さない。_.1.2 や ①.1 ではなく、(_.1).2、(①).1 のように括弧で囲む
   (user.data.address より (user.data).address のほうが、どこで取っているか見えるから) *)
and atom st =
  let l = line st in
  let already =
    (match peek st with HOLE_AT _ -> true | SYM "." -> true | _ -> false)
    || (match peek st, peek2 st, peek3 st with
        | NAME x, SYM ".", NAME _ -> List.mem x (Prelude.sums ())
        | _ -> false)
  in
  let e = atom_head st in
  if peek st <> SYM "." then e
  else begin
    let chain () = error l "つなげて書けません。(_.1).2 のように括弧で囲みます" in
    if already then chain ();
    advance st;
    match peek st with
    | NUM n when n >= 1L && n <= 1_000_000L ->
        advance st;
        if peek st = SYM "." then chain ();
        Dot (e, Int64.to_int n)
    | NUM _ -> error l "番号は 1 から始まります(.1 が 1 番目)"
    | _ -> error l ". の後には番号を書きます"
  end

and atom_head st =
  let l = line st in
  match peek st with
  | NUM n -> advance st; Lit (Int n)
  | STR s -> advance st; Lit (Str s)
  | CHR c -> advance st; Lit (Char c)
  | FSTR parts -> advance st; fstring parts l
  | HOLE_AT i -> advance st; Dot (Hole, i)
  | NAME "_" -> advance st; Hole
  | SYM "." ->
      (* .Red: 期待される型(シグネチャの結果の型)で決める構成子 *)
      advance st;
      (match peek st with
       | NAME c -> advance st; Ctor (None, c, l)
       | _ -> error l ". の後には、構成子の名前を書きます(.Red)")
  | NAME x when peek2 st = SYM "." && (match peek3 st with NAME _ -> List.mem x (Prelude.sums ()) | _ -> false) ->
      (* 色.Red: 型を明示した構成子 *)
      advance st; advance st;
      let c = name st in
      Ctor (Some x, c, l)
  | NAME "fn" when peek2 st = SYM "[" -> advance st; box st true l
  | SYM "[" -> box st false l
  | NAME x -> advance st; Name (x, l)
  | SYM ("<" | "<list") ->
      advance st;
      if accept st ">" then ListLit []
      else begin
        let rec items acc =
          let e = pipeline st in
          if accept st "," then items (e :: acc)
          else (expect st ">"; List.rev (e :: acc))
        in
        let outer = st.in_list in
        st.in_list <- true;
        let es = items [] in
        st.in_list <- outer;
        ListLit es
      end
  | SYM "{" -> guard st
  | SYM "(" ->
      advance st;
      let outer = st.in_list in
      st.in_list <- false;
      let restore e = st.in_list <- outer; e in
      restore @@
      if accept st ":" then begin
        expect st ")";
        if accept st "?" then ConsTest else ConsFn
      end
      else if accept st ")" then Pair []
      else begin
        let rec items acc =
          let e = pipeline st in
          if accept st "|" then items (e :: acc)
          else (expect st ")"; List.rev (e :: acc))
        in
        match items [] with
        | [ e ] -> if accept st "?" then Cond (e, l) else e
        | es -> Pair es
      end
  | _ -> error l "式が必要です"

(* f"…{e}…" は <"…", e, "…"> -> concat。部品がなければ ""、埋め込みが 1 つだけなら、その式
   (sara-lang の types-and-stdlib.md「補間文字列」)。埋め込みは Str だけ(型の検査が concat : Str* => Str で確かめる) *)
and fstring parts l =
  let part = function
    | FText t -> Lit (Str t)
    | FCode (code, cl) ->
        let sub = { toks = lex ~line0:cl code; pos = 0; in_list = false } in
        let e = pipeline sub in
        if peek sub <> EOF then error (line sub) "f\"…\" の { } の中は、式 1 つです";
        e
  in
  match parts with
  | [] -> Lit (Str "")
  | [ FCode _ as p ] -> part p
  | ps -> Pipe (ListLit (List.map part ps), [ (ConcatFn, l) ])

(* [ 本体 ] と fn [ 本体 ]。本体の頭は、入力を名前に受ける形(x |->、(h | t) |->)でもよい *)
and box st has_input l =
  expect st "[";
  let outer = st.in_list in
  st.in_list <- false;
  let body = if recv_ahead st then Pipe (Hole, [ (recv st, l) ]) else pipeline st in
  st.in_list <- outer;
  expect st "]";
  Box (has_input, body, l)

and guard st =
  let outer = st.in_list in
  st.in_list <- false;
  expect st "{";
  let rec clauses acc =
    let l = line st in
    if peek st = NAME "else" then begin
      advance st;
      expect st "->";
      let fallback = pipeline st in
      ignore (accept st ";");
      expect st "}";
      st.in_list <- outer;
      Guard (List.rev acc, fallback)
    end else begin
      let test =
        match comparison st with
        | Cond (t, _) -> t
        | _ -> error l "ガードは (条件)? -> 式 を並べ、最後に else -> 式 を置きます"
      in
      expect st "->";
      let body = pipeline st in
      if peek st = SYM "}" then error (line st) "ガードの最後には else -> 式 が必要です";
      expect st ";";
      clauses ((test, body, l) :: acc)
    end
  in
  clauses []

(* (h | t) |-> 本体、または x |-> 本体。受ける名前は、本体の中でだけ使える。
   x |-> は (x) |-> と同じ(1 つの名前で、流れてきた値をそのまま受ける) *)
and recv st =
  let l = line st in
  if peek2 st = SYM "|->" then begin
    let x = name st in
    expect st "|->";
    Recv ([ x ], pipeline st, l)
  end else
  let () = expect st "(" in
  if accept st ")" then (expect st "|->"; Recv ([], pipeline st, l)) else
  let rec go acc =
    let x = name st in
    if accept st "|" then go (x :: acc) else (expect st ")"; List.rev (x :: acc))
  in
  let names = go [] in
  expect st "|->";
  Recv (names, pipeline st, l)

(* u'X と d'X は、上 / 下 のレーンの X(Up(X …) / Down(X …))。型の u'T と同じ形 *)
and lane_prefix n =
  if String.length n > 2 && (String.sub n 0 2 = "u'" || String.sub n 0 2 = "d'") then
    Some ((if n.[0] = 'u' then Prelude.name_of sum1 tag1 else Prelude.name_of sum1 tag2), String.sub n 2 (String.length n - 2))
  else None

and branch st =
  expect st "{";
  (* パターン 1 つ。中身の名前の列(葉で受ける名前)と一緒に返す *)
  let rec pattern () =
    let pl = line st in
    let n = name st in
    let n = if List.mem n (Prelude.sums ()) && accept st "." then n ^ "." ^ name st else n in
    match lane_prefix n with
    | Some (lane, inner) ->
        let p, names = rest_of pl inner in
        ({ pname = lane; pline = pl; sub = Some p }, names)
    | None -> rest_of pl n
  and rest_of pl n =
    if accept st "#" then ignore (name st);    (* 人向けのメモ *)
    if accept st "(" then begin
      match peek st with
      | NAME c when Prelude.candidates c <> [] || lane_prefix c <> None || List.mem c (Prelude.sums ()) ->
          (* 入れ子のパターン Down(ParseErr(p)) *)
          let p, names = pattern () in
          expect st ")";
          ({ pname = n; pline = pl; sub = Some p }, names)
      | _ ->
          let rec go acc =
            let x = name st in
            if accept st "|" then go (x :: acc) else (expect st ")"; List.rev (x :: acc))
          in
          ({ pname = n; pline = pl; sub = None }, go [])
    end
    else ({ pname = n; pline = pl; sub = None }, [])
  in
  let rec arms acc =
    let al = line st in
    if peek st = NAME "else" then begin
      (* else |-> は「ほかのどれでもない」を受ける。札をはがさず、値そのものが _ に流れる。一番最後に置く *)
      advance st;
      expect st "|->";
      let body = pipeline st in
      if accept st ";" && peek st <> SYM "}" then error al "else は一番最後に置きます";
      expect st "}";
      (List.rev acc, Some (body, al))
    end else begin
      let p, names = pattern () in
      expect st "|->";
      let body = pipeline st in
      (* 枝の名前 Up(h | t) |-> 本体 は、Up |-> _ -> (h | t) |-> 本体 の糖衣。
         名前を受ける段(Recv)に書き換える。_ は、枝の中身 *)
      let body = if names = [] then body else Pipe (Hole, [ (Recv (names, body, al), al) ]) in
      let acc = (p, body) :: acc in
      if accept st ";" && peek st <> SYM "}" then arms acc
      else (expect st "}"; (List.rev acc, None))
    end
  in
  let a, e = arms [] in
  Branch (a, e)

let definition st =
  let l = line st in
  let n = name st in
  let rec params acc =
    match peek st with
    | NAME x -> advance st; params (x :: acc)
    | _ -> List.rev acc
  in
  let ps = params [] in
  expect st ":=";
  { dname = n; params = ps; rhs = pipeline st; line = l }

(* 最後に program で読んだファイルの、最後の export に並べた名前と行(並べた順)。空なら export なし *)
let program_exports : (string * int) list ref = ref []

(* ファイルの最後の export a, b?, c; を読む(何文に分けてもよいが、後ろに export 以外は続かない) *)
let read_exports st =
  let out = ref [] in
  while peek st <> EOF do
    let l = line st in
    if peek st <> NAME "export" then error l "export は、ファイルの最後(定義より後)にだけ書けます";
    advance st;
    let form () = error l "export の後には、公開する定義の名前を , で区切って並べます(例: export sumTo, loop;)" in
    let rec names () =
      let x = match peek st with NAME x -> advance st; x | _ -> form () in
      let x = if peek st = SYM "?" then (advance st; x ^ "?") else x in
      if List.mem_assoc x !out then error l ("export に " ^ x ^ " が 2 回あります");
      out := (x, l) :: !out;
      if accept st "," then names () else if not (accept st ";") then form ()
    in
    names ()
  done;
  List.rev !out

let program (toks : (token * int) array) : item list =
  let st = { toks; pos = 0; in_list = false } in
  program_exports := [];
  let rec items acc =
    if peek st = EOF then List.rev acc
    else if peek st = NAME "export" && (match peek2 st with NAME _ -> true | _ -> false) then begin
      (* export は、ファイルの最後(定義より後)にだけ書ける。上から下へ読み、並べる名前はもう上で定義してある *)
      let l = line st in
      let n = Array.length st.toks in
      let rec only_exports i =
        if i >= n then true
        else match fst st.toks.(i) with
          | EOF -> true
          | SYM ";" -> (match fst st.toks.(min (i + 1) (n - 1)) with
                        | EOF -> true
                        | NAME "export" -> only_exports (i + 1)
                        | _ -> false)
          | _ -> only_exports (i + 1)
      in
      if not (only_exports st.pos) then error l "export は、ファイルの最後(定義より後)にだけ書けます";
      program_exports := read_exports st;
      List.rev acc
    end
    else begin
      let is_rec = peek st = NAME "rec" in
      if is_rec then advance st;
      let item =
        match peek st, peek2 st with
        | NAME "use", NAME _ when not is_rec ->
            error (line st) "use は、ファイルの先頭(コードより前)にだけ書けます"
        | NAME _, SYM ":" ->
            (* シグネチャは => で区切って、各部分が名前ひとつなら、その型として覚える(あとで型の検査に使う)。
               rec a : 型 and b : 型 と and でつなぐと、たがいに呼び合う組の宣言になる *)
            let l = line st in
            let one () =
              let n = name st in
              expect st ":";
              let segs = ref [] and cur = ref [] in
              (* 一番右の [ データ => 結果 ]: 括弧の外が設定(名前に並べて渡す)、中が -> で流すデータ。
                 括弧の中の => は 1 つだけ(データが 2 つ以上なら束にする) *)
              let depth = ref 0 and arrows = ref 0 and bracket = ref None and inner = ref 0 and closed = ref false in
              while peek st <> SYM ";" && peek st <> NAME "and" && peek st <> EOF do
                if !closed then error (line st) "[ ] は、シグネチャの一番右に置きます(括弧の外が設定、中が流れてくるデータと結果)";
                (match peek st with
                 | SYM "(" -> incr depth; cur := !cur @ [ "" ]
                 | SYM ")" -> decr depth; cur := !cur @ [ "" ]
                 | SYM "[" ->
                     if !depth <> 0 || !bracket <> None then
                       error (line st) "[ ] は、シグネチャの一番右に 1 つだけ置きます";
                     bracket := Some !arrows
                 | SYM "]" ->
                     if !bracket = None || !depth <> 0 then error (line st) "] に対応する [ がありません";
                     if !inner <> 1 then
                       error (line st) "[ ] の中の => は 1 つだけです(流れてくるデータが 2 つ以上なら、束にします)";
                     closed := true
                 | SYM "=>" ->
                     if !depth = 0 then (if !bracket = None then incr arrows else incr inner);
                     segs := !cur :: !segs; cur := []
                 | NAME t -> cur := !cur @ [ t ]
                 | _ -> cur := !cur @ [ "" ]);
                advance st
              done;
              if !bracket <> None && not !closed then error (line st) "[ が閉じていません";
              segs := !cur :: !segs;
              (n, List.rev_map (function [ t ] when t <> "" -> Some t | _ -> None) !segs, !bracket)
            in
            let rec more acc =
              if peek st = NAME "and" then (advance st; match peek st, peek2 st with
                | NAME _, SYM ":" -> more (one () :: acc)
                | _ -> error (line st) "and の後には、仲間のシグネチャ(名前 : 型)を書きます")
              else List.rev acc
            in
            (match more [ one () ] with
             | [ (n, segs, b) ] -> Signature (n, segs, b)
             | sigs ->
                 if not is_rec then error l "and でつなぐシグネチャ(呼び合う組の宣言)には rec が必要です";
                 Sigs (sigs, l))
        | NAME "type", NAME sum when not is_rec ->
            let l = line st in
            advance st; advance st;
            (* 型の引数は読み飛ばす *)
            while peek st <> SYM ":=" && peek st <> EOF do advance st done;
            expect st ":=";
            if peek st = SYM "(" then begin
              (* 束の別名: type 名前 引数… := ( 欄: 型 | … );。構成子は作らない。
                 中身の型は types.ml が読む。ここでは ; まで読み飛ばす *)
              while peek st <> SYM ";" && peek st <> EOF do advance st done;
              Type (sum, [])
            end else
            (* 構成子は上から順に。各構成子の先頭の名前だけを使い、引数の型は読み飛ばす *)
            let rec ctors acc =
              let c = name st in
              while peek st <> SYM "+|" && peek st <> SYM ";" && peek st <> EOF do advance st done;
              if accept st "+|" then ctors (c :: acc) else List.rev (c :: acc)
            in
            let cs = ctors [] in
            (try Prelude.declare sum cs with Prelude.Error m -> error l m);
            Type (sum, cs)
        | _ ->
            let rec group acc =
              let d = definition st in
              if peek st = NAME "and" then (advance st; group (d :: acc))
              else List.rev (d :: acc)
            in
            (match group [] with
             | _ :: d2 :: _ ->
                 error d2.line
                   ("呼び合う定義は、先に rec " ^ "a : 型 and b : 型; と組を宣言してから、a := …; b := …; と 1 つずつ定義します")
             | [ { dname; params = []; rhs = Ctor (Some s, t, _); line = l } ]
               when (not is_rec) && Prelude.ctor_in s t <> None ->
                 (* 色.Red のように型を明示した構成子の別名 *)
                 (try Prelude.add_alias_ctor dname (Option.get (Prelude.ctor_in s t))
                  with Prelude.Error m -> error l m);
                 Alias dname
             | ds -> Group (is_rec, ds))
      in
      expect st ";";
      let item =
        match item with
        | Sigs (sigs, l) -> List.map (fun (n, segs, b) -> Signature (n, segs, b)) sigs @ [ Declare (List.map (fun (n, _, _) -> n) sigs, l) ]
        | i -> [ i ]
      in
      items (List.rev_append item (Vis !Prelude.step :: acc))
    end
  in
  items []

(* ---- Core への展開 ---- *)

let counter = ref 0
let fresh base = incr counter; Printf.sprintf "%%%s%d" base !counter

(* この式の「手前から流れてくる値」を使うかどうか。
   パイプの2段目より後と、分岐の枝の中は、別の値が流れる。 *)
let rec uses_input = function
  | Hole -> true
  | Dot (e, _) -> uses_input e
  | Name _ | Lit _ | ConsFn | ConcatFn | ConsTest | Branch _ | Try _ | Recv _ | Ctor _ | Box _ -> false
  | Pair es | ListLit es -> List.exists uses_input es
  | Cond (e, _) -> uses_input e
  | Apply (f, a) -> uses_input f || uses_input a
  | QCall (e, _) -> uses_input e
  | Op (_, a, b) | Cmp (_, a, b) -> uses_input a || uses_input b
  | Pipe (head, _) -> uses_input head
  | Guard (clauses, fallback) ->
      uses_input fallback
      || List.exists (fun (t, b, _) -> uses_input t || uses_input b) clauses

(* 糖衣の展開は、標準(prelude.sara)の定義の呼び出しにする。展開は opt.ml *)
let std_call name args = List.fold_left (fun f a -> App (f, a)) (Var ("std'" ^ name)) args

module Names = Set.Make (String)

(* rec … and … で宣言して、組の全員がまだ定義されていない名前。組の外からは、全員そろうまで使えない *)
let waiting : Names.t ref = ref Names.empty

(* input: 穴が指す Core の名前。scope: 使える名前 *)
(* シグネチャの結果の型(和の名前)。定義の「結果の位置」にある構成子は、この型の構成子とみなす。
   結果の位置: 枝の本体、パイプの最後の段、ガードの本体と fallback。引数や組の中などは含めない *)
let expected : string option ref = ref None
let result_sums : (string * string) list ref = ref []

(* 引数の型(シグネチャの => の左)。引数の名前(Core の変数名)から和の名前。
   パイプの最初の段の分岐は、流れてくる値の型(flow)を、枝の名前を決める手がかりにする *)
let arg_sums : (string * string list) list ref = ref []   (* 定義の名前 → 引数ごとの型(宣言した和だけ。他は "") *)
let arg_types : (string * string) list ref = ref []        (* 変数名 → 和の名前 *)

(* シグネチャの一番右に [ データ => 結果 ] と書いた定義: 名前 → 括弧の前の引数(設定)の数。
   設定は名前に並べて渡し(f a)、括弧の中のデータは -> で流す(x -> f a)。書いた定義だけを確かめる *)
let brackets : (string * int) list ref = ref []
let shadow : string list ref = ref []   (* 引数や受けた名前(同じ名前の定義を隠す) *)

let rec spine e acc = match e with Apply (f, a) -> spine f (a :: acc) | _ -> (e, acc)

let bracket_of e =
  match spine e [] with
  | Name (g, l), args when not (List.mem g !shadow) ->
      Option.map (fun n -> (g, l, n, args)) (List.assoc_opt g !brackets)
  | _ -> None

(* f a b … の形(流さずに並べて渡す)。設定より多くは渡せない。_ は [ ] の中の位置にだけ置ける *)
let check_apply e =
  match bracket_of e with
  | None -> ()
  | Some (g, l, n, args) ->
      let is_hole = function Hole -> true | _ -> false in
      List.iteri
        (fun i a -> if i < n && is_hole a then
            error l ("流れてくる値(_)は、" ^ g ^ " の [ ] の中の引数に入れます(_ の位置は " ^ string_of_int (n + 1) ^ " 番目)"))
        args;
      let k = List.length args in
      if k > n && not (k = n + 1 && is_hole (List.nth args n)) then
        error l (g ^ " の [ ] の中の引数は、-> で流します(x -> " ^ g ^ (if n = 0 then "" else " …") ^ "。設定は "
                 ^ string_of_int n ^ " 個)")

(* x -> f a … の段。流れてくる値は [ ] の中に入るので、その前に設定が全部そろっている *)
let check_stage s =
  match bracket_of s with
  | Some (g, l, n, args) when List.length args < n ->
      error l (g ^ " に流れてくる値は [ ] の中の引数に入ります。その前に、設定を " ^ string_of_int n ^ " 個、"
               ^ g ^ " のあとに並べて渡します")
  | _ -> ()
let flow : string option ref = ref None

let with_exp e f =
  let old = !expected in
  expected := e;
  match f () with
  | v -> expected := old; v
  | exception ex -> expected := old; raise ex

(* 名前から構成子を決める。
   - 裸の名前(Red): 全体で 1 つだけなら、それ。複数の型にあるときは、エラー(黙って選ばない)
   - 型を明示(色.Red): その型の構成子
   - 先頭ドット(.Red): シグネチャの結果の型で決める。結果の型が分からない場所では、エラー
   シグネチャの結果の型が分かっているとき、決まった構成子がその型でなければエラー *)
let ctor_for (q : string option option) n l : Prelude.ctor =
  let cs = Prelude.candidates n in
  let c : Prelude.ctor =
    match q with
    | None ->
        (* 裸の名前は位置(期待される型)でだけ決まる。一意でも大域には引かない。
           別名(赤 := 色.Red など)は定義された名前なので、そのまま使える *)
        (match !expected, cs with
         | _, [] -> error l (n ^ " は構成子ではありません")
         | Some s, _ ->
             (match Prelude.ctor_in s n with
              | Some c -> c
              | None -> error l (n ^ " は " ^ s ^ " の構成子ではありません(シグネチャの結果の型は " ^ s ^ ")"))
         | None, [ c ] when c.Prelude.cname <> n -> c
         | None, _ ->
             error l (n ^ " は、ここで何の型になるか分かりません。シグネチャに結果の型を書くか、"
                      ^ "型の名前を付けて 型." ^ n ^ " と書きます"))
    | Some (Some s) ->
        (match Prelude.ctor_in s n with
         | Some c -> c
         | None -> error l (s ^ " に " ^ n ^ " はありません"))
    | Some None ->
        (match !expected with
         | None ->
             error l ("." ^ n ^ " は、ここで何の型になるか分からないので使えません。シグネチャに結果の型を書くか、"
                      ^ "型の名前を付けて 型." ^ n ^ " と書きます")
         | Some s ->
             (match Prelude.ctor_in s n with
              | Some c -> c
              | None -> error l (n ^ " は " ^ s ^ " の構成子ではありません(シグネチャの結果の型は " ^ s ^ ")")))
  in
  (match !expected with
   | Some s when c.csum <> s ->
       error l (n ^ " は " ^ s ^ " の構成子ではありません(シグネチャの結果の型は " ^ s ^ ")")
   | _ -> ());
  c

(* 名前の印(sara-lang の言語仕様「名前の印: 問いの ? と試みの try」、2026-12-12)。
   - 問いの ? は、呼び出しの終わりに書く: x -> same y?、xs -> nth 3?、x -> in <1, 2>?。
     頭の名前が ? なしでは見つからず ? 付きで見つかるとき、終わりの ? はその名前の印。
     keep even? は keep があるので、even? を keep に渡す形のまま。
     前の書き方(same? y)は、頭の名前 same? がそのまま見つかるので、いまも読める。
   - 試みの try は、名前の頭に書く: tryEval、try読む、try。try の次の字が英小文字なら印ではない(trying)。 *)
let builtin_names =
  [ "concat"; "codePoint"; "lenBytes"; "toStr"; "unconsScalar?"; "fromCodePoint?"; "sliceSpan?"; "uncons"; "eachLane" ]

let found scope n = Names.mem n scope || Prelude.candidates n <> [] || List.mem n builtin_names

let base_name n =
  match String.rindex_opt n '.' with Some i -> String.sub n (i + 1) (String.length n - i - 1) | None -> n

let try_mark n =
  let n = base_name n in
  String.length n >= 3 && String.sub n 0 3 = "try" && (String.length n = 3 || not (n.[3] >= 'a' && n.[3] <= 'z'))

let question_mark n = String.length n > 1 && String.ends_with ~suffix:"?" n

(* さらりのモジュールが export に並べなかった定義の名前と、そのモジュール(エラーの文面に使う) *)
let private_names : (string, string) Hashtbl.t = Hashtbl.create 16

let resolve_q scope e =
  let qcall, app, l = match e with QCall (a, l) -> (true, a, l) | a -> (false, a, 0) in
  let rebuild h args = List.fold_left (fun f a -> Apply (f, a)) h args in
  match spine app [] with
  | Name (h, hl), (_ :: _ as args) when not (found scope h) && found scope (h ^ "?") ->
      let args' =
        if qcall then Some args
        else
          match List.rev args with
          | Name (x, xl) :: rest when question_mark x ->
              Some (List.rev (Name (String.sub x 0 (String.length x - 1), xl) :: rest))
          | Cond (t, _) :: rest when not (uses_input t) -> Some (List.rev (t :: rest))   (* nth (i + 1)? *)
          | _ -> None
      in
      (match args' with
       | Some a -> rebuild (Name (h ^ "?", hl)) a
       | None -> app)
  | Name (h, _), _ :: _ when qcall ->
      if found scope h && found scope (h ^ "?") then
        error l (h ^ " と " ^ h ^ "? の両方があるので、終わりの ? がどちらの印か決まりません")
      else if found scope h then
        error l ("終わりの ? は、問いの名前の印です。" ^ h ^ " は問いではありません(" ^ h ^ "? がありません)")
      else (
        match Hashtbl.find_opt private_names (h ^ "?") with
        | Some m -> error l (h ^ "? は " ^ m ^ " の中だけの定義です(" ^ m ^ " の export に並んでいません)")
        | None -> error l (h ^ "? はまだ定義されていません"))
  | _ when qcall -> error l "終わりの ? は、問いの名前の呼び出し(x -> same y?)の後ろに書きます"
  | _ -> e

let rec lower scope input line e =
  let e = resolve_q scope e in
  match e with
  | Name _ | Ctor _ | Pipe _ | Guard _ | Apply _ -> lower_t scope input line e
  | _ -> with_exp None (fun () -> lower_t scope input line e)

and lower_t scope input line = function
  | Hole -> Var (need input line)
  | Dot (e, i) -> Proj (i, lower scope input line e)
  | Name (n, l) when Prelude.candidates n <> [] ->
      (* 構成子は、値を包む関数としても使える。複数の型にある名前は、黙って選ばない *)
      let c = ctor_for None n l in
      let x = fresh "x" in
      Lam (x, Inject (c.Prelude.csumid, c.Prelude.ctag, Var x))
  | Ctor (q, n, l) ->
      let c = ctor_for (Some q) n l in
      let x = fresh "x" in
      Lam (x, Inject (c.Prelude.csumid, c.Prelude.ctag, Var x))
  | Name ("concat", _) when not (Names.mem "concat" scope) -> lower scope input line ConcatFn
  | Name (("codePoint" | "lenBytes" | "toStr") as f, _) when not (Names.mem f scope) ->
      (* codePoint : Char => Int、lenBytes : Str => Int、toStr : Char => Str(Core の演算) *)
      let x = fresh "x" in
      Lam (x, Prim ((match f with "codePoint" -> CodePoint | "lenBytes" -> LenBytes | _ -> ToStr), [ Var x ]))
  | Name (("unconsScalar?" | "fromCodePoint?") as f, _) when not (Names.mem f scope) ->
      (* unconsScalar? : Str => u'(Char | Str) +| d'()。先頭の 1 字と残り。
         fromCodePoint? : Int => u'Char +| d'()。番号の Char(サロゲートと範囲の外は Down) *)
      let x = fresh "x" and p = fresh "p" in
      let test = if f = "unconsScalar?" then UnconsScalar else FromCodePoint in
      Lam (x, Guard ([ { test; args = [ Var x ]; gbind = p; gbody = Inject (sum1, tag1, Var p) } ],
                     Inject (sum1, tag2, Tuple [])))
  | Name ("sliceSpan?", _) when not (Names.mem "sliceSpan?" scope) ->
      (* sliceSpan? : (Str | Span) => u'Str +| d'()。Span はバイトの半開区間で、両端が字の境目でなければ Down *)
      let x = fresh "x" and s = fresh "s" and sp = fresh "sp" and p = fresh "p" in
      Lam (x, Open ([ s; sp ], Var x,
                    Guard ([ { test = SliceSpan; args = [ Var s; Var sp ]; gbind = p; gbody = Inject (sum1, tag1, Var p) } ],
                           Inject (sum1, tag2, Tuple []))))
  | Name (x, l) ->
      if not (Names.mem x scope) then
        if Names.mem x !waiting then
          error l (x ^ " は rec の組の仲間です。組の外からは、組の全員を定義するまで使えません")
        else (
          match Hashtbl.find_opt private_names x with
          | Some m -> error l (x ^ " は " ^ m ^ " の中だけの定義です(" ^ m ^ " の export に並んでいません)")
          | None -> error l (x ^ " はまだ定義されていません"));
      Var x
  | Lit c -> Const c
  | Box (true, body, l) ->
      let x = fresh "in" in
      Lam (x, with_exp None (fun () -> lower scope (Some x) l body))
  | Box (false, body, l) ->
      if uses_input body then error l "札のない箱 [ ] では、入力の _ を使えません。入力を受けるなら fn [ … ] と書きます";
      (* 札のない箱は () を受ける(型は () => A)。() で受けるので、引数の型が外から決まる *)
      let x = fresh "u" in
      Lam (x, Open ([], Var x, with_exp None (fun () -> lower scope None l body)))
  | Pair es -> Tuple (List.map (lower scope input line) es)
  | ListLit es -> List (List.map (lower scope input line) es)   (* 先頭から順に評価する *)
  | ConsFn ->
      (* (:) は (先頭 | 残り) を受けて、先頭に足す *)
      let x = fresh "x" and h = fresh "h" and t = fresh "t" in
      Lam (x, Open ([ h; t ], Var x, Prim (Cons, [ Var h; Var t ])))
  | ConcatFn ->
      let x = fresh "x" in
      Lam (x, Prim (Concat, [ Var x ]))
  | ConsTest ->
      (* (:)? は、テスト Uncons の腕で Up / Down に包むだけ(std の 二択) *)
      let x = fresh "x" and p = fresh "p" in
      Lam (x, Guard ([ { test = Uncons; args = [ Var x ]; gbind = p; gbody = Inject (sum1, tag1, Var p) } ],
                     Inject (sum1, tag2, Tuple [])))
  | Cond (test, l) ->
      if not (uses_input test) then error l ("条件の中で _ を使っていません。x -> (_ = 0)? のように調べる値を流すか、"
                 ^ "{ (x = 0)? -> ... ; else -> ... } のガードを使ってください");
      (* 条件は単独の段としてだけ書ける(下の stage で扱う) *)
      let x = fresh "x" in
      Lam (x, condition scope x l test)
  | QCall (_, l) -> error l "終わりの ? は、問いの名前の呼び出しの後ろに書きます"
  | Apply (f, a) ->
      check_apply (Apply (f, a));
      (* 構成子を直接適用する(Circle 3)ときだけ、結果の型が効く *)
      let fe = match f with Name _ | Ctor _ -> !expected | _ -> None in
      let lf = with_exp fe (fun () -> lower scope input line f) in
      App (lf, with_exp None (fun () -> lower scope input line a))
  | Op (p, a, b) ->
      Prim (p, [ lower scope input line a; lower scope input line b ])
  | Cmp _ ->
      error line "比べる式(= < >)は、ガード { (条件)? -> … } かセンサー (条件)? の中にだけ書きます"
  | Pipe (head, stages) ->
      let exp = !expected in
      let n = List.length stages in
      (* 最初の段に流れてくる値の型: 頭が引数(_ か引数の名前)で、その型がシグネチャにあるとき *)
      let head_type =
        match head with
        | Hole -> Option.bind input (fun x -> List.assoc_opt x !arg_types)
        | Name (v, _) when Names.mem v scope -> List.assoc_opt v !arg_types
        | _ -> None
      in
      (* eachLane f は、束の成分の数がわかるときだけ展開できる。数は、手前の束の式か、次の段の (x | y) |-> から知る *)
      let arr = Array.of_list stages in
      let width_of = function Pair es when List.length es >= 2 -> Some (List.length es) | _ -> None in
      let lane_width = Array.make (n + 1) None in
      lane_width.(0) <- width_of head;
      Array.iteri
        (fun k (s, _) ->
          let i = k + 1 in
          lane_width.(i) <-
            (match s with
             | Apply (Name ("eachLane", _), _) when not (Names.mem "eachLane" scope) ->
                 (match lane_width.(i - 1) with
                  | Some w -> Some w
                  | None ->
                      (match if i < n then Some (fst arr.(i)) else None with
                       | Some (Recv (names, _, _)) when List.length names >= 2 -> Some (List.length names)
                       | _ -> None))
             | s -> width_of s))
        arr;
      let _, v =
        List.fold_left
          (fun (i, value) (s, l) ->
            let x = fresh "x" in
            (* 最後の段だけが結果の位置。最初の段だけが、頭の型を知っている *)
            let old = !flow in
            flow := (if i = 1 then head_type else None);
            let r =
              try
                match s with
                | Apply (Name ("eachLane", l2), f) when not (Names.mem "eachLane" scope) ->
                    (* eachLane f: 束の各レーンに f をかける。(a | b | c) -> eachLane f は (a -> f | b -> f | c -> f) *)
                    let w =
                      match lane_width.(i) with
                      | Some w -> w
                      | None ->
                          error l2 ("eachLane は、束の成分の数がわかるところで使います。"
                                    ^ "(a | b) -> eachLane f のように束に続けるか、eachLane f -> (x | y) |-> のように受けます")
                    in
                    (* f はレーンごとに書く(その場で呼ぶ fn なら、引数の型がレーンの型から決まる) *)
                    let xs = List.init w (fun _ -> fresh "x") in
                    Open (xs, Var x, Tuple (List.map (fun xi -> App (with_exp None (fun () -> lower scope input l f), Var xi)) xs))
                | _ -> with_exp (if i = n then exp else None) (fun () -> stage scope x l s)
              with ex -> flow := old; raise ex
            in
            flow := old;
            (i + 1, Let (x, value, r)))
          (1, with_exp None (fun () -> lower scope input line head))
          stages
      in
      v
  | Branch _ -> error line "分岐は -> の後に書きます"
  | Try (_, l) -> error l "->? は、パイプの段として書きます(左が Up か Down の値)"
  | Recv (_, _, l) -> error l "(名前) |-> は、パイプの段として書きます(-> の後)"
  | Guard (clauses, fallback) ->
      (* 条件は並列で、順番はない。腕は箱なので、選ばれた腕だけが評価される *)
      Guard
        ( List.map
            (fun (t, body, l) ->
              let test, args = with_exp None (fun () -> test_of scope input l t) in
              { test; args; gbind = fresh "g"; gbody = lower scope input l body })
            clauses,
          lower scope input line fallback )

and need input line =
  match input with
  | Some x -> x
  | None -> error line "ここには流れてくる値がないので _ は使えません"

(* 条件 (…)? の中身。比べる式だけが書ける *)
and test_of scope input line = function
  | Cmp (t, a, b) -> (t, [ lower scope input line a; lower scope input line b ])
  | _ -> error line "条件には比べる式(= < >)を書きます"

(* センサー (条件)?: 流れてきた値 x を、条件が成り立てば Up、そうでなければ Down に包む(std の 二択) *)
and condition scope x line t =
  let test, args = with_exp None (fun () -> test_of scope (Some x) line t) in
  Guard ([ { test; args; gbind = fresh "g"; gbody = Inject (sum1, tag1, Var x) } ], Inject (sum1, tag2, Var x))

(* パイプの1段。x が手前から流れてきた値 *)
and stage scope x line = function
  | Recv (names, body, l) ->
      (* 流れてきた値 x を名前に受ける。名前が 1 つなら x そのもの、2 つ以上なら束を開く(数が違えば止まる) *)
      List.iter
        (fun n ->
          if Prelude.reserved n then
            error l ("「" ^ n ^ "」は構成子の名前です(定義や引数、受ける名前には使えません)"))
        names;
      let scope' = List.fold_left (fun s n -> Names.add n s) scope names in
      (* 受けた名前は、同じ名前の引数とは別物 *)
      let saved = !arg_types and saved_shadow = !shadow in
      arg_types := List.filter (fun (v, _) -> not (List.mem v names)) saved;
      shadow := names @ saved_shadow;
      Fun.protect ~finally:(fun () -> arg_types := saved; shadow := saved_shadow) @@ fun () ->
      let k = lower scope' (Some x) l body in
      (match names with
       | [ n ] -> Let (n, Var x, k)
       | ns -> Open (ns, Var x, k))
  | Try (s, l) ->
      (* 成功側(Up)だけを進める。Down は、何も評価せずそのまま通す。
         後ろに置けるのは関数(名前、呼び出し、fn [ ])だけ。問いか試みの印があれば、成否はその関数が返す(flat)。
         そうでなければ、結果を Up で包む(lift)。関数の式は、Up のときだけ評価する(遅延) *)
      let rec head_name = function
        | Name (n, _) | Ctor (_, n, _) -> Some n
        | Apply (f, _) -> head_name f
        | _ -> None
      in
      let s = resolve_q scope s in
      (* 問い(? で終わる名前)と試み(try で始まる名前)は、成否をその関数に任せる(flat)。
         try (fn [ ]) は、名前が try の呼び出しなので flat(sara-lang、2026-12-12) *)
      let flat =
        match s, head_name s with
        | Box (true, _, _), _ -> false   (* 印のない fn [ ] は inU で包む(lift) *)
        | _, Some n -> question_mark n || try_mark n
        | _, None -> error l "->? の後ろには、関数(名前、呼び出し、fn [ ])を置きます"
      in
      check_stage s;
      let f = with_exp None (fun () -> lower scope None l s) in
      std_call (if flat then "try_flat" else "try_lift") [ Var x; Lam (Opt.fresh "u", f) ]
  | Branch (arms, els) ->
      (* else は、どの深さで余っても、外の値そのもの(x)を受ける。何か所からでも呼べるよう、関数にしておく *)
      (match els with
       | None -> branch_switch scope x line arms None ~top:true
       | Some (body, l) ->
           let k = fresh "else" in
           let kv = lower scope (Some x) l body in
           Let (k, (let u = fresh "u" in Lam (u, Open ([], Var u, kv))), branch_switch scope x line arms (Some (App (Var k, Tuple []))) ~top:true))
  | Apply (Name ("uncons", l), Pair [ (Box (true, _, _) as yes); (Box (true, _, _) as no) ])
    when not (Names.mem "uncons" scope) ->
      (* xs -> uncons ( fn [ (h | t) |-> … ] | fn [ () |-> … ] ): リストに聞くテスト。
         空でなければ上の腕に (先頭 | 残り) を、空なら下の腕に () を渡す。呼ばれなかった腕は走らない *)
      let p = fresh "p" in
      let yes = with_exp None (fun () -> lower scope None l yes)
      and no = with_exp None (fun () -> lower scope None l no) in
      Guard ([ { test = Uncons; args = [ Var x ]; gbind = p; gbody = App (yes, Var p) } ], App (no, Tuple []))
  | Apply (Name (("unconsScalar" | "sliceSpan" | "fromCodePoint") as f, l), Pair [ (Box (true, _, _) as yes); (Box (true, _, _) as no) ])
    when not (Names.mem f scope) ->
      (* s -> unconsScalar ( fn [ (c | rest) |-> … ] | fn [ () |-> … ] ) と
         (s | span) -> sliceSpan ( fn [ t |-> … ] | fn [ () |-> … ] ): Str に聞くテスト(Core を書き出した形) *)
      let p = fresh "p" in
      let yes = with_exp None (fun () -> lower scope None l yes)
      and no = with_exp None (fun () -> lower scope None l no) in
      let test, args =
        match f with
        | "unconsScalar" -> (UnconsScalar, [ Var x ])
        | "fromCodePoint" -> (FromCodePoint, [ Var x ])
        | _ -> (SliceSpan, [ Proj (1, Var x); Proj (2, Var x) ])
      in
      Guard ([ { test; args; gbind = p; gbody = App (yes, Var p) } ], App (no, Tuple []))
  | Cond (test, l) ->
      if not (uses_input test) then error l ("条件の中で _ を使っていません。x -> (_ = 0)? のように調べる値を流すか、"
                 ^ "{ (x = 0)? -> ... ; else -> ... } のガードを使ってください");
      condition scope x l test
  | s when uses_input s -> lower scope (Some x) line s
  | Lit _ | ListLit _ | Pair _ | Op _ | Cmp _ | Guard _ ->
      error line "流れてきた値を捨てています"
  | s -> check_stage s; App (lower scope None line s, Var x)

(* 値 x を、枝のパターンで分ける。els は、余ったものを受ける式(else。なければ None)。
   パターンは途中で止めてよい(Down で、下のレーンをまとめて受ける)。同じ構成子の枝で、
   止めたもの(Down)と入れ子(Down(ParseErr(p)))を一緒に書くのは重なり。入れ子の枝は、構成子ごとに集めて中身をもう一度分ける。
   枝には順番がない。別の和の構成子が並んでもよい(下のレーンに型が 2 つ以上並ぶとき)。
   top: パイプの段に書いた分岐(流れてくる値の型 flow を使う) *)
and branch_switch scope x line (arms : (bpat * expr) list) (els : core option) ~top : core =
  let cands =
    List.map
      (fun ((p : bpat), body) ->
        let n = p.pname and l = p.pline in
        match String.index_opt n '.' with
        | Some i ->
            (* 型を明示した枝(色.Red): その型の構成子だけ *)
            let sm = String.sub n 0 i and c = String.sub n (i + 1) (String.length n - i - 1) in
            (match Prelude.ctor_in sm c with
             | Some ct -> (c, l, (p, body), [ ct ])
             | None -> error l (sm ^ " に " ^ c ^ " はありません"))
        | None ->
            (match Prelude.candidates n with
             | [] -> error l (n ^ " は構成子ではありません")
             | cs -> (n, l, (p, body), cs)))
      arms
  in
  let first = match cands with (n, _, _, _) :: _ -> n | [] -> "" in
  (* 全部の枝の名前を持つ型。なければ、枝ごとに決める(別の和の構成子が並ぶ) *)
  let common =
    List.fold_left
      (fun acc (_, _, _, cs) ->
        let ss = Prelude.sum_list cs in
        match acc with None -> Some ss | Some a -> Some (List.filter (fun s -> List.mem s ss) a))
      None cands
    |> Option.value ~default:[]
  in
  let flowing = if top then !flow else None in
  let pick_in sm = List.map (fun (_, l, a, cs) -> (List.find (fun (c : Prelude.ctor) -> c.csum = sm) cs, l, a)) cands in
  let resolved =
    match flowing, common with
    | Some f, _ when not (List.mem f common) ->
        error line
          (first ^ " などの枝は、流れてくる値の型 " ^ f ^ " の構成子ではありません(シグネチャの引数の型は " ^ f ^ ")")
    | Some f, _ -> pick_in f
    | None, [ sm ] -> pick_in sm
    | None, (_ :: _ as ss) ->
        error line
          (first ^ " などの枝が、複数の型(" ^ String.concat " / " ss ^ ")に当てはまります。"
           ^ List.hd ss ^ "." ^ first ^ " のように型を明示するか、シグネチャで引数の型を書きます")
    | None, [] ->
        (* 別の和の構成子が並ぶ。裸の名前は、1 つの型にしかないときだけ *)
        List.map
          (fun (n, l, a, cs) ->
            match cs with
            | [ c ] -> (c, l, a)
            | _ ->
                error l
                  (n ^ " は複数の型(" ^ String.concat " / " (Prelude.sum_list cs) ^ ")の構成子です。"
                   ^ List.hd (Prelude.sum_list cs) ^ "." ^ n ^ " のように型を明示します"))
          cands
  in
  (* Down を書かずに、上のレーンの枝と下のレーンの中身の構成子を並べるのは、Down を黙って捨てることになる *)
  let sums_here = List.sort_uniq compare (List.map (fun ((c : Prelude.ctor), _, _) -> c.csumid) resolved) in
  if List.length sums_here > 1 && List.mem sum1 sums_here then begin
    let c, l, _ = List.find (fun ((c : Prelude.ctor), _, _) -> c.csumid <> sum1) resolved in
    let down = Prelude.name_of sum1 tag2 in
    error l (c.Prelude.cname ^ " は下のレーンの中身です。" ^ down ^ "(" ^ c.cname ^ " …) か d'" ^ c.cname ^ " と書きます")
  end;
  (* 構成子ごとに集める *)
  let groups =
    List.fold_left
      (fun acc ((c : Prelude.ctor), l, a) ->
        match List.assoc_opt (c.csumid, c.ctag) acc with
        | Some _ -> List.map (fun (k, (c', l', xs)) -> if k = (c.csumid, c.ctag) then (k, (c', l', xs @ [ (l, a) ])) else (k, (c', l', xs))) acc
        | None -> acc @ [ ((c.csumid, c.ctag), (c, l, [ (l, a) ])) ])
      [] resolved
  in
  let core_arms =
    List.map
      (fun (_, ((c : Prelude.ctor), _, xs)) ->
        let payload = fresh "b" in
        let leaves = List.filter (fun (_, ((p : bpat), _)) -> p.sub = None) xs in
        let nested = List.filter (fun (_, ((p : bpat), _)) -> p.sub <> None) xs in
        let body =
          match leaves, nested with
          | [ (_, (_, body)) ], [] -> lower scope (Some payload) line body
          | (_, _) :: (l, _) :: _, _ -> error l (c.cname ^ " の枝が2つあります")
          | [ _ ], (l, ((p : bpat), _)) :: _ ->
              let inner = Option.get p.sub in
              error l (c.cname ^ " の枝と " ^ c.cname ^ "(" ^ inner.pname ^ " …) の枝が重なっています。"
                       ^ c.cname ^ " で受けるか、中身の枝を全部書きます")
          | [], _ ->
              let sub = List.map (fun (_, ((p : bpat), body)) -> (Option.get p.sub, body)) nested in
              branch_switch scope payload line sub els ~top:false
        in
        { sum = c.csumid; tag = c.ctag; name = c.cname; bind = payload; body })
      groups
  in
  (* 網羅性: 出てきた和の構成子が全部そろっていること。else があれば、残りは else が受ける *)
  if els = None then
    List.iter
      (fun sm ->
        List.iter
          (fun (m : Prelude.ctor) ->
            if not (List.exists (fun (a : arm) -> a.sum = m.csumid && a.tag = m.ctag) core_arms) then
              error line (m.cname ^ " の枝がありません"))
          (Prelude.members sm))
      (List.sort_uniq compare (List.map (fun ((c : Prelude.ctor), _, _) -> c.csum) resolved));
  (* パイプの段に書いた分岐で、流れてくる値の型がその和だと分かっていて、構成子が全部そろっていれば、
     else に来るものはない。入れ子の内側(下のレーンの中身)や、流れてくる型の分からないところ
     (シグネチャのない Core を読み直したときなど)は、ほかの型の値も来うるので、else を残す *)
  let complete =
    match sums_here with
    | [ _ ] when top ->
        let sm = (match resolved with ((c : Prelude.ctor), _, _) :: _ -> c.csum | [] -> "") in
        flowing = Some sm
        && List.for_all
          (fun (m : Prelude.ctor) -> List.exists (fun (a : arm) -> a.sum = m.csumid && a.tag = m.ctag) core_arms)
          (Prelude.members sm)
    | _ -> false
  in
  let els = if complete then None else els in
  Switch (Var x, core_arms, Option.map (fun e -> { ebind = fresh "v"; ebody = e }) els)

(* 定義の引数の列。右辺が _ で始まるなら、入力の引数を1つ足す *)
let arguments d =
  if uses_input d.rhs then
    let x = fresh "in" in
    (d.params @ [ x ], Some x)
  else (d.params, None)

let lambdas args body = List.fold_right (fun a b -> Lam (a, b)) args body

let body_of scope d args input =
  let scope = List.fold_left (fun s a -> Names.add a s) scope args in
  (* シグネチャの引数の型を、引数の名前に結びつける。引数は、(引数の名前 @ 流れてくる値)の順 *)
  let types =
    match List.assoc_opt d.dname !arg_sums with
    | Some ts ->
        List.concat
          (List.mapi
             (fun i a -> match List.nth_opt ts i with Some t when t <> "" -> [ (a, t) ] | _ -> [])
             args)
    | None -> []
  in
  let saved = !arg_types and saved_flow = !flow and saved_shadow = !shadow in
  arg_types := types;
  flow := None;
  shadow := args @ saved_shadow;
  Fun.protect ~finally:(fun () -> arg_types := saved; flow := saved_flow; shadow := saved_shadow) @@ fun () ->
  with_exp (List.assoc_opt d.dname !result_sums) (fun () -> lower scope input d.line d.rhs)

(* 定義 1 つ。rec なら、自分の名前を本体から呼べる(Core の rec の組になる) *)
let lower_single scope is_rec d : Core.group =
  let args, input = arguments d in
  if is_rec && args = [] && (match d.rhs with Box (true, _, _) -> false | _ -> true) then
    error d.line "rec は関数にだけ付けられます";
  let inner = if is_rec then Names.add d.dname scope else scope in
  let body = body_of inner d args input in
  { Core.recursive = is_rec; defs = [ { Core.name = d.dname; value = lambdas args body } ] }

(* 項目の列を展開する。シグネチャは、項目の列の中だけで効く *)
let run_items ?(pending_ok = false) ?(seen_sigs = []) ~is_std scope items =
  (* seen_sigs: 上で読んださらりのシグネチャ(利用者が隠していないもの)。さらりの関数を呼ぶところにも効かせる *)
  let all_items = items in
  let items = seen_sigs @ items in
  (* シグネチャの結果の型が、宣言した和の名前なら、その定義の結果の位置の構成子はその型 *)
  brackets :=
    List.filter_map (function Signature (n, _, Some k) -> Some (n, k) | _ -> None) items;
  result_sums :=
    List.filter_map
      (function
        | Signature (n, segs, _) ->
            (match List.rev segs with
             | Some t :: _ when List.mem t (Prelude.sums ()) -> Some (n, t)
             | _ -> None)
        | _ -> None)
      items;
  arg_sums :=
    List.filter_map
      (function
        | Signature (n, segs, _) ->
            let args = List.filteri (fun i _ -> i < List.length segs - 1) segs in
            Some (n, List.map (function Some t when List.mem t (Prelude.sums ()) -> t | _ -> "") args)
        | _ -> None)
      items;
  let items = all_items in
  (* rec a : 型 and b : 型; で宣言して、まだ全員を定義していない組 *)
  let pending : (string list * int * (string * Core.def) list ref) list ref = ref [] in
  let check_names d is_rec =
    List.iter
      (fun n ->
        if Prelude.reserved n then
          error d.line ("「" ^ n ^ "」は構成子の名前です(定義や引数、受ける名前には使えません)");
        if (not is_std) && String.starts_with ~prefix:"std'" n then
          error d.line ("「" ^ n ^ "」は標準が使う名前です(std' で始まる名前は使えません)"))
      (d.dname :: d.params);
    ignore is_rec
  in
  let scope, out =
    List.fold_left
      (fun (scope, acc) item ->
        match item with
        | Vis n -> Prelude.limit := n; (scope, acc)
        | Signature _ | Type _ | Alias _ | Sigs _ -> (scope, acc)
        | Declare (names, l) ->
            List.iteri
              (fun i n ->
                if Names.mem n scope then error l (n ^ " は定義済みです");
                if List.exists (fun (ns, _, _) -> List.mem n ns) !pending || List.mem n (List.filteri (fun j _ -> j < i) names)
                then error l (n ^ " は、もう組の仲間として宣言してあります"))
              names;
            pending := !pending @ [ (names, l, ref []) ];
            waiting := List.fold_left (fun s n -> Names.add n s) !waiting names;
            (scope, acc)
        | Group (is_rec, ds) ->
            let d = match ds with [ d ] -> d | _ -> error (List.hd ds).line "定義の組が読めません" in
            check_names d is_rec;
            if Names.mem d.dname scope then error d.line (d.dname ^ " は定義済みです");
            (match List.find_opt (fun (ns, _, _) -> List.mem d.dname ns) !pending with
             | None -> (Names.add d.dname scope, acc @ [ lower_single scope is_rec d ])
             | Some ((names, _, got) as g) ->
                 (* 組の仲間。本体からは、組の全員を呼べる *)
                 if is_rec then
                   error d.line (d.dname ^ " は rec の組で宣言してあります。定義には rec を付けません");
                 if List.mem_assoc d.dname !got then error d.line (d.dname ^ " は定義済みです");
                 let inner = List.fold_left (fun s n -> Names.add n s) scope names in
                 let args, _ = arguments d in
                 if args = [] && (match d.rhs with Box (true, _, _) -> false | _ -> true) then error d.line (d.dname ^ " は rec の組の仲間なので、関数として定義します");
                 let one = lower_single inner false d in
                 got := (d.dname, List.hd one.Core.defs) :: !got;
                 if List.for_all (fun n -> List.mem_assoc n !got) names then begin
                   (* 全員そろったら、宣言の順に 1 つの組にする *)
                   pending := List.filter (fun x -> x != g) !pending;
                   waiting := List.fold_left (fun s n -> Names.remove n s) !waiting names;
                   let group = { Core.recursive = true; defs = List.map (fun n -> List.assoc n !got) names } in
                   (List.fold_left (fun s n -> Names.add n s) scope names, acc @ [ group ])
                 end
                 else (scope, acc)))
      (scope, []) items
  in
  (match !pending with
   | (names, l, got) :: _ when not pending_ok ->
       let missing = List.filter (fun n -> not (List.mem_assoc n !got)) names in
       error l (String.concat "、" missing ^ " の定義がありません(rec … and … で宣言した仲間は、下で 1 つずつ定義します)")
   | _ -> ());
  pending := [];
  waiting := Names.empty;
  (scope, out)

(* ---- さらり(saralib-std)を読む: 暗黙の std と use(sara-lang、持ち主の決定 2026-12-11) ----
   - std は racket/base のように最初からある。さらりの std/ の直下の .sara を、名前の順に全部読む。
   - ほかは、ファイルの先頭(コードより前)に use a.b; と書いて読む。a/b.sara か、なければ a/b/b.sara。
   - さらりの場所は環境変数 SARALIB。ないときは std を読まず、use はエラー。
   - core の印のあるファイル(コンパイラの書いた Core)は、std を読まない(使った定義はもう中に書いてある)。
   - 利用者(や後から読んだファイル)の定義は、さらりの同じ名前の定義を隠す。隠された定義は、
     さらりの中から呼ばれる分だけ残り、名前を %std_list'名前 のように付け替える。
   - さらりの定義は、使うものだけを出力に足す(prelude の rec の組と同じ)。 *)

type lib = {
  rel : string;                          (* さらりの中の場所(std/list.sara) *)
  tag : string;                          (* 付け替えた名前に使う札(std_list) *)
  text : string;                         (* use の行を空白にしたソース *)
  mutable renames : (string * string) list;   (* 隠されて付け替えた名前: (元, 新) *)
  mutable exports : (string * int) list; (* 最後の export に並べた名前と行。空なら全部を見せる *)
}

(* 最後に compile したプログラムが読んだ、さらりのファイル(--core の書き出しと、差分テストのデータに使う) *)
let last_libs : lib list ref = ref []

(* 最後に compile したプログラムの、最後の export に並べた名前(sara2c --lib が公開するもの。空なら決まりなし) *)
let last_exports : (string * int) list ref = ref []

(* export に並べた名前が、そのファイルの定義にあること *)
let check_exports (exports : (string * int) list) (defined : string list) =
  List.iter
    (fun (x, l) ->
      if not (List.mem x defined) then error l ("export の " ^ x ^ " は、このファイルで定義されていません"))
    exports

let saralib_root () = match Sys.getenv_opt "SARALIB" with Some s when s <> "" -> Some s | _ -> None

(* ファイルの先頭(コードより前)の印と文。use の文の字は空白にする(行の数は変えない)。export は最後の文なので、program が読む *)
type head = {
  uses : (string * int) list;     (* use するモジュールの名前と行 *)
  body : string;                  (* 残りのソース *)
  is_core : bool;                 (* (*# core #*) の印があったか *)
}

let take_head (src : string) : head =
  let n = String.length src in
  let b = Bytes.of_string src in
  let i = ref 0 and line = ref 1 and uses = ref [] and core = ref false and go = ref true in
  let starts s = let k = String.length s in !i + k <= n && String.sub src !i k = s in
  let word w = starts w && !i + String.length w < n && (src.[!i + String.length w] = ' ' || src.[!i + String.length w] = '\t') in
  let is_name_char c = c = '.' || c = '_' || c = '\'' || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || Char.code c >= 0x80 in
  (* w の文の、; までの中身。文の字は空白にする *)
  let statement w =
    let l = !line and j0 = !i in
    let semi = try String.index_from src !i ';' with Not_found -> error l (w ^ " の文が ; で終わっていません") in
    let body = String.sub src (j0 + String.length w) (semi - j0 - String.length w) in
    for k = j0 to semi do if Bytes.get b k <> '\n' then Bytes.set b k ' ' done;
    String.iter (fun c -> if c = '\n' then incr line) body;
    i := semi + 1;
    (l, body)
  in
  while !go && !i < n do
    let c = src.[!i] in
    if c = '\n' then (incr line; incr i)
    else if c = ' ' || c = '\t' || c = '\r' then incr i
    else if starts "(*" then begin
      if starts "(*# core #*)" then core := true;
      let d = ref 0 in
      let fin = ref false in
      while not !fin && !i < n do
        if starts "(*" then (incr d; i := !i + 2)
        else if starts "*)" then (decr d; i := !i + 2; if !d = 0 then fin := true)
        else (if src.[!i] = '\n' then incr line; incr i)
      done
    end
    else if word "use" then begin
      let l, body = statement "use" in
      let m = String.trim body in
      if m = "" || not (String.for_all is_name_char m) || String.contains m '\n' then
        error l "use の後には、モジュールの名前を 1 つ書きます(例: use core.types;)";
      uses := (m, l) :: !uses
    end
    else go := false
  done;
  { uses = List.rev !uses; body = Bytes.to_string b; is_core = !core }

(* 先頭の use の文を読み取って、その字を空白にする。
   (モジュールの名前, 行) の列、残りのソース、core の印があったか *)
let take_uses (src : string) : (string * int) list * string * bool =
  let h = take_head src in
  (h.uses, h.body, h.is_core)

let read_text path = In_channel.with_open_bin path In_channel.input_all

let resolve_use root (m, l) =
  let parts = String.split_on_char '.' m in
  if List.mem "" parts then error l ("use " ^ m ^ ": モジュールの名前の形が読めません");
  let rel_dir = String.concat "/" parts in
  let last = List.nth parts (List.length parts - 1) in
  let cands = [ rel_dir ^ ".sara"; rel_dir ^ "/" ^ last ^ ".sara" ] in
  match List.find_opt (fun r -> Sys.file_exists (Filename.concat root r)) cands with
  | Some r -> r
  | None -> ignore root; error l ("use " ^ m ^ ": さらりに " ^ String.concat " も " cands ^ " もありません")

(* 読むファイルを、使われる順(使うものが先)に並べる *)
let collect_libs ~(core : bool) (uses : (string * int) list) : lib list =
  match saralib_root () with
  | None ->
      (match uses with
       | (m, l) :: _ -> error l ("use " ^ m ^ ": さらり(saralib-std)の場所がわかりません。環境変数 SARALIB に書いてください")
       | [] -> [])
  | Some root ->
      let out = ref [] and seen = ref [] and doing = ref [] in
      let tag_of rel = String.map (fun c -> if c = '/' || c = '.' || c = '-' then '_' else c) (Filename.remove_extension rel) in
      let rec visit rel =
        if List.mem rel !seen then ()
        else if List.mem rel !doing then begin
          (* doing は新しいものが先。rel から今までの道を、古い順に *)
          let rec upto = function [] -> [] | r :: rest -> if r = rel then [ r ] else r :: upto rest in
          let path = List.rev (upto !doing) @ [ rel ] in
          raise (Compile_error ("さらりの use が輪になっています: " ^ String.concat " → " path))
        end
        else begin
          doing := rel :: !doing;
          let raw = read_text (Filename.concat root rel) in
          let { uses = us; body = text; _ } =
            try take_head raw with Compile_error m -> raise (Compile_error ("さらりの " ^ rel ^ " の " ^ m))
          in
          List.iter (fun u ->
              let r = try resolve_use root u with Compile_error m -> raise (Compile_error ("さらりの " ^ rel ^ " の " ^ m)) in
              visit r) us;
          doing := List.tl !doing;
          seen := rel :: !seen;
          out := { rel; tag = tag_of rel; text; renames = []; exports = [] } :: !out
        end
      in
      (if not core then
         let dir = Filename.concat root "std" in
         if Sys.file_exists dir && Sys.is_directory dir then
           Sys.readdir dir |> Array.to_list
           |> List.filter (fun f -> Filename.check_suffix f ".sara" && not (Sys.is_directory (Filename.concat dir f)))
           |> List.sort compare
           |> List.iter (fun f -> visit ("std/" ^ f)));
      List.iter (fun u -> visit (resolve_use root u)) uses;
      List.rev !out

(* 自由に出てくる名前 x を y にする(x を受け直すところから内側は、別の x なので変えない) *)
let rec rename_free x y (e : core) : core =
  let r = rename_free x y in
  let under b k = if b = x then k else r k in
  match e with
  | Var v when v = x -> Var y
  | Var _ | Const _ -> e
  | Let (v, a, k) -> Let (v, r a, under v k)
  | App (a, b) -> App (r a, r b)
  | Tuple xs -> Tuple (List.map r xs)
  | List xs -> List (List.map r xs)
  | Prim (p, xs) -> Prim (p, List.map r xs)
  | Inject (s, t, p) -> Inject (s, t, r p)
  | Proj (i, t) -> Proj (i, r t)
  | Open (vs, t, k) -> Open (vs, r t, if List.mem x vs then k else r k)
  | Lam (v, b) -> Lam (v, under v b)
  | Switch (sv, arms, fb) ->
      Switch (r sv, List.map (fun (a : arm) -> { a with body = under a.bind a.body }) arms,
              Option.map (fun f -> { f with ebody = under f.ebind f.ebody }) fb)
  | Guard (arms, e) -> Guard (List.map (fun g -> { g with args = List.map r g.args; gbody = under g.gbind g.gbody }) arms, r e)

(* 項目の列が定義する名前 *)
let defined_names (items : item list) : string list =
  List.concat_map
    (function
      | Group (_, ds) -> List.map (fun d -> d.dname) ds
      | Declare (ns, _) -> ns
      | _ -> [])
    items

(* check: シグネチャを頼りに、定義の型を検査する(Types.check_source)。REPL で式を評価するときは false
   (REPL は値と型のヒントを並べて見せるので、型が合わなくても値を出す) *)
(* 標準の関数(prelude.sara の rec の組)の名前。compile が出力に足す。--core の表示では書かない *)
let std_library : string list ref = ref []

let compile ?(check = true) ?(core_check = true) ?(pending_ok = false) (src : string) : Core.group list =
  (* 標準を先に読んで、構成子と定義を登録する。そのあとで利用者のソースを読む
     (標準の中の Up / Down は、利用者の type より先に決まる) *)
  Prelude.reset ();
  Prelude.loading_std := true;
  let std_items = program (lex Stdsrc.source) in
  Prelude.loading_std := false;
  let std_scope, std_defs = run_items ~is_std:true Names.empty std_items in
  (* 標準の定義は 2 種類。rec の付いたもの(map、fold_left など)は、ふつうの関数として出力に足す。
     それ以外(std' の糖衣の意味と、別名)は、展開してから消す *)
  let std_lib, std_sugar = List.partition (fun (g : Core.group) -> g.recursive) std_defs in
  std_library := List.concat_map (fun (g : Core.group) -> List.map (fun (d : Core.def) -> d.name) g.defs) std_lib;
  Opt.std_defs :=
    List.concat_map (fun (g : Core.group) -> List.map (fun (d : Core.def) -> (d.name, d.value)) g.defs) std_sugar;
  Prelude.limit := max_int;
  (* さらり: 先頭の use と、暗黙の std *)
  let { uses; body = src; is_core } = take_head src in
  Hashtbl.reset private_names;
  let libs = collect_libs ~core:is_core uses in
  last_libs := libs;
  let in_lib (lb : lib) f = try f () with Compile_error m -> raise (Compile_error ("さらりの " ^ lb.rel ^ " の " ^ m)) in
  (* 先に全部を読む(type の宣言は読んだ時点で登録される。さらりの型が先、利用者の型が後) *)
  let lib_items =
    List.map
      (fun lb ->
        core_file := false;
        let its = in_lib lb (fun () -> program (lex lb.text)) in
        lb.exports <- !program_exports;
        (lb, its))
      libs
  in
  core_file := false;
  let items = program (lex src) in
  let user_exports = !program_exports in
  last_exports := user_exports;
  (* 定義を Core にする。後から定義する名前が、さらりの同じ名前を隠す *)
  let owner : (string, lib) Hashtbl.t = Hashtbl.create 64 in
  let lib_groups : Core.group list ref = ref [] in
  let scope = ref std_scope in
  let hide (names : string list) =
    List.iter
      (fun x ->
        match Hashtbl.find_opt owner x with
        | Some lb when Names.mem x !scope ->
            let y = "%" ^ lb.tag ^ "'" ^ x in
            lb.renames <- (x, y) :: lb.renames;
            lib_groups :=
              List.map
                (fun (g : Core.group) ->
                  { g with defs = List.map (fun (d : Core.def) ->
                        { name = (if d.name = x then y else d.name); value = rename_free x y d.value }) g.defs })
                !lib_groups;
            scope := Names.remove x !scope;
            Hashtbl.remove owner x
        | _ -> ())
      names
  in
  List.iter
    (fun (lb, its) ->
      hide (defined_names its);
      let sc, defs = in_lib lb (fun () -> run_items ~is_std:false !scope its) in
      Prelude.limit := max_int;
      scope := sc;
      List.iter (fun n -> Hashtbl.replace owner n lb) (defined_names its);
      lib_groups := !lib_groups @ defs;
      (* export があれば、並べなかった定義は、このモジュールの中だけのものにする(外からは見えない名前に付け替える) *)
      if lb.exports <> [] then begin
        in_lib lb (fun () -> check_exports lb.exports (defined_names its));
        let hidden = List.filter (fun x -> not (List.mem_assoc x lb.exports)) (defined_names its) in
        hide hidden;
        (* use で書く名前にもどす(calc/calc.sara は calc、a/b.sara は a.b) *)
        let parts = String.split_on_char '/' (Filename.remove_extension lb.rel) in
        let parts =
          match List.rev parts with
          | x :: y :: rest when x = y -> List.rev (y :: rest)
          | _ -> parts
        in
        let m = String.concat "." parts in
        List.iter (fun x -> Hashtbl.replace private_names x m) hidden
      end)
    lib_items;
  check_exports user_exports (defined_names items);
  hide (defined_names items);
  let mine = defined_names items in
  let seen_sigs =
    List.concat_map
      (fun (_, its) -> List.filter (function Signature (n, _, _) -> not (List.mem n mine) | _ -> false) its)
      lib_items
  in
  let _, defs = run_items ~pending_ok ~seen_sigs ~is_std:false !scope items in
  Prelude.limit := max_int;
  let lib_texts = List.map (fun lb -> lb.text) libs in
  (if check then
     match Types.check_source ~libs:lib_texts src with
     | Some (l, m) -> error l m
     | None -> ());
  (* 糖衣は標準の定義の呼び出しになっているので、展開して片付ける。標準の定義そのものは出力しない *)
  let simplify_groups gs =
    List.map
      (fun (g : Core.group) ->
        { g with
          defs =
            List.map
              (fun (d : Core.def) ->
                let value = Opt.simplify d.value in
                (match Opt.mentions_std value with
                 | Some g -> error 1 ("標準の定義 " ^ g ^ " を展開できませんでした")
                 | None -> ());
                { d with value })
              g.defs })
      gs
  in
  let out = simplify_groups defs in
  (* 使っている標準の関数(rec の組)と、さらりの定義を、利用者の定義より前に足す。使わないものは足さない *)
  let out =
    let simplified =
      List.map
        (fun (g : Core.group) ->
          { g with defs = List.map (fun (d : Core.def) -> { d with value = Opt.simplify d.value }) g.defs })
        std_lib
      @ simplify_groups !lib_groups
    in
    let names_of (g : Core.group) = List.map (fun (d : Core.def) -> d.name) g.defs in
    let uses (g : Core.group) =
      List.fold_left (fun acc (d : Core.def) -> Opt.S.union acc (Opt.fv d.value)) Opt.S.empty g.defs
    in
    let rec close need =
      let more =
        List.fold_left
          (fun acc g -> if List.exists (fun n -> Opt.S.mem n need) (names_of g) then Opt.S.union acc (uses g) else acc)
          need simplified
      in
      if Opt.S.equal more need then need else close more
    in
    let need = close (List.fold_left (fun acc g -> Opt.S.union acc (uses g)) Opt.S.empty out) in
    List.filter (fun g -> List.exists (fun n -> Opt.S.mem n need) (names_of g)) simplified @ out
  in
  (* Core は型の検査を必要とする(sara-lang の core-and-execution-model.md「Core の型」)。
     どのプログラムも、Core にしたあとで、わからないものを通さずに確かめる *)
  (if check && core_check then
     let libs = List.map (fun lb -> (lb.rel, lb.text, lb.renames)) libs in
     match Ccheck.check_groups ~libs src out with
     | Some (l, m) -> error l m
     | None -> ());
  out
