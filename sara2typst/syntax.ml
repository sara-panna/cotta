(* sara2typst の入口: 現行仕様の sara を、書いたままの木にする。
   型検査も名前解決もしない(Transformer は元の表記を保つ段なので)。
   記号は ASCII と Unicode のどちらで書いてもよい(-> と →、|-> と ↦、_ と ◦ など)。 *)

exception Error of int * string  (* 行, メッセージ *)

let error line msg = raise (Error (line, msg))

(* ---- 字句 ---- *)

type token =
  | ID of string
  | NUM of string
  | STR of string     (* "..." の中身(エスケープは書いたまま) *)
  | FSTR of string    (* f"..." *)
  | CHR of string     (* 'a' の中身 *)
  | SYM of string
  | EOF

type tk = {
  t : token;
  line : int;
  adj : bool;        (* 直前に空白がない *)
  sp_after : bool;   (* 直後が空白か終端 *)
  idx : int;
}

type comment = { cline : int; before : int; (* この番号のトークンの手前 *) text : string }

(* 長いものを先に調べる。右は正規化後の記号。 *)
let symbols =
  [ ("|->", "|->"); ("↦", "|->"); ("->?", "->?"); ("→✓", "->?"); ("->", "->");
    ("→", "->"); ("=>", "=>"); ("⇒", "=>"); (":=", ":="); ("+|", "+|");
    ("..=", "..="); ("..<", "..<"); ("<=.", "<=."); (">=.", ">=.");
    ("!=.", "!=."); ("<=", "<="); (">=", ">="); ("!=", "!="); ("+.", "+.");
    ("-.", "-."); ("*.", "*."); ("/.", "/."); ("=.", "=."); ("<.", "<.");
    (">.", ">."); ("++", "++"); ("(", "("); (")", ")"); ("{", "{"); ("}", "}");
    ("[", "["); ("]", "]"); ("「", "["); ("」", "]"); ("⟨", "⟨"); ("⟩", "⟩");
    ("<", "<"); (">", ">"); ("|", "|"); (";", ";"); (":", ":"); ("?", "?");
    ("#", "#"); ("+", "+"); ("-", "-"); ("*", "*"); ("/", "/"); ("\\", "\\");
    ("=", "="); (".", "."); (",", ","); ("◦", "_");
    ("⊤", "⊤"); ("∈", "∈"); ("∅", "∅"); ("↕", "↕"); ("↗", "↗");
    ("↖", "↖"); ("↙", "↙"); ("↘", "↘"); ("≤", "<="); ("≥", ">="); ("≠", "!=") ]

(* ⓐ〜ⓩ と Ⓐ〜Ⓩ。穴の成分の取り出し(①②③ の英字版)。正規化後は "circ:a" *)
let circled_letters =
  let enc cp =
    let b = Buffer.create 4 in
    Buffer.add_utf_8_uchar b (Uchar.of_int cp);
    Buffer.contents b
  in
  List.init 26 (fun i -> (enc (0x24D0 + i), "circ:" ^ String.make 1 (Char.chr (Char.code 'a' + i))))
  @ List.init 26 (fun i -> (enc (0x24B6 + i), "circ:" ^ String.make 1 (Char.chr (Char.code 'A' + i))))

(* ①〜⑳。束の第n成分(位置の取り出し)。正規化後は "num:n" *)
let circled_numbers =
  List.init 20 (fun i ->
      let b = Buffer.create 4 in
      Buffer.add_utf_8_uchar b (Uchar.of_int (0x2460 + i));
      (Buffer.contents b, "num:" ^ string_of_int (i + 1)))

let is_circ s = String.length s = 6 && String.sub s 0 5 = "circ:"
let num_of s = if String.length s > 4 && String.sub s 0 4 = "num:" then int_of_string_opt (String.sub s 4 (String.length s - 4)) else None

let lex (src : string) : tk array * comment list =
  let n = String.length src in
  let out = ref [] and comments = ref [] in
  let count = ref 0 and line = ref 1 and i = ref 0 in
  let starts s =
    let k = String.length s in
    !i + k <= n && String.sub src !i k = s
  in
  let is_space_at j =
    j >= n || (match src.[j] with ' ' | '\t' | '\r' | '\n' -> true | _ -> false)
    || (j + 2 < n && String.sub src j 3 = "\xe3\x80\x80")
  in
  let sym_at () = List.find_opt (fun (s, _) -> starts s) (symbols @ circled_letters @ circled_numbers) in
  let push t ~adj ~len =
    out := { t; line = !line; adj; sp_after = is_space_at (!i + len); idx = !count } :: !out;
    incr count
  in
  let is_digit c = c >= '0' && c <= '9' in
  let is_alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') in
  let utf8_len c =
    let c = Char.code c in
    if c < 0x80 then 1 else if c < 0xe0 then 2 else if c < 0xf0 then 3 else 4
  in
  let last_end = ref (-1) in      (* 直前のトークンの終わり位置 *)
  let tok t len =
    push t ~adj:(!last_end = !i) ~len;
    i := !i + len;
    last_end := !i
  in
  while !i < n do
    let c = src.[!i] in
    if c = '\n' then (incr line; incr i)
    else if is_space_at !i then
      i := !i + (if c = '\xe3' then 3 else 1)
    else if starts "(*" then begin
      let start = !i and l0 = !line in
      i := !i + 2;
      while !i < n && not (starts "*)") do
        if src.[!i] = '\n' then incr line;
        incr i
      done;
      if !i >= n then error l0 "コメントが閉じていません";
      i := !i + 2;
      let body = String.sub src (start + 2) (!i - start - 4) in
      comments := { cline = l0; before = !count; text = String.trim body } :: !comments
    end
    else if starts "f\"" || starts "r#\"" || c = '"' then begin
      (* 文字列。f"..." と r#"..."# も読む *)
      let kind = if starts "f\"" then `F else if starts "r#\"" then `R else `S in
      let start = !i in
      i := !i + (match kind with `F -> 2 | `R -> 3 | `S -> 1);
      let b = Buffer.create 16 in
      let closed = ref false in
      while not !closed do
        if !i >= n then error !line "文字列が閉じていません";
        (match kind with
         | `R when starts "\"#" -> closed := true; i := !i + 2
         | (`F | `S) when src.[!i] = '"' -> closed := true; incr i
         | _ ->
             if kind <> `R && src.[!i] = '\\' && !i + 1 < n then begin
               Buffer.add_char b '\\'; incr i
             end;
             if src.[!i] = '\n' then incr line;
             Buffer.add_char b src.[!i]; incr i)
      done;
      let s = Buffer.contents b in
      let len = !i - start in
      i := start;
      tok (match kind with `F -> FSTR s | _ -> STR s) len
    end
    else if c = '\'' then begin
      (* 文字 'a' *)
      let j = ref (!i + 1) in
      while !j < n && src.[!j] <> '\'' do
        if src.[!j] = '\\' then incr j;
        incr j
      done;
      if !j >= n then error !line "文字が閉じていません";
      tok (CHR (String.sub src (!i + 1) (!j - !i - 1))) (!j + 1 - !i)
    end
    else if is_digit c then begin
      let j = ref !i in
      let alnum x = is_digit x || is_alpha x || x = '_' in
      while !j < n && alnum src.[!j] do incr j done;
      if !j + 1 < n && src.[!j] = '.' && is_digit src.[!j + 1] then begin
        incr j;
        while !j < n && alnum src.[!j] do incr j done
      end;
      tok (NUM (String.sub src !i (!j - !i))) (!j - !i)
    end
    else
      match (if is_alpha c || c = '_' then None else sym_at ())
      with
      | Some (s, norm) -> tok (SYM norm) (String.length s)
      | None ->
          if is_alpha c || c = '_' || Char.code c >= 0x80 then begin
            let j = ref !i in
            let continue_ = ref true in
            while !continue_ && !j < n do
              let d = src.[!j] in
              if is_alpha d || is_digit d || d = '_' || d = '\'' then incr j
              else if Char.code d >= 0x80 then begin
                (* 記号として登録した Unicode 文字で名前を切る *)
                let save = !i in
                i := !j;
                let stop = sym_at () <> None in
                i := save;
                if stop then continue_ := false else j := !j + utf8_len d
              end
              else continue_ := false
            done;
            let name = String.sub src !i (!j - !i) in
            (* maximumBy? のように、名前の末尾の ? は名前の一部(_ は除く) *)
            let name, j =
              if name <> "_" && !j < n && src.[!j] = '?' then (name ^ "?", !j + 1)
              else (name, !j)
            in
            let len = j - !i in
            (match name with
             | "in" -> tok (SYM "∈") len
             | "_" -> tok (SYM "_") len
             | _ -> tok (ID name) len)
          end else
            error !line ("読めない文字があります: " ^ String.make 1 c)
  done;
  push EOF ~adj:false ~len:0;
  (Array.of_list (List.rev !out), List.rev !comments)

(* ---- 木 ---- *)

type ty =
  | TName of string
  | TApp of ty * ty
  | TStar of ty
  | TFn of ty * ty
  | TSum of ty * ty
  | TTuple of (string option * ty) list   (* ( A | B ) と ( 名前: A | ... ) *)
  | TUnit
  | TEmpty
  | TGroup of ty

type expr =
  | Hole
  | Nth of int
  | Circled of char                  (* ⓐ: 穴の成分 a *)
  | Num of string
  | Str of string
  | FStr of string
  | Chr of string
  | Name of string
  | Memo of string * string          (* Up#List *)
  | Tag of string                    (* .Ruby *)
  | Field of expr * string           (* u.field *)
  | Proj of expr * int               (* x.1 *)
  | Unit
  | Group of expr                    (* ( e ) *)
  | Tuple of expr list               (* ( a | b ) *)
  | Record of (string * expr) list   (* ( x: a | y: b ) *)
  | List of expr list
  | ConsFn                           (* (:) *)
  | ConsTest                         (* (:)? *)
  | OpFn of string                   (* (+.) *)
  | Cond of expr                     (* ( 条件 )? と ∈ 集合? *)
  | App of expr * expr
  | QCall of expr                   (* same 1? : 呼び出しの終わりの ?(問いの名前の印) *)
  | Bin of string * expr * expr
  | In of expr                       (* ∈ 集合 *)
  | Range of bool * expr * expr * bool   (* 左が閉か, 右が閉か *)
  | Pipe of expr * (bool * expr) list    (* 先頭, 段(->? か, 式) *)
  | TypeMemo of ty                   (* -> : 型 -> *)
  | Branch of clause list
  | Box of string * expr             (* 札(""、fn、*、/、\、rec など), 中身 *)
  | Lam of expr * expr               (* 受け取る形 |-> 本体 *)
  | Transpose                        (* ⊤ *)
  | Swap                             (* ↕ / 上下 *)
  | Empty                            (* ∅ *)

and clause =
  | Match of expr * expr             (* パターン |-> 式 *)
  | Test of expr * expr              (* (条件)? -> 式 *)
  | Else of expr                     (* else -> 式 *)

type binder = string * ty option

type def = {
  name : string;
  params : string list;
  rhs : expr;
  where : def list;
  line : int;
}

type item =
  | Note of string                                   (* 独立したコメント *)
  | Sig of bool * string * binder list * ty          (* rec か, 名前, 引数, 型 *)
  | AndSig of string * binder list * ty              (* rec a : 型 and b : 型 の、2 つめ以降(呼び合う組の宣言) *)
  | Defs of bool * def list                          (* rec か, 定義の組 *)
  | TypeDecl of string * string list * ty
  | Expr of expr                                     (* 式だけの項目 *)

(* ---- 構文解析 ---- *)

type state = {
  toks : tk array;
  mutable pos : int;
  mutable in_list : bool;   (* < > の中では > は閉じ括弧 *)
}

let peek st = st.toks.(st.pos)
let peek_at st k = st.toks.(min (st.pos + k) (Array.length st.toks - 1))
let tok st = (peek st).t
let line st = (peek st).line
let advance st = if st.pos < Array.length st.toks - 1 then st.pos <- st.pos + 1

let is_sym st s = tok st = SYM s
let accept st s = if is_sym st s then (advance st; true) else false

let expect st s =
  if not (accept st s) then error (line st) ("ここには " ^ s ^ " が必要です")

let ident st =
  match tok st with
  | ID x -> advance st; x
  | _ -> error (line st) "ここには名前が必要です"

let keywords = [ "mod"; "and"; "rec"; "where"; "else"; "type" ]

let with_flag st v f =
  let outer = st.in_list in
  st.in_list <- v;
  let r = f () in
  st.in_list <- outer;
  r

(* ---- 型 ---- *)

let rec ty_expr st =
  let a = ty_sum st in
  if accept st "=>" then TFn (a, ty_expr st) else a

and ty_sum st =
  let a = ty_app st in
  if accept st "+|" then TSum (a, ty_sum st) else a

and ty_app st =
  let rec go f = if ty_starts st then go (TApp (f, ty_post st)) else f in
  go (ty_post st)

and ty_post st =
  let rec go a = if accept st "*" then go (TStar a) else a in
  go (ty_atom st)

and ty_starts st =
  match tok st with
  | ID x -> not (List.mem x keywords)
  | SYM ("(" | "∅") -> true
  | _ -> false

and ty_atom st =
  match tok st with
  | ID x -> advance st; TName x
  | SYM "∅" -> advance st; TEmpty
  | SYM "(" ->
      advance st;
      if accept st ")" then TUnit
      else begin
        let item () =
          match tok st, (peek_at st 1).t with
          | ID l, SYM ":" -> advance st; advance st; (Some l, ty_expr st)
          | _ -> (None, ty_expr st)
        in
        let rec items acc =
          let it = item () in
          if accept st "|" then items (it :: acc)
          else (expect st ")"; List.rev (it :: acc))
        in
        match items [] with
        | [ (None, t) ] -> TGroup t
        | xs -> TTuple xs
      end
  | _ -> error (line st) "型が必要です"

(* ---- 式 ---- *)

let rec lam st =
  let p = pipe st in
  if accept st "|->" then Lam (p, lam st) else p

and pipe st =
  let head = cmp st in
  let rec stages acc =
    let check =
      if accept st "->" then Some false
      else if accept st "->?" then Some true
      else None
    in
    match check with
    | None -> List.rev acc
    | Some ck ->
        let s =
          if accept st ":" then TypeMemo (ty_expr st) else cmp st
        in
        stages ((ck, s) :: acc)
  in
  match stages [] with [] -> head | s -> Pipe (head, s)

and cmp st =
  let a = range st in
  let op =
    match tok st with
    | SYM (("=" | "=." | "<=" | ">=" | "<=." | ">=." | "<." | ">." | "!=" | "!=.") as o) -> Some o
    | SYM "<" when (peek st).sp_after -> Some "<"
    | SYM ">" when not st.in_list -> Some ">"
    | _ -> None
  in
  match op with
  | Some o -> advance st; Bin (o, a, range st)
  | None -> a

and range st =
  let a = concat st in
  match tok st with
  | SYM (("..=" | "..<") as o) -> advance st; Bin (o, a, concat st)
  | _ -> a

and concat st =
  let a = additive st in
  if accept st "++" then Bin ("++", a, concat st) else a

and additive st =
  let rec go a =
    match tok st with
    | SYM (("+" | "-" | "+." | "-.") as o) -> advance st; go (Bin (o, a, term st))
    | _ -> a
  in
  go (term st)

and box_ahead st =
  (* * / \ ↗ ↖ ↙ ↘ の直後に隣り合って [ があれば、演算子ではなく箱の札 *)
  match tok st, (peek_at st 1) with
  | SYM ("*" | "/" | "\\" | "↗" | "↖" | "↙" | "↘"), { t = SYM "["; adj = true; _ } -> true
  | _ -> false

and term st =
  let rec go a =
    match tok st with
    | SYM (("*" | "/" | "*." | "/.") as o) when not (box_ahead st) ->
        advance st; go (Bin (o, a, application st))
    | ID "mod" -> advance st; go (Bin ("mod", a, application st))
    | _ -> a
  in
  go (application st)

and starts_atom st =
  let t = peek st in
  match t.t with
  | ID x -> not (List.mem x keywords)
  | NUM _ | STR _ | FSTR _ | CHR _ -> true
  | SYM ("(" | "[" | "⟨" | "_" | "⊤" | "∅" | "↕") -> true
  | SYM c when num_of c <> None -> true
  | SYM c when is_circ c -> true
  | SYM "<" -> not t.sp_after
  | SYM "." -> not t.adj && not t.sp_after
  | SYM _ -> box_ahead st
  | EOF -> false

and application st =
  let rec go f = if starts_atom st then go (App (f, postfix st)) else f in
  match go (postfix st) with
  | App _ as e when accept st "?" -> QCall e   (* x -> same 1?、xs -> nth 3?(sara-lang、2026-12-12) *)
  | e -> e

and postfix st =
  let rec go a =
    let t = peek st in
    match t.t, (peek_at st 1) with
    | SYM ".", { t = ID f; adj = true; _ } when t.adj -> advance st; advance st; go (Field (a, f))
    | SYM ".", { t = NUM d; adj = true; _ } when t.adj ->
        advance st; advance st;
        (match int_of_string_opt d with
         | Some k -> go (Proj (a, k))
         | None -> error t.line "添字は整数です")
    | _ -> a
  in
  go (atom st)

and interval_or_paren st =
  (* ∈ の直後。[a, b] [a, b) (a, b] (a, b) は区間、それ以外は式 *)
  match tok st with
  | SYM (("[" | "(") as o) ->
      let save = st.pos in
      advance st;
      let a = with_flag st false (fun () -> pipe st) in
      if accept st "," then begin
        let b = with_flag st false (fun () -> pipe st) in
        let rclosed =
          if accept st "]" then true
          else if accept st ")" then false
          else error (line st) "区間は ] か ) で閉じます"
        in
        Range (o = "[", a, b, rclosed)
      end else begin
        st.pos <- save;
        postfix st
      end
  | _ -> postfix st

and brace st =
  expect st "{";
  with_flag st false (fun () ->
      let rec clauses acc =
        if accept st "}" then List.rev acc
        else begin
          let c =
            if tok st = ID "else" then begin
              advance st;
              expect st "->";
              Else (pipe st)
            end else begin
              let head = cmp st in
              if accept st "|->" then Match (head, lam st)
              else if accept st "->" then Test (head, pipe st)
              else error (line st) "ここには |-> か -> が必要です"
            end
          in
          if accept st ";" then clauses (c :: acc)
          else (expect st "}"; List.rev (c :: acc))
        end
      in
      Branch (clauses []))

and box_body st tag =
  expect st "[";
  let e = with_flag st false (fun () -> lam st) in
  expect st "]";
  Box (tag, e)

and atom st =
  let t = peek st in
  let l = t.line in
  match t.t with
  | NUM n -> advance st; Num n
  | STR s -> advance st; Str s
  | FSTR s -> advance st; FStr s
  | CHR s -> advance st; Chr s
  | SYM "_" -> advance st; Hole
  | SYM c when is_circ c -> advance st; Circled c.[5]
  | SYM c when num_of c <> None -> advance st; Nth (Option.get (num_of c))
  | SYM "⊤" -> advance st; Transpose
  | SYM "↕" -> advance st; Swap
  | SYM "∅" -> advance st; Empty
  | SYM "." ->
      advance st;
      (match tok st with
       | ID x when (peek st).adj -> advance st; Tag x
       | NUM d when (peek st).adj -> advance st; Tag d
       | _ -> error l "ここには .名前 が必要です")
  | SYM (("*" | "/" | "\\" | "↗" | "↖" | "↙" | "↘") as tag) when box_ahead st ->
      advance st; box_body st tag
  | SYM "[" -> box_body st ""
  | SYM "{" -> brace st
  | SYM "∈" ->
      advance st;
      let s = interval_or_paren st in
      if accept st "?" then Cond (In s) else In s
  | SYM ("<" | "⟨") ->
      let close = if t.t = SYM "<" then ">" else "⟩" in
      advance st;
      if accept st close then List []
      else
        with_flag st true (fun () ->
            let rec items acc =
              let e = pipe st in
              if accept st "," then items (e :: acc)
              else (expect st close; List.rev (e :: acc))
            in
            List (items []))
  | SYM "(" -> paren st
  | ID ("fn" | "rec" as tag) when (peek_at st 1).t = SYM "[" ->
      advance st; box_body st tag
  | ID n ->
      if List.mem n keywords then error l (n ^ " はここには置けません");
      advance st;
      (match tok st with
       | SYM "#" when (peek st).adj && (match (peek_at st 1).t with ID _ -> true | _ -> false) ->
           advance st;
           Memo (n, ident st)
       | _ ->
           (match n with
            | "上下" -> Swap
            | "transpose" -> Transpose
            | _ -> Name n))
  | _ -> error l "式が必要です"

and paren st =
  expect st "(";
  with_flag st false (fun () ->
      if accept st ":" then (expect st ")"; if accept st "?" then ConsTest else ConsFn)
      else if accept st ")" then Unit
      else
        match tok st, (peek_at st 1).t with
        | SYM (("+" | "-" | "*" | "/" | "+." | "-." | "*." | "/." | "++" | "=" | "<" | ">" | "<." | "=." | ">." as o)), SYM ")" ->
            advance st; advance st; OpFn o
        | ID "mod", SYM ")" -> advance st; advance st; OpFn "mod"
        | _ ->
            let labeled () =
              match tok st, (peek_at st 1).t with
              | ID f, SYM ":" -> advance st; advance st; Some f
              | _ -> None
            in
            let rec items acc =
              let lab = labeled () in
              let e = lam st in
              let acc = (lab, e) :: acc in
              if accept st "|" then items acc
              else (expect st ")"; List.rev acc)
            in
            let its = items [] in
            let e =
              if List.for_all (fun (l, _) -> l <> None) its then
                Record (List.map (function Some l, e -> (l, e) | None, _ -> assert false) its)
              else
                match its with
                | [ (None, e) ] -> Group e
                | _ ->
                    if List.exists (fun (l, _) -> l <> None) its then
                      error (line st) "名前付きと名前なしの項目は混ぜられません";
                    Tuple (List.map snd its)
            in
            (match e with
             | Group inner -> if accept st "?" then Cond inner else e
             | _ -> if accept st "?" then Cond e else e))

(* ---- 定義と項目 ---- *)

let rec definition st =
  let l = line st in
  let name = ident st in
  let rec params acc =
    match tok st with
    | ID x when x <> "where" && not (List.mem x keywords) -> advance st; params (x :: acc)
    | SYM "_" -> advance st; params ("_" :: acc)
    | _ -> List.rev acc
  in
  let ps = params [] in
  expect st ":=";
  let rhs = lam st in
  let where = where_ st in
  { name; params = ps; rhs; where; line = l }

and where_ st =
  if tok st = ID "where" then begin
    advance st;
    expect st "(";
    let rec defs acc =
      let d = with_flag st false (fun () ->
          let l = line st in
          let name = ident st in
          let rec ps acc =
            match tok st with ID x -> advance st; ps (x :: acc) | _ -> List.rev acc
          in
          let params = ps [] in
          expect st ":=";
          { name; params; rhs = lam st; where = []; line = l })
      in
      if accept st "|" then defs (d :: acc)
      else (expect st ")"; List.rev (d :: acc))
    in
    defs []
  end else []

let binders st =
  let rec go acc =
    match tok st with
    | ID x when not (List.mem x keywords) -> advance st; go ((x, None) :: acc)
    | SYM "(" when (match (peek_at st 1).t, (peek_at st 2).t with ID _, SYM ":" -> true | _ -> false) ->
        advance st;
        let x = ident st in
        expect st ":";
        let t = ty_expr st in
        expect st ")";
        go ((x, Some t) :: acc)
    | _ -> List.rev acc
  in
  go []

let head_name st =
  match tok st, (peek_at st 1).t, (peek_at st 2).t with
  | SYM "(", (ID _ | SYM _ as o), SYM ")" ->
      advance st; advance st; advance st;
      (match o with ID x -> "(" ^ x ^ ")" | SYM s -> "(" ^ s ^ ")" | _ -> assert false)
  | _ -> ident st

let program (src : string) : item list =
  let toks, comments = lex src in
  let st = { toks; pos = 0; in_list = false } in
  let pending = ref comments in
  let notes_before idx =
    let rec take acc = function
      | c :: rest when c.before <= idx -> take (Note c.text :: acc) rest
      | rest -> pending := rest; List.rev acc
    in
    take [] !pending
  in
  let pushed = ref [] in
  let rec items acc =
    let first = (peek st).idx in
    let notes = notes_before first in
    let acc = List.rev_append notes acc in
    if tok st = EOF then List.rev acc
    else begin
      let item =
        if tok st = ID "type" then begin
          advance st;
          let name = ident st in
          let rec ps acc = match tok st with ID x -> advance st; ps (x :: acc) | _ -> List.rev acc in
          let params = ps [] in
          expect st ":=";
          TypeDecl (name, params, ty_expr st)
        end else begin
          let is_rec = tok st = ID "rec" && (advance st; true) in
          let save = st.pos in
          let name = try head_name st with Error _ -> "" in
          let bs = if name = "" then [] else binders st in
          if name <> "" && is_sym st ":" then begin
            advance st;
            let first = Sig (is_rec, name, bs, ty_expr st) in
            let rec more acc =
              if tok st = ID "and" then begin
                advance st;
                let n = head_name st in
                let bs = binders st in
                expect st ":";
                let t = ty_expr st in
                more (AndSig (n, bs, t) :: acc)
              end
              else acc
            in
            (match more [] with
             | [] -> first
             | rest -> pushed := rest; first)
          end else if name = "" || not (is_sym st ":=" ) then begin
            st.pos <- save;
            Expr (lam st)
          end else begin
            st.pos <- save;
            let rec group acc =
              let d = definition st in
              if tok st = ID "and" then (advance st; group (d :: acc))
              else List.rev (d :: acc)
            in
            Defs (is_rec, group [])
          end
        end
      in
      if tok st <> EOF then expect st ";";
      let extra = !pushed in
      pushed := [];
      items (extra @ (item :: acc))
    end
  in
  let its = items [] in
  its @ List.map (fun c -> Note c.text) !pending
