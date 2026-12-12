(* 木(Syntax)から Typst のソースを出す。紙面記法の2次元の形に写す。
   部品(rail、roof、bundle など)は prelude.typ にある。 *)

open Syntax

(* ---- 文字列まわり ---- *)

let esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (function '\\' -> Buffer.add_string b "\\\\" | '"' -> Buffer.add_string b "\\\"" | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let q s = "\"" ^ esc s ^ "\""

let is_alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

(* 1文字の名前は数式の文字(斜体)、それ以外は立体の文字列 *)
let ident n =
  if String.length n = 1 && is_alpha n.[0] then n else q n

let number n =
  let plain = ref true in
  String.iter (fun c -> if not ((c >= '0' && c <= '9') || c = '.' || c = '_') then plain := false) n;
  if !plain then String.concat "" (String.split_on_char '_' n) else q n

(* 見た目の幅の見積もり(全角は2)。長い列を折るかどうかに使う *)
let width s =
  let w = ref 0 in
  String.iter
    (fun c ->
      let c = Char.code c in
      if c < 0x80 then incr w
      else if c >= 0xe0 then w := !w + 2   (* 3 バイト文字の先頭 *)
      else if c >= 0xc0 then incr w)       (* 2 バイト文字の先頭 *)
    s;
  !w

let rec vlen = function
  | Hole | Nth _ | Circled _ | Unit | ConsFn | Transpose | Swap | Empty -> 1
  | ConsTest -> 4
  | Num n -> String.length n
  | Str s | FStr s -> width s + 2
  | Chr s -> width s + 2
  | Name n | Tag n -> width n + 1
  | Memo (n, m) -> width n + width m + 1
  | OpFn o -> String.length o + 2
  | Field (e, f) -> vlen e + width f + 1
  | Proj (e, _) -> vlen e + 2
  | Group e | Cond e | In e -> vlen e + 3
  | QCall e -> vlen e + 1
  | Tuple es -> List.fold_left (fun a e -> max a (vlen e)) 0 es + 2
  | Record fs -> List.fold_left (fun a (l, e) -> max a (width l + 2 + vlen e)) 0 fs + 2
  | List es -> List.fold_left (fun a e -> a + vlen e + 2) 2 es
  | App (a, b) | Bin (_, a, b) -> vlen a + vlen b + 2
  | Lam (a, b) -> vlen a + vlen b + 4
  | Range (_, a, b, _) -> vlen a + vlen b + 4
  | Pipe (h, ss) -> List.fold_left (fun a (_, s) -> a + vlen s + 4) (vlen h) ss
  | TypeMemo _ -> 6
  | Branch cs ->
      List.fold_left
        (fun a c ->
          let w = match c with Match (p, b) | Test (p, b) -> vlen p + vlen b + 5 | Else b -> vlen b + 9 in
          max a w)
        0 cs
      + 3
  | Box (_, b) -> vlen b + 4

(* ---- 型 ---- *)

let rec ty = function
  | TName n -> ident n
  | TApp (a, b) -> ty a ^ " thin " ^ ty b
  | TStar (TName n) -> ident n ^ "^*"
  | TStar t -> "(" ^ ty t ^ ")^*"
  | TFn (a, b) -> ty a ^ " arrow.r.double " ^ ty b
  | TSum (a, b) -> ty a ^ " class(\"binary\", \"+|\") " ^ ty b
  | TUnit -> q "()"
  | TEmpty -> "emptyset"
  | TGroup t -> "(" ^ ty t ^ ")"
  | TTuple xs ->
      "( "
      ^ String.concat " bar.v "
          (List.map (function Some l, t -> q l ^ " colon " ^ ty t | None, t -> ty t) xs)
      ^ " )"

(* ---- 式 ---- *)

let tag_symbol = function
  | "/" -> q "↗"
  | "\\" -> q "↖"
  | "" -> "\"\""
  | t -> q t

let op_math = function
  | "+" -> "+" | "-" -> "-" | "*" -> "times" | "/" -> "div"
  | "=" -> "=" | "<" -> "<" | ">" -> ">"
  | "<=" -> "lt.eq" | ">=" -> "gt.eq" | "!=" -> "eq.not"
  | "mod" -> "class(\"binary\", \"mod\")"
  | ("+." | "-." | "*.") as o -> "class(\"binary\", " ^ q o ^ ")"
  | ("=." | "<." | ">." | "<=." | ">=." | "!=.") as o -> "class(\"relation\", " ^ q o ^ ")"
  | ("++" | "..=" | "..<") as o -> "class(\"binary\", " ^ q o ^ ")"
  | o -> q o

(* 枝の見出しが Up / Down か *)
let rec head_tag = function
  | Name n | Memo (n, _) -> Some n
  | App (f, _) -> head_tag f
  | _ -> None

(* 名前と穴とフィールドの連なりは、1つの文字列にして字間をそろえる *)
let rec plain_text = function
  | Hole -> Some "◦"
  | Name n -> Some n
  | Field (e, f) -> Option.map (fun t -> t ^ "." ^ f) (plain_text e)
  | _ -> None

let rec ex ?(pat = false) (e : expr) : string =
  match e with
  | Hole -> "hole"
  | Nth i ->
      let b = Buffer.create 4 in
      Buffer.add_utf_8_uchar b (Uchar.of_int (0x2460 + i - 1));
      q (Buffer.contents b)
  | Circled c ->
      let cp = if c >= 'a' then 0x24D0 + Char.code c - Char.code 'a' else 0x24B6 + Char.code c - Char.code 'A' in
      let b = Buffer.create 4 in
      Buffer.add_utf_8_uchar b (Uchar.of_int cp);
      q (Buffer.contents b)
  | Num n -> number n
  | Str s -> q ("“" ^ s ^ "”")
  | FStr s -> q ("f“" ^ s ^ "”")
  | Chr s -> q ("'" ^ s ^ "'")
  | Name n -> ident n
  | Memo (n, m) -> q (n ^ "#" ^ m)
  | Tag t -> q ("." ^ t)
  | Field (Hole, f) -> "hole_" ^ q f           (* 穴の成分は下添字(立体のラベル) *)
  | Proj (Hole, i) -> "hole_" ^ string_of_int i
  | Field (e, f) -> (
      match plain_text e with
      | Some t -> q (t ^ "." ^ f)
      | None -> ex ~pat e ^ " " ^ q ("." ^ f))
  | Proj (e, i) -> (
      match plain_text e with
      | Some t -> q (t ^ "." ^ string_of_int i)
      | None -> ex ~pat e ^ " " ^ q ("." ^ string_of_int i))
  | Unit -> q "()"
  | Group e -> "( " ^ ex ~pat e ^ " )"
  | Tuple es when pat -> "( " ^ String.concat " bar.v " (List.map (ex ~pat) es) ^ " )"
  | Tuple es -> "bundle(" ^ String.concat "; " (List.map (ex ~pat) es) ^ ";)"
  | Record fs when pat ->
      "( " ^ String.concat " bar.v " (List.map (fun (l, e) -> q l ^ " colon " ^ ex ~pat e) fs) ^ " )"
  | Record fs ->
      "bundle(" ^ String.concat "; " (List.map (fun (l, e) -> q l ^ " colon " ^ ex ~pat e) fs) ^ ";)"
  | List [] -> "chevron.l chevron.r"
  | List es -> "lr(chevron.l " ^ String.concat " comma " (List.map (ex ~pat) es) ^ " chevron.r)"
  | ConsFn -> q "(:)"
  | ConsTest -> q "(:)?"
  | OpFn o -> q ("(" ^ o ^ ")")
  | Cond (In s) -> "thin in thin " ^ ex s ^ " class(\"closing\", \"?\")"
  | Cond e -> "( " ^ ex ~pat e ^ " ) class(\"closing\", \"?\")"
  | QCall e -> ex ~pat e ^ " class(\"closing\", \"?\")"
  | In s -> "thin in thin " ^ ex s
  | Range (lc, a, b, rc) ->
      "lr(" ^ (if lc then "bracket.l" else "paren.l") ^ " " ^ ex a ^ " comma " ^ ex b ^ " "
      ^ (if rc then "bracket.r" else "paren.r") ^ ")"
  | App (init, Box (("/" | "\\" | "↗" | "↖" | "↙" | "↘") as tag, body)) ->
      "roof(" ^ tag_symbol tag ^ ", " ^ ex body ^ ", " ^ ex init ^ ")"
  | App (f, a) -> ex ~pat f ^ " thin " ^ ex ~pat a
  | Bin ("/.", a, b) -> "frac(" ^ ex a ^ ", " ^ ex b ^ ")"
  | Bin (o, a, b) -> ex a ^ " " ^ op_math o ^ " " ^ ex b
  | Pipe (h, ss) -> String.concat " " (pipe_items h ss)
  | TypeMemo t -> "arrt(" ^ ty t ^ ")"
  | Lam (p, b) -> ex ~pat:true p ^ " maps " ^ ex b
  | Box (tag, body) -> "roof(" ^ tag_symbol tag ^ ", " ^ ex body ^ ", \"\")"
  | Transpose -> "class(\"normal\", top)"
  | Swap -> "class(\"normal\", arrow.t.b)"
  | Empty -> "emptyset"
  | Branch cs -> branch cs

(* パイプラインを「矢印つきの段」の並びにする。先頭は矢印なし。
   型のメモ(-> : 型 ->)は、次の矢印と1つにして、矢印の下へ小さく書く。 *)
and pipe_items head stages =
  let memo = ref None in
  let items = ref [ ex head ] in
  List.iter
    (fun (check, s) ->
      match s with
      | TypeMemo t -> memo := Some t
      | s ->
          let arrow =
            match !memo with
            | Some t -> memo := None; "arrt(" ^ ty t ^ ")"
            | None -> if check then "arrq" else "arr"
          in
          items := (arrow ^ " " ^ ex s) :: !items)
    stages;
  (match !memo with Some t -> items := ("arrt(" ^ ty t ^ ")") :: !items | None -> ());
  List.rev !items

and branch cs =
  let arms_two_rail =
    match cs with
    | [ Match (a, _); Match (b, _) ] -> (
        match head_tag a, head_tag b with
        | Some "Up", Some "Down" | Some "Down", Some "Up" -> true
        | _ -> false)
    | _ -> false
  in
  if arms_two_rail then begin
    (* 札: 𝕋 / 𝔽(メモがあればその代わりにメモ)に、中身の名前を添える *)
    let label p =
      let tag, memo = match p with Memo (n, m) | App (Memo (n, m), _) -> (n, Some m) | p -> ((match head_tag p with Some n -> n | None -> ""), None) in
      (* 二重線の 𝕋 / 𝔽。#メモがあれば、手書きと同じく 𝕋 / 𝔽 の代わりにメモを書く *)
      let letter = if tag = "Up" then "bb(T)" else "bb(F)" in
      let s = match memo with Some m -> q m | None -> letter in
      match p with App (_, arg) -> s ^ " " ^ ex ~pat:true arg | _ -> s
    in
    let find tag =
      List.find_map
        (function Match (p, b) when head_tag p = Some tag -> Some (label p, ex b) | _ -> None)
        cs
    in
    match find "Up", find "Down" with
    | Some (lt, ut), Some (lf, dt) -> "rail(" ^ lt ^ ", " ^ lf ^ ", " ^ ut ^ ", " ^ dt ^ ")"
    | _ -> assert false
  end else
    let row = function
      | Match (p, b) -> ex ~pat:true p ^ ", maps, " ^ ex b
      | Test (c, b) -> ex c ^ ", arr, " ^ ex b
      | Else b -> q "else" ^ ", arr, " ^ ex b
    in
    "gcases(" ^ String.concat "; " (List.map row cs) ^ ";)"

(* ---- 定義 ---- *)

let max_line = 52

let def_equation ~prefix (d : def) =
  let lhs =
    String.concat " "
      (prefix @ [ ident d.name ] @ List.map ident d.params @ [ "colon.eq" ])
  in
  match d.rhs with
  | Pipe (h, ss) when vlen d.rhs > max_line ->
      lhs ^ " & " ^ String.concat " \\ & " (pipe_items h ss)
  | e -> lhs ^ " & " ^ ex e

let display s = "$ " ^ s ^ " $"

let def_block ~prefix (d : def) =
  let main = display (def_equation ~prefix d) in
  match d.where with
  | [] -> "#sara-def(" ^ main ^ ")"
  | ws ->
      "#sara-def(\n  " ^ main ^ ",\n  where: (\n"
      ^ String.concat "" (List.map (fun w -> "    " ^ display (def_equation ~prefix:[] w) ^ ",\n") ws)
      ^ "  ),\n)"

let item = function
  | Note t -> "#sara-note(" ^ q t ^ ")"
  | Expr e -> "#sara-def(" ^ display (ex e) ^ ")"
  | TypeDecl (n, ps, t) ->
      "#sara-sig("
      ^ display (String.concat " " ([ q "type"; ident n ] @ List.map ident ps @ [ "colon.eq"; ty t ]))
      ^ ")"
  | Sig (is_rec, n, bs, t) ->
      let b = function
        | x, None -> ident x
        | x, Some t -> "( " ^ ident x ^ " colon " ^ ty t ^ " )"
      in
      "#sara-sig("
      ^ display
          (String.concat " "
             ((if is_rec then [ q "rec" ] else []) @ [ ident n ] @ List.map b bs @ [ "colon"; ty t ]))
      ^ ")"
  | AndSig (n, bs, t) ->
      let b = function
        | x, None -> ident x
        | x, Some t -> "( " ^ ident x ^ " colon " ^ ty t ^ " )"
      in
      "#sara-sig(" ^ display (String.concat " " ([ q "and"; ident n ] @ List.map b bs @ [ "colon"; ty t ])) ^ ")"
  | Defs (is_rec, ds) ->
      String.concat "\n"
        (List.mapi
           (fun i d ->
             let prefix = if i = 0 then (if is_rec then [ q "rec" ] else []) else [ q "and" ] in
             def_block ~prefix d)
           ds)

(* ---- 文書 ---- *)

type options = {
  prelude : bool;      (* プレリュードを含める *)
  page : string option; (* "auto" か用紙名。None ならページ設定を出さない *)
  fonts : string list;
}

let document ~prelude_src (opts : options) (items : item list) =
  let b = Buffer.create 4096 in
  let add s = Buffer.add_string b s in
  add "// sara2typst で生成した Typst ソース\n";
  if opts.prelude then (add prelude_src; add "\n");
  (match opts.page with
   | None -> ()
   | Some p ->
       if p = "auto" then add "#set page(width: auto, height: auto, margin: 14pt)\n"
       else add (Printf.sprintf "#set page(paper: %s, margin: 18mm)\n" (q p));
       let fonts = opts.fonts @ [ "New Computer Modern"; "Noto Serif CJK JP"; "IPAexMincho"; "IPAGothic" ] in
       add
         (Printf.sprintf "#set text(font: (%s), size: 12pt, lang: \"ja\")\n"
            (String.concat ", " (List.map q fonts)));
       add "#show math.equation.where(block: true): set align(left)\n";
       add "// 漢字は数式の矢印や括弧より上に寄るので、中央がそろうように下げる\n";
       add "#show regex(\"\\p{Han}+\"): set text(baseline: 1.47pt)\n\n");
  List.iter (fun it -> add (item it); add "\n") items;
  Buffer.contents b
