(* 型の解決。sara-lang の docs/types-and-stdlib.md と language-spec.md の型の言葉に従う。

   できること(第1段・第2段):
   1. 型の言葉: シグネチャ `name : A* => A* => A*;` と `type` の宣言を読み、型変数を付け替えて単一化する。
   2. パイプラインの各段の型: `x -> f a b -> g` で、f のシグネチャに引数と流れる値を当てはめて、
      各段の関数の型と、出てくる値の型を決める。型が合わなければ、その段に出す。

   まだできないこと: 分岐・和・`?`・`.ident` の期待型による解決、`Down` の型を連ねる規則、
   シグネチャのない定義の推論、中置の演算子。そういう式は「わからない」(型変数)として通す。
   つまり、ここで出す型エラーは、シグネチャを頼りに言えるものだけ。 *)

(* ---- 型 ---- *)

type ty =
  | TVar of tv ref
  | TGen of string                       (* シグネチャの中の型変数(A, B, …)。使うたびに付け替える *)
  | TCon of string * ty list             (* Int, Str, Range Int, Opt A *)
  | TList of ty                          (* A* *)
  | TFun of ty * ty                      (* A => B *)
  | TTup of (string option * ty) list    (* (A | B)、( kept: B* | dropped: C* ) *)
  | TSum of ty * ty                      (* u'A +| d'B。上のレーンと下のレーン *)
  | TLane of ty list                     (* 下のレーンに 2 つ以上の型が並んだもの(d'P +| d'E)。順番はなく、同じ型は 1 つ *)
  (* () は 0 個の組 TTup []。「ない」専用の型は持たない(Core の Tuple [] と同じ) *)

and tv = Unbound of int | Link of ty

let counter = ref 0
let fresh () = incr counter; TVar (ref (Unbound !counter))

let rec prune t =
  match t with
  | TVar ({ contents = Link u } as r) -> let u' = prune u in r := Link u'; u'
  | _ -> t

let rec occurs r t =
  match prune t with
  | TVar r' -> r == r'
  | TCon (_, ts) -> List.exists (occurs r) ts
  | TList a -> occurs r a
  | TFun (a, b) | TSum (a, b) -> occurs r a || occurs r b
  | TTup l -> List.exists (fun (_, t) -> occurs r t) l
  | TLane l -> List.exists (occurs r) l
  | TGen _ -> false

exception Mismatch of ty * ty

(* 数の型は、リテラルの幅が期待型で決まるので、たがいに合うものとして通す。
   幅の名前は Int8〜Int64 と UInt8〜UInt64(Byte は UInt8 の別名。2026-12-19)。
   stage0 は幅を決めた整数の計算をまだ持たず、どれも Int(上限なし)として動く *)
let numeric =
  [ "Int"; "Float"; "Num"; "Byte"; "Int8"; "Int16"; "Int32"; "Int64"; "UInt8"; "UInt16"; "UInt32"; "UInt64" ]

let rec unify a b =
  let a = prune a and b = prune b in
  if a == b then ()
  else
    match a, b with
    | TVar r, t | t, TVar r -> if occurs r t then raise (Mismatch (a, b)) else r := Link t
    | TCon (n, []), TCon (m, _) | TCon (n, _), TCon (m, []) when n = m -> ()   (* 引数を書かない 形 は、形 A の A がわからないもの *)
    | TCon (n, xs), TCon (m, ys) ->
      if n = m && List.length xs = List.length ys then List.iter2 unify xs ys
      else if List.mem n numeric && List.mem m numeric then ()
      else raise (Mismatch (a, b))
    | TList x, TList y -> unify x y
    | TFun (x1, y1), TFun (x2, y2) -> unify x1 x2; unify y1 y2
    | TSum (x1, y1), TSum (x2, y2) -> unify x1 x2; unify y1 y2
    | TTup xs, TTup ys when List.length xs = List.length ys -> List.iter2 (fun (_, x) (_, y) -> unify x y) xs ys
    | TLane xs, TLane ys when List.length xs = List.length ys -> List.iter2 unify xs ys   (* どちらも同じ順に並べてある *)
    | TLane xs, (TCon (n, _) as t) | (TCon (n, _) as t), TLane xs ->
        (* 下のレーンの並びと、その中の 1 つの型。並びに同じ名前の型があれば合う(Down に 1 つの型だけを持つ値を、
           並びを受けるところへ渡すとき) *)
        (match List.find_opt (fun x -> match prune x with TCon (m, _) -> m = n | _ -> false) xs with
         | Some x -> unify x t
         | None -> raise (Mismatch (a, b)))
    | _ -> raise (Mismatch (a, b))

(* シグネチャの型変数を、新しい型変数に付け替える *)
let instantiate (t : ty) : ty =
  let tbl = Hashtbl.create 8 in
  let rec go t =
    match t with
    | TGen n ->
      (match Hashtbl.find_opt tbl n with
       | Some v -> v
       | None -> let v = fresh () in Hashtbl.add tbl n v; v)
    | TVar _ -> t
    | TCon (n, xs) -> TCon (n, List.map go xs)
    | TList a -> TList (go a)
    | TFun (a, b) -> TFun (go a, go b)
    | TSum (a, b) -> TSum (go a, go b)
    | TTup l -> TTup (List.map (fun (n, t) -> (n, go t)) l)
    | TLane l -> TLane (List.map go l)
  in
  go t

let rec has_free t =
  match prune t with
  | TVar _ | TGen _ -> true
  | TCon (_, ts) -> List.exists has_free ts
  | TList a -> has_free a
  | TFun (a, b) | TSum (a, b) -> has_free a || has_free b
  | TTup l -> List.exists (fun (_, t) -> has_free t) l
  | TLane l -> List.exists has_free l

(* 下のレーンの集まり。並べる順は型の名前で決める(書いた順に依らない)。同じ型は 1 つにまとめる *)
let rec lane_key t =
  match prune t with
  | TCon (n, xs) -> n ^ String.concat "" (List.map (fun x -> " " ^ lane_key x) xs)
  | TList a -> lane_key a ^ "*"
  | TTup l -> "(" ^ String.concat "|" (List.map (fun (_, t) -> lane_key t) l) ^ ")"
  | TFun (a, b) -> lane_key a ^ "=>" ^ lane_key b
  | TGen n -> n
  | TVar _ -> "?"
  | TSum (a, b) -> lane_key a ^ "+|" ^ lane_key b
  | TLane l -> String.concat "+|" (List.map lane_key l)

let lane_of t = match prune t with TLane l -> l | t' -> [ t' ]

let mk_lane (l : ty list) : ty =
  let l = List.concat_map lane_of l in
  let rec dedup = function [] -> [] | t :: tl -> t :: dedup (List.filter (fun u -> lane_key u <> lane_key t) tl) in
  match List.sort (fun a b -> compare (lane_key a) (lane_key b)) (dedup l) with
  | [ t ] -> t
  | l -> TLane l

(* ---- 表示 ---- *)

(* 型変数に A, B, … の名前を付ける。1つの行の中で、名前がそろうように使い回す *)
type names = { mutable seen : (int * string) list }

let new_names () = { seen = [] }

let var_name ctx id =
  match List.assoc_opt id ctx.seen with
  | Some s -> s
  | None ->
    let n = List.length ctx.seen in
    let s = String.make 1 (Char.chr (65 + (n mod 26))) ^ (if n >= 26 then string_of_int (n / 26) else "") in
    ctx.seen <- ctx.seen @ [ (id, s) ];
    s

(* prec: 0 = どこでも / 1 = => の左(=> は括弧) / 2 = 型の引数・* の前(=>、+|、引数つきの型は括弧) *)
let rec show ctx ?(prec = 0) t =
  let paren b s = if b then "(" ^ s ^ ")" else s in
  match prune t with
  | TVar { contents = Unbound id } -> var_name ctx id
  | TVar _ -> "?"
  | TGen n -> n
  | TCon (n, []) -> n
  | TCon (n, xs) -> paren (prec >= 2) (n ^ " " ^ String.concat " " (List.map (show ctx ~prec:2) xs))
  | TList a -> show ctx ~prec:2 a ^ "*"
  | TFun (a, b) -> paren (prec >= 1) (show ctx ~prec:1 a ^ " => " ^ show ctx ~prec:0 b)
  | TSum (a, b) ->
    (* u'A +| d'E1 +| d'E2。下の選択肢は、右へ入れ子の二択として持っているのを平らに見せる *)
    let mark m t =
      match prune t with
      | TCon (_, []) | TGen _ | TVar _ | TTup _ -> m ^ show ctx ~prec:2 t
      | TList x when (match prune x with TCon (_, []) | TGen _ | TVar _ | TTup _ -> true | _ -> false) -> m ^ show ctx ~prec:2 t
      | _ -> m ^ "(" ^ show ctx t ^ ")"
    in
    paren (prec >= 2) (String.concat " +| " (mark "u'" a :: List.map (mark "d'") (lane_of b)))
  | TLane l -> paren (prec >= 1) (String.concat " +| " (List.map (show ctx ~prec:1) l))
  | TTup l ->
    "("
    ^ String.concat " | "
        (List.map (fun (n, t) -> (match n with Some l -> l ^ ": " | None -> "") ^ show ctx ~prec:1 t) l)
    ^ ")"

(* ---- 字句 ---- *)

type kind = Word | Num | Str | Chr | Punct
type tok = { k : kind; s : string; a : int; b : int }

let is_symbol_cp cp =
  (cp >= 0x2000 && cp <= 0x206F) || (cp >= 0x2190 && cp <= 0x22FF) || (cp >= 0x25A0 && cp <= 0x25FF)
  || (cp >= 0x2900 && cp <= 0x297F) || (cp >= 0x2B00 && cp <= 0x2BFF) || (cp >= 0x3000 && cp <= 0x303F)
  || (cp >= 0xFF00 && cp <= 0xFF20) || (cp >= 0xFF3B && cp <= 0xFF40) || (cp >= 0xFF5B && cp <= 0xFF65)
  || cp = 0xD7 || cp = 0xF7

let utf8_len c = if c < 0x80 then 1 else if c < 0xE0 then 2 else if c < 0xF0 then 3 else 4

(* 名前に使える文字なら、その文字のバイト数。そうでなければ 0 *)
let word_char_len src i =
  let n = String.length src in
  if i >= n then 0
  else
    let c = src.[i] in
    if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' || c = '\'' then 1
    else if Char.code c >= 0x80 then begin
      let l = min (utf8_len (Char.code c)) (n - i) in
      let cp = Uchar.to_int (Uchar.utf_decode_uchar (String.get_utf_8_uchar src i)) in
      if is_symbol_cp cp then 0 else l
    end
    else 0

let word_start_len src i =
  let n = String.length src in
  if i >= n then 0
  else
    let c = src.[i] in
    if (c >= '0' && c <= '9') || c = '\'' then 0 else word_char_len src i

let multi_puncts = [ "++"; "|->"; "=>"; "+|"; "->"; ":="; "<>"; "..="; "..<"; "<="; ">="; "!="; "==" ]

let tokenize (src : string) : tok array =
  let n = String.length src in
  let out = ref [] in
  let i = ref 0 in
  let at s = let l = String.length s in !i + l <= n && String.sub src !i l = s in
  let push k a b s = out := { k; s; a; b } :: !out in
  while !i < n do
    let c = src.[!i] in
    let st = !i in
    if c = ' ' || c = '\n' || c = '\t' || c = '\r' then incr i
    else if at "(*" then begin
      let d = ref 1 in
      i := !i + 2;
      while !i < n && !d > 0 do
        if at "(*" then (incr d; i := !i + 2) else if at "*)" then (decr d; i := !i + 2) else incr i
      done
    end
    else if at "f\"" then begin
      (* f"…{式}…" は concat で Str になる(埋め込みの式の型は、Core の検査が concat : Str* => Str で確かめる) *)
      i := !i + 2;
      let depth = ref 0 in
      while !i < n && (!depth > 0 || src.[!i] <> '"') do
        (match src.[!i] with
         | '\\' when !depth = 0 -> incr i
         | '{' -> if not (!depth = 0 && at "{{") then incr depth else incr i
         | '}' -> if !depth > 0 then decr depth else if at "}}" then incr i
         | '"' ->
             incr i;
             while !i < n && src.[!i] <> '"' do (if src.[!i] = '\\' then incr i); incr i done
         | _ -> ());
        incr i
      done;
      i := min n (!i + 1);
      push Str st !i (String.sub src st (!i - st))
    end
    else if c = '"' then begin
      incr i;
      while !i < n && src.[!i] <> '"' do (if src.[!i] = '\\' then incr i); incr i done;
      i := min n (!i + 1);
      push Str st !i (String.sub src st (!i - st))
    end
    else if c = '\'' && !i + 2 < n
            && (src.[!i + 1] = '\\'
                || (let l = utf8_len (Char.code src.[!i + 1]) in !i + 1 + l < n && src.[!i + 1 + l] = '\'')) then begin
      (* 文字 'a' *)
      incr i;
      if src.[!i] = '\\' && !i + 2 < n && src.[!i + 1] = 'u' && src.[!i + 2] = '{' then
        (* '\u{HEX}' は } まで *)
        (while !i < n && src.[!i] <> '}' do incr i done; incr i)
      else if src.[!i] = '\\' then (incr i; i := !i + utf8_len (Char.code src.[!i]))
      else i := !i + utf8_len (Char.code src.[!i]);
      i := min n (!i + 1);
      push Chr st !i (String.sub src st (!i - st))
    end
    else if c >= '0' && c <= '9' then begin
      while !i < n && (word_char_len src !i > 0 || (src.[!i] = '.' && !i + 1 < n && src.[!i + 1] >= '0' && src.[!i + 1] <= '9')) do
        i := !i + (let l = word_char_len src !i in if l = 0 then 1 else l)
      done;
      push Num st !i (String.sub src st (!i - st))
    end
    else if c = '%' && word_start_len src (!i + 1) > 0 then begin
      (* コンパイラが付けた名前(core のファイルだけ)。さらりの隠れた名前 %std_list'revOnto のように ' も含む *)
      incr i;
      while !i < n && (word_char_len src !i > 0 || src.[!i] = '\'') do
        i := !i + (let l = word_char_len src !i in if l = 0 then 1 else l)
      done;
      if !i < n && src.[!i] = '?' then incr i;
      push Word st !i (String.sub src st (!i - st))
    end
    else if word_start_len src !i > 0 then begin
      let continue = ref true in
      while !continue && !i < n do
        let l = word_char_len src !i in
        if l > 0 then i := !i + l
        else if src.[!i] = '.' && word_start_len src (!i + 1) > 0 && not (!i + 1 < n && src.[!i + 1] = '.') then incr i
        else continue := false
      done;
      if !i < n && src.[!i] = '?' then incr i;
      push Word st !i (String.sub src st (!i - st))
    end
    else if at "→" then (i := !i + String.length "→"; push Punct st !i "->")
    else begin
      match List.find_opt at multi_puncts with
      | Some p -> i := !i + String.length p; push Punct st !i p
      | None ->
        let l = if Char.code c >= 0x80 then min (utf8_len (Char.code c)) (n - !i) else 1 in
        i := !i + l;
        push Punct st !i (String.sub src st l)
    end
  done;
  Array.of_list (List.rev !out)

(* ---- 型の式を読む ---- *)

exception Parse of string

type pst = { toks : tok array; mutable pos : int; is_var : string -> bool }

let peek st = if st.pos < Array.length st.toks then Some st.toks.(st.pos) else None
let advance st = st.pos <- st.pos + 1
let is_p st s = match peek st with Some { k = Punct; s = x; _ } -> x = s | _ -> false

(* 型変数: シグネチャでは、大文字1字(と数字)。type の宣言では、宣言の引数 *)
let sig_var w =
  let n = String.length w in
  n >= 1 && n <= 2 && w.[0] >= 'A' && w.[0] <= 'Z' && (n = 1 || (w.[1] >= '0' && w.[1] <= '9'))

(* シグネチャを読むあいだだけ、一番右の [ データ => 結果 ] を受ける *)
let allow_bracket = ref false

(* 束の別名: type 名前 引数… := ( 欄: 型 | … );。名前 → (引数, 中身の型)。
   型の言葉を読むときに、名前をその場で中身に開く(別名どうしの区別は持たない) *)
let aliases : (string, string list * ty) Hashtbl.t = Hashtbl.create 8

let rec subst_gen tbl t =
  match t with
  | TGen n -> (match List.assoc_opt n tbl with Some u -> u | None -> t)
  | TCon (n, xs) -> TCon (n, List.map (subst_gen tbl) xs)
  | TList x -> TList (subst_gen tbl x)
  | TFun (a, b) -> TFun (subst_gen tbl a, subst_gen tbl b)
  | TSum (a, b) -> TSum (subst_gen tbl a, subst_gen tbl b)
  | TTup l -> TTup (List.map (fun (l, x) -> (l, subst_gen tbl x)) l)
  | TLane l -> TLane (List.map (subst_gen tbl) l)
  | TVar _ -> t

(* 名前が束の別名なら、引数を当てはめた中身にする。引数を書かないところは、わからない型にする *)
let rec expand_alias n args =
  (* 引数に書いた束の別名も開く(Expr Span の Span) *)
  let args = List.map (function TCon (m, []) when Hashtbl.mem aliases m -> expand_alias m [] | t -> t) args in
  match Hashtbl.find_opt aliases n with
  | None -> if args = [] then TCon (n, []) else TCon (n, args)
  | Some (params, body) ->
    if List.length args > List.length params then
      raise (Parse (n ^ " の引数が多すぎます(" ^ string_of_int (List.length params) ^ " つまで)"));
    let tbl = List.mapi (fun i p -> (p, match List.nth_opt args i with Some a -> a | None -> fresh ())) params in
    subst_gen tbl body

let rec ty_fun st =
  let a = ty_sum st in
  if is_p st "=>" then (advance st; TFun (a, ty_fun st)) else a

(* +| は順番のない和。レーンは印だけから決まる: u'T(Up T)が上、d'T(Down T)が下。
   2 レールの型では、選択肢の全部に印を付ける。上は 1 つ。印のない和(レーンのない和)は、
   型の式には書かない(type の宣言で名前を付ける)。
   同じレーンの同じ型は 1 つにまとまる(d'Str +| d'Str は d'Str)。上と下はまとまらない(u'() +| d'() は 2 つの値)。
   下に選択肢が 2 つ以上あるときは、順番のない集まり TLane として持つ *)
and ty_sum st =
  let rec ops acc =
    let a = ty_app st in
    if is_p st "+|" then (advance st; ops (a :: acc)) else List.rev (a :: acc)
  in
  let side = function
    | TCon (("Up" | "上"), [ x ]) -> `Up x
    | TCon (("Down" | "下"), [ x ]) -> `Down x
    | t -> `Plain t
  in
  let rec dedup = function
    | [] -> []
    | t :: tl -> t :: dedup (List.filter (fun u -> u <> t) tl)
  in
  match ops [] with
  | [ t ] -> (match side t with `Plain t -> t | _ -> raise (Parse "Up / Down は +| の選択肢として書きます"))
  | l ->
    if List.exists (fun t -> match side t with `Plain _ -> true | _ -> false) l then
      raise (Parse "+| の選択肢には u' か d' の印を付けます(印のない和はレーンを持ちません。名前を付けるなら type で宣言します)");
    let ups = dedup (List.filter_map (fun t -> match side t with `Up x -> Some x | _ -> None) l) in
    let downs = dedup (List.filter_map (fun t -> match side t with `Down x -> Some x | _ -> None) l) in
    (match ups, downs with
     | [ _ ], [] -> raise (Parse "下(d')の選択肢がありません")
     | [ u ], _ -> TSum (u, mk_lane downs)
     | [], _ -> raise (Parse "上(u')の選択肢がありません")
     | _ -> raise (Parse "上(u')が 2 つあります"))

(* 糖衣: u'T は Up T、d'T は Down T(X'Y は「X の Y」。std'nil と同じ読み) *)
and ty_app st =
  let prefixed w = String.length w >= 2 && (String.sub w 0 2 = "u'" || String.sub w 0 2 = "d'") in
  match peek st with
  | Some { k = Word; s = w; _ } when prefixed w ->
    advance st;
    let ctor = if w.[0] = 'u' then "Up" else "Down" in
    let rest = String.sub w 2 (String.length w - 2) in
    let inner =
      if rest = "" then ty_post st
      else begin
        let a = ref (if st.is_var rest then TGen rest else expand_alias rest []) in
        while is_p st "*" do advance st; a := TList !a done;
        !a
      end
    in
    TCon (ctor, [ inner ])
  | _ ->
  let head = ty_post st in
  match head with
  | TCon (n, []) ->
    let args = ref [] in
    while (match peek st with Some { k = Word; _ } -> true | Some { k = Punct; s = "("; _ } -> true | _ -> false) do
      args := ty_post st :: !args
    done;
    expand_alias n (List.rev !args)
  | _ -> head

and ty_post st =
  let a = ref (ty_atom st) in
  (* A* の A が束の別名なら、ここで開く(引数の付く形は ty_app で開く) *)
  (match !a with TCon (n, []) when is_p st "*" -> a := expand_alias n [] | _ -> ());
  while is_p st "*" do advance st; a := TList !a done;
  !a

and ty_atom st =
  match peek st with
  | Some { k = Punct; s = "["; _ } when !allow_bracket ->
    (* シグネチャの一番右の [ データ => 結果 ]。意味は => と同じで、どこから -> で流すかを書き手が示す *)
    advance st;
    let a = ty_sum st in
    if not (is_p st "=>") then raise (Parse "[ ] の中には、データ => 結果 を書きます");
    advance st;
    let b = ty_sum st in
    if is_p st "=>" then raise (Parse "[ ] の中の => は 1 つだけです(流れてくるデータが 2 つ以上なら、束にします)");
    if not (is_p st "]") then raise (Parse "[ が閉じていません");
    advance st;
    TFun (a, b)
  | Some { k = Word; s = w; _ } -> advance st; if st.is_var w then TGen w else TCon (w, [])
  | Some { k = Punct; s = "("; _ } ->
    advance st;
    if is_p st ")" then (advance st; TTup [])
    else begin
      let items = ref [] in
      let fin = ref false in
      while not !fin do
        let label =
          match peek st, (if st.pos + 1 < Array.length st.toks then Some st.toks.(st.pos + 1) else None) with
          | Some { k = Word; s = l; _ }, Some { k = Punct; s = ":"; _ } -> advance st; advance st; Some l
          | _ -> None
        in
        let t = ty_fun st in
        items := (label, t) :: !items;
        if is_p st "|" then advance st else fin := true
      done;
      if not (is_p st ")") then raise (Parse "閉じ括弧がありません");
      advance st;
      match List.rev !items with
      | [ (None, t) ] -> t
      | l -> TTup l
    end
  | _ -> raise (Parse "型が読めません")

(* ---- 環境: シグネチャと構成子 ---- *)

type env = {
  sigs : (string * ty) list;
  ctors : (string * ty) list;
  locals : (string * ty) list;
  amb : string list;   (* 2 つ以上の型にある構成子の裸の名前。位置で決まるので、ここでは「わからない」とする *)
}

let empty = { sigs = []; ctors = []; locals = []; amb = [] }

(* 一番外側の ; で文に分ける。(始まり, 終わり) の添字 *)
let statements (toks : tok array) : (int * int) list =
  let out = ref [] and depth = ref 0 and st = ref 0 in
  Array.iteri
    (fun i t ->
      if t.k = Punct then
        match t.s with
        | "(" | "[" | "{" -> incr depth
        | ")" | "]" | "}" -> decr depth
        | ";" when !depth <= 0 -> out := (!st, i) :: !out; st := i + 1
        | _ -> ())
    toks;
  if !st < Array.length toks then out := (!st, Array.length toks) :: !out;
  List.rev !out

let sub_toks toks lo hi = Array.sub toks lo (max 0 (hi - lo))

let is_word s t = t.k = Word && t.s = s

(* 一番外側にある、記号 s の位置 *)
let top_positions (toks : tok array) (s : string) : int list =
  let depth = ref 0 and out = ref [] in
  Array.iteri
    (fun i t ->
      if t.k = Punct then
        match t.s with
        | "(" | "[" | "{" -> incr depth
        | ")" | "]" | "}" -> decr depth
        | x when x = s && !depth = 0 -> out := i :: !out
        | _ -> ())
    toks;
  List.rev !out

let read_decl env (toks : tok array) : env =
  (* type 名前 引数… := 本体 *)
  match Array.to_list toks with
  | { s = "type"; k = Word; _ } :: { k = Word; s = name; _ } :: rest ->
    let rec split_params acc = function
      | { k = Word; s = p; _ } :: tl -> split_params (p :: acc) tl
      | { k = Punct; s = ":="; _ } :: tl -> (List.rev acc, tl)
      | _ -> raise (Parse "type の宣言が読めません")
    in
    let params, body = split_params [] rest in
    let body = Array.of_list body in
    if Array.length body = 0 then env
    else if body.(0).k = Punct && body.(0).s = "(" then begin
      (* 束の別名。中身を読んで、表に入れる *)
      let st = { toks = body; pos = 0; is_var = (fun w -> List.mem w params) } in
      let t = ty_fun st in
      if st.pos < Array.length body then raise (Parse "束の別名の後ろに、余分なものがあります");
      Hashtbl.replace aliases name (params, t);
      env
    end
    else begin
      let result =
        match name, params with
        | "二択", [ a; b ] -> TSum (TGen a, TGen b)   (* A +| B: Up が左、Down が右 *)
        | _ -> TCon (name, List.map (fun p -> TGen p) params)
      in
      let is_var w = List.mem w params in
      let seps = top_positions body "+|" in
      let bounds =
        let rec go lo = function
          | [] -> [ (lo, Array.length body) ]
          | p :: tl -> (lo, p) :: go (p + 1) tl
        in
        go 0 seps
      in
      let ctors =
        List.filter_map
          (fun (lo, hi) ->
            let alt = sub_toks body lo hi in
            if Array.length alt = 0 then None
            else
              match alt.(0) with
              | { k = Word; s = c; _ } ->
                let st = { toks = alt; pos = 1; is_var } in
                let payload = ref [] in
                while st.pos < Array.length alt do payload := ty_post st :: !payload done;
                let t =
                  match List.rev !payload with
                  | [] -> TFun (TTup [], result)   (* 中身のない構成子も、() を受ける関数 *)
                  | [ p ] -> TFun (p, result)
                  | ps -> TFun (TTup (List.map (fun p -> (None, p)) ps), result)
                in
                Some [ (c, t); (name ^ "." ^ c, t) ]
              | _ -> None)
          bounds
      in
      let ctors = List.concat ctors in
      let amb =
        List.filter_map
          (fun (c, _) -> if (not (String.contains c '.')) && List.mem_assoc c env.ctors then Some c else None)
          ctors
      in
      { env with ctors = ctors @ env.ctors; amb = amb @ env.amb }
    end
  | _ -> env

let read_sig env (toks : tok array) : env =
  (* 名前 : 型   (名前は、(++) のような演算子の形でもよい。rec が付いていてもよい) *)
  let toks =
    match Array.to_list toks with
    | { k = Word; s = ("rec" | "mod"); _ } :: tl -> Array.of_list tl
    | _ -> toks
  in
  match top_positions toks ":" with
  | c :: _ when c >= 1 ->
    let head = sub_toks toks 0 c in
    let name =
      if Array.length head = 1 && head.(0).k = Word then Some head.(0).s
      else if Array.length head >= 3 && head.(0).s = "(" && head.(Array.length head - 1).s = ")" then
        Some ("(" ^ String.concat "" (List.map (fun t -> t.s) (Array.to_list (sub_toks head 1 (Array.length head - 1)))) ^ ")")
      else if Array.length head >= 4 && head.(0).s = "(" && head.(Array.length head - 2).s = ")" && head.(Array.length head - 1).s = "?" then
        Some ("(" ^ String.concat "" (List.map (fun t -> t.s) (Array.to_list (sub_toks head 1 (Array.length head - 2)))) ^ ")?")
      else None
    in
    (match name with
     | None -> env
     | Some n ->
       let st = { toks = sub_toks toks (c + 1) (Array.length toks); pos = 0; is_var = sig_var } in
       allow_bracket := true;
       let t = Fun.protect ~finally:(fun () -> allow_bracket := false) (fun () -> ty_fun st) in
       if st.pos < Array.length st.toks then raise (Parse "型のあとに余りがあります");
       { env with sigs = (n, t) :: List.remove_assoc n env.sigs })
  | _ -> env

(* rec a : A and b : B を、シグネチャ 1 つずつに分ける *)
let sig_parts (st : tok array) : tok array list =
  let ands = List.filter (fun i -> is_word "and" st.(i)) (List.init (Array.length st) Fun.id) in
  let rec go lo = function
    | [] -> [ sub_toks st lo (Array.length st) ]
    | p :: tl -> sub_toks st lo p :: go (p + 1) tl
  in
  go 0 ands

(* シグネチャの文が読めるか。読めなければ理由を返す(REPL で、入れたときに見せる) *)
let sig_error (src : string) : string option =
  let toks = tokenize src in
  List.find_map
    (fun (lo, hi) ->
      let st = sub_toks toks lo hi in
      if Array.length st = 0 then None
      else try List.iter (fun part -> ignore (read_sig empty part)) (sig_parts st); None with Parse m -> Some m)
    (statements toks)

(* ソースの文字列から、シグネチャと type の宣言を読み足す。読めない文は飛ばす *)
let add_source (env : env) (src : string) : env =
  let toks = tokenize src in
  List.fold_left
    (fun env (lo, hi) ->
      let st = sub_toks toks lo hi in
      if Array.length st = 0 then env
      else
        try
          if is_word "type" st.(0) then read_decl env st
          else if Array.exists (fun t -> t.k = Punct && t.s = ":=") st && top_positions st ":" = [] then env
          else List.fold_left (fun env part -> read_sig env part) env (sig_parts st)
        with Parse _ -> env)
    env (statements toks)

(* 標準のシグネチャ。types-and-stdlib.md の表から写したもの。実装はまだ stage0 にないものもある *)
let std_source =
  {|
type 二択 A B := Up A +| Down B;
type Opt A := Present A +| Absent;
type Res A E := Ok A +| Err E;
type Index := FromStart Int +| FromEnd Int +| Invalid;
type Bound A := Closed A +| Open A;

inU : A => u'A +| d'B;
inD : B => u'A +| d'B;
上  : A => u'A +| d'B;
下  : B => u'A +| d'B;
(:)  : (A | A*) => A*;
(:)? : A* => u'(A | A*) +| d'();

(++)  : (A* | A*) => A*;
std'append : (A* | A*) => A*;
(mod) : (Num | Num) => Num;
partition : (A => u'B +| d'C) => A* => ( kept: B* | dropped: C* );
keep   : (A => u'B +| d'C) => A* => B*;
drop   : (A => u'B +| d'C) => A* => C*;
oneOf? : A* => A => u'A +| d'A;
all?   : (A => u'A +| d'A)* => A => u'A +| d'A;
any?   : (A => u'A +| d'A)* => A => u'A +| d'A;

Index.start : Index;
Index.end   : Index;
Index.of    : Int => Index;
in?    : Range Int => Int => u'Int +| d'Int;
at?    : Index => A* => u'A +| d'();
slice? : Range Index => A* => u'A* +| d'();

map        : (A => B) => [A* => B*];
try        : (A => B) => A => B;
fold_left  : B => ((A | B) => B) => [A* => B];
fold_right : ( ((A | B) => B) | (() => B) ) => [A* => B];

concat        : Str* => Str;
join          : Str => Str* => Str;
lenBytes      : Str => Int;
codePoint     : Char => Int;
fromCodePoint? : Int => u'Char +| d'();
toStr         : Char => Str;
sliceSpan?    : (Str | ( start: Int | end: Int )) => u'Str +| d'();
unconsScalar? : Str => u'(Char | Str) +| d'();
uncons?       : Str => u'(Str | Str) +| d'();
bytes         : Str => Byte*;
scalars       : Str => Char*;
graphemes     : Str => Str*;
nfc           : Str => Str;
nfd           : Str => Str;
|}

let std_env = lazy (add_source empty std_source)

let lookup env name : ty option =
  match List.assoc_opt name env.locals with
  | Some t -> Some t
  | None ->
  match List.assoc_opt name env.sigs with
  | Some t -> Some (instantiate t)
  | None ->
    if List.mem name env.amb then None
    else (match List.assoc_opt name env.ctors with Some t -> Some (instantiate t) | None -> None)

(* ---- 式の型(パイプラインの段) ---- *)

type result = { fn : ty option; out : ty; err : string option }

exception Type_error of string

(* toks.(i) が ( [ { < のどれかのとき、対応する閉じの位置。なければ -1 *)
let match_close (toks : tok array) (i : int) : int =
  let opener = toks.(i).s in
  let closer = match opener with "(" -> ")" | "[" -> "]" | "{" -> "}" | _ -> ">" in
  let d = ref 0 and j = ref i and found = ref (-1) in
  while !found < 0 && !j < Array.length toks do
    let t = toks.(!j) in
    if t.k = Punct && t.s = opener then incr d
    else if t.k = Punct && t.s = closer then (decr d; if !d = 0 then found := !j);
    incr j
  done;
  !found

(* 式の中の、閉じた1まとまり(原子)に切る。中置の演算子などがあれば None(型はわからないとする) *)
let atoms_of (src : string) (toks : tok array) (from : int) : string list option =
  let n = Array.length toks in
  let slice a b = String.sub src toks.(a).a (toks.(b).b - toks.(a).a) in
  let rec go i acc =
    if i >= n then Some (List.rev acc)
    else
      let t = toks.(i) in
      match t.k with
      | Word | Num | Str | Chr -> go (i + 1) (slice i i :: acc)
      | Punct ->
        (match t.s with
         | "(" | "[" | "{" | "<" ->
           let j = match_close toks i in
           if j < 0 then None else go (j + 1) (slice i j :: acc)
         | "<>" -> go (i + 1) (slice i i :: acc)
         | _ -> None)
  in
  go from []

let keywords = [ "rec"; "and"; "mod"; "where"; "else"; "type" ]

(* 同じ型か(型変数は同じ変数のときだけ同じ)。単一化はしない *)
let rec same (a : ty) (b : ty) : bool =
  match prune a, prune b with
  | TVar r, TVar r' -> r == r'
  | TGen x, TGen y -> x = y
  | TCon (n, xs), TCon (m, ys) -> n = m && List.length xs = List.length ys && List.for_all2 same xs ys
  | TList x, TList y -> same x y
  | TFun (a, b), TFun (c, d) | TSum (a, b), TSum (c, d) -> same a c && same b d
  | TLane l, TLane l' -> List.length l = List.length l' && List.for_all2 same l l'
  | TTup l, TTup l' ->
    List.length l = List.length l' && List.for_all2 (fun (n, x) (m, y) -> n = m && same x y) l l'
  | _ -> false

(* Down の型を連ねる: E に F を足す。(E1 +| E2) に足すときは、末尾に足す。
   和は名前の集まりなので、もう入っている型は足さない(E +| E は E)。
   どちらかがわからない(型変数)ときは、連ねた結果もわからないとする *)
let down_add (e : ty) (f : ty) : ty =
  match prune e, prune f with
  | TVar _, _ | _, TVar _ -> fresh ()
  | _ -> mk_lane [ e; f ]

(* _ か ①〜⑳ を含むか(括弧の中も見る。Front の uses_input と同じく、段の中の _ は流れてきた値) *)
let has_hole (toks : tok array) : bool =
  let circled s = String.length s = 3 && s.[0] = '\xe2' && s.[1] = '\x91' && Char.code s.[2] >= 0xa0 && Char.code s.[2] <= 0xb3 in
  Array.exists (fun t -> t.k = Word && (t.s = "_" || circled t.s)) toks

(* 一番外側の中置の演算子の位置と種類。= が一番弱く、次に + -、その次に * / mod *)
let infix_at (toks : tok array) =
  let at pred =
    let depth = ref 0 and out = ref [] in
    Array.iteri
      (fun i t ->
        match t.k, t.s with
        | Punct, ("(" | "[" | "{") -> incr depth
        | Punct, (")" | "]" | "}") -> decr depth
        | _ when !depth = 0 && i > 0 && pred t -> out := i :: !out
        | _ -> ())
      toks;
    List.rev !out
  in
  let has_lt = Array.exists (fun t -> t.k = Punct && (t.s = "<" || t.s = ">" || t.s = "|->" || t.s = "?")) toks in
  if has_lt then None
  else
    match at (fun t -> t.k = Punct && t.s = "=") with
    | _ :: _ as ps -> Some (ps, `Eq)
    | [] ->
      match at (fun t -> t.k = Punct && t.s = "++") with
      | _ :: _ as ps -> Some (ps, `Concat)
      | [] ->
      match at (fun t -> t.k = Punct && (t.s = "+" || t.s = "-")) with
      | _ :: _ as ps -> Some (ps, `Arith)
      | [] ->
        match at (fun t -> (t.k = Punct && (t.s = "*" || t.s = "/")) || (t.k = Word && t.s = "mod")) with
        | _ :: _ as ps -> Some (ps, `Arith)
        | [] -> None

(* 関数の型 t0 に、引数を順に当て、最後に流れてくる値を当てる *)
let apply_to (t0 : ty) (args : ty list) (flow : ty option) : result =
  let t = ref t0 in
  let apply_arg at =
    match prune !t with
    | TFun (p, r) -> unify p at; t := r
    | TVar _ -> let r = fresh () in unify !t (TFun (at, r)); t := r
    | _ -> raise (Mismatch (!t, TFun (at, fresh ())))
  in
  List.iter apply_arg args;
  (match flow with Some f -> apply_arg f | None -> ());
  { fn = Some t0; out = !t; err = None }

(* 呼び出しの終わりの ?(x -> same y?、xs -> nth 3?)は、頭の名前の問いの印。
   頭の名前が ? なしで見つからず ? 付きで見つかるとき、same? y の形に書き直して型を見る(front.ml の resolve_q と同じ見分け方) *)
let question_text env (text : string) (toks : tok array) : string option =
  let n = Array.length toks in
  if n < 2 || toks.(0).k <> Word then None
  else
    let h = toks.(0).s in
    if lookup env h <> None || lookup env (h ^ "?") = None then None
    else
      let last = toks.(n - 1) in
      let rest upto = String.sub text toks.(0).b (upto - toks.(0).b) in
      if last.k = Punct && last.s = "?" && n >= 3 then Some (h ^ "?" ^ rest last.a)
      else if last.k = Word && String.length last.s > 1 && String.ends_with ~suffix:"?" last.s then
        Some (h ^ "?" ^ rest (last.b - 1))
      else None

(* 段(パイプラインの1つの式)の型。flow は流れてくる値の型(最初の段では None) *)
let rec typed (env : env) (text : string) ~(flow : ty option) : result =
  let toks = tokenize text in
  let text, toks =
    match question_text env text toks with Some t -> (t, tokenize t) | None -> (text, toks)
  in
  if Array.length toks = 0 then { fn = None; out = fresh (); err = None }
  else
    try typed_toks env text toks ~flow with
    | Mismatch (a, b) ->
      let ctx = new_names () in
      let sa = show ctx a in
      let sb = show ctx b in
      { fn = None; out = fresh (); err = Some (Printf.sprintf "型が合いません: %s と %s" sa sb) }
    | Type_error m -> { fn = None; out = fresh (); err = Some m }

and typed_toks env text toks ~flow : result =
  let unknown () = { fn = None; out = fresh (); err = None } in
  let n = Array.length toks in
  let head = toks.(0) in
  let trimmed = String.trim text in
  if head.k = Punct && head.s = "?" then rail env text toks ~flow

  else if List.mem_assoc trimmed env.sigs then
    (* (:) や (:)? のように、記号の名前の関数 *)
    apply_to (instantiate (List.assoc trimmed env.sigs)) [] flow
  else if head.k = Punct && head.s = "(" && match_close toks 0 = n - 2 && toks.(n - 1).k = Punct && toks.(n - 1).s = "?" then begin
    (* 条件 (…)? は、入力そのものを成功にも失敗にも返す: A => A +| A *)
    let a = match flow with Some f -> f | None -> fresh () in
    let t = TFun (a, TSum (a, a)) in
    match flow with
    | Some f -> { fn = Some t; out = TSum (f, f); err = None }
    | None -> { fn = None; out = t; err = None }
  end
  else if head.k = Punct && head.s = "{" && match_close toks 0 = n - 1 then branch env text toks ~flow
  else if flow <> None && has_hole toks then begin
    (* _ を含む段は、流れてきた値を _ に入れた式(関数として当てはめない) *)
    let f = Option.get flow in
    let r = typed_toks { env with locals = ("_", f) :: env.locals } text toks ~flow:None in
    { r with fn = None }
  end
  else if infix_at toks <> None then infix env text toks
  else begin
    let named = if head.k = Word && not (List.mem head.s keywords) then lookup env head.s else None in
    match atoms_of text toks (if named <> None then 1 else 0) with
    | None -> unknown ()
    | Some atoms ->
      (match named with
       | Some t0 ->
         if atoms = [] && flow = None then { fn = None; out = t0; err = None }
         else apply_to t0 (List.map (atom env) atoms) flow
       | None ->
         (match atoms with
          | [ a ] when flow = None -> { fn = None; out = atom env a; err = None }
          | _ -> unknown ()))
  end

(* 中置の演算。= は二択(成り立つか)、+ - * / mod は Int どうしで Int。< と > は、リストの字と見分けにくいので、まだ見ない *)
and infix env text toks : result =
  let ops, kind = Option.get (infix_at toks) in
  let parts =
    let rec go lo = function
      | [] -> [ String.sub text toks.(lo).a (String.length text - toks.(lo).a) ]
      | p :: tl -> String.sub text toks.(lo).a (toks.(p).a - toks.(lo).a) :: go (p + 1) tl
    in
    go 0 ops
  in
  let ts = List.map (fun p -> expr env (String.trim p)) parts in
  match kind with
  | `Eq -> { fn = None; out = TSum (TTup [], TTup []); err = None }
  | `Concat ->
    let l = TList (fresh ()) in
    List.iter (fun t -> unify l t) ts;
    { fn = None; out = l; err = None }
  | `Arith ->
    let int = TCon ("Int", []) in
    List.iter (fun t -> unify int t) ts;
    { fn = None; out = int; err = None }

(* x ->? f: 左辺は 2 レール (T +| E)。f は T を受け取る。
   f の結果が和(U +| F)なら、そのまま Down を連ねる(E +| F)。和でなければ inU で包む(U +| E) *)
and rail env text toks ~flow : result =
  let f = match flow with Some f -> f | None -> fresh () in
  let up = fresh () and dn = fresh () in
  (try unify f (TSum (up, dn)) with Mismatch _ ->
     raise (Type_error ("->? の左辺が2レールではありません: " ^ show (new_names ()) f)));
  let inner = String.trim (String.sub text toks.(0).b (String.length text - toks.(0).b)) in
  let r = typed env inner ~flow:(Some up) in
  if r.err <> None then r
  else
    let out =
      match prune r.out with
      | TSum (u, f2) -> TSum (u, down_add dn f2)
      | _ when r.fn = None -> fresh ()
      | o -> TSum (o, dn)
    in
    { r with out }

(* { Up |-> a ; Down |-> b }: 枝の名前から、受け取る中身の型が決まる。枝の本体の型は、たがいに合う *)
and branch env text toks ~flow : result =
  let s = match flow with Some f -> f | None -> fresh () in
  let last = Array.length toks - 1 in
  let inner = String.trim (String.sub text toks.(0).b (toks.(last).a - toks.(0).b)) in
  let arms = List.filter (fun a -> a <> "") (split_text inner ";") in
  let res = fresh () in
  let is_arm a = top_positions (tokenize a) "|->" <> [] in
  if arms <> [] && not (List.exists is_arm arms) then begin
    (* ガード { (条件)? -> a ; else -> b }: 本体の型は、たがいに合う。_ は流れてきた値 *)
    let env = match flow with Some f -> { env with locals = ("_", f) :: env.locals } | None -> env in
    List.iter
      (fun arm ->
        let at = tokenize arm in
        match top_positions at "->" with
        | p :: _ -> unify res (expr env (String.sub arm at.(p).b (String.length arm - at.(p).b)))
        | [] -> ())
      arms;
    { fn = None; out = res; err = None }
  end
  else begin
  (* 別の和の構成子が並ぶ枝は、下のレーンの集まりを分けている。先に集まりの型を決める *)
  let pats =
    List.filter_map
      (fun arm -> let at = tokenize arm in
        match top_positions at "|->" with p :: _ -> Some (String.trim (String.sub arm 0 at.(p).a)) | [] -> None)
      arms
  in
  let lane_ctors lower =
    List.filter_map
      (fun pat ->
        let pt = tokenize pat in
        if Array.length pt = 0 then None
        else
          let w0 = pt.(0).s in
          let inner_head () =
            if Array.length pt >= 3 && pt.(1).s = "(" then Some pt.(2).s else None
          in
          let c =
            match lane_prefix w0, lower with
            | Some (false, rest), true -> Some rest
            | None, true when w0 = "Down" || w0 = "下" -> inner_head ()
            | None, false when not (List.mem w0 [ "Up"; "上"; "Down"; "下"; "else" ]) -> Some w0
            | _ -> None
          in
          Option.bind c (ctor_res env))
      pats
  in
  let distinct l = List.length (List.sort_uniq compare (List.map lane_key l)) >= 2 in
  (let l = lane_ctors true in
   if distinct l then
     (match prune s with
      | TSum (_, r) -> (try unify r (mk_lane l) with Mismatch _ -> ())
      | TVar _ -> unify s (TSum (fresh (), mk_lane l))
      | _ -> ()));
  (let l = lane_ctors false in
   if distinct l then (try unify s (mk_lane l) with Mismatch _ -> ()));
  List.iter
    (fun arm ->
      let at = tokenize arm in
      match top_positions at "|->" with
      | p :: _ ->
        let pat = String.sub arm 0 at.(p).a in
        let body = String.sub arm at.(p).b (String.length arm - at.(p).b) in
        (* どの枝のまちがいかを、メッセージの頭に付ける *)
        let label = match tokenize pat with [||] -> "?" | ts -> ts.(0).s in
        (try
           let payload, binds = pattern env s pat in
           let env' = { env with locals = (("_", payload) :: binds) @ env.locals } in
           unify res (expr env' body)
         with
         | Mismatch (a, b) ->
           let ctx = new_names () in
           let sa = show ctx a in
           let sb = show ctx b in
           raise (Type_error (Printf.sprintf "%s の枝: 型が合いません: %s と %s" label sa sb))
         | Type_error m -> raise (Type_error (label ^ " の枝: " ^ m)))
      | [] -> ())
    arms;
  { fn = Some (TFun (s, res)); out = res; err = None }
  end

(* u'X / d'X: (上なら true, X) *)
and lane_prefix w =
  if String.length w > 2 && (String.sub w 0 2 = "u'" || String.sub w 0 2 = "d'") then
    Some (w.[0] = 'u', String.sub w 2 (String.length w - 2))
  else None

(* 構成子の和の型 *)
and ctor_res env c =
  match lookup env c with
  | Some t -> (match prune t with TFun (_, res) -> Some res | res -> Some res)
  | None -> None

(* 構成子の和 res を、値の型 s に当てはめる。s が下のレーンの集まりなら、その中の同じ名前の型 *)
and fit s res =
  match prune s, prune res with
  | TLane l, TCon (n, _) ->
    (match List.find_opt (fun t -> match prune t with TCon (m, _) -> m = n | _ -> false) l with
     | Some t -> unify t res
     | None -> raise (Mismatch (s, res)))
  | _ -> unify s res

(* 枝の左辺(Up、Down#メモ、Cons(head: h | tail: t)、d'ParseErr(p)、Down(ParseErr(p))、else など)。
   タグをはがした中身の型と、束縛する名前を返す。else は札をはがさず、値そのもの *)
and pattern env (s : ty) (pat : string) : ty * (string * ty) list =
  let toks = tokenize pat in
  if Array.length toks = 0 then (fresh (), [])
  else begin
    let w0 = toks.(0).s in
    let sides () =
      match prune s with
      | TSum (l, r) -> (l, r)
      | _ -> let l = fresh () and r = fresh () in unify s (TSum (l, r)); (l, r)
    in
    match lane_prefix w0 with
    | _ when w0 = "else" -> (s, [])
    | Some (up, rest) ->
      (* d'ParseErr(p) は Down(ParseErr(p)) *)
      let lane = if up then fst (sides ()) else snd (sides ()) in
      pattern env lane (rest ^ String.sub pat toks.(0).b (String.length pat - toks.(0).b))
    | None ->
    let payload =
      match w0 with
      | _ when List.mem w0 env.amb -> fresh ()
      | "Up" | "上" -> fst (sides ())
      | "Down" | "下" -> snd (sides ())
      | c ->
        (match lookup env c with
         | Some t ->
           (match prune t with
            | TFun (p, res) -> fit s res; p
            | res -> fit s res; TTup [])
         | None -> fresh ())
    in
    (* 入れ子のパターン Down(ParseErr(p)): ( の中が構成子で始まるなら、中身をもう一度分ける *)
    let nested =
      if Array.length toks >= 3 && toks.(1).s = "(" then
        let c = toks.(2).s in
        let close = match_close toks 1 in
        if close = Array.length toks - 1
           && (lane_prefix c <> None || List.mem c [ "Up"; "上"; "Down"; "下" ] || List.mem_assoc c env.ctors)
        then Some (String.sub pat toks.(2).a (toks.(close).a - toks.(2).a))
        else None
      else None
    in
    match nested with
    | Some inner -> pattern env payload inner
    | None ->
    (* 名前の束縛: ( … ) の中 *)
    let binds =
      let opens = ref (-1) in
      Array.iteri (fun i t -> if !opens < 0 && t.k = Punct && t.s = "(" then opens := i) toks;
      if !opens < 0 then []
      else begin
        let close = match_close toks !opens in
        if close < 0 then []
        else begin
          let inner = String.trim (String.sub pat toks.(!opens).b (toks.(close).a - toks.(!opens).b)) in
          let parts = split_text inner "|" in
          let items = match prune payload with TTup l -> Some l | _ -> None in
          let one idx part =
            let pt = tokenize part in
            let var, label =
              match Array.to_list pt with
              | [ { k = Word; s = v; _ } ] -> (Some v, None)
              | [ { k = Word; s = l; _ }; { k = Punct; s = ":"; _ }; { k = Word; s = v; _ } ] -> (Some v, Some l)
              | _ -> (None, None)
            in
            match var with
            | None | Some "_" -> []
            | Some v ->
              let t =
                match items with
                | Some l when List.length parts > 1 ->
                  (match label with
                   | Some lb -> (match List.find_opt (fun (n, _) -> n = Some lb) l with Some (_, t) -> t | None -> fresh ())
                   | None -> (match List.nth_opt l idx with Some (_, t) -> t | None -> fresh ()))
                | _ -> if List.length parts = 1 then payload else fresh ()
              in
              [ (v, t) ]
          in
          List.concat (List.mapi one parts)
        end
      end
    in
    (payload, binds)
  end

(* 原子(リテラル、名前、括弧、リスト)の型 *)
and atom env (text : string) : ty =
  let toks = tokenize text in
  if Array.length toks = 0 then fresh ()
  else if List.mem_assoc (String.trim text) env.sigs then instantiate (List.assoc (String.trim text) env.sigs)
  else
    let t = toks.(0) in
    match t.k with
    | Num -> if String.contains text '.' then TCon ("Float", []) else TCon ("Int", [])
    | Str -> TCon ("Str", [])
    | Chr -> TCon ("Char", [])
    | Word -> (match lookup env t.s with Some ty -> ty | None -> fresh ())
    | Punct ->
      let inner () = String.trim (String.sub text 1 (String.length text - 2)) in
      (match t.s with
       | "<>" -> TList (fresh ())
       | "<" ->
         let items = split_text (inner ()) "," in
         let el = fresh () in
         List.iter (fun s -> unify el (expr env s)) items;
         TList el
       | "(" ->
         let s = inner () in
         if s = "" then TTup []
         else begin
           let parts = split_text s "|" in
           if List.length parts > 1 then
             TTup
               (List.map
                  (fun p ->
                    let pt = tokenize p in
                    if Array.length pt >= 2 && pt.(0).k = Word && pt.(1).k = Punct && pt.(1).s = ":" then
                      (Some pt.(0).s, expr env (String.sub p pt.(1).b (String.length p - pt.(1).b)))
                    else (None, expr env p))
                  parts)
           else expr env s
         end
       | _ -> fresh ())

(* 文字列を、一番外側の記号 sep で切る(括弧の中は切らない) *)
and split_text (s : string) (sep : string) : string list =
  let toks = tokenize s in
  let pos = top_positions toks sep in
  let rec go lo = function
    | [] -> [ String.sub s lo (String.length s - lo) ]
    | p :: tl -> String.sub s lo (toks.(p).a - lo) :: go toks.(p).b tl
  in
  List.map String.trim (go 0 pos)

(* 括弧の中などの式の型。-> があればパイプラインとして、最後の段の型 *)
and expr env (text : string) : ty =
  let stages = split_text text "->" in
  match stages with
  | [] -> fresh ()
  | _ ->
    let flow = ref None in
    let last = ref (fresh ()) in
    List.iteri
      (fun i st ->
        let r = typed env st ~flow:(if i = 0 then None else Some (match !flow with Some f -> f | None -> fresh ())) in
        (* 括弧や枝の中の型エラーは、外の段のエラーとして出す *)
        (match r.err with Some m -> raise (Type_error m) | None -> ());
        flow := Some r.out; last := r.out)
      stages;
    !last

(* ---- 外から使う ---- *)

type stage_info = {
  fn_type : string option;   (* この段の関数の型(シグネチャから) *)
  out_type : string option;  (* 段が出す値の型 *)
  closed : bool;             (* out_type に型変数が残っていない *)
  error : string option;     (* 型が合わないとき、その理由 *)
}

let no_info = { fn_type = None; out_type = None; closed = false; error = None }

(* 段の式の並びを、上から順に型に当てはめる *)
let pipeline (env : env) (stages : string list) : stage_info list =
  let flow = ref None in
  List.mapi
    (fun i st ->
      if String.trim st = "" then (flow := None; no_info)
      else begin
        let f = if i = 0 then None else Some (match !flow with Some f -> f | None -> fresh ()) in
        let r = typed env st ~flow:f in
        flow := (if r.err <> None then None else Some r.out);
        let ctx = new_names () in
        let fn_type = match r.fn with Some t -> Some (show ctx t) | None -> None in
        let out_type = if r.err <> None then None else Some (show ctx r.out) in
        { fn_type; out_type; closed = (r.err = None && not (has_free r.out)); error = r.err }
      end)
    stages

(* ---- ファイルの定義を検査する ----
   REPL が段ごとに出す型のヒントと、同じ検査器を使う。だから「REPL で ! が出るものは、ファイルではコンパイルエラー」。
   シグネチャを頼りに言えることだけを言う。わからないところは型変数(わからない)として通す。

   - 定義の引数は、シグネチャがあればその型、なければ型変数に結ぶ。_ は、シグネチャの次の引数の型(流れてくる値)
   - 段を上から順に当てはめ、型が合わない段があればエラー
   - シグネチャがあれば、最後の段の型を、シグネチャの結果の型と合わせる
   - シグネチャのない利用者の定義は、標準のシグネチャ(まだ実装のないものも含む)を隠す *)

let line_of (src : string) (off : int) : int =
  let c = ref 1 in
  for i = 0 to min (String.length src) off - 1 do if src.[i] = '\n' then incr c done;
  !c

(* toks.(lo) 〜 toks.(hi - 1) を、一番外側の -> で段に切る。(段の文字列, 始まりの文字位置) *)
let stages_at (src : string) (toks : tok array) (lo : int) (hi : int) : (string * int) list =
  let parts = ref [] and depth = ref 0 and start = ref lo in
  for i = lo to hi - 1 do
    let t = toks.(i) in
    if t.k = Punct then
      match t.s with
      | "(" | "[" | "{" -> incr depth
      | ")" | "]" | "}" -> decr depth
      | "->" when !depth = 0 -> parts := (!start, i) :: !parts; start := i + 1
      | _ -> ()
  done;
  parts := (!start, hi) :: !parts;
  List.rev_map
    (fun (a, b) ->
      if a >= b then ("", if a < Array.length toks then toks.(a).a else String.length src)
      else (String.sub src toks.(a).a (toks.(b - 1).b - toks.(a).a), toks.(a).a))
    !parts

(* 流れてきた値を名前に受ける段 (a | b) |-> の名前。構成子の枝 Up(h | t) |-> は除く(枝の検査が結ぶ) *)
let recv_names (toks : tok array) (lo : int) (hi : int) : string list =
  let out = ref [] in
  for p = lo to hi - 1 do
    if toks.(p).k = Punct && toks.(p).s = "|->" && p - 1 >= lo && toks.(p - 1).s = ")" then begin
      (* 対応する ( を後ろ向きに探す *)
      let d = ref 0 and j = ref (p - 1) and o = ref (-1) in
      while !o < 0 && !j >= lo do
        (match toks.(!j).s with ")" -> incr d | "(" -> (decr d; if !d = 0 then o := !j) | _ -> ());
        decr j
      done;
      let is_ctor = !o - 1 >= lo && toks.(!o - 1).k = Word in
      if !o >= 0 && not is_ctor then
        for i = !o + 1 to p - 2 do
          if toks.(i).k = Word then out := toks.(i).s :: !out
        done
    end
  done;
  !out

let uses_hole (toks : tok array) (lo : int) (hi : int) : bool =
  let circled s = String.length s = 3 && s.[0] = '\xe2' && s.[1] = '\x91' && Char.code s.[2] >= 0xa0 && Char.code s.[2] <= 0xb3 in
  let r = ref false in
  for i = lo to hi - 1 do
    if toks.(i).k = Word && (toks.(i).s = "_" || circled toks.(i).s) then r := true
  done;
  !r

(* 定義の文を (名前, 引数, 本体の始まり, 終わり) に切る。rec / and の組にも対応 *)
let definitions (toks : tok array) : (string * string list * int * int) list =
  List.concat_map
    (fun (lo, hi) ->
      if hi <= lo || is_word "type" toks.(lo) then []
      else
        let st = sub_toks toks lo hi in
        if top_positions st ":=" = [] then []
        else begin
          (* 一番外側の and で切る *)
          let ands = List.filter (fun p -> is_word "and" st.(p)) (List.init (Array.length st) Fun.id) in
          let bounds =
            let rec go a = function [] -> [ (a, Array.length st) ] | p :: tl -> (a, p) :: go (p + 1) tl in
            go 0 ands
          in
          List.filter_map
            (fun (a, b) ->
              let a = if a < b && is_word "rec" st.(a) then a + 1 else a in
              let rec find i = if i >= b then -1 else if st.(i).k = Punct && st.(i).s = ":=" then i else find (i + 1) in
              let c = find a in
              if c <= a then None
              else
                let head = Array.to_list (sub_toks st a c) in
                if List.for_all (fun t -> t.k = Word) head then
                  match head with
                  | n :: ps -> Some (n.s, List.map (fun t -> t.s) ps, lo + c + 1, lo + b)
                  | [] -> None
                else None)
            bounds
        end)
    (statements toks)

(* ファイルのシグネチャと type の宣言のうち、読めないもの。(行, 理由) *)
let decl_errors (src : string) (toks : tok array) : (int * string) list =
  List.filter_map
    (fun (lo, hi) ->
      let st = sub_toks toks lo hi in
      if Array.length st = 0 then None
      else
        try
          if is_word "type" st.(0) then ignore (read_decl empty st)
          else if Array.exists (fun t -> t.k = Punct && t.s = ":=") st && top_positions st ":" = [] then ()
          else List.iter (fun part -> ignore (read_sig empty part)) (sig_parts st);
          None
        with Parse m -> Some (line_of src st.(0).a, "型が読めません: " ^ m))
    (statements toks)

let check_source ?(libs = []) (src : string) : (int * string) option =
  let toks = tokenize src in
  match decl_errors src toks with
  | e :: _ -> Some e
  | [] ->
  (* さらりのファイル(暗黙の std と use)のシグネチャと型も、利用者のものの下に見える。
     束の別名(LangTag など)は読んだときに覚えるので、利用者のシグネチャより先に読む *)
  let base = add_source (List.fold_left add_source (Lazy.force std_env) libs) src in
  let user = add_source empty src in
  let defs = definitions toks in
  let hidden = List.filter (fun (n, _, _, _) -> not (List.mem_assoc n user.sigs)) defs in
  let base = { base with sigs = List.filter (fun (n, _) -> not (List.exists (fun (m, _, _, _) -> m = n) hidden)) base.sigs } in
  let errors =
    List.filter_map
      (fun (name, params, lo, hi) ->
        if lo >= hi then None
        else begin
          (* 引数の型 *)
          let sig_t = Option.map instantiate (List.assoc_opt name user.sigs) in
          let rest = ref sig_t in
          let bind p =
            match Option.map prune !rest with
            | Some (TFun (a, r)) -> rest := Some r; (p, a)
            | _ -> rest := None; (p, fresh ())
          in
          let locals = List.map bind params in
          let locals = if uses_hole toks lo hi then bind "_" :: locals else locals in
          (* (a | b) |-> で受ける名前は、使うたびに型変数(わからない) *)
          let recv = List.map (fun n -> (n, TGen "?")) (recv_names toks lo hi) in
          let env = { base with locals = locals @ base.locals; sigs = recv @ base.sigs } in
          let env = { env with locals = List.filter (fun (n, _) -> not (List.mem_assoc n recv)) env.locals } in
          let stages = stages_at src toks lo hi in
          let flow = ref None in
          let err = ref None in
          List.iteri
            (fun i (st, off) ->
              if !err = None then
                if String.trim st = "" then flow := None
                else begin
                  let f = if i = 0 then None else Some (match !flow with Some f -> f | None -> fresh ()) in
                  let r = typed env st ~flow:f in
                  match r.err with
                  | Some m -> err := Some (line_of src off, m)
                  | None -> flow := Some r.out
                end)
            stages;
          match !err, !rest, !flow with
          | (Some _ as e), _, _ -> e
          | None, Some want, Some got ->
            (try unify want got; None
             with Mismatch _ ->
               let ctx = new_names () in
               let sw = show ctx want and sg = show ctx got in
               Some (line_of src (snd (List.hd (List.rev stages))),
                     Printf.sprintf "%s の結果の型がシグネチャと合いません: シグネチャは %s、式は %s" name sw sg))
          | None, _, _ -> None
        end)
      defs
  in
  match List.sort compare errors with e :: _ -> Some e | [] -> None
