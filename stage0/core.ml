(* PN stage0: 最小コア(Core)の型、S式への書き出し、インタプリタ。
   ここの評価器は型を見ないので、型の注釈は持ちません(型の検査は ccheck.ml)。
   fn [ ] の型を Lam に書く欄は、まだない(2026-12-13 に足すと決めた。sara-lang の TODO.md)。

   値の約束
   - Up はタグ 1、Down はタグ 2。0 はどのタグでもない(使わない)
   - リストは横の積(和ではない)。空かどうかを聞くのはテスト(下の Guard)だけ
   - 射影の番号は 1 始まり(PN の ① は proj 1)
   - Core は真偽を持たない。比べること(=、<)と、リストが空でないか聞くこと((:)?)は「テスト」で、
     値を作らず、Guard の腕を 1 本選ぶだけ。テストは Guard の中にしか置けない。
     Guard の腕は並列で、順番はない。全部のテストの引数を(書いた順に)評価してから、テストを全部調べる。
     成り立つ腕が 1 つならその腕、なければ else、2 つ以上なら止まる(「2つの条件が同時に成り立ちました」)。
     Up / Down は std(prelude.sara の 二択)のもので、(:)? やセンサー (条件)? が Guard の腕で包むだけ
   - 和を受けて、構成子ごとに枝を分けるのは Switch だけ(s -> { A |-> a ; B |-> b })。
     タグは、和の中の構成子の位置で、1 始まり(Up = 1, Down = 2)。
     構成子の正体は(和の番号, タグ)の組。枝も和の番号を持ち、両方が合う枝を選ぶ
     (色.Red と 形.Circle はどちらもタグ 1 だが、取り違えない)。
     枝には順番がなく、(和の番号, タグ)が重ならない。1 つの分岐に、別の和の構成子が並んでもよい
     (下のレーンに型が 2 つ以上並ぶとき。d'ParseErr(p) と d'EvalErr(e) を分ける内の分岐)。
     else は「ほかのどれでもない」を受ける。札をはがさず、値そのものを受ける。
     左上を原点にして、右へ、下へ増える。0 はどのタグでもない。
   - 再帰は式の中に置かない。プログラム(定義の組の列)の性質で、定義どうしが名前で呼び合う(下の group) *)

type const =
  | Int of int64
  | Str of string
  | Char of int        (* 文字 'a'。Unicode のスカラ値(サロゲートを除く)。値は番号で持つ *)

type prim =
  | Add | Sub | Mul | Div | Mod
  | Cons               (* (:) は先頭に 1 つ足す *)
  | Concat             (* concat: Str* を 1 つの Str につなぐ(f"…" の展開先) *)
  | CodePoint          (* codePoint: Char の番号(Unicode のスカラ値)。Char の大小は、これで番号にしてから比べる *)
  | LenBytes           (* lenBytes: Str の UTF-8 のバイト数 *)
  | ToStr              (* toStr: Char を 1 字の Str にする *)

(* テスト。腕が受け取るもの: Eq と Lt は ()、Uncons は (先頭 | 残り)、
   UnconsScalar は Str の (先頭の Char | 残りの Str)、SliceSpan は切り出した Str、
   FromCodePoint は番号の Char(サロゲートと範囲の外は成り立たない)。
   Str を読む操作のうち、Str の決まり(正しい UTF-8)を壊しうるものだけを Core が持つ(2026-12-11 に決めた線) *)
type test = Eq | Lt | Uncons | UnconsScalar | SliceSpan | FromCodePoint

type core =
  | Var of string
  | Let of string * core * core            (* 名前, 値, 続き *)
  | App of core * core
  | Tuple of core list                     (* () は 0 個の組 Tuple []。何もないことを 1 つの値にしたもの *)
  | List of core list                      (* <a, b>。横の積(有限で、全部が一度にある)。和ではない *)
  | Inject of int * int * core             (* 和の番号(表示用の札), タグ(その和の中の位置), 中身 *)
  | Switch of core * arm list * fallback option   (* 枝と else *)
  | Proj of int * core
  | Open of string list * core * core      (* 名前の列, 束, 続き。t -> (x | y) |-> k。成分の数が名前の数と違えば止まる *)
  | Lam of string * core                   (* 引数, 本体 *)
  | Const of const
  | Prim of prim * core list
  | Guard of garm list * core              (* 腕の列(順番はない)と else *)

(* name は構成子の名前(Up、Down、Red など)。読み手向けの札で、評価には使わない *)
and arm = { sum : int; tag : int; name : string; bind : string; body : core }
(* sum: 和の番号(Inject と同じ) *)

(* Switch の else: 分けた値そのものを bind に受ける *)
and fallback = { ebind : string; ebody : core }

(* Guard の腕: テストと、その引数、テストが成り立ったときに受け取るものの名前、本体 *)
and garm = { test : test; args : core list; gbind : string; gbody : core }

(* プログラムは、定義の組の列。再帰は式の中には置かず、定義どうしが名前で呼び合うことで表す(連立方程式)。
   recursive の組の定義は、たがいに(自分も)名前で呼べる。その値は関数(Lam)。
   recursive でない組は定義 1 つで、それより上の組だけを見る *)
type def = { name : string; value : core }
type group = { recursive : bool; defs : def list }

(* 和の構成子のタグは、構成子の位置(1 始まり)。コンパイラが自分で作る2択(比較、条件、->? など)は、
   1 番目(成り立つ。Up)と 2 番目(成り立たない。Down)を使う。名前ではなく位置の約束 *)
(* 最初の和(標準の二択)の番号。コンパイラが作る2択は、この和の 1 番目と 2 番目 *)
let sum1 = 1
let tag1 = 1
let tag2 = 2

let prim_name = function
  | Add -> "add" | Sub -> "sub" | Mul -> "mul" | Div -> "div" | Mod -> "mod"
  | Cons -> "cons"
  | Concat -> "concat"
  | CodePoint -> "codePoint"
  | LenBytes -> "lenBytes"
  | ToStr -> "toStr"

let test_name = function
  | Eq -> "eq" | Lt -> "lt" | Uncons -> "uncons"
  | UnconsScalar -> "unconsScalar" | SliceSpan -> "sliceSpan" | FromCodePoint -> "fromCodePoint"

(* OCaml の %S は日本語を数字の列にしてしまうので、自分でエスケープする *)
let quote s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

(* 文字 'a' の書き方。読み直せる形にする(' と \ はエスケープ、改行とタブは \n \t、ほかの制御文字は \u{…}) *)
let quote_char c =
  let body =
    match c with
    | 0x27 -> "\\'"
    | 0x5C -> "\\\\"
    | 0x0A -> "\\n"
    | 0x09 -> "\\t"
    | c when c < 0x20 || c = 0x7F -> Printf.sprintf "\\u{%X}" c
    | c -> let b = Buffer.create 4 in Buffer.add_utf_8_uchar b (Uchar.of_int c); Buffer.contents b
  in
  "'" ^ body ^ "'"

type sexp = Atom of string | Node of sexp list

let node head args = Node (Atom head :: args)
let num n = Atom (string_of_int n)

let rec to_sexp = function
  | Var x -> node "var" [ Atom x ]
  | Let (x, v, k) -> node "let" [ Atom x; to_sexp v; to_sexp k ]
  | App (f, a) -> node "app" [ to_sexp f; to_sexp a ]
  | Tuple xs -> node "tuple" (List.map to_sexp xs)
  | List xs -> node "list" (List.map to_sexp xs)
  | Inject (s, t, p) -> node "inject" [ num s; num t; Atom (Prelude.name_of s t); to_sexp p ]   (* 枝と同じく 和 タグ 名前 *)
  | Switch (s, arms, e) ->
      node "switch"
        ((to_sexp s :: List.map arm_to_sexp arms)
        @ match e with Some { ebind; ebody } -> [ node "else" [ Atom ebind; to_sexp ebody ] ] | None -> [])
  | Proj (i, t) -> node "proj" [ num i; to_sexp t ]
  | Open (xs, t, k) -> node "open" [ Node (List.map (fun x -> Atom x) xs); to_sexp t; to_sexp k ]
  | Lam (x, b) -> node "lam" [ Atom x; to_sexp b ]
  | Const (Int n) -> node "const" [ Atom (Int64.to_string n) ]
  | Const (Str s) -> node "const" [ Atom (quote s) ]
  | Const (Char c) -> node "const" [ Atom (quote_char c) ]
  | Prim (p, args) ->
      node "prim" (Atom (prim_name p) :: List.map to_sexp args)
  | Guard (arms, e) ->
      node "guard"
        (List.map
           (fun a -> Node (node (test_name a.test) (List.map to_sexp a.args) :: [ Atom a.gbind; to_sexp a.gbody ]))
           arms
        @ [ node "else" [ to_sexp e ] ])

and arm_to_sexp { sum; tag; name; bind; body } =
  Node [ num sum; num tag; Atom name; Atom bind; to_sexp body ]

(* 短い式は1行、長い式は折り返して字下げする *)
let rec flat = function
  | Atom a -> a
  | Node xs -> "(" ^ String.concat " " (List.map flat xs) ^ ")"

let rec pretty indent s =
  let line = flat s in
  match s with
  | Node xs when indent + String.length line > 72 ->
      (* 先頭に並ぶ語(def rev、lam xs など)は1行目に残す *)
      let rec split acc = function
        | Atom a :: rest -> split (a :: acc) rest
        | rest -> (List.rev acc, rest)
      in
      let head, rest = split [] xs in
      let pad = "\n" ^ String.make (indent + 2) ' ' in
      "(" ^ String.concat " " head
      ^ String.concat "" (List.map (fun x -> pad ^ pretty (indent + 2) x) rest)
      ^ ")"
  | _ -> line

let def_sexp { name; value } = node "def" [ Atom name; to_sexp value ]

(* rec の組は (rec (def …) (def …))、そうでなければ (def …) *)
let group_to_string { recursive; defs } =
  if recursive then pretty 0 (node "rec" (List.map def_sexp defs))
  else String.concat "\n" (List.map (fun d -> pretty 0 (def_sexp d)) defs)

(* ---- インタプリタ ----
   正本は saralib-std の eval/core_eval.sara。ここはその写しで、run.sh の [差分] で同じ結果になるかを確かめる。
   末尾の位置(Let の続き、Switch の枝、App の本体)では eval を
   そのまま末尾呼び出しするので、末尾再帰はスタックを積まない。 *)

module Env = Map.Make (String)

type value =
  | VInt of int64
  | VStr of string
  | VChar of int                           (* 文字。Unicode のスカラ値 *)
  | VTuple of value array                  (* () は 0 個の組 *)
  | VList of value list                    (* リスト。stage0 は意味を決める実装なので、OCaml のリストで持つ *)
  | VInject of int * int * value           (* 和の番号, タグ, 中身 *)
  | VFun of string * core * value Env.t
      (* 引数, 本体, 定義時の環境。定義(大域の名前)は環境に入れず、globals で引く *)

exception Runtime_error of string

(* 定義(大域の名前)の表。run が作る。関数の本体の中の名前は、局所の環境になければここで引く *)
let globals : (string, value) Hashtbl.t = Hashtbl.create 64

let fail msg = raise (Runtime_error msg)

(* () は 0 個の組。Core の中に「ない」の書き方は 1 つだけ *)
let unit = Tuple []
let vunit = VTuple [||]

let overflow () = fail "整数があふれました"

let arith p a b =
  match p with
  | Add ->
      let r = Int64.add a b in
      if (a >= 0L) = (b >= 0L) && (r >= 0L) <> (a >= 0L) then overflow ();
      r
  | Sub ->
      let r = Int64.sub a b in
      if (a >= 0L) <> (b >= 0L) && (r >= 0L) <> (a >= 0L) then overflow ();
      r
  | Mul ->
      let r = Int64.mul a b in
      if (a = -1L && b = Int64.min_int)
         || (a <> 0L && Int64.div r a <> b) then overflow ();
      r
  | Div | Mod ->
      (* ユークリッドの割り算: a = b·q + r、0 <= r < |b|。余りはいつも 0 以上(数学の mod と同じ) *)
      if b = 0L then fail "0 で割りました";
      if p = Div && a = Int64.min_int && b = -1L then overflow ();
      let q = if b = -1L then Int64.neg a else Int64.div a b in
      let r = if b = -1L then 0L else Int64.rem a b in
      if r >= 0L then (if p = Div then q else r)
      else if p = Div then (if b > 0L then Int64.pred q else Int64.succ q)
      else if b > 0L then Int64.add r b
      else Int64.sub r b
  | Cons | Concat | CodePoint | LenBytes | ToStr -> fail "算術ではありません"

(* 構造の等しさ。関数を含まないデータなら、どの型でも比べられる。
   型が違えば(別の和の構成子、Int と Str など)等しくない。関数に当たったら止まる(関数の等しさは決められない)。
   左から順に調べ、最後の要素はループで調べる(長いリストでもスタックが深くならない)。sara2c の pn_equal と同じ順 *)
let rec equal a b =
  match a, b with
  | VFun _, _ | _, VFun _ -> fail "関数は比べられません"
  | VInt x, VInt y -> Int64.equal x y
  | VStr x, VStr y -> String.equal x y
  | VChar x, VChar y -> x = y
  | VTuple xs, VTuple ys ->
      let n = Array.length xs in
      n = Array.length ys
      && (n = 0
          || (let rec loop i = if i = n - 1 then equal xs.(i) ys.(i) else equal xs.(i) ys.(i) && loop (i + 1) in
              loop 0))
  | VInject (s, t, p), VInject (s', t', p') -> s = s' && t = t' && equal p p'
  | VList xs, VList ys ->
      let rec loop xs ys =
        match xs, ys with
        | [], [] -> true
        | [ x ], [ y ] -> equal x y
        | x :: xs, y :: ys -> equal x y && loop xs ys
        | _ -> false
      in
      List.length xs = List.length ys && loop xs ys
  | _ -> false

let prim p args =
  match p, args with
  | (Add | Sub | Mul | Div | Mod), [ VInt a; VInt b ] -> VInt (arith p a b)
  | Cons, [ h; VList t ] -> VList (h :: t)
  | Cons, _ -> fail "(:) の残りがリストではありません"
  | Concat, [ VList xs ] ->
      VStr (String.concat "" (List.map (function VStr s -> s | _ -> fail "concat はリストの中の Str だけをつなぎます") xs))
  | Concat, _ -> fail "concat は Str のリストを受けます"
  | CodePoint, [ VChar c ] -> VInt (Int64.of_int c)
  | ToStr, [ VChar c ] -> let b = Buffer.create 4 in Buffer.add_utf_8_uchar b (Uchar.of_int c); VStr (Buffer.contents b)
  | LenBytes, [ VStr s ] -> VInt (Int64.of_int (String.length s))
  | _ -> fail ("演算の引数が合いません: " ^ prim_name p)

(* テストを調べる。成り立てば、腕が受け取るもの *)
let test t args =
  match t, args with
  | Eq, [ a; b ] -> if equal a b then Some vunit else None
  | Lt, [ VInt a; VInt b ] -> if Int64.compare a b < 0 then Some vunit else None
  | Lt, [ VStr a; VStr b ] -> if String.compare a b < 0 then Some vunit else None
  | Uncons, [ VList (h :: t) ] -> Some (VTuple [| h; VList t |])
  | Uncons, [ VList [] ] -> None
  | Uncons, _ -> fail "(:)? はリストにだけ聞けます"
  | FromCodePoint, [ VInt n ] ->
      if Int64.compare n 0L >= 0 && Int64.compare n 0x10FFFFL <= 0 && Uchar.is_valid (Int64.to_int n)
      then Some (VChar (Int64.to_int n)) else None
  | UnconsScalar, [ VStr "" ] -> None
  | UnconsScalar, [ VStr s ] ->
      let d = String.get_utf_8_uchar s 0 in
      let k = Uchar.utf_decode_length d in
      Some (VTuple [| VChar (Uchar.to_int (Uchar.utf_decode_uchar d)); VStr (String.sub s k (String.length s - k)) |])
  | SliceSpan, [ VStr s; VTuple [| VInt a; VInt b |] ] ->
      (* [a, b) のバイトの区間。両端が字の切れ目にないとき、範囲の外のときは、切り出せない *)
      let n = Int64.of_int (String.length s) in
      let edge i = i = 0 || i = String.length s || Char.code s.[i] land 0xC0 <> 0x80 in
      if 0L <= a && a <= b && b <= n && edge (Int64.to_int a) && edge (Int64.to_int b) then
        Some (VStr (String.sub s (Int64.to_int a) (Int64.to_int (Int64.sub b a))))
      else None
  | _ -> fail ("演算の引数が合いません: " ^ test_name t)

let overlap = "2つの条件が同時に成り立ちました"

(* 腕の列と、評価した引数(全部の腕の分を順に並べたもの)から、進む先を選ぶ *)
let choose arms vs =
  let rec go arms vs acc =
    match arms with
    | [] -> List.rev acc
    | a :: rest ->
        let n = List.length a.args in
        let mine = List.filteri (fun i _ -> i < n) vs and others = List.filteri (fun i _ -> i >= n) vs in
        go rest others (match test a.test mine with Some p -> (a, p) :: acc | None -> acc)
  in
  match go arms vs [] with
  | [] -> None
  | [ hit ] -> Some hit
  | _ -> fail overlap

(* 評価は、継続のスタックをヒープに持つ機械(CEK マシン)で行う。
   OCaml のスタックは使わない(go / ret / call は互いに末尾で呼び合うだけ)ので、
   深い非末尾再帰でも OS のスタックあふれ(Stack_overflow や SIGSEGV)にならない。
   スタックの深さの上限は、ランタイム自身が決めて、超えたら自分のエラーで止まる。
   末尾の位置(Let の続き、Switch の枝、関数の本体)は継続を積まないので、末尾再帰は今までどおり深くならない *)
let max_depth = ref 1_000_000   (* 差分テスト(coredata.ml)は小さくする *)

(* 継続: 値が1つ返ってきたら、次に何をするか *)
type frame =
  | KLet of string * core * value Env.t                    (* 値に名前を付けて、続きを評価する *)
  | KArg of core * value Env.t                             (* 関数が返った。次は引数を評価する *)
  | KCall of value                                         (* 引数が返った。関数を呼ぶ *)
  | KTuple of value list * core list * value Env.t         (* 評価済み(逆順)と、残り *)
  | KList of value list * core list * value Env.t
  | KInject of int * int
  | KSwitch of arm list * fallback option * value Env.t
  | KProj of int
  | KOpen of string list * core * value Env.t             (* 束を開いて名前を付け、続きを評価する *)
  | KPrim of prim * value list * core list * value Env.t   (* 評価済みの引数(逆順)と、残り *)
  | KGuard of garm list * core * value list * core list * value Env.t   (* 腕、else、評価済みの引数(逆順)、残り *)

let open_mismatch n m =
  Printf.sprintf "束の成分の数が合いません: %d つの名前で、%d つの束を開こうとしました" n m

type start = Eval of value Env.t * core | Call of value * value

let exec (start : start) : value =
  let stack = ref [] in
  let depth = ref 0 in
  let push f =
    incr depth;
    if !depth > !max_depth then fail "スタックがあふれました";
    stack := f :: !stack
  in
  let rec go env = function
    | Var x ->
        (match Env.find_opt x env with
         | Some v -> ret v
         | None ->
             match Hashtbl.find_opt globals x with
             | Some v -> ret v
             | None -> fail ("未定義の名前: " ^ x))
    | Let (x, v, k) -> push (KLet (x, k, env)); go env v
    | App (f, a) -> push (KArg (a, env)); go env f
    | Tuple [] -> ret (VTuple [||])
    | Tuple (x :: xs) -> push (KTuple ([], xs, env)); go env x
    | List [] -> ret (VList [])
    | List (x :: xs) -> push (KList ([], xs, env)); go env x
    | Inject (s, t, p) -> push (KInject (s, t)); go env p
    | Switch (s, arms, e) -> push (KSwitch (arms, e, env)); go env s
    | Proj (i, t) -> push (KProj i); go env t
    | Open (xs, t, k) -> push (KOpen (xs, k, env)); go env t
    | Lam (x, b) -> ret (VFun (x, b, env))
    | Const (Int n) -> ret (VInt n)
    | Const (Str s) -> ret (VStr s)
    | Const (Char c) -> ret (VChar c)
    | Prim (p, []) -> ret (prim p [])
    | Prim (p, x :: xs) -> push (KPrim (p, [], xs, env)); go env x
    | Guard (arms, e) ->
        (match List.concat_map (fun a -> a.args) arms with
         | [] -> pick env arms e []
         | x :: xs -> push (KGuard (arms, e, [], xs, env)); go env x)
  and pick env arms e vs =
    match choose arms vs with
    | Some (a, p) -> go (Env.add a.gbind p env) a.gbody
    | None -> go env e
  and ret v =
    match !stack with
    | [] -> v
    | f :: rest ->
        stack := rest;
        decr depth;
        (match f with
         | KLet (x, k, env) -> go (Env.add x v env) k
         | KArg (a, env) -> push (KCall v); go env a
         | KCall fv -> call fv v
         | KTuple (done_, [], _) -> ret (VTuple (Array.of_list (List.rev (v :: done_))))
         | KTuple (done_, x :: xs, env) -> push (KTuple (v :: done_, xs, env)); go env x
         | KList (done_, [], _) -> ret (VList (List.rev (v :: done_)))
         | KList (done_, x :: xs, env) -> push (KList (v :: done_, xs, env)); go env x
         | KInject (s, t) -> ret (VInject (s, t, v))
         | KSwitch (arms, e, env) ->
             (match v with
              | VInject (s, t, payload) ->
                  (match List.find_opt (fun a -> a.sum = s && a.tag = t) arms, e with
                   | Some a, _ -> go (Env.add a.bind payload env) a.body
                   | None, Some { ebind; ebody } -> go (Env.add ebind v env) ebody
                   | None, None -> fail "合う枝がありません")
              | _ -> fail "タグのない値は分岐できません")
         | KProj i ->
             (match v with
              | VTuple xs when i >= 1 && i <= Array.length xs -> ret xs.(i - 1)
              | _ -> fail "射影できません")
         | KOpen (xs, k, env) ->
             (match v with
              | VTuple vs when Array.length vs = List.length xs ->
                  go (List.fold_left2 (fun env x v -> Env.add x v env) env xs (Array.to_list vs)) k
              | VTuple vs -> fail (open_mismatch (List.length xs) (Array.length vs))
              | _ -> fail "束でない値は開けません")
         | KPrim (p, done_, [], _) -> ret (prim p (List.rev (v :: done_)))
         | KPrim (p, done_, x :: xs, env) -> push (KPrim (p, v :: done_, xs, env)); go env x
         | KGuard (arms, e, done_, [], env) -> pick env arms e (List.rev (v :: done_))
         | KGuard (arms, e, done_, x :: xs, env) -> push (KGuard (arms, e, v :: done_, xs, env)); go env x)
  and call f a =
    match f with
    | VFun (x, body, env) -> go (Env.add x a env) body
    | _ -> fail "関数でない値を呼びました"
  in
  match start with
  | Eval (env, e) -> go env e
  | Call (f, a) -> call f a

let eval env e = exec (Eval (env, e))
let apply f a = exec (Call (f, a))

(* 定義の組を上から順に評価して、名前の表を作る。
   rec の組は、値(関数)を先に全部作ってから表に入れる。関数の中の名前は呼ばれたときに引くので、たがいに呼べる *)
let run (groups : group list) =
  Hashtbl.reset globals;
  List.iter
    (fun { recursive; defs } ->
      if recursive then begin
        let vs =
          List.map
            (fun d ->
              match d.value with
              | Lam (x, b) -> (d.name, VFun (x, b, Env.empty))
              | _ -> fail (d.name ^ " は rec の組の定義なのに、関数ではありません"))
            defs
        in
        List.iter (fun (n, v) -> Hashtbl.replace globals n v) vs
      end
      else List.iter (fun d -> Hashtbl.replace globals d.name (eval Env.empty d.value)) defs)
    groups;
  Hashtbl.fold Env.add globals Env.empty

(* リストは <...>。Up / Down の値は、形が似ていてもリストとは表示しない *)
let rec show v =
  match v with
  | VInt n -> Int64.to_string n
  | VStr s -> quote s
  | VChar c -> quote_char c
  | VTuple xs ->
      "(" ^ String.concat " | " (Array.to_list (Array.map show xs)) ^ ")"
  | VList xs -> "<" ^ String.concat ", " (List.map show xs) ^ ">"
  | VFun _ -> "<関数>"
  | VInject (s, t, p) -> Prelude.name_of s t ^ " " ^ show p

