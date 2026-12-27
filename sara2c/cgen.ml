(* cgen.ml -- Core から ISO C23 を生成する。
   値の所有権の約束(pn_rt.c と同じ):
   - 式は「所有している」値を作る。使い終わったら drop する。
   - 変数を使うときは pn_dup して新しい参照を作る。ただし、持っている名前をそのあと使わないなら、
     dup せずに移す(Perceus と同じ。下の env.after)。捕まえた名前も、関数が共有されていなければ移す(pn_take)。
     こうすると、rev acc のように渡し続けるリストは持ち主が 1 人のままで、(:) がその場で書き込める。

   定義は、ふつうの C の関数にする(lavandula のハンドラーが、ふつうの関数に見えるのと同じ):
   - rec loop acc := _ -> … は、static Int loop(Int acc, Int in)。引数がそろった呼び出しは loop(a, b)。
   - 自分への末尾呼び出しは for (;;) のループ。引数を書き換えて、先頭に戻る。
   - 呼び合う組の仲間への末尾呼び出しは return pn_tail(odd, x)、値になった関数への末尾呼び出しは
     return pn_tailcall(f, x)。どちらも自分は先に終わり、続きは pn_run か pn_apply のループが呼ぶので、
     C のスタックを積まない。こう終わりうる関数は pn_bounce を返すと書き、呼ぶ側が pn_run(even(x)) で受ける。
   - 上の組の定義への末尾呼び出しは、ただの return g(x)(定義は上から下へ並ぶので、深さは定義の数まで)。
   - 値として渡す定義だけに、その値 f_value と、引数を 1 つずつ受ける関数 f_arg1、f_arg2 … を書く。
     マクロで名前を作らない(f_arg1 を検索すれば、書いてあるところが見つかるように)。

   人が読める C にするための決まり:
   - 関数の上に、元の sara の文をコメントで並べる(srcview.ml)。
   - C の名前は sara の名前から作る(ぶつかれば 2, 3 … をつける)。型の検査が決めた型があれば、
     その名前(Int、List、色)で宣言する。どれも pn_val の別名なので、意味には関わらない。
   - 小さい数と文字は、使うところに pn_int(3)、pn_char(U'あ') と書く。文字列は str_赤 のような名前にする。
   - 構成子は pn_new(色_Red, x)、枝は case 色_Red。番号を裸で書かない。作るときも分けるときも、同じ名前を書く。
   - 式は、できるだけ C の式のまま入れ子にする(一時変数を作らない)。
     ただし、失敗しうる呼び出し(関数の呼び出しや算術)は、書いた順に評価されるよう、
     1 つの式の中に 1 つまで、それも最後に評価される位置にだけ置く。ほかは名前に入れる。
   - 移した変数に () を入れ直さない。どの変数をもう持っていないか(移したか捨てたか)を
     生成するときに数えておき(fc.consumed)、持っているものだけを drop する。
     分岐では、ある枝で移した外の変数を、移さなかった枝の終わりで drop してそろえる。 *)

open Core
module S = Set.Make (String)
module M = Map.Make (String)

exception Cgen_error of string

let error msg = raise (Cgen_error msg)

(* ---- 自由変数 ---- *)

let rec fv = function
  | Var ("%par_fork" | "%par_join") -> S.empty (* sara2c --par のレーン(par.ml)。名前ではなく、ランタイムの呼び出し *)
  | Var x -> S.singleton x
  | Const _ -> S.empty
  | Let (x, v, k) -> S.union (fv v) (S.remove x (fv k))
  | App (a, b) -> S.union (fv a) (fv b)
  | Tuple xs | Prim (_, xs) -> List.fold_left (fun s e -> S.union s (fv e)) S.empty xs
  | Inject (_, _, p) -> fv p
  | Proj (_, t) -> fv t
  | Switch (s, arms, e) ->
      List.fold_left
        (fun acc a -> S.union acc (S.remove a.bind (fv a.body)))
        (fv s) (Opt.all_arms arms e)
  | Open (xs, t, k) -> S.union (fv t) (S.diff (fv k) (S.of_list xs))
  | Lam (x, b) -> S.remove x (fv b)
  | List xs -> List.fold_left (fun s e -> S.union s (fv e)) S.empty xs
  | Guard (arms, e) ->
      List.fold_left
        (fun acc a ->
          S.union acc (S.union (List.fold_left (fun s x -> S.union s (fv x)) S.empty a.args) (S.remove a.gbind (fv a.gbody))))
        (fv e) arms



(* ---- 生成の状態 ---- *)

(* C の関数にする定義。Lam を arity 枚(PN_MAX_ARGS 枚まで)重ねたもの *)
type fn = {
  arity : int;
  params : string list; (* sara の引数の名前 *)
  body : core; (* その内側 *)
  group : int; (* 定義の組の番号 *)
  loops : bool; (* 自分への末尾呼び出しがある(本体を for (;;) で包む) *)
  bounces : bool; (* 末尾呼び出しの印(PN_TAILCALL)を返しうる *)
  ret : string; (* 結果の型の C の名前 *)
  mutable given : int option; (* 値として使うとき、先に渡しておく引数の数のいちばん小さいもの(0 なら f_value が要る)*)
  mutable early : bool; (* 定義より前(同じ組の中)で使う(宣言が要る) *)
  mutable early_value : bool; (* 同じ組の中で、値として使う *)
}

(* 和の C での名前。cn を 色 とすると、型は 色、構成子の番号は 色_Red *)
type sum = { cn : string; ctors : (int * string) list (* タグ → 色_ のあとの名前 *) }

(* 起動時に作る定数。text は、名前からはわからない中身 *)
type const_made = { ctype : string; cvar : string; init : string; text : string option; first : int (* はじめに使う組の番号 *) }

type g = {
  lib : bool;
  fns : (string, fn) Hashtbl.t; (* 定義の C の名前 → 関数 *)
  sums : sum array; (* 和の番号 - 1 で引く *)
  mutable used_sums : int list; (* 作るか分けるかする和(これだけを書き出す) *)
  type_names : (string, string) Hashtbl.t; (* 型(Int、List …)→ C の名前 *)
  local_types : (string * string, string) Hashtbl.t; (* (定義、名前)→ 型の C の名前。名前が "" なら定義そのもの *)
  consts : (string, string) Hashtbl.t; (* 定数の値 → C の名前 *)
  statics : (string, unit) Hashtbl.t; (* 不滅の値の C の式(drop も dup も要らない。移さない) *)
  mutable consts_made : const_made list; (* 新しいものが先 *)
  mutable used_types : string list; (* 使った型の C の名前 *)
  mutable out : Buffer.t; (* いま作っている組の関数 *)
  mutable globals : (string * string) list; (* いま見えている定義の名前 → C の名前 *)
  file_names : (string, unit) Hashtbl.t; (* ファイルの水準の C の名前 *)
  all_names : (string, unit) Hashtbl.t; (* これまでに使ったすべての C の名前 *)
  mutable strs : int;
  mutable now : int; (* いま作っている組の番号 *)
}

(* いま作っている C の関数の種類。末尾の呼び出しの書き方が変わる *)
type mode =
  | Def of string * string list (* 定義の関数: C の名前と、引数の C の名前 *)
  | Closure (* pn_apply から呼ばれる関数。印を返してよい *)
  | Value (* 値の定義を計算する関数。答えそのものを返す *)

(* 1 つの C の関数を作っているところ。
   consumed: もう持っていない C の変数(移したか、捨てたか)。drop するときに飛ばす *)
type fc = {
  mutable buf : Buffer.t;
  mutable ind : int;
  mutable locals : (string, unit) Hashtbl.t; (* いま見えている名前 *)
  mutable bounced : bool; (* 末尾呼び出しの印を返しうる *)
  temps : (string, unit) Hashtbl.t; (* コンパイラが付けた名前(1 度しか使わないなら、名前にしなくてよい) *)
  tys : (string, string) Hashtbl.t; (* C の変数 → 型の C の名前 *)
  mutable consumed : S.t;
  mode : mode;
  def : string; (* いま作っている定義の sara の名前 *)
  cdef : string; (* その C の名前(中の関数の名前に使う) *)
}

(* vars: Core の名前 → その値を持つ(か借りている)C の名前。owned: drop する責任のある C の変数。
   after: いま作っている式のあとで使う名前。持っている名前を、あとで使わないなら、最後に使うところで
   dup せずに移す(Perceus と同じ) *)
type env = { vars : string M.t; owned : string list; after : S.t }

(* 式の値。code は値を所有する C の式で、まだ評価していない(どこかに一度だけ書く)。
   call: 評価すると失敗しうる(呼び出しや算術。書いた順に評価しないといけない)。
   reads: pn_dup で読む C の変数(これを drop するより前に評価する)。moves: 移す C の変数。
   dup_of: ちょうど pn_dup(x) のときの x(借りて読めば足りるところで使う)。
   fresh: この式のために作った一時変数の名前そのもの。
   ty: 型の C の名前(わからなければ pn_val)。hint: 一時変数にするときの名前 *)
type v = {
  code : string;
  call : bool;
  reads : S.t;
  moves : S.t;
  dup_of : string option;
  fresh : bool;
  ty : string;
  hint : string;
}

let any = "pn_val"

let atom ?(ty = any) code =
  { code; call = false; reads = S.empty; moves = S.empty; dup_of = None; fresh = false; ty; hint = "tmp" }

let combine ~call ?(ty = any) ?(hint = "tmp") code vs =
  {
    code;
    call = call || List.exists (fun v -> v.call) vs;
    reads = List.fold_left (fun s v -> S.union s v.reads) S.empty vs;
    moves = List.fold_left (fun s v -> S.union s v.moves) S.empty vs;
    dup_of = None;
    fresh = false;
    ty;
    hint;
  }

let emit fc fmt =
  Printf.ksprintf
    (fun s ->
      Buffer.add_string fc.buf (String.make (fc.ind * 2) ' ');
      Buffer.add_string fc.buf s;
      Buffer.add_char fc.buf '\n')
    fmt


(* バイト列を C の文字列リテラルにする。
   正しい UTF-8 の字は、そのまま書く(日本語の文字列が、生成した C でも読める)。
   次のものだけ、8進(か \ つきの書き方)で書く: 二重引用符と \、制御文字、不正な UTF-8 のバイト、
   見えない書式文字(右から左への切り替え U+202E など。読み手を惑わせるので)。
   ? はそのまま書くが、2つ続くときは2つめを \? にする。三字語(??= など)は C23 で規格から
   消えたけれど、gcc と clang は ??= を見ると警告する(-Wall -Werror で落ちる) *)
(* C23 の識別子は、名前と同じ XID_Start / XID_Continue(UAX #31)。' や末尾の ? は sara だけの字 *)
let ident_ok n =
  let ok = ref (n <> "") and first = ref true and i = ref 0 in
  while !ok && !i < String.length n do
    let d = String.get_utf_8_uchar n !i in
    let cp = Uchar.to_int (Uchar.utf_decode_uchar d) in
    if not (Uchar.utf_decode_is_valid d)
       || not (if !first then Unicode_ident.is_start cp else Unicode_ident.is_continue cp)
    then ok := false;
    first := false;
    i := !i + Uchar.utf_decode_length d
  done;
  !ok
let c_string s =
  let b = Buffer.create (String.length s + 2) in
  let n = String.length s in
  let oct i len =
    for k = 0 to len - 1 do
      Buffer.add_string b (Printf.sprintf "\\%03o" (Char.code s.[i + k]))
    done
  in
  let invisible u =
    (u >= 0x80 && u <= 0x9F)
    || (u >= 0x200B && u <= 0x200F)
    || (u >= 0x2028 && u <= 0x202E)
    || (u >= 0x2066 && u <= 0x2069)
    || u = 0xFEFF
  in
  Buffer.add_char b '"';
  let i = ref 0 in
  let prev_q = ref false in
  while !i < n do
    let d = String.get_utf_8_uchar s !i in
    let len = Uchar.utf_decode_length d in
    (if Uchar.utf_decode_is_valid d then begin
       let u = Uchar.to_int (Uchar.utf_decode_uchar d) in
       if u = 0x22 then Buffer.add_string b "\\\""
       else if u = 0x5C then Buffer.add_string b "\\\\"
       else if u = 0x3F then Buffer.add_string b (if !prev_q then "\\?" else "?")
       else if u >= 0x20 && u < 0x7F then Buffer.add_char b (Char.chr u)
       else if u < 0x80 || invisible u then oct !i len
       else Buffer.add_substring b s !i len
     end
     else oct !i len);
    prev_q := (len = 1 && s.[!i] = '?');
    i := !i + len
  done;
  Buffer.add_char b '"';
  Buffer.contents b

let c_int n =
  if n = Int64.min_int then "(-INT64_C(9223372036854775807) - 1)"
  else Printf.sprintf "INT64_C(%Ld)" n

(* 構成子の名前を、C の enum の名前にする: even → PN_EVEN。組ごとに enum を1つ出す。
   C の名前にならない字(' や末尾の ? など)を含むときや、同じ名前になってしまうとき
   (even と Even など)、PN_UP / PN_DOWN とぶつかるときは、PN_MEMBER_2 のように番号だけにする。
   stdio.h の EOF のようなマクロとぶつからないよう、PN_ を前につける *)
(* ---- C の名前 ---- *)

let lines s = String.split_on_char '\n' s |> List.filter (fun l -> l <> "")

let table xs =
  let h = Hashtbl.create 1024 in
  List.iter (fun x -> Hashtbl.replace h x ()) xs;
  h

(* C23 のキーワード(_ で始まるものは下でまとめて避ける) *)
let keywords =
  table
    [ "alignas"; "alignof"; "auto"; "bool"; "break"; "case"; "char"; "const"; "constexpr"; "continue";
      "default"; "do"; "double"; "else"; "enum"; "extern"; "false"; "float"; "for"; "goto"; "if";
      "inline"; "int"; "long"; "nullptr"; "register"; "restrict"; "return"; "short"; "signed";
      "sizeof"; "static"; "static_assert"; "struct"; "switch"; "thread_local"; "true"; "typedef";
      "typeof"; "typeof_unqual"; "union"; "unsigned"; "void"; "volatile"; "while" ]

(* pn_rt.c が読むヘッダーのマクロと、ファイルの水準の宣言(reserved/gen.sh で作る) *)
let macros = table (lines Reserved.macros)
let decls = table (lines Reserved.decls)

let starts p s = String.length s >= String.length p && String.sub s 0 (String.length p) = p

(* 局所の名前で避けるもの。関数の中では、マクロとキーワードとランタイムの名前だけがぶつかる *)
let bad_local n =
  Hashtbl.mem keywords n || Hashtbl.mem macros n || starts "pn_" n || starts "PN_" n || starts "_" n
  || n = "self" || n = "main"

(* ファイルの水準では、ヘッダーが宣言する名前(exit や free など)も避ける *)
let bad_file n = bad_local n || Hashtbl.mem decls n || starts "sara_" n

(* sara の名前を C の名前にする。Core が作る名前の % を取り、? は _q、' は _p にする *)
let rec mangle x =
  (* コンパイラが作る名前(%x72 など)は、% と後ろの番号を取る(ぶつかれば pick が番号をつけ直す) *)
  let x =
    if starts "%" x then begin
      let n = ref (String.length x) in
      while !n > 2 && x.[!n - 1] >= '0' && x.[!n - 1] <= '9' do decr n done;
      let x = String.sub x 1 (!n - 1) in
      (* 展開で作った束縛(%o59%b、%o68x)は、もとの名前の部分(b、x)だけを使う *)
      let len = String.length x in
      let d = ref 1 in
      while !d < len && x.[!d] >= '0' && x.[!d] <= '9' do incr d done;
      if len > 0 && x.[0] = 'o' && !d > 1 && !d < len then begin
        let rest = String.sub x !d (len - !d) in
        (* 展開を重ねた名前(%o9%o8%x)は、いちばん内側まで *)
        if starts "%" rest then mangle rest else rest
      end
      else x
    end
    else x
  in
  let b = Buffer.create (String.length x + 4) in
  String.iter
    (function
      | '?' -> Buffer.add_string b "_q"
      | '\'' -> Buffer.add_string b "_p"
      | '%' | '-' -> Buffer.add_char b '_'
      | c -> Buffer.add_char b c)
    x;
  let s = Buffer.contents b in
  (* _ で始まる名前は C が予約している。pn_ / PN_ / sara_ はランタイムと生成するコードの名前 *)
  let s = if s = "_" then "unused" else s in
  let s = if starts "_" s || starts "pn_" s || starts "PN_" s || starts "sara_" s then "v" ^ s else s in
  if ident_ok s then s else "v"

(* base が使えなければ、base2, base3 …(数で終わる名前は base_2 …) *)
let pick ok base =
  if ok base then base
  else
    let last = base.[String.length base - 1] in
    let sep = if last >= '0' && last <= '9' then "_" else "" in
    let rec go i =
      let c = Printf.sprintf "%s%s%d" base sep i in
      if ok c then c else go (i + 1)
    in
    go 2

(* ファイルの水準の名前(大域変数、関数、定数)。これまでに使ったどの名前ともぶつけない *)
let file_name g base =
  let n = pick (fun n -> not (bad_file n || Hashtbl.mem g.all_names n)) base in
  Hashtbl.replace g.file_names n ();
  Hashtbl.replace g.all_names n ();
  n

(* 関数の中の名前。ファイルの水準の名前と、同じ関数の名前とぶつけない *)
let local_name g fc base =
  let n =
    pick (fun n -> not (bad_local n || Hashtbl.mem g.file_names n || Hashtbl.mem fc.locals n)) base
  in
  Hashtbl.replace fc.locals n ();
  Hashtbl.replace g.all_names n ();
  n

let new_fc g ~def ~cdef ~mode ~ind =
  ignore g;
  { buf = Buffer.create 256; ind; locals = Hashtbl.create 16; bounced = false; temps = Hashtbl.create 16; tys = Hashtbl.create 16; consumed = S.empty; mode; def; cdef }

(* ---- 型の名前 ----
   どれも pn_val の別名(typedef。Int や List は pn.h に、宣言した和は、その構成子の enum の隣に書く)。型の検査(ccheck.ml)が決めた型を、読み手のための札として書く。
   型変数や、下のレーンの並びのように 1 つの名前で言えないものは pn_val のまま *)

let base_types = [ "Int"; "Str"; "Char"; "Float"; "Byte"; "Int8"; "Int16"; "Int32"; "Int64"; "UInt8"; "UInt16"; "UInt32"; "UInt64" ]

(* 名前の付いた束(type Cursor := (last: Int | rest: Token* ))と同じ形か。成分の名前も同じで、型変数を含まないこと *)
let rec same_shape a b =
  match Types.prune a, Types.prune b with
  | TCon (n, xs), TCon (m, ys) -> n = m && List.length xs = List.length ys && List.for_all2 same_shape xs ys
  | TList a, TList b -> same_shape a b
  | TFun (a, b), TFun (c, d) | TSum (a, b), TSum (c, d) -> same_shape a c && same_shape b d
  | TTup xs, TTup ys when List.length xs = List.length ys ->
      List.for_all2 (fun (n, a) (m, b) -> n = m && same_shape a b) xs ys
  | TLane xs, TLane ys -> List.length xs = List.length ys && List.for_all2 same_shape xs ys
  | _ -> false

(* 束 t に付いている、ただ 1 つの別名。名前のない成分だけの束は、どの (Int | Int) も同じになるので、別名で呼ばない *)
let bundle_alias t =
  let labelled = match Types.prune t with TTup l -> List.exists (fun (n, _) -> n <> None) l | _ -> false in
  if not labelled then None
  else
    match Hashtbl.fold (fun n (ps, b) acc -> if ps = [] && same_shape b t then n :: acc else acc) Types.aliases [] with
    | [ n ] -> Some n
    | _ -> None

let type_key (t : Types.ty) =
  match Types.prune t with
  | TCon (n, _) when List.mem n base_types || List.mem n (Prelude.sums ()) -> n
  | TList _ -> "List"
  | TTup [] -> "Unit"
  | TTup _ as t -> (match bundle_alias t with Some n -> n | None -> "Bundle")
  | TFun _ -> "Fun"
  | TSum _ -> (match Prelude.sums () with s :: _ -> s | [] -> "")
  | TCon _ | TLane _ | TGen _ | TVar _ -> ""

(* 型の名前を使う(typedef を書く) *)
let use_type g cty =
  if not (List.mem cty g.used_types) then g.used_types <- cty :: g.used_types;
  Array.iteri (fun i (s : sum) -> if s.cn = cty && not (List.mem (i + 1) g.used_sums) then g.used_sums <- (i + 1) :: g.used_sums) g.sums;
  cty

let named_type g key = match Hashtbl.find_opt g.type_names key with Some c -> c | None -> any
let local_type g fc x = match Hashtbl.find_opt g.local_types (fc.def, x) with Some c -> c | None -> any

(* 関数の中の変数。型を覚えておく *)
let new_local g fc ?(ty = any) base =
  let n = local_name g fc base in
  Hashtbl.replace fc.tys n ty;
  Hashtbl.remove fc.temps n;
  fc.consumed <- S.remove n fc.consumed; (* 終わった枝の中の、同じ名前の変数のことは忘れる *)
  n

(* 変数の宣言の頭: "Int n" *)
let declare g fc n =
  use_type g (match Hashtbl.find_opt fc.tys n with Some t -> t | None -> any) ^ " " ^ n

(* いくつかの変数を、型ごとにまとめて宣言する: "Env g, e; Int d;" *)
let declare_all g fc names =
  let ty n = match Hashtbl.find_opt fc.tys n with Some t -> t | None -> any in
  let tys = List.fold_left (fun acc n -> if List.mem (ty n) acc then acc else acc @ [ ty n ]) [] names in
  String.concat " "
    (List.map (fun t -> Printf.sprintf "%s %s;" (use_type g t) (String.concat ", " (List.filter (fun n -> ty n = t) names))) tys)

(* ---- 和 ---- *)

let sum_of g id =
  if not (List.mem id g.used_sums) then g.used_sums <- id :: g.used_sums;
  g.sums.(id - 1)
let ctor_name (s : sum) tag = List.assoc tag s.ctors

(* 構成子の C の名前: 色_Red。最初の和(標準の二択)だけは、pn.h が決めた Up と Down で書く(表示や、上に並べる sara と同じ字)。
   作るときも分けるときも、この 1 つの名前を使う *)
let label g id tag = if id = sum1 then if tag = tag1 then "Up" else "Down" else let s = sum_of g id in s.cn ^ "_" ^ ctor_name s tag

(* ---- 定数 ----
   小さい Int と Char は、即値なので、使うところにそのまま書く(どの大きさのポインタでも箱にならない範囲)。
   大きな数と文字列は、起動時に一度だけ作る不滅の値にして、値から名前を付ける(str_赤、str_1、int_big …) *)

let c_char c =
  if c = 0x27 then "U'\\''"
  else if c = 0x5C then "U'\\\\'"
  else if c = 0x0A then "U'\\n'"
  else if c = 0x09 then "U'\\t'"
  else
    let b = Buffer.create 4 in
    Buffer.add_utf_8_uchar b (Uchar.of_int c);
    let s = c_string (Buffer.contents b) in
    let s = String.sub s 1 (String.length s - 2) in
    (* エスケープになる字(制御文字、見えない書式文字)は番号で *)
    let blank = c = 0xA0 || c = 0x1680 || (c >= 0x2000 && c <= 0x200A) || c = 0x202F || c = 0x205F || c = 0x3000 in
    if blank then Printf.sprintf "0x%X" c (* 見えない空白 *)
    else if s = Buffer.contents b || s = "\\\"" then "U'" ^ Buffer.contents b ^ "'" else Printf.sprintf "0x%X" c

(* 1 字から 3 字の記号の読み *)
let symbol_name s =
  let name = function
    | '(' -> "lparen" | ')' -> "rparen" | '[' -> "lbracket" | ']' -> "rbracket" | '{' -> "lbrace" | '}' -> "rbrace"
    | '<' -> "lt" | '>' -> "gt" | '=' -> "eq" | '+' -> "plus" | '-' -> "minus" | '*' -> "star" | '/' -> "slash"
    | '%' -> "percent" | '|' -> "bar" | '&' -> "amp" | '!' -> "bang" | '?' -> "question" | '.' -> "dot" | ',' -> "comma"
    | ':' -> "colon" | ';' -> "semi" | '"' -> "quote" | '\'' -> "apos" | '\\' -> "backslash" | '#' -> "hash" | '@' -> "at"
    | '^' -> "caret" | '~' -> "tilde" | '$' -> "dollar" | '`' -> "backquote" | ' ' -> "space" | '\n' -> "newline" | '\t' -> "tab"
    | '_' -> "underscore" | _ -> ""
  in
  let parts = List.map name (List.of_seq (String.to_seq s)) in
  if s <> "" && String.length s <= 3 && List.for_all (fun p -> p <> "") parts then Some (String.concat "_" parts) else None

let const g c : v =
  let static ty code =
    Hashtbl.replace g.statics code ();
    atom ~ty:(named_type g ty) code
  in
  let global ?text ty key base init =
    let name =
      match Hashtbl.find_opt g.consts key with
      | Some name -> name
      | None ->
          let name = file_name g (base ()) in
          Hashtbl.add g.consts key name;
          (* 名前から中身がわかる(空白を _ にしただけ、記号の読み)なら、書かなくてよい *)
          let plain t =
            let w = String.map (function ' ' -> '_' | ch -> ch) t in
            name = "str_" ^ w || t = "" || Option.map (( ^ ) "str_") (symbol_name t) = Some name
          in
          let text = match text with Some t when not (plain t) -> Some (c_string t) | _ -> None in
          g.consts_made <- { ctype = named_type g ty; cvar = name; init; text; first = g.now } :: g.consts_made;
          name
    in
    static ty name
  in
  match c with
  | Int n -> (
      match Bigint.to_int64_opt n with
      | Some v when Int64.compare (Int64.abs v) 0x1000_0000L < 0 -> static "Int" (Printf.sprintf "pn_int(%Ld)" v)
      | v ->
          (* int64_t に入らない数は、10 進の文字列から大きな数を作る。名前は長くなりすぎないよう int_big *)
          let digits = Bigint.to_string (if Bigint.sign n < 0 then Bigint.neg n else n) in
          let base () =
            if String.length digits > 19 then "int_big" else if Bigint.sign n < 0 then "int_neg" ^ digits else "int_" ^ digits
          in
          global "Int" ("i" ^ Bigint.to_string n) base
            (match v with
             | Some v -> Printf.sprintf "pn_const_int(%s)" (c_int v)
             | None -> Printf.sprintf "pn_const_big(%s)" (c_string (Bigint.to_string n))))
  | Char c -> static "Char" (Printf.sprintf "pn_char(%s)" (c_char c))
  | Str s ->
      (* 名前から中身がわかるようにする: 記号だけなら、その読み(str_lparen)。字があれば、名前にならない字を _ にして使う。
         長いものは、はじめの 14 字まで。記号ばかりのものは番号。名前から中身が決まらなければ、宣言の隣に書く *)
      let base () =
        match symbol_name s with
        | Some n -> "str_" ^ n
        | None ->
            let b = Buffer.create 32 and i = ref 0 and letters = ref 0 and cut = ref None in
            while !i < String.length s do
              let d = String.get_utf_8_uchar s !i in
              let len = Uchar.utf_decode_length d in
              let ch = String.sub s !i len in
              if Uchar.utf_decode_is_valid d && ident_ok ("x" ^ ch) && ch <> "_" then begin
                incr letters;
                Buffer.add_string b ch;
                if !letters = 14 then cut := Some (Buffer.contents b)
              end
              else if Buffer.length b > 0 && Buffer.nth b (Buffer.length b - 1) <> '_' then Buffer.add_char b '_';
              i := !i + len
            done;
            let w = Buffer.contents b in
            let w = if String.ends_with ~suffix:"_" w then String.sub w 0 (String.length w - 1) else w in
            if s = "" then "str_empty"
            else if !letters > 0 && String.length w * 2 >= String.length s && not (String.for_all (fun c -> c >= '0' && c <= '9') w)
            then "str_" ^ (match !cut with Some c when !letters > 24 -> c | _ -> w)
            else begin
              g.strs <- g.strs + 1;
              Printf.sprintf "str_%d" g.strs
            end
      in
      global ~text:s "Str" ("s" ^ s) base (Printf.sprintf "pn_const_str(%s)" (c_string s))


(* ---- 式の材料 ---- *)

let lookup g env x =
  match M.find_opt x env.vars with
  | Some c -> c
  | None -> (
      match List.assoc_opt x g.globals with
      | Some c -> c
      | None -> error ("未定義の名前: " ^ x))

(* 式 e を、あとで more の名前も使うとして作る *)
let later env more = { env with after = S.union more env.after }

let fv_list xs = List.fold_left (fun s e -> S.union s (fv e)) S.empty xs

let arms_fv arms = List.fold_left (fun acc (a : arm) -> S.union acc (S.remove a.bind (fv a.body))) S.empty arms

let prim_fn p = "pn_" ^ prim_name p

let prim_type g = function
  | Add | Sub | Mul | Div | Mod | CodePoint | LenBytes -> named_type g "Int"
  | Concat | ToStr -> named_type g "Str"
  | Cons -> named_type g "List"

(* 名前の並びを、100 字くらいで折り返す *)
let wrap ~indent names =
  let b = Buffer.create 256 and col = ref indent in
  List.iteri
    (fun i n ->
      if i > 0 then Buffer.add_string b ",";
      if i > 0 && !col + String.length n > 100 then begin
        Buffer.add_string b ("\n" ^ String.make indent ' ');
        col := indent
      end
      else if i > 0 then Buffer.add_char b ' ';
      col := !col + String.length n + 2;
      Buffer.add_string b n)
    names;
  Buffer.contents b

(* 並べた引数で呼ぶ形: pn_tuple(a, b)。多すぎて数えられないとき(PN_COUNT は 16 まで)は、数を書く形 *)
let max_count = 16

let spread fc name ?(first = []) (codes : string list) =
  let n = List.length codes in
  let join xs =
    let one = String.concat ", " xs in
    if List.length xs < 2 || String.length one <= 90 then one
    else begin
      (* 長い並びは、行を分ける。短いものだけの並び(数のリストなど)は、1 行に詰めて折り返す *)
      let indent = (fc.ind + 2) * 2 in
      let nl = "\n" ^ String.make indent ' ' in
      nl ^ if List.for_all (fun x -> String.length x <= 24) xs then wrap ~indent xs else String.concat ("," ^ nl) xs
    end
  in
  if n <= max_count then Printf.sprintf "%s(%s)" name (join (first @ codes))
  else Printf.sprintf "%s_n(%s)" name (String.concat ", " (first @ [ string_of_int n; "(pn_val[]){" ^ join codes ^ "}" ]))

let codes vs = List.map (fun v -> v.code) vs

(* 定義 c を、いまの所から使えるようにする。同じ組の、まだ書いていない定義なら、先に宣言が要る
   (自分の中で自分を呼ぶなら要らない) *)
let use_fn g fc ?given c (f : fn) =
  Option.iter (fun n -> f.given <- Some (match f.given with Some m -> min m n | None -> n)) given;
  if f.group = g.now then
    if given <> None then f.early_value <- true
    else match fc.mode with Def (self, _) when self = c -> () | _ -> f.early <- true

(* 名前を使う。不滅の値はそのまま、持っていてあとで使わないなら移す、それ以外は dup *)
let use_var g fc env x =
  let c = lookup g env x in
  let ty =
    match Hashtbl.find_opt fc.tys c with
    | Some t when M.mem x env.vars -> t
    | _ -> (match Hashtbl.find_opt g.local_types (x, "") with Some t when not (M.mem x env.vars) -> t | _ -> any)
  in
  match if M.mem x env.vars then None else Hashtbl.find_opt g.fns c with
  | Some f ->
      use_fn g fc ~given:0 c f;
      let code = "&" ^ c ^ "_value" in
      Hashtbl.replace g.statics code ();
      atom ~ty code
  | None ->
      if Hashtbl.mem g.statics c then atom ~ty c
      else if (not (S.mem x env.after)) && List.mem c env.owned && not (S.mem c fc.consumed) then begin
        fc.consumed <- S.add c fc.consumed;
        { (atom ~ty c) with moves = S.singleton c }
      end
      else { (atom ~ty ("pn_dup(" ^ c ^ ")")) with reads = S.singleton c; dup_of = Some c }

(* 値をいま評価して、一時変数に入れる *)
let materialize ?base g fc v =
  let n = new_local g fc ~ty:v.ty (match base with Some b -> b | None -> v.hint) in
  if base = None then Hashtbl.replace fc.temps n ();
  emit fc "%s = %s;" (declare g fc n) v.code;
  { (atom ~ty:v.ty n) with fresh = true }

(* 受け取らない成分。何を捨てたのかがわかるよう、名前を添える *)
let skipped x = match mangle x with "unused" | "v" -> "nullptr" | n -> "nullptr /* " ^ n ^ " */"

(* 値を読むための C の変数と、それを読み終えたら drop するか。
   移した変数や一時変数はそのまま使って最後に捨てる。pn_dup(x) なら、dup せずに x を借りて読む *)
let is_name v = v.fresh || (S.cardinal v.moves = 1 && S.mem v.code v.moves)

let read_base g fc v =
  if is_name v then (v.code, true)
  else match v.dup_of with Some c -> (c, false) | None -> ((materialize g fc v).code, true)

(* 値を所有する C の変数(関数に渡して手放すため) *)
let own_base g fc v = if is_name v then v.code else (materialize g fc v).code

(* env' で増えた、まだ持っている変数(このスコープの終わりで drop する) *)
let new_owned fc env env' =
  List.filter (fun c -> (not (List.mem c env.owned)) && not (S.mem c fc.consumed)) env'.owned

let drops fc cs = List.iter (fun c -> emit fc "pn_drop(%s);" c) cs

(* 捨てる前に、捨てる変数を読む値を評価しておく *)
let settle g fc (to_drop : string list) v =
  if List.exists (fun c -> S.mem c v.reads) to_drop then materialize g fc v else v

(* 評価すると失敗しうる式か(呼び出し、算術、射影、分岐)。関数を作るだけなら失敗しない *)
let rec may_fail = function
  | Var _ | Const _ | Lam _ -> false
  | Tuple xs | List xs -> List.exists may_fail xs
  | Inject (_, _, p) -> may_fail p
  | Let (_, v, k) -> may_fail v || may_fail k
  | Open _ | App _ | Prim _ | Proj _ | Switch _ | Guard _ -> true

(* s の中に、名前 n が C の名前として出てくるか *)
let mentions s n =
  let ln = String.length n and ls = String.length s in
  let part c = c >= '\x80' || c = '_' || (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') in
  let rec go i =
    i + ln <= ls
    && ((String.sub s i ln = n && (i = 0 || not (part s.[i - 1])) && (i + ln = ls || not (part s.[i + ln]))) || go (i + 1))
  in
  go 0

(* いま書いているまとまりの中の文「型 x = 式;」を探す: (前の行、式、後の行) *)
let find_decl fc x =
  let head = String.make (fc.ind * 2) ' ' ^ (match Hashtbl.find_opt fc.tys x with Some t -> t | None -> any) ^ " " ^ x ^ " = " in
  let rec go before = function
    | [] -> None
    | l :: after when starts head l && String.ends_with ~suffix:";" l ->
        let h = String.length head in
        Some (List.rev before, String.sub l h (String.length l - h - 1), after)
    | l :: rest -> go (l :: before) rest
  in
  go [] (lines (Buffer.contents fc.buf))

let rewrite fc ls =
  Buffer.clear fc.buf;
  List.iter (fun l -> Buffer.add_string fc.buf (l ^ "\n")) ls

(* s の中の名前 n を code に取り替える。1 度だけ出てくるときだけ *)
let replace_once s n code =
  let ln = String.length n and ls = String.length s in
  let rec at i = if i + ln > ls then None else if String.sub s i ln = n && mentions (String.sub s (max 0 (i - 1)) (min ls (i + ln + 1) - max 0 (i - 1))) n then Some i else at (i + 1) in
  match at 0 with
  | None -> None
  | Some i ->
      let before = String.sub s 0 i and after = String.sub s (i + ln) (ls - i - ln) in
      if mentions after n then None else Some (before ^ code ^ after)

(* 読む幅。日本語の字は 2 つ分 *)
let width s =
  let w = ref 0 and i = ref 0 in
  while !i < String.length s do
    let d = String.get_utf_8_uchar s !i in
    let len = Uchar.utf_decode_length d in
    w := !w + if len >= 3 then 2 else 1;
    i := !i + len
  done;
  !w

(* 文 stmt を書く。すぐ上の文が、コンパイラが付けた名前に値を入れるだけのもの(List x = map(f, in);)で、
   stmt がそれを 1 度だけ使うなら、名前を付けずに中へ書く: return fold_left(z, g, map(f, in));
   safe: stmt のほかの部分が、失敗しうる呼び出しを含まない(書いた順に評価されるように) *)
let emit_inlined fc ~safe stmt =
  let last =
    match List.rev (lines (Buffer.contents fc.buf)) with
    | l :: _ when safe -> (
        (* 「型 名前 = 式;」の名前 *)
        match String.split_on_char ' ' (String.trim l) with _ :: n :: "=" :: _ when Hashtbl.mem fc.temps n -> Some n | _ -> None)
    | _ -> None
  in
  match Option.bind last (fun n -> Option.map (fun d -> (n, d)) (find_decl fc n)) with
  | Some (n, (before, code, [])) -> (
      match replace_once stmt n code with
      | Some s when (fc.ind * 2) + width s <= 100 && not (String.contains s '\n') ->
          rewrite fc before;
          emit fc "%s" s
      | _ -> emit fc "%s" stmt)
  | _ -> emit fc "%s" stmt

(* ---- 定義の呼び出し ---- *)

(* e が、大域の定義に引数を渡す形(f a1 … an、n は f の引数の数まで)なら、その定義と引数 *)
let def_call g bound (e : core) : (string * fn * core list) option =
  let rec flat e acc = match e with App (f, a) -> flat f (a :: acc) | Var x -> Some (x, acc) | _ -> None in
  match flat e [] with
  | Some (x, args) when not (bound x) -> (
      match List.assoc_opt x g.globals with
      | Some c -> (
          match Hashtbl.find_opt g.fns c with
          | Some f when List.length args <= f.arity -> Some (c, f, args)
          | _ -> None)
      | None -> None)
  | _ -> None

(* 答えになるまで呼ぶ。ライブラリでは、スタックの残りを見る pn_call を通す *)
let call_code g fc c (f : fn) args =
  use_fn g fc c f;
  if g.lib then spread fc "pn_call" ~first:[ c ] args
  else
    let call = spread fc c args in
    if f.bounces then "pn_run(" ^ call ^ ")" else call

(* 定義 self(番号 group の組)の本体の、末尾の位置を調べる: (自分への呼び出しがあるか、印を返しうるか)。
   tail_expr と同じ道をたどる *)
let tail_shape g ~self ~group params body =
  let loops = ref false and bounces = ref false in
  let rec go bound e =
    match e with
    | App (Var ("%par_fork" | "%par_join"), _) -> ()
    | App _ -> (
        match def_call g (fun x -> S.mem x bound) e with
        | Some (_, f, args) when List.length args < f.arity -> ()
        | Some (c, _, _) when c = self -> loops := true
        | Some (_, f, _) -> if f.group = group || f.bounces then bounces := true
        | None -> bounces := true)
    | Let (x, _, k) -> go (S.add x bound) k
    | Open (xs, _, k) -> go (S.union (S.of_list xs) bound) k
    | Switch (_, arms, e) ->
        List.iter (fun (a : arm) -> go (S.add a.bind bound) a.body) arms;
        Option.iter (fun f -> go (S.add f.ebind bound) f.ebody) e
    | Guard (arms, e) ->
        List.iter (fun a -> go (S.add a.gbind bound) a.gbody) arms;
        go bound e
    | _ -> ()
  in
  go (S.of_list params) body;
  (!loops, !bounces)

(* ---- 条件ガードの重なり ----
   同じ変数を、たがいに重ならない定数の範囲で聞く腕(x < 0、x = 0、100 < x など)は、2 つ同時に成り立たない。
   そのときは、順に if で聞けば足りる(全部を先に調べて、重なりを確かめなくてよい) *)

type region = Below of Bigint.t | At of string | Point of Bigint.t | Above of Bigint.t

let disjoint_tests g env (arms : garm list) : (string * string) list option =
  let var x = match M.find_opt x env.vars with Some c when not (Hashtbl.mem g.statics c) -> Some c | _ -> None in
  let one a =
    match a.test, a.args with
    | Eq, ([ Var x; Const (Int n) ] | [ Const (Int n); Var x ]) -> Option.map (fun c -> (c, Point n)) (var x)
    | Eq, ([ Var x; Const (Str s) ] | [ Const (Str s); Var x ]) -> Option.map (fun c -> (c, At ("s" ^ s))) (var x)
    | Eq, ([ Var x; Const (Char k) ] | [ Const (Char k); Var x ]) -> Option.map (fun c -> (c, At ("c" ^ string_of_int k))) (var x)
    | Lt, [ Var x; Const (Int n) ] -> Option.map (fun c -> (c, Below n)) (var x)
    | Lt, [ Const (Int n); Var x ] -> Option.map (fun c -> (c, Above n)) (var x)
    | _ -> None
  in
  let apart a b =
    let cmp = Bigint.compare in
    match a, b with
    | At a, At b -> a <> b && a.[0] = b.[0]
    | Point a, Point b -> cmp a b <> 0
    | Point p, Below k | Below k, Point p -> cmp p k >= 0
    | Point p, Above k | Above k, Point p -> cmp p k <= 0
    | Below b, Above a | Above a, Below b -> cmp b (Bigint.add a (Bigint.of_int 2)) < 0 || cmp b a <= 0
                                             || cmp b (Bigint.add a Bigint.one) = 0
    | _ -> false
  in
  let rs = List.map one arms in
  if List.length arms < 2 || List.exists Option.is_none rs then None
  else
    let rs = List.map Option.get rs in
    let c0 = fst (List.hd rs) in
    let rec pairwise = function [] -> true | (_, r) :: tl -> List.for_all (fun (_, r') -> apart r r') tl && pairwise tl in
    if List.for_all (fun (c, _) -> c = c0) rs && pairwise rs then
      Some
        (List.map
           (fun a ->
             let code = function Var _ -> c0 | Const k -> (const g k).code | _ -> assert false in
             (c0, Printf.sprintf "pn_%s(%s)" (test_name a.test) (String.concat ", " (List.map code a.args))))
           arms)
    else None

(* 作ったところが、文 1 つだけか(枝を 1 行に書ける) *)
let one_line (b : Buffer.t) =
  let s = Buffer.contents b in
  match String.index_opt s '\n' with
  | Some i when i = String.length s - 1 -> Some (String.trim s)
  | _ -> None

(* ---- 式 ---- *)

let rec expr g fc env (e : core) : v =
  match e with
  | Var x -> use_var g fc env x
  | Const c -> const g c
  | Let (x, v, k) ->
      let env' = bind g fc env x (fv k) v in
      let r = expr g fc env' k in
      close_scope g fc env env' r
  | App (Var "%par_fork", Lam (x, b)) ->
      (* sara2c --par: レーンを作る(par.ml)。作るだけで、失敗しない。レーンの入れ物 pn_lane は、この関数のスタックに置く *)
      let lane = local_name g fc "lane" in
      emit fc "pn_lane %s;" lane;
      closure ~fork:lane g fc env ~param:x ~body:b
  | App (Var "%par_join", t) ->
      (* レーンの答えを受け取る。レーンのエラーはここで出る *)
      let vt = expr g fc env t in
      combine ~call:true (Printf.sprintf "pn_join(%s)" vt.code) [ vt ]
  | App (f, a) -> (
      match def_call g (fun x -> M.mem x env.vars) e with
      | Some (c, d, args) ->
          let vs = seq g fc env args in
          let n = List.length args in
          if n < d.arity then begin
            (* 引数がまだそろわない: 渡した分だけを持つ関数の値 *)
            use_fn g fc ~given:n c d;
            combine ~call:false ~ty:(named_type g "Fun")
              (spread fc "pn_closure" ~first:[ Printf.sprintf "%s_arg%d" c (n + 1) ] (codes vs)) vs
          end
          else combine ~call:true ~ty:d.ret ~hint:(c ^ "_out") (call_code g fc c d (codes vs)) vs
      | None -> (
          match seq g fc env [ f; a ] with
          | [ vf; va ] ->
              let hint = match f with Var x -> mangle x ^ "_out" | _ -> "tmp" in
              combine ~call:true ~hint (Printf.sprintf "pn_apply(%s, %s)" vf.code va.code) [ vf; va ]
          | _ -> assert false))
  | Tuple [] -> atom ~ty:(named_type g "Unit") "pn_unit" (* () は不滅の 0 個の組を 1 つだけ持つ *)
  | Tuple xs ->
      let vs = seq g fc env xs in
      combine ~call:false ~ty:(named_type g "Bundle") (spread fc "pn_tuple" (codes vs)) vs
  | Inject (s, tag, p) ->
      let ty = (sum_of g s).cn in
      if p = Tuple [] then begin
        let code = Printf.sprintf "pn_new(%s, pn_unit)" (label g s tag) in
        if s = sum1 then Hashtbl.replace g.statics code (); (* Up () と Down () は不滅の値 *)
        atom ~ty code
      end
      else
        let vp = expr g fc env p in
        combine ~call:false ~ty (Printf.sprintf "pn_new(%s, %s)" (label g s tag) vp.code) [ vp ]
  | Proj (i, tup) ->
      let vt = expr g fc env tup in
      combine ~call:true (Printf.sprintf "pn_proj(%s, %d)" vt.code i) [ vt ]
  | Open (xs, t, k) ->
      let env' = open_tuple g fc env xs t k in
      let r = expr g fc env' k in
      close_scope g fc env env' r
  | Prim (p, ([ _; _ ] as args)) -> (
      match seq g fc env args with
      | [ va; vb ] ->
          combine ~call:true ~ty:(prim_type g p) (Printf.sprintf "%s(%s, %s)" (prim_fn p) va.code vb.code) [ va; vb ]
      | _ -> assert false)
  | Prim ((Concat | CodePoint | LenBytes | ToStr) as p, [ a ]) ->
      let va = expr g fc env a in
      combine ~call:true ~ty:(prim_type g p) (Printf.sprintf "%s(%s)" (prim_fn p) va.code) [ va ]
  | Prim (p, _) -> error ("演算の引数の数が合いません: " ^ prim_name p)
  | Lam (x, b) -> closure g fc env ~param:x ~body:b
  | Switch _ | Guard _ ->
      let r = new_local g fc "r" in
      branch g fc env ~res:(Some r) e;
      { (atom r) with fresh = true }
  | List [] -> atom ~ty:(named_type g "List") "pn_nil" (* 空のリストは不滅の 1 つ *)
  | List xs ->
      let vs = seq g fc env xs in
      combine ~call:false ~ty:(named_type g "List") (spread fc "pn_list" (codes vs)) vs

(* Let や Open のスコープを閉じる。r を評価してから、このスコープで持った変数を捨てる *)
and close_scope g fc env env' r =
  let to_drop = new_owned fc env env' in
  let r = settle g fc to_drop r in
  drops fc to_drop;
  r

(* x に値を結ぶ。kfv は続きで使う名前 *)
and bind g fc env x kfv value =
  let env_v = later env (S.remove x kfv) in
  match value with
  | Switch _ | Guard _ ->
      let n = new_local g fc ~ty:(local_type g fc x) (mangle x) in
      branch g fc env_v ~res:(Some n) value;
      { env with vars = M.add x n env.vars; owned = n :: env.owned }
  | _ ->
      let v = expr g fc env_v value in
      if S.cardinal v.moves = 1 && S.mem v.code v.moves then begin
        (* 移す変数をそのまま新しい名前で呼ぶ(持ち主は変わらない) *)
        fc.consumed <- S.remove v.code fc.consumed;
        { env with vars = M.add x v.code env.vars }
      end
      else if Hashtbl.mem g.statics v.code then { env with vars = M.add x v.code env.vars }
      else if v.fresh then { env with vars = M.add x v.code env.vars; owned = v.code :: env.owned }
      else if not (S.mem x kfv) then begin
        (* 使わない値も、失敗しうるので作ってから捨てる *)
        emit fc "pn_drop(%s);" v.code;
        env
      end
      else begin
        let ty = match local_type g fc x with t when t <> any -> t | _ -> v.ty in
        let n = new_local g fc ~ty (mangle x) in
        if starts "%" x then Hashtbl.replace fc.temps n ();
        emit fc "%s = %s;" (declare g fc n) v.code;
        { env with vars = M.add x n env.vars; owned = n :: env.owned }
      end

and seq g fc env es =
  let settle_pending pred pending =
    (* pending は逆順。書いた順に評価する *)
    List.rev (List.map (fun p -> if pred p then materialize g fc p else p) (List.rev pending))
  in
  let rec go pending = function
    | [] -> List.rev pending
    | e :: rest ->
        let env' = later env (fv_list rest) in
        let saved = fc.buf and before = fc.consumed in
        let sub = Buffer.create 64 in
        fc.buf <- sub;
        let v = expr g fc env' e in
        fc.buf <- saved;
        let pending =
          if Buffer.length sub > 0 then begin
            let newly = S.diff fc.consumed before in
            let p = settle_pending (fun p -> p.call || not (S.is_empty (S.inter p.reads newly))) pending in
            Buffer.add_buffer fc.buf sub;
            p
          end
          else pending
        in
        let pending =
          settle_pending (fun p -> (v.call && p.call) || not (S.is_empty (S.inter p.reads v.moves))) pending
        in
        go (v :: pending) rest
  in
  go [] es

(* 束を開いて、続きで使う成分を 1 つずつ名前に持つ(数が違えば実行時に止まる) *)
and open_tuple g fc env xs t k =
  let kfv = fv k in
  open_into g fc env xs kfv (expr g fc (later env (S.diff kfv (S.of_list xs))) t).code

(* 束を作る C の式 code を開いて、使う成分(kfv にあるもの)を名前に入れる *)
and open_into g fc env xs kfv code =
  (* すぐ上の文で、コンパイラの名前に入れただけの束なら、名前を付けずに開く *)
  let code =
    match if Hashtbl.mem fc.temps code then find_decl fc code else None with
    | Some (before, c, []) ->
        rewrite fc before;
        c
    | _ -> code
  in
  let names =
    List.map (fun x -> if S.mem x kfv then Some (x, new_local g fc ~ty:(local_type g fc x) (mangle x)) else None) xs
  in
  let used = List.filter_map Fun.id names in
  if used <> [] then emit fc "%s" (declare_all g fc (List.map snd used));
  (* 使わない成分には、何を捨てたのかがわかるよう、名前を添える *)
  let outs =
    List.map2
      (fun x -> function
        | Some (_, n) -> "&" ^ n
        | None -> skipped x)
      xs names
  in
  (if List.length xs <= max_count then emit fc "pn_open(%s);" (String.concat ", " (code :: outs))
   else emit fc "pn_open_n(%s, %d, (pn_val *[]){ %s });" code (List.length xs) (String.concat ", " outs));
  {
    env with
    vars = List.fold_left (fun m (x, n) -> M.add x n m) env.vars used;
    owned = List.rev_append (List.map snd used) env.owned;
  }

(* 関数の末尾で値を返す。持っている変数を捨ててから return *)
and ret g fc env v =
  let to_drop = List.filter (fun c -> not (S.mem c fc.consumed)) env.owned in
  let v = settle g fc to_drop v in
  drops fc to_drop;
  (* すぐ上の文で名前に入れただけの値なら、名前を付けずに返す *)
  match if is_name v then find_decl fc v.code else None with
  | Some (before, code, []) ->
      rewrite fc before;
      emit fc "return %s;" code
  | _ -> emit_inlined fc ~safe:(not v.call) (Printf.sprintf "return %s;" v.code)

(* 関数の末尾の呼び出し。持っている変数は、呼ぶより前に捨てる
   (呼び出しのあいだ持っていると、共有に見えてリストを写すことになる) *)
and ret_call g fc env vs code =
  let to_drop = List.filter (fun c -> not (S.mem c fc.consumed)) env.owned in
  let vs = List.map (settle g fc to_drop) vs in
  drops fc to_drop;
  emit_inlined fc ~safe:(not (List.exists (fun v -> v.call) vs)) (Printf.sprintf "return %s;" (code (codes vs)))

(* 自分への末尾呼び出し: 引数を書き換えて、for (;;) の先頭に戻る。
   まだ使う引数を上書きしないよう、あとの引数の式が読むものは、いったん別の名前に入れる *)
and loop_back g fc env (params : string list) args =
  let rec go pending ps args =
    match ps, args with
    | [], [] -> List.rev pending
    | p :: ps, a :: rest ->
        let rest_fv = fv_list rest in
        let v = expr g fc (later env rest_fv) a in
        if v.code = p && S.mem p v.moves then go pending ps rest (* そのまま渡す引数 *)
        else begin
          let still = S.exists (fun x -> M.find_opt x env.vars = Some p) rest_fv in
          let ty = match Hashtbl.find_opt fc.tys p with Some t -> t | None -> any in
          if still then go ((p, (materialize ~base:p g fc { v with ty }).code) :: pending) ps rest
          else begin
            (* 古い値がまだ残っていれば捨てる。いま作った値が読むなら、作ってから *)
            let v =
              if S.mem p fc.consumed then v
              else begin
                let v = if S.mem p v.reads then materialize ~base:p g fc { v with ty } else v in
                emit fc "pn_drop(%s);" p;
                fc.consumed <- S.add p fc.consumed;
                v
              end
            in
            (* 「Int x = 式; … n = x;」は、間の文が n も x も見ないなら、はじめから「n = 式;」と書く *)
            (match if is_name v then find_decl fc v.code else None with
             | Some (before, code, after)
               when S.mem p fc.consumed && not (List.exists (fun l -> mentions l p || mentions l v.code) after) ->
                 rewrite fc (before @ (String.make (fc.ind * 2) ' ' ^ p ^ " = " ^ code ^ ";") :: after)
             | _ -> emit fc "%s = %s;" p v.code);
            go pending ps rest
          end
        end
    | _ -> assert false
  in
  let pending = go [] params args in
  drops fc (List.filter (fun c -> not (S.mem c fc.consumed)) env.owned);
  List.iter (fun (p, t) -> emit fc "%s = %s;" p t) pending;
  emit fc "continue;"

(* 関数の末尾の位置。どの道も return か continue で終わる *)
and tail_expr g fc env (e : core) : unit =
  match e with
  | App (Var ("%par_fork" | "%par_join"), _) -> ret g fc env (expr g fc env e)
  | App (f, a) -> (
      match def_call g (fun x -> M.mem x env.vars) e, fc.mode with
      | Some (_, d, args), _ when List.length args < d.arity -> ret g fc env (expr g fc env e)
      | Some (c, _, args), Def (self, params) when c = self -> loop_back g fc env params args
      | Some (c, d, args), (Def _ | Closure) ->
          use_fn g fc c d;
          if d.bounces then fc.bounced <- true;
          let vs = seq g fc env args in
          let same_group = match fc.mode with Def _ -> d.group = g.now | _ -> false in
          ret_call g fc env vs (fun cs -> if same_group then spread fc "pn_tail" ~first:[ c ] cs else spread fc c cs)
      | Some (c, d, args), Value ->
          let vs = seq g fc env args in
          ret_call g fc env vs (call_code g fc c d)
      | None, _ ->
          let vs = seq g fc env [ f; a ] in
          if fc.mode <> Value then fc.bounced <- true;
          ret_call g fc env vs (spread fc (if fc.mode = Value then "pn_apply" else "pn_tailcall")))
  | Let (x, v, k) -> tail_expr g fc (bind g fc env x (fv k) v) k
  | Open (xs, t, k) -> tail_expr g fc (open_tuple g fc env xs t k) k
  | Switch _ | Guard _ -> branch g fc env ~res:None e
  | _ -> ret g fc env (expr g fc env e)

(* 枝の中身を書き終える。末尾なら return、そうでなければ r に入れて、枝で持った変数を捨てる *)
and finish g fc env env' ~res body =
  match res with
  | None -> tail_expr g fc env' body
  | Some r ->
      let v = expr g fc env' body in
      emit fc "%s = %s;" r v.code;
      drops fc (new_owned fc env env')

(* 枝を 1 つずつ別のバッファーに作る(d は字下げの深さの差)。
   どの枝も、分かれる前に持っていた変数から始める。末尾でない分岐では、
   ある枝で移した外の変数を、移さなかった枝の終わりで捨てて、合流したあとをそろえる *)
and gen_arms _g fc env ~res (bodies : (int * (unit -> unit)) list) : Buffer.t list =
  let c0 = fc.consumed and saved = fc.buf and ind0 = fc.ind and l0 = fc.locals in
  let outs =
    List.map
      (fun (d, f) ->
        fc.consumed <- c0;
        (* となりの枝とは別の { } なので、同じ名前を使ってよい *)
        if List.length bodies > 1 then fc.locals <- Hashtbl.copy l0;
        fc.buf <- Buffer.create 256;
        fc.ind <- ind0 + d;
        f ();
        (fc.buf, fc.consumed, d))
      bodies
  in
  (match res with
   | Some _ ->
       let union = List.fold_left (fun acc (_, c, _) -> S.union acc c) c0 outs in
       let outer = List.filter (fun c -> S.mem c union && not (S.mem c c0)) env.owned in
       List.iter
         (fun (b, c, d) ->
           fc.buf <- b;
           fc.ind <- ind0 + d;
           drops fc (List.filter (fun x -> not (S.mem x c)) outer))
         outs;
       fc.consumed <- union
   | None -> fc.consumed <- c0);
  if List.length bodies > 1 then fc.locals <- l0;
  fc.buf <- saved;
  fc.ind <- ind0;
  List.map (fun (b, _, _) -> b) outs

and branch g fc env ~res e =
  match e with
  | Switch (s, arms, e) -> switch g fc env ~res s arms e
  | Guard (arms, e) -> guard g fc env ~res arms e
  | _ -> assert false
(* 和を受けて、構成子ごとに枝を分ける。
   標準の二択(Up と Down)の 2 枝なら if / else、それ以外は switch。
   Up / Down の枝は、C でも Up / Down と書く。宣言した和の枝は 色_Red のように書く。
   定数を左に置く(どの行も聞いているのは同じ札だから、Up か Down かを目で拾いやすい)。
   末尾の位置では、どの枝も return するので、最後の枝は else に入れずに続けて書く *)
and switch g fc env ~res s arms e =
  match arms, e with
  | a :: rest, None when List.for_all (fun (b : arm) -> b.sum = a.sum) rest -> switch_general g fc env ~res s arms
  | _ -> switch_mixed g fc env ~res s arms e

(* 枝の本体を書く。中身を(使うなら)名前に持ち、持っている和の値は手放す。take は中身を取り出す C の関数。
   中身の束をすぐ開く Up(h | t) のような枝は、束に名前を付けずに開く *)
and arm_body g fc env ?(take = fun base -> "pn_unwrap(" ^ base ^ ")") base owned ~res (a : arm) =
  let payload = if owned then take base else Printf.sprintf "pn_dup(pn_payload(%s))" base in
  match a.body with
  | Inject (s, t, Var y) when owned && y = a.bind && s = a.sum && t = a.tag ->
      (* 同じ札を付け直すだけの枝(->? の、失敗をそのまま渡すところ)。開けずに、値をそのまま渡す *)
      finish g fc env { env with vars = M.add y base env.vars; owned = base :: env.owned } ~res (Var y)
  | Open (xs, Var y, k) when y = a.bind && not (S.mem y (S.diff (fv k) (S.of_list xs))) ->
      finish g fc env (open_into g fc env xs (fv k) payload) ~res k
  | _ ->
      let env' =
        if S.mem a.bind (fv a.body) then begin
          let n = new_local g fc ~ty:(local_type g fc a.bind) (mangle a.bind) in
          if starts "%" a.bind then Hashtbl.replace fc.temps n ();
          emit fc "%s = %s;" (declare g fc n) payload;
          { env with vars = M.add a.bind n env.vars; owned = n :: env.owned }
        end
        else begin
          if owned then emit fc "pn_drop(%s);" base;
          env
        end
      in
      finish g fc env env' ~res a.body

and declare_res g fc res = match res with Some r -> emit fc "%s;" (declare g fc r) | None -> ()

and add_lines fc (b : Buffer.t) = Buffer.add_buffer fc.buf b

(* 条件つきの枝を書く。conds は枝ごとの C の条件、bs は枝の中身(最後の 1 つは else)。
   末尾なら、どの枝も return するので、else を使わずに if を並べる *)
and if_chain fc ~res conds bs =
  let tail = res = None in
  List.iteri
    (fun i c ->
      if tail then emit fc "if (%s) {" c else emit fc "%s (%s) {" (if i = 0 then "if" else "} else if") c;
      add_lines fc (List.nth bs i);
      if tail then emit fc "}")
    conds;
  let last = List.nth bs (List.length conds) in
  if conds = [] || tail then add_lines fc last
  else begin
    if Buffer.length last > 0 then emit fc "} else {";
    add_lines fc last;
    emit fc "}"
  end

and switch_general g fc env ~res s (arms : arm list) =
  let sum = match arms with a :: _ -> a.sum | [] -> assert false in
  let vs = expr g fc (later env (arms_fv arms)) s in
  let tail = res = None in
  let one_ctor = List.length (sum_of g sum).ctors = 1 in
  (* どの枝も中身を使わず、値をここで手放すなら、番号だけ受け取れば足りる *)
  let only_tag =
    vs.dup_of = None && (not one_ctor) && List.length arms > 1
    && List.for_all (fun (a : arm) -> not (S.mem a.bind (fv a.body))) arms
  in
  let base, owned = if only_tag then ("", false) else read_base g fc vs in
  let tag = if only_tag then Printf.sprintf "pn_tag_drop(%s)" vs.code else Printf.sprintf "pn_tag(%s)" base in
  let body a () = arm_body g fc env base owned ~res a in
  let find t = List.find_opt (fun (a : arm) -> a.tag = t) arms in
  match (sum = sum1, arms, find tag1, find tag2) with
  | _, [ a ], _, _ when one_ctor ->
      (* 構成子が 1 つだけの和(名前の付いた束)は、分けることがない。中身を取り出すだけ *)
      declare_res g fc res;
      arm_body g fc env ~take:(fun base -> Printf.sprintf "pn_unwrap_as(%s, %s)" base (label g sum a.tag)) base owned ~res a
  | true, [ _; _ ], Some u, Some d ->
      let bs = gen_arms g fc env ~res [ (1, body u); ((if tail then 0 else 1), body d) ] in
      declare_res g fc res;
      if_chain fc ~res [ Printf.sprintf "%s == %s" (label g sum1 tag1) tag ] bs
  | _ ->
      let label (a : arm) = label g a.sum a.tag in
      let bs = gen_arms g fc env ~res (List.map (fun a -> (1, body a)) arms) in
      declare_res g fc res;
      emit fc "switch (%s) {" tag;
      List.iter2
        (fun (a : arm) b ->
          match one_line b with
          | Some l -> emit fc "case %s: %s%s" (label a) l (if tail then "" else " break;")
          | None ->
              emit fc "case %s: {" (label a);
              add_lines fc b;
              if not tail then begin
                fc.ind <- fc.ind + 1;
                emit fc "break;";
                fc.ind <- fc.ind - 1
              end;
              emit fc "}")
        arms bs;
      emit fc "default: pn_fail(\"合う枝がありません\");";
      emit fc "}"

(* 別の和の構成子が並ぶ分岐(下のレーンの型を分ける)と、else のある分岐。
   構成子を 1 つずつ聞く。else は、札をはがさず値そのものを受ける *)
and switch_mixed g fc env ~res s arms e =
  let all = Opt.all_arms arms e in
  let vs = expr g fc (later env (arms_fv all)) s in
  let base, owned = read_base g fc vs in
  if arms = [] then emit fc "(void)pn_tag(%s);" base; (* 札のない値なら止まる(腕があれば pn_is が見る) *)
  let tail = res = None in
  let arm_body a () = arm_body g fc env base owned ~res a in
  let else_body () =
    match e with
    | Some f ->
        let env' =
          if not (S.mem f.ebind (fv f.ebody)) then begin
            if owned then emit fc "pn_drop(%s);" base;
            env
          end
          else if owned then { env with vars = M.add f.ebind base env.vars; owned = base :: env.owned }
          else begin
            let n = new_local g fc ~ty:(local_type g fc f.ebind) (mangle f.ebind) in
            emit fc "%s = pn_dup(%s);" (declare g fc n) base;
            { env with vars = M.add f.ebind n env.vars; owned = n :: env.owned }
          end
        in
        finish g fc env env' ~res f.ebody
    | None -> emit fc "pn_fail(\"合う枝がありません\");"
  in
  let bs =
    gen_arms g fc env ~res
      (List.map (fun a -> (1, arm_body a)) arms @ [ ((if tail || arms = [] then 0 else 1), else_body) ])
  in
  declare_res g fc res;
  if_chain fc ~res
    (List.map
       (fun (a : arm) ->
         Printf.sprintf "pn_is(%s, %s)" base (label g a.sum a.tag))
       arms)
    bs

(* テストで腕を 1 本選ぶ。値(Up / Down)は作らずに、C の比較と空かどうかで分ける。
   重ならないとわかっている腕は、順に if で聞く(disjoint_tests)。
   そうでなければ、全部の腕の引数を書いた順に作ってから、テストを全部調べる。2 つ以上成り立てば止まる。
   腕が 1 本なら、テストをそのまま if に書く。
   (:)? の腕は、受けてすぐ (h | t) に開くなら、先頭と残りを直接名前に持つ *)
and guard g fc env ~res (arms : garm list) e =
  let bodies_fv = List.fold_left (fun acc a -> S.union acc (S.remove a.gbind (fv a.gbody))) (fv e) arms in
  let single = match arms with [ _ ] -> true | _ -> false in
  let used a = S.mem a.gbind (fv a.gbody) in
  (* 腕ごとに、成り立つかの C の式と、腕が持つ値:
     (:)? と unconsScalar? は聞いた相手(選ばれたら分ける)、sliceSpan? と fromCodePoint? は
     作った値(成り立たなければ nullptr) *)
  let test_of a vs =
    match a.test, vs with
    | (Eq | Lt), [ va; vb ] ->
        (* 2 つとも、手放さなくてよい値(定数か、あとでも使う名前)なら、借りて比べる *)
        let borrow v = match v.dup_of with Some c -> Some c | None -> if Hashtbl.mem g.statics v.code then Some v.code else None in
        let code =
          match borrow va, borrow vb with
          | Some x, Some y -> Printf.sprintf "pn_%s(%s, %s)" (test_name a.test) x y
          | _ -> Printf.sprintf "pn_%s_drop(%s, %s)" (test_name a.test) va.code vb.code
        in
        (a, code, None)
    | Uncons, [ vx ] ->
        let x = own_base g fc vx in
        (a, Printf.sprintf "pn_list_nonempty(%s)" x, Some x)
    | UnconsScalar, [ vx ] ->
        let x = own_base g fc vx in
        (a, Printf.sprintf "pn_str_nonempty(%s)" x, Some x)
    | SliceSpan, [ vs; vsp ] ->
        let n = new_local g fc ~ty:(named_type g "Str") (if used a then mangle a.gbind else "piece") in
        emit fc "%s = pn_slice_span(%s, %s);" (declare g fc n) vs.code vsp.code;
        (a, n ^ " != nullptr", Some n)
    | FromCodePoint, [ vn ] ->
        let n = new_local g fc ~ty:(named_type g "Char") (if used a then mangle a.gbind else "ch") in
        emit fc "%s = pn_from_code_point(%s);" (declare g fc n) vn.code;
        (a, n ^ " != nullptr", Some n)
    | _ -> error ("テストの引数の数が合いません: " ^ test_name a.test)
  in
  let as_bool i (a, c, tx) =
    let n = local_name g fc (Printf.sprintf "arm%d" (i + 1)) in
    emit fc "bool %s = %s;" n c;
    ((a, c, tx), n)
  in
  let tested, conds =
    match disjoint_tests g env arms with
    | Some cs -> (List.map2 (fun a (_, c) -> (a, c, None)) arms cs, List.map snd cs)
    | None ->
        if single then begin
          let a = List.hd arms in
          let t = test_of a (seq g fc (later env bodies_fv) a.args) in
          let _, c, _ = t in
          ([ t ], [ c ])
        end
        else begin
          let tested =
            if List.for_all (fun a -> not (List.exists may_fail a.args)) (List.tl arms) then begin
              (* 2 本目からの引数が失敗しないなら、腕ごとに引数を作ってすぐ調べる *)
              let rec go i = function
                | [] -> []
                | a :: rest ->
                    let rest_fv = fv_list (List.concat_map (fun a -> a.args) rest) in
                    let t = test_of a (seq g fc (later env (S.union bodies_fv rest_fv)) a.args) in
                    let b = as_bool i t in
                    b :: go (i + 1) rest
              in
              go 0 arms
            end
            else begin
              (* 全部の腕の引数を書いた順に作ってから(呼び出しは先に済ませる)、テストを順に調べる *)
              let vs = seq g fc (later env bodies_fv) (List.concat_map (fun a -> a.args) arms) in
              let vs = List.map (fun v -> if v.call then materialize g fc v else v) vs in
              let rec split arms vs =
                match arms with
                | [] -> []
                | a :: rest ->
                    let n = List.length a.args in
                    (a, List.filteri (fun i _ -> i < n) vs) :: split rest (List.filteri (fun i _ -> i >= n) vs)
              in
              List.mapi as_bool (List.map (fun (a, vs) -> test_of a vs) (split arms vs))
            end
          in
          let tested, names = List.split tested in
          emit fc "pn_one_arm(%s);" (String.concat " + " names);
          (tested, names)
        end
  in
  let tail = res = None in
  (* 選ばれなかった腕の値を捨てる(sliceSpan? の nullptr は捨てない) *)
  let drop_others keep =
    List.iter
      (fun (a, _, tx) ->
        match tx with
        | Some t when Some t <> keep ->
            if a.test = SliceSpan || a.test = FromCodePoint then begin
              if not (single && keep = None) then emit fc "if (%s) pn_drop(%s);" t t
            end
            else emit fc "pn_drop(%s);" t
        | _ -> ())
      tested
  in
  let arm_body (a, _, tx) () =
    drop_others tx;
    match tx with
    | None -> finish g fc env { env with vars = M.add a.gbind "pn_unit" env.vars } ~res a.gbody
    | Some tx when a.test = SliceSpan || a.test = FromCodePoint ->
        finish g fc env { env with vars = M.add a.gbind tx env.vars; owned = tx :: env.owned } ~res a.gbody
    | Some tx when a.test = UnconsScalar ->
        let b = new_local g fc ~ty:(named_type g "Bundle") (mangle a.gbind) in
        emit fc "%s = pn_uncons_scalar(%s);" (declare g fc b) tx;
        finish g fc env { env with vars = M.add a.gbind b env.vars; owned = b :: env.owned } ~res a.gbody
    | Some tx -> (
        match a.gbody with
        | Open ([ h; t ], Var y, k) when y = a.gbind && not (S.mem y (fv k) || S.mem h (fv k) || S.mem t (fv k)) ->
            (* 空でないとわかれば足りる *)
            emit fc "pn_drop(%s);" tx;
            finish g fc env env ~res k
        | Open ([ h; t ], Var y, k) when y = a.gbind && not (S.mem y (fv k) || S.mem h (fv k)) ->
            let vt = new_local g fc ~ty:(local_type g fc t) (mangle t) in
            emit fc "%s;" (declare g fc vt);
            emit fc "pn_uncons(%s, %s, &%s);" tx (skipped h) vt;
            finish g fc env { env with vars = M.add t vt env.vars; owned = vt :: env.owned } ~res k
        | Open ([ h; t ], Var y, k) when y = a.gbind && not (S.mem y (fv k)) ->
            let vh = new_local g fc ~ty:(local_type g fc h) (mangle h) in
            let vt = new_local g fc ~ty:(local_type g fc t) (mangle t) in
            emit fc "%s" (declare_all g fc [ vh; vt ]);
            emit fc "pn_uncons(%s, &%s, &%s);" tx vh vt;
            let env' = { env with vars = M.add t vt (M.add h vh env.vars); owned = vt :: vh :: env.owned } in
            finish g fc env env' ~res k
        | _ ->
            let b = new_local g fc ~ty:(named_type g "Bundle") (mangle a.gbind) in
            emit fc "%s = pn_uncons_pair(%s);" (declare g fc b) tx;
            finish g fc env { env with vars = M.add a.gbind b env.vars; owned = b :: env.owned } ~res a.gbody)
  in
  let else_body () =
    drop_others None;
    finish g fc env env ~res e
  in
  let bs =
    gen_arms g fc env ~res (List.map (fun t -> (1, arm_body t)) tested @ [ ((if tail then 0 else 1), else_body) ])
  in
  declare_res g fc res;
  if_chain fc ~res conds bs

(* 名前のない関数を C の関数に切り出して、使う名前を捕まえたクロージャを作る。
   定義(大域の名前)は捕まえず、C の関数か大域変数としてそのまま使う。
   中の関数は外の関数より先に書くので、前方宣言は要らない *)
and closure ?fork g fc env ~param ~body : v =
  let free = S.remove param (fv body) in
  S.iter
    (fun x -> if not (M.mem x env.vars) && not (List.mem_assoc x g.globals) then error ("未定義の名前: " ^ x))
    free;
  let caps = List.filter (fun x -> M.mem x env.vars) (S.elements free) in
  (* 不滅の値(定数の別名など)は捕まえず、中でもそのまま書く *)
  let known, caps = List.partition (fun x -> Hashtbl.mem g.statics (M.find x env.vars)) caps in
  let fname =
    let ok n = not (bad_file n || Hashtbl.mem g.all_names n) in
    let n = pick (fun n -> ok n && ok (n ^ "_value")) (fc.cdef ^ if fork = None then "_lambda" else "_lane") in
    List.iter (fun n -> ignore (file_name g n)) [ n; n ^ "_value" ];
    n
  in
  let fc2 = new_fc g ~def:fc.def ~cdef:fc.cdef ~mode:Closure ~ind:1 in
  let a = new_local g fc2 ~ty:(local_type g fc param) (mangle param) in
  (* 捕まえた名前は、入口で pn_take して自分のものにする(関数が共有されていなければ移す) *)
  let taken =
    List.mapi
      (fun i x ->
        let ty = match Hashtbl.find_opt fc.tys (M.find x env.vars) with Some t -> t | None -> any in
        let c = new_local g fc2 ~ty (mangle x) in
        emit fc2 "%s = pn_take(self, %d);" (declare g fc2 c) i;
        (x, c))
      caps
  in
  let vars = List.fold_left (fun m x -> M.add x (M.find x env.vars) m) M.empty known in
  let vars = List.fold_left (fun m (x, c) -> M.add x c m) vars taken in
  let vars = M.add param a vars in
  tail_expr g fc2 { vars; owned = a :: List.rev_map snd taken; after = S.empty } body;
  Buffer.add_string g.out
    (Printf.sprintf "static %s %s(pn_obj *%s, %s) {\n" (if fc2.bounced then "pn_bounce" else "pn_val") fname (if caps = [] then "" else "self") (declare g fc2 a));
  Buffer.add_buffer g.out fc2.buf;
  (* 何も捕まえない関数は、1 つだけある不滅の値にする(使うたびに作らない) *)
  let still = caps = [] && fork = None in
  Buffer.add_string g.out (if still then Printf.sprintf "}\nstatic pn_obj %s_value = PN_FUN_VALUE(%s);\n\n" fname fname else "}\n\n");
  if still then begin
    let code = "&" ^ fname ^ "_value" in
    Hashtbl.replace g.statics code ();
    atom ~ty:(named_type g "Fun") code
  end
  else
  (* あとで使わない名前は、クロージャへ移す *)
  let vs = List.map (use_var g fc env) caps in
  (* --par のレーンは、クロージャを作らずに、関数と捕まえる値をレーンの入れ物に置く *)
  let name, first = match fork with None -> ("pn_closure", [ fname ]) | Some lane -> ("pn_fork", [ "&" ^ lane; fname ]) in
  combine ~call:false ~ty:(if fork = None then named_type g "Fun" else any) (spread fc name ~first (codes vs)) vs

(* ---- 定義 ---- *)

(* 引数の名前と、その内側。C の関数の引数は PN_MAX_ARGS 個まで(残りは、関数を返す関数になる) *)
let max_args = 8

let peel value =
  let rec go n = function
    | Lam (x, b) when n < max_args ->
        let ps, inner = go (n + 1) b in
        (x :: ps, inner)
    | e -> ([], e)
  in
  go 0 value

(* 定義 c を値として使うための名前: 値そのもの c_value と、k 番目の引数を受ける関数 c_argk *)
let value_names c arity = (c ^ "_value") :: List.init arity (fun i -> Printf.sprintf "%s_arg%d" c (i + 1))

(* その中身。given 個より多く渡したあとの形だけを書く(ps は、C の引数の宣言と名前)。
   sara の関数は引数を 1 つずつ受けるので、c_argk は、前の k-1 個を self に持っていて、k 個目を受ける *)
let value_forms c ~bounces given ps =
  let n = List.length ps in
  let held k = List.init k (fun i -> Printf.sprintf "pn_take(self, %d)" i) in
  let step k =
    (* k 個持っていて、次の 1 つを受ける *)
    let decl, x = List.nth ps k in
    let args = String.concat ", " (held k @ [ x ]) in
    Printf.sprintf "static %s %s_arg%d(pn_obj *%s, %s) { return %s; }\n" (if bounces && k + 1 = n then "pn_bounce" else "pn_val") c (k + 1) (if k = 0 then "" else "self") decl
      (if k + 1 = n then Printf.sprintf "%s(%s)" c args else Printf.sprintf "pn_closure(%s_arg%d, %s)" c (k + 2) args)
  in
  String.concat "" (List.init (n - given) (fun i -> step (n - 1 - i)))
  ^ if given = 0 then Printf.sprintf "static pn_obj %s_value = PN_FUN_VALUE(%s_arg1);\n" c c else ""

let fn_type (f : fn) = if f.bounces then "pn_bounce" else f.ret

(* ループの本体(字下げは 4)を、for (;;) か while で包む。
   先頭が if (条件) { … } で、続けるのがその中だけか、その外だけなら、while (条件) か while (!条件) と書く。
   ループの最後の continue; は、なくても先頭に戻るので書かない *)
let loop_text body =
  let ls = lines body in
  let dedent = List.map (fun l -> if starts "  " l then String.sub l 2 (String.length l - 2) else l) in
  let continues = List.exists (fun l -> String.trim l = "continue;" || String.ends_with ~suffix:" continue;" l) in
  let strip ind ls =
    match List.rev ls with l :: rest when l = String.make ind ' ' ^ "continue;" -> List.rev rest | _ -> ls
  in
  let text ls = String.concat "" (List.map (fun l -> l ^ "\n") ls) in
  let rec split acc = function
    | "    }" :: rest -> Some (List.rev acc, rest)
    | l :: rest when starts "      " l -> split (l :: acc) rest
    | _ -> None
  in
  let general () = "  for (;;) {\n" ^ text (strip 4 ls) ^ "  }\n" in
  match ls with
  | first :: rest when starts "    if (" first && String.ends_with ~suffix:") {" first -> (
      let cond = String.sub first 8 (String.length first - 11) in
      match split [] rest with
      | Some (inside, after) when continues inside && not (continues after) ->
          (* 条件が成り立つあいだ回り、成り立たなくなったら下へ *)
          "  while (" ^ cond ^ ") {\n" ^ text (dedent (strip 6 inside)) ^ "  }\n" ^ text (dedent after)
      | Some (inside, after) when continues after && not (continues inside) ->
          let not_cond =
            match String.index_opt cond ' ' with
            | Some i when String.length cond > i + 4 && String.sub cond i 4 = " == " ->
                String.sub cond 0 i ^ " != " ^ String.sub cond (i + 4) (String.length cond - i - 4)
            | _ -> if starts "pn_" cond then "!" ^ cond else "!(" ^ cond ^ ")"
          in
          "  while (" ^ not_cond ^ ") {\n" ^ text (strip 4 after) ^ "  }\n" ^ text (dedent (dedent inside))
      | _ -> general ())
  | _ -> general ()

(* 定義 1 つを C の関数にする。返すのは、関数の頭(宣言にも使う)と、引数の宣言と名前 *)
let define_fn g ~def ~cdef (f : fn) =
  let fc = new_fc g ~def ~cdef ~mode:(Def (cdef, [])) ~ind:(if f.loops then 2 else 1) in
  let params = List.map (fun p -> (p, new_local g fc ~ty:(local_type g fc p) (mangle p))) f.params in
  let cs = List.map snd params in
  let fc = { fc with mode = Def (cdef, cs) } in
  let vars = List.fold_left (fun m (p, c) -> M.add p c m) M.empty params in
  tail_expr g fc { vars; owned = List.rev cs; after = S.empty } f.body;
  if not f.bounces then ignore (use_type g f.ret);
  let ps = List.map (fun c -> (declare g fc c, c)) cs in
  let head = Printf.sprintf "static %s %s(%s)" (fn_type f) cdef (String.concat ", " (List.map fst ps)) in
  let body = Buffer.contents fc.buf in
  Buffer.add_string g.out (head ^ " {\n");
  Buffer.add_string g.out (if f.loops then loop_text body else body);
  Buffer.add_string g.out "}\n";
  (head, ps)

(* 値の定義は、計算する関数にする。いつ計算するかは、main(か sara_lib_setup)に並ぶ *)
let define_value g ~def ~cdef ~fname ty value =
  let fc = new_fc g ~def ~cdef ~mode:Value ~ind:1 in
  tail_expr g fc { vars = M.empty; owned = []; after = S.empty } value;
  Buffer.add_string g.out (Printf.sprintf "static %s %s(void) {\n" (use_type g ty) fname);
  Buffer.add_buffer g.out fc.buf;
  Buffer.add_string g.out "}\n"

(* ---- プログラム全体 ---- *)

(* ライブラリとして出力するとき(sara2c --lib)に公開する関数。sara の名前、C の名前(Mod_sumTo)、引数と結果の型。
   受け渡せる型は、整数と、その組とリスト(入れ子も):
   - Int(上限なし): C では (int64_t 値, int32_t 桁数, 桁の配列) の 3 つ。桁数が 0 なら値そのもの。
     0 でなければ、絶対値を |桁数| 個の 2^32 進の桁(下の桁から)で持ち、桁数が負なら負の数。Haskell では Integer
   - Int64: C では int64_t、Haskell では Int64。結果が 64 ビットに収まらなければエラー
   整数だけを受け渡す関数は、C では値を上の形でそのまま渡す。組やリストがある関数は、全部の値を int64_t の列に並べて渡す(pn_rt.h) *)
type bty =
  | KInt
  | KInt64
  | KTup of bty list
  | KList of bty
  | KStr               (* Str: Haskell では Text *)
  | KChar              (* Char *)
  | KSum of bty * bty  (* 二択 u'A +| d'B: Haskell では Either B A(上のレーンが Right) *)

type export = { sara : string; cname : string; params : bty list; result : bty; sigtext : string }

let ints_only (e : export) = List.for_all (function KInt | KInt64 -> true | _ -> false) (e.result :: e.params)

(* 列で渡すときの形の書き方。pn_lib_read と pn_lib_write が読む *)
let rec shape = function
  | KInt -> "i"
  | KInt64 -> "q"
  | KList t -> "L" ^ shape t
  | KTup ts -> Printf.sprintf "T%d;%s" (List.length ts) (String.concat "" (List.map shape ts))
  | KStr -> "s"
  | KChar -> "c"
  | KSum (u, d) -> "E" ^ shape u ^ shape d

(* 公開する関数の C の宣言(引数と、結果を書く先と、エラーの置き場) *)
let export_params (e : export) =
  if not (ints_only e) then "const int64_t *in, size_t in_len, int64_t **out, size_t *out_len, char *err, size_t err_cap"
  else
  let arg i = function
    | KInt -> Printf.sprintf "int64_t a%d, int32_t a%d_n, const uint32_t *a%d_limbs, " i i i
    | KInt64 -> Printf.sprintf "int64_t a%d, " i
    | _ -> assert false
  in
  String.concat "" (List.mapi (fun i k -> arg (i + 1) k) e.params)
  ^ (match e.result with
     | KInt -> "int64_t *out, int32_t *out_n, uint32_t **out_limbs, "
     | KInt64 -> "int64_t *out, "
     | _ -> assert false)
  ^ "char *err, size_t err_cap"

(* out: 出力するファイルの名前(作り方のコメントに書く)。split なら、ランタイムを中に入れず、#include "pn.h" にして、
   読み込んださらりは、元のファイルごとのヘッダーに分ける。返すのは、.c の中身と、分けたヘッダー(名前と中身) *)
(* ライブラリの .c の先頭。ヘッダーを読む前に決めておくこと *)
let lib_prologue = {|#define _GNU_SOURCE 1        /* pn_rt.c が使う(pthread_getattr_np) */
/* ThreadSanitizer は longjmp を見張って、呼び出しの記録を巻き戻す。_FORTIFY_SOURCE(Ubuntu などの gcc の既定)だと
   longjmp が __longjmp_chk になり、TSan に見えずに記録だけが積もって、エラーを繰り返すうちに TSan が落ちる */
#if defined(__SANITIZE_THREAD__)
#  undef _FORTIFY_SOURCE
#elif defined(__has_feature)
#  if __has_feature(thread_sanitizer)
#    undef _FORTIFY_SOURCE
#  endif
#endif
|}

(* 1 つのファイルにまとめるときは、pn_rt.c の中の #include "pn.h" は要らない(もう上にある) *)
let without_include text =
  String.concat "\n" (List.filter (fun l -> l <> {|#include "pn.h"|}) (String.split_on_char '\n' text))

let generate ?(lib : (string * export list) option) ?(par = false) ?(split = false) ?(out = "prog.c") ~(source : string) ~(view : Srcview.t)
    (groups : group list) : string * (string * string) list =
  let file_names = Hashtbl.create 64 and all_names = Hashtbl.create 256 in
  let reserve n =
    Hashtbl.replace file_names n ();
    Hashtbl.replace all_names n ()
  in
  let free n = not (bad_file n || Hashtbl.mem all_names n) in
  (* pn.h が決めている名前 *)
  let base = base_types @ [ "List"; "Bundle"; "Fun"; "Unit" ] in
  List.iter reserve ([ "Up"; "Down"; "二択" ] @ base);
  (match Prelude.sums () with
   | s :: _ when List.map (fun (c : Prelude.ctor) -> c.cname) (Prelude.members s) = [ "Up"; "Down" ] -> ()
   | _ -> error "標準の二択が、pn.h と違います");
  (* 公開する関数の C の名前は外から見えるので、ほかの名前より先に取っておく *)
  (match lib with
   | Some (modname, exports) ->
       List.iter reserve ((modname ^ "_leaks") :: (modname ^ "_free") :: List.map (fun e -> e.cname) exports)
   | None -> ());
  (* 定義の名前を先に全部決める(関数の中の名前が、あとの定義の名前とぶつからないように)。
     関数には、値として使うときの名前(f_with1 など)も取っておく *)
  let names =
    List.concat_map
      (fun { defs; _ } ->
        List.map
          (fun d ->
            let base = if d.name = "main" then "main_value" else mangle d.name in
            let arity = List.length (fst (peel d.value)) in
            let extra c = if arity > 0 then value_names c arity else [ c ^ "_init" ] in
            let c = pick (fun c -> free c && List.for_all free (extra c)) base in
            List.iter reserve (c :: extra c);
            (d, c))
          defs)
      groups
  in
  let cname (d : def) = List.assq d names in
  (* 和の名前: 色、色_Red … が全部あいている名前 *)
  let sums =
    Array.of_list
      (List.map
         (fun s ->
           let ctors =
             List.map
               (fun (c : Prelude.ctor) -> (c.ctag, if ident_ok ("x" ^ c.cname) then c.cname else Printf.sprintf "番%d" c.ctag))
               (Prelude.members s)
           in
           let all cn = cn :: List.map (fun (_, l) -> cn ^ "_" ^ l) ctors in
           let cn = if s = List.hd (Prelude.sums ()) then "二択" else pick (fun cn -> List.for_all free (all cn)) (mangle s) in
           List.iter reserve (all cn);
           { cn; ctors })
         (Prelude.sums ()))
  in
  let g =
    {
      lib = lib <> None;
      fns = Hashtbl.create 64;
      sums;
      used_sums = [];
      type_names = Hashtbl.create 16;
      local_types = Hashtbl.create 256;
      consts = Hashtbl.create 16;
      statics = table [ "pn_unit"; "pn_nil" ];
      consts_made = [];
      used_types = [];
      out = Buffer.create 4096;
      globals = [];
      file_names;
      all_names;
      strs = 0;
      now = 0;
    }
  in
  List.iteri (fun i s -> Hashtbl.replace g.type_names s sums.(i).cn) (Prelude.sums ());
  List.iter (fun t -> Hashtbl.replace g.type_names t t) base;
  (* 型の検査が名前に結んだ型。同じ定義の中の同じ名前に、違う型が結ばれていれば、名前を付けない *)
  List.iter
    (fun (def, x, t) ->
      let key = type_key t in
      let c =
        if key = "" then any
        else match Hashtbl.find_opt g.type_names key with
          | Some c -> c
          | None ->
              let c = file_name g key in
              Hashtbl.replace g.type_names key c;
              c
      in
      match Hashtbl.find_opt g.local_types (def, x) with
      | Some c' when c' <> c -> Hashtbl.replace g.local_types (def, x) any
      | _ -> Hashtbl.replace g.local_types (def, x) c)
    !Ccheck.bound;
  (* 定義の結果の型(引数を arity 個渡したあと) *)
  let result_type name arity =
    match List.find_opt (fun (d, x, _) -> d = name && x = "") !Ccheck.bound with
    | None -> any
    | Some (_, _, t) ->
        let rec go n t = if n = 0 then named_type g (type_key t) else match Types.prune t with Types.TFun (_, r) -> go (n - 1) r | _ -> any in
        go arity t
  in
  let add_group_fns i { recursive; defs } =
    let visible = g.globals in
    if recursive then begin
      List.iter
        (fun d -> match d.value with Lam _ -> () | _ -> error (d.name ^ " は rec の組の定義なのに、関数ではありません"))
        defs;
      List.iter (fun d -> g.globals <- (d.name, cname d) :: g.globals) defs
    end;
    let fns =
      List.filter_map
        (fun d ->
          match peel d.value with
          | [], _ -> None
          | params, body ->
              let arity = List.length params in
              Some
                ( cname d,
                  { arity; params; body; group = i; loops = false; bounces = false; ret = result_type d.name arity;
                    given = None; early = false; early_value = false } ))
        defs
    in
    (* 仲間への末尾呼び出しを見分けるため、先に全部を登録してから、末尾の形を調べる *)
    if recursive then List.iter (fun (c, f) -> Hashtbl.replace g.fns c f) fns;
    let shaped =
      List.map
        (fun (c, (f : fn)) ->
          let loops, bounces = tail_shape g ~self:c ~group:i f.params f.body in
          (c, { f with loops; bounces }))
        fns
    in
    if recursive then List.iter (fun (c, f) -> Hashtbl.replace g.fns c f) shaped else g.globals <- visible;
    shaped
  in
  (* 値の定義を計算する順番(main に並べる)*)
  let steps = ref [] in
  let last_def = match List.rev groups with { defs; _ } :: _ -> (match List.rev defs with d :: _ -> Some d | [] -> None) | [] -> None in
  let main_code = ref "" in
  let chunks =
    List.mapi
      (fun i group ->
        g.now <- i;
        g.out <- Buffer.create 1024;
        let shaped = add_group_fns i group in
        let heads =
          List.concat_map
            (fun (d : def) ->
              let c = cname d in
              Buffer.add_string g.out (Srcview.def_comment view d.name);
              let out =
                match List.assoc_opt c shaped with
                | Some f ->
                    let head = define_fn g ~def:d.name ~cdef:c f in
                    if d.name = "main" then main_code := "&" ^ c ^ "_value";
                    if d.name = "main" then f.given <- Some 0;
                    [ (c, f, head) ]
                | None ->
                    let ty = match Hashtbl.find_opt g.local_types (d.name, "") with Some t -> t | None -> any in
                    let is_main = d.name = "main" && lib = None in
                    let fname = if is_main then "sara_main" else c ^ "_init" in
                    let last = match last_def with Some l -> l == d | None -> false in
                    (* ほかの定義から読む値は、大域変数に置く *)
                    if not (is_main && last) then Buffer.add_string g.out (Printf.sprintf "static %s %s; /* 不滅。何度渡してもよい */\n" (use_type g ty) c);
                    define_value g ~def:d.name ~cdef:(if is_main then "main" else c) ~fname ty d.value;
                    if is_main && last then main_code := "sara_main()"
                    else begin
                      (* 大域の値は、作ったらすぐ不滅にする。使う側は、文字列や数の定数と同じように、名前を書くだけでよい *)
                      Hashtbl.replace g.statics c ();
                      steps := Printf.sprintf "%s = pn_keep(%s());" c fname :: !steps;
                      if is_main then main_code := c
                    end;
                    []
              in
              Buffer.add_char g.out '\n';
              if not group.recursive then begin
                List.iter (fun (c, f) -> Hashtbl.replace g.fns c f) shaped;
                g.globals <- (d.name, c) :: g.globals
              end;
              out)
            group.defs
        in
        (g.out, heads))
      groups
  in
  (match List.assoc_opt "main" g.globals, lib with
   | None, None -> error "main がありません"
   | _ -> ());
  let steps = List.rev !steps in
  let b = Buffer.create 8192 in
  let add = Buffer.add_string b in
  (* ランタイムの中身は、プログラムの後ろに置く。プログラムは pn.h の言葉だけで書いてある *)
  let runtime () =
    if split then add "\n/* ランタイムの中身。別にコンパイルせず、ここで 1 つにまとめる(小さな関数が、上のプログラムに展開されるように) */\n#include \"pn_rt.c\"\n"
    else begin
      add "\n/* ==== プログラムはここまで。ここから下はランタイムの中身(pn_rt.c) ==== */\n";
      add (without_include Runtime.pn_rt_c)
    end
  in
  let where = if split then "" else "。言葉の表(pn.h)、プログラム、ランタイムの中身(pn_rt.c)の順に並ぶ" in
  let exe = Filename.remove_extension out in
  (match lib with
   | None when par ->
       add (Printf.sprintf "/* sara2c --par が %s から生成した ISO C23 のコード(並列束のレーンを、ほかのスレッドでも動かす)%s */\n" source where);
       add (Printf.sprintf "/* ビルド: cc -std=c2x -O2 -pthread %s -o %s(スレッドの数は環境変数 PN_THREADS) */\n\n" out exe);
       add "#define PN_PAR 1\n"
   | None ->
       add (Printf.sprintf "/* sara2c が %s から生成した ISO C23 のコード%s */\n" source where);
       add (Printf.sprintf "/* ビルド: cc -std=c2x -O2 %s -o %s */\n\n" out exe)
   | Some (m, _) ->
       add (Printf.sprintf "/* sara2c --lib が %s から生成した ISO C23 のコード(ライブラリ。main はない)%s */\n" source where);
       add (Printf.sprintf "/* ビルド: cc -std=c2x -O2 -c %s_sara.c(公開する関数は %s_sara.h に宣言してある) */\n\n" m m);
       add ("#define PN_LIB 1\n" ^ lib_prologue));
  add (if split then "#include \"pn.h\"\n" else Runtime.pn_h);
  (* 使う和だけを書く。番号も詰めて振り直す(読んださらりの型の数で、出力が変わらないように)。1 は pn.h の二択 *)
  let sums =
    List.mapi (fun i s -> (i + 1, s)) (Prelude.sums ())
    |> List.filter (fun (i, _) -> i <> sum1 && List.mem i g.used_sums)
    |> List.mapi (fun k (i, name) -> (k + 2, i, name, List.map (fun (t, _) -> label g i t) g.sums.(i - 1).ctors))
  in
  (* 元のファイルごとに分ける(--split)。読み込んださらりの順(使うものが先)に並べ、最後がこのプログラム。
     組の並びがその順になっていなければ(ふつうは起きない)、分けずに 1 つにする *)
  let files = (Srcview.builtin :: List.map (fun (lb : Front.lib) -> lb.rel) !Front.last_libs) @ [ source ] in
  let index f = let rec go i = function [] -> List.length files - 1 | x :: r -> if x = f then i else go (i + 1) r in go 0 files in
  let main_file = List.length files - 1 in
  let group_files =
    let rec go prev = function
      | [] -> []
      | (gr : group) :: rest ->
          let i = match List.find_map (fun (d : def) -> Srcview.file_of_def view d.name) gr.defs with Some f -> index f | None -> prev in
          i :: go i rest
    in
    let l = go main_file groups in
    if List.sort compare l = l then l else List.map (fun _ -> main_file) l
  in
  let together = List.for_all (fun i -> i = main_file) group_files in
  let type_file name =
    if together then main_file else match Srcview.file_of_type view name with Some f -> index f | None -> main_file
  in
  (* 使った束の別名(type Cursor := (last: Int | rest: Token* )) *)
  let bundles =
    Hashtbl.fold
      (fun n _ acc ->
        match Hashtbl.find_opt g.type_names n with Some c when List.mem c g.used_types && not (List.mem n base) -> (n, c) :: acc | _ -> acc)
      Types.aliases []
    |> List.sort compare
  in
  (* ファイル f の中身: 型、文字列、関数。part = `All なら全部 *)
  let types_of f =
    let b = Buffer.create 256 in
    List.iter
      (fun (k, i, name, labels) ->
        if type_file name = f then begin
          Buffer.add_string b (Srcview.type_comment view name);
          Buffer.add_string b
            (Printf.sprintf "typedef pn_val %s;\nenum : uint16_t { %s };\n\n" g.sums.(i - 1).cn
               (wrap ~indent:2 (List.mapi (fun j l -> if j = 0 then Printf.sprintf "%s = PN_CTOR(%d)" l k else l) labels)))
        end)
      sums;
    List.iter
      (fun (name, c) ->
        if type_file name = f then begin
          Buffer.add_string b (Srcview.type_comment view name);
          Buffer.add_string b (Printf.sprintf "typedef pn_val %s;\n\n" c)
        end)
      bundles;
    Buffer.contents b
  in
  let made f = List.rev g.consts_made |> List.filter (fun m -> List.nth group_files m.first = f) in
  let consts_of f =
    let b = Buffer.create 256 in
    let decls = made f in
    if decls <> [] then begin
      Buffer.add_string b "/* 文字列と大きな数。不滅。main が、はじめに中身を入れる */\n";
      List.iter
        (fun ty ->
          let mine = List.filter (fun m -> m.ctype = ty) decls in
          (match List.filter_map (fun m -> if m.text = None then Some m.cvar else None) mine with
           | [] -> ()
           | names -> Buffer.add_string b ("static " ^ ty ^ " " ^ wrap ~indent:4 names ^ ";\n"));
          (* 名前から中身がわからないものは、隣に書く *)
          List.iter
            (fun m -> Option.iter (fun t -> Buffer.add_string b (Printf.sprintf "static %s %s; // %s\n" ty m.cvar t)) m.text)
            mine)
        (List.sort_uniq compare (List.map (fun m -> m.ctype) decls));
      Buffer.add_char b '\n'
    end;
    Buffer.contents b
  in
  (* 定数を作る関数。ファイルごとに 1 つ *)
  let consts_fn =
    List.mapi
      (fun f file ->
        if made f = [] then None
        else if f = main_file then Some "sara_consts"
        else
          let base = if file = Srcview.builtin then "std" else String.map (fun c -> if c = '/' then '_' else c) (Filename.remove_extension file) in
          Some (file_name g (mangle (base ^ "_consts"))))
      files
  in
  let consts_init f =
    match List.nth consts_fn f with
    | None -> ""
    | Some fn ->
        Printf.sprintf "static void %s(void) {\n%s}\n\n" fn
          (String.concat "" (List.map (fun m -> Printf.sprintf "  %s = %s;\n" m.cvar m.init) (made f)))
  in
  let functions_of f =
    let b = Buffer.create 4096 in
    let add = Buffer.add_string b in
    List.iter2
      (fun gf (body, heads) ->
        if gf = f then begin
          (* 同じ組の中で、書くより前に使う定義の宣言と、値にする形 *)
          let values l =
            List.iter (fun (c, (fn : fn), (_, ps)) -> match fn.given with Some n -> add (value_forms c ~bounces:fn.bounces n ps) | None -> ()) l
          in
          let early = List.filter (fun (_, (fn : fn), _) -> fn.early || fn.early_value) heads in
          List.iter (fun (_, _, (head, _)) -> add (head ^ ";\n")) early;
          let ev, rest = List.partition (fun (_, (fn : fn), _) -> fn.early_value) heads in
          values ev;
          if early <> [] then add "\n";
          let late = List.filter (fun (_, (fn : fn), _) -> fn.given <> None) rest in
          let body = Buffer.contents body in
          if late = [] then add body
          else begin
            add (String.sub body 0 (String.length body - 1)); (* 最後の空行の前に置く *)
            values late;
            add "\n"
          end
        end)
      group_files chunks;
    Buffer.contents b
  in
  let parts =
    List.mapi (fun f file -> (f, file, types_of f ^ consts_of f ^ functions_of f ^ if f = main_file then "" else consts_init f)) files
    |> List.filter (fun (f, _, text) -> f = main_file || text <> "")
  in
  (* 分けたヘッダーの名前: std/list.sara → std_list.h *)
  let header_name file =
    if file = Srcview.builtin then "sara_std.h"
    else String.map (fun c -> if c = '/' || c = ' ' then '_' else c) (Filename.remove_extension file) ^ ".h"
  in
  (* 先に書いたヘッダーのうち、このファイルが使うもの。名前が出てくるかで決める(コメントは見ない) *)
  let words text =
    let h = Hashtbl.create 256 in
    List.iter
      (fun l ->
        if not (starts "//" l) then begin
          let part c = c >= '\x80' || c = '_' || (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') in
          let n = String.length l and i = ref 0 in
          while !i < n do
            if part l.[!i] then begin
              let j = ref !i in
              while !j < n && part l.[!j] do incr j done;
              Hashtbl.replace h (String.sub l !i (!j - !i)) ();
              i := !j
            end
            else incr i
          done
        end)
      (lines text);
    h
  in
  let defined f =
    List.concat (List.map2 (fun gf (gr : group) -> if gf = f then List.map cname gr.defs else []) group_files groups)
  in
  let consts_in f = List.map (fun m -> m.cvar) (made f) in
  let names_in f =
    List.concat_map (fun (_, i, name, labels) -> if type_file name = f then g.sums.(i - 1).cn :: labels else []) sums
    @ List.filter_map (fun (n, c) -> if type_file n = f then Some c else None) bundles
    @ consts_in f
    @ List.concat_map
        (fun c -> c :: (match Hashtbl.find_opt g.fns c with Some fn -> value_names c fn.arity | None -> []))
        (defined f)
  in
  let includes f text =
    let w = words text in
    List.filter_map
      (fun (f', file, _) ->
        if f' >= f then None
        else if List.exists (Hashtbl.mem w) (names_in f') then begin
          (* 何を使うのか: 定義、型、文字列 *)
          let some xs =
            let shown = List.filteri (fun i _ -> i < 4) xs in
            String.concat "、" shown ^ if List.length xs > 4 then Printf.sprintf " ほか %d" (List.length xs - 4) else ""
          in
          let used = List.filter (Hashtbl.mem w) in
          let types =
            List.filter_map
              (fun (_, i, name, labels) ->
                let cn = g.sums.(i - 1).cn in
                if type_file name = f' && used (cn :: labels) <> [] then Some cn else None)
              sums
            @ used (List.filter_map (fun (n, c) -> if type_file n = f' then Some c else None) bundles)
          in
          let what =
            String.concat "; "
              (List.filter (( <> ) "")
                 [ some (used (defined f')); (if types = [] then "" else "型 " ^ some types);
                   (if used (consts_in f') = [] then "" else "文字列 " ^ some (used (consts_in f'))) ])
          in
          Some (Printf.sprintf "#include \"%s\" // %s\n" (header_name file) what)
        end
        else None)
      parts
    |> String.concat ""
  in
  let headers =
    if not split then [] else
    List.filter_map
      (fun (f, file, text) ->
        if f = main_file then None
        else
          let guard = "SARA_" ^ String.map (fun c -> if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') then Char.uppercase_ascii c else if c >= '\x80' then c else '_') (header_name file) in
          Some
            ( header_name file,
              Printf.sprintf
                "/* %s を C にしたもの(sara2c が %s から生成。使う定義だけ)\n   // は、元の sara(C ではない)。その下が、同じことをする C。pn_ で始まる言葉は、pn.h にある。\n   関数は全部 static。%s だけが読む */\n#ifndef %s\n#define %s\n\n#include \"pn.h\"\n%s\n%s#endif\n"
                (if file = Srcview.builtin then "sara の標準" else "さらり " ^ file) source out guard guard (includes f text) text ))
      parts
  in
  let main_text =
    if split then match List.rev parts with (_, _, t) :: _ -> t | [] -> ""
    else
      (* 1 つのファイルなら、元のファイルの切れ目に見出しを付ける *)
      String.concat ""
        (List.map
           (fun (_, file, t) ->
             if List.length parts = 1 then t
             else Printf.sprintf "/* ==== %s ==== */\n\n%s" (if file = Srcview.builtin then "sara の標準" else file) t)
           parts)
  in
  if split then add (includes main_file main_text);
  add
    (Printf.sprintf
       "\n/* ==== ここからプログラム: %s ====\n   // は、元の sara(C ではない)。その下が、同じことをする C。\n   pn_ で始まる言葉と、値の持ち主の約束は、pn.h の先頭にある */\n\n"
       source);
  add main_text;
  (* 裏方: 名前、文字列、始まり *)
  add "/* ---- ここから下は裏方 ---- */\n\n";
  if sums <> [] then begin
    add "/* 構成子の番号から、表示に使う名前 */\nstatic const char *sara_ctor_name(uint16_t ctor) {\n  switch (ctor) {\n";
    List.iter
      (fun (_, _, name, labels) ->
        List.iter2 (fun l (c : Prelude.ctor) -> add (Printf.sprintf "  case %s: return %s;\n" l (c_string c.cname))) labels (Prelude.members name))
      sums;
    add "  default: return nullptr;\n  }\n}\n\n"
  end;
  add (consts_init main_file);
  let setup () =
    add (if sums = [] then "  pn_init(nullptr);\n" else "  pn_init(sara_ctor_name);\n");
    List.iter (Option.iter (fun fn -> add (Printf.sprintf "  %s();\n" fn))) consts_fn;
    List.iter (fun s -> add ("  " ^ s ^ "\n")) steps
  in
  match lib with
  | Some (modname, exports) ->
      runtime ();
      add (Printf.sprintf "\n#include \"%s_sara.h\"\n" modname);
      add "\n/* 最初の呼び出しで 1 回だけ(pthread_once)。作った値は、このあと不滅になる */\n";
      add "static void sara_lib_setup(void) {\n";
      setup ();
      add "}\n";
      add "\n/* ---- 公開する関数 ---- */\n";
      List.iter
        (fun e ->
          let global =
            match List.assoc_opt e.sara g.globals with
            | Some c -> c
            | None -> error ("公開する定義が見つかりません: " ^ e.sara)
          in
          add (Printf.sprintf "\n/* %s */\nint %s(%s) {\n"
                 (String.map (function '*' | '/' -> '_' | ch -> ch) e.sigtext) e.cname (export_params e));
          add "  if (!pn_lib_enter(err, err_cap)) return 1;\n";
          add "  jmp_buf jb;\n  pn_jmp = &jb;\n";
          add "  if (setjmp(jb) != 0) {\n    pn_lib_error(err, err_cap);\n    return 1;\n  }\n";
          (* 引数が、C の関数の引数の数だけあれば、そのまま呼ぶ。足りなければ(関数を返す定義や、値の定義)、残りは 1 つずつ渡す *)
          let apply arg =
            let args = List.mapi (fun i k -> arg (i + 1) k) e.params in
            let more = List.fold_left (fun f a -> Printf.sprintf "pn_apply(%s, %s)" f a) in
            match Hashtbl.find_opt g.fns global with
            | Some f when f.arity <= List.length args ->
                more
                  (Printf.sprintf "pn_call(%s, %s)" global (String.concat ", " (List.filteri (fun i _ -> i < f.arity) args)))
                  (List.filteri (fun i _ -> i >= f.arity) args)
            | Some _ -> error (e.sara ^ " の引数の数が、シグネチャと合いません")
            | None -> more (Printf.sprintf "pn_dup(%s)" global) args
          in
          if ints_only e then begin
            let call =
              apply (fun i k ->
                  if k = KInt then Printf.sprintf "pn_lib_int_in(a%d, a%d_n, a%d_limbs)" i i i else Printf.sprintf "pn_int(a%d)" i)
            in
            if e.result = KInt then begin
              add "  int64_t r;\n  int32_t rn;\n  uint32_t *rl;\n";
              add (Printf.sprintf "  pn_lib_int_out(%s, &r, &rn, &rl);\n" call);
              add "  pn_lib_leave();\n  *out = r;\n  *out_n = rn;\n  *out_limbs = rl;\n  return 0;\n}\n"
            end
            else begin
              add (Printf.sprintf "  int64_t r = pn_lib_int64(%s);\n" call);
              add "  pn_lib_leave();\n  *out = r;\n  return 0;\n}\n"
            end
          end
          else begin
            if e.params = [] then add "  (void)in;\n  if (in_len != 0) pn_fail(\"渡された値が余っています\");\n"
            else begin
              add "  const int64_t *at = in, *end = in_len == 0 ? in : in + in_len;\n";
              List.iteri
                (fun i k ->
                  add (Printf.sprintf "  const char *d%d = \"%s\";\n" (i + 1) (shape k));
                  add (Printf.sprintf "  pn_val a%d = pn_lib_read(&d%d, &at, end);\n" (i + 1) (i + 1)))
                e.params;
              add "  if (at != end) pn_fail(\"渡された値が余っています\");\n"
            end;
            add (Printf.sprintf "  pn_val r = %s;\n" (apply (fun i _ -> Printf.sprintf "a%d" i)));
            add (Printf.sprintf "  const char *dr = \"%s\";\n" (shape e.result));
            add "  pn_wbuf w = {0, 0};\n  pn_lib_write(&dr, r, &w);\n  pn_drop(r);\n  pn_lib_leave();\n";
            add "  *out = pn_lib_out;\n  *out_len = w.len;\n  pn_lib_out = nullptr;\n  return 0;\n}\n"
          end)
        exports;
      if List.exists (fun e -> not (ints_only e)) exports then
        add (Printf.sprintf "\n/* 整数のほかを受け渡す関数の *out を手放す */\nvoid %s_free(int64_t *p) { free(p); }\n" modname);
      add "\n/* 試験用: 呼び出しの終わりに残っていた値の数(参照カウントの漏れ)。いつも 0 のはず */\n";
      add (Printf.sprintf "uint64_t %s_leaks(void) { return atomic_load(&pn_lib_leaks); }\n" modname);
      (Buffer.contents b, [])
  | None ->
  (* main は、このプログラムの目次: 値の定義を上から順に計算して、main の値を書く *)
  add "int main(void) {\n";
  setup ();
  add (Printf.sprintf "  pn_print_main(%s);\n" !main_code);
  add "  return pn_finish();\n}\n";
  runtime ();
  (Buffer.contents b, headers)
