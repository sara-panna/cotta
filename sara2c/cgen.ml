(* cgen.ml -- Core から ISO C23 を生成する。
   値の所有権の約束(pn_rt.h と同じ):
   - 式は「所有している」値を作る。使い終わったら drop する。
   - 変数を使うときは pn_dup して新しい参照を作る。ただし、持っている名前をそのあと使わないなら、
     dup せずに移す(Perceus と同じ。下の env.after)。捕まえた名前も、関数が共有されていなければ移す(pn_take)。
     こうすると、rev acc のように渡し続けるリストは持ち主が 1 人のままで、(:) がその場で書き込める。
   - 関数の末尾の位置(tail_expr)では、持っている名前を drop してから
     pn_tailcall で return する。呼び出しは pn_apply のループが行うので、
     末尾再帰は C のスタックを積まない。

   人が読める C にするための決まり:
   - C の名前は sara の名前から作る(大域は定義の名前、関数は 定義_fn、引数と局所は sara の名前、
     定数は int_0 / char_a / str_hello のように値から)。ぶつかれば 2, 3 … をつける。
   - 式は、できるだけ C の式のまま入れ子にする(一時変数を作らない)。
     ただし、失敗しうる呼び出し(pn_apply や算術)は、書いた順に評価されるよう、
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

(* 引数がそろった呼び出しを、中間のクロージャを作らずに呼べる大域の定義。
   定義が Lam を arity 枚重ねたもの(x1 … xk、本体 inner_body)のとき、いちばん内側の関数 dname を直接呼ぶ。
   その関数が pn_take で取る値(捕まえる名前、名前の辞書順)は capnames。使わない引数は呼ぶ側で捨てる *)
type direct = {
  arity : int;
  init_params : string list; (* x1 … x(k-1) *)
  inner_param : string; (* xk *)
  inner_body : core;
  capnames : string list;
  dname : string; (* いちばん内側の関数の C の名前 *)
}

type g = {
  directs : (string, direct) Hashtbl.t; (* 定義の C の名前 → 直接呼べる情報 *)
  consts : (string, string) Hashtbl.t; (* 定数の値 → C の名前 *)
  statics : (string, unit) Hashtbl.t; (* 不滅の値の C の名前(drop も dup も要らない。移さない) *)
  const_decls : Buffer.t;
  const_inits : Buffer.t;
  members : Buffer.t; (* 宣言した和の構成子の番号の名前(enum) *)
  fns : Buffer.t;
  mutable globals : (string * string) list; (* いま見えている定義の名前 → C の名前 *)
  global_names : (string, string) Hashtbl.t; (* すべての定義の名前 → C の名前(先に決めておく) *)
  file_names : (string, unit) Hashtbl.t; (* ファイルの水準の C の名前 *)
  all_names : (string, unit) Hashtbl.t; (* これまでに使ったすべての C の名前 *)
  mutable strs : int;
}

(* 1 つの C の関数(か sara_init)を作っているところ。
   consumed: もう持っていない C の変数(移したか、捨てたか)。drop するときに飛ばす *)
type fc = {
  mutable buf : Buffer.t;
  mutable ind : int;
  locals : (string, unit) Hashtbl.t;
  mutable consumed : S.t;
  mutable def : string; (* いま作っている定義の C の名前(関数の名前に使う) *)
}

(* vars: Core の名前 → その値を持つ(か借りている)C の名前。owned: drop する責任のある C の変数。
   after: いま作っている式のあとで使う名前。持っている名前を、あとで使わないなら、最後に使うところで
   dup せずに移す(Perceus と同じ) *)
type env = { vars : string M.t; owned : string list; after : S.t }

(* 式の値。code は値を所有する C の式で、まだ評価していない(どこかに一度だけ書く)。
   call: 評価すると失敗しうる(呼び出しや算術。書いた順に評価しないといけない)。
   reads: pn_dup で読む C の変数(これを drop するより前に評価する)。moves: 移す C の変数。
   dup_of: ちょうど pn_dup(x) のときの x(借りて読めば足りるところで使う)。
   fresh: この式のために作った一時変数の名前そのもの *)
type v = { code : string; call : bool; reads : S.t; moves : S.t; dup_of : string option; fresh : bool }

let atom code = { code; call = false; reads = S.empty; moves = S.empty; dup_of = None; fresh = false }

let combine ~call code vs =
  {
    code;
    call = call || List.exists (fun v -> v.call) vs;
    reads = List.fold_left (fun s v -> S.union s v.reads) S.empty vs;
    moves = List.fold_left (fun s v -> S.union s v.moves) S.empty vs;
    dup_of = None;
    fresh = false;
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

(* 位置 t(1 始まり)の構成子の、C での名前。標準が別名を付けていればその最初のもの(上 / 下)、
   なければ PN_ と大文字の名前(PN_UP)。標準の構成子の名前は、パーサーにも C の字句にも決め打ちしない *)
let upper_label t =
  let n = String.uppercase_ascii (Prelude.name_of_tag t) in
  if ident_ok n then "PN_" ^ n else Printf.sprintf "PN_TAG_%d" t

let tag_label t =
  match List.find_opt (fun (c : Prelude.ctor) -> c.csumid = sum1 && c.ctag = t) !Prelude.ctors with
  | Some c ->
      (match List.filter ident_ok c.std_aliases with a :: _ -> a | [] -> upper_label t)
  | None -> upper_label t

let seen_enums : (string, unit) Hashtbl.t = Hashtbl.create 8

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
let member_labels g (arms : arm list) : arm -> string =
  let upper = List.map (fun (a : arm) -> String.uppercase_ascii a.name) arms in
  let taken x = List.length (List.filter (( = ) x) upper) > 1 || x = String.uppercase_ascii (Prelude.name_of_tag tag1)
                                                                  || x = String.uppercase_ascii (Prelude.name_of_tag tag2) in
  (* この枝の組が、どの型の構成子か(rec の組なら None) *)
  let owner =
    List.find_opt
      (fun s ->
        List.for_all
          (fun (a : arm) ->
            List.exists (fun (c : Prelude.ctor) -> c.cname = a.name && c.ctag = a.tag) (Prelude.members s))
          arms)
      (Prelude.sums ())
  in
  (* 宣言した型の構成子は、いつも PN_色_RED のように型の名前を前につける。
     同じ名前の別の型があるかどうかで名前が変わらないようにする(位置や他の宣言に左右されない) *)
  let base (a : arm) =
    let u = String.uppercase_ascii a.name in
    let u =
      match owner with
      | Some s when ident_ok s -> String.uppercase_ascii s ^ "_" ^ u
      | _ -> u
    in
    if ident_ok a.name && not (taken u) then u else Printf.sprintf "MEMBER_%d" a.tag
  in
  let label (a : arm) = "PN_" ^ base a in
  (* 枝の並び順は分岐ごとに違ってよいので、タグ順にそろえて宣言を作る(同じ型は同じ文字列になる) *)
  let sorted = List.sort (fun (a : arm) (b : arm) -> compare a.tag b.tag) arms in
  let decl =
    Printf.sprintf "enum PN_AUTOGEN_%s : uint32_t { %s };\n"
      (String.concat "_" (List.map base sorted))
      (String.concat ", " (List.map (fun (a : arm) -> Printf.sprintf "%s = %d" (label a) a.tag) sorted))
  in
  (* type で宣言した和は、使う場所ごとに同じ enum が出るので、1回だけ出す *)
  if not (Hashtbl.mem seen_enums decl) then begin
    Hashtbl.add seen_enums decl ();
    Buffer.add_string g.members decl
  end;
  label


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

(* pn_rt.h が読むヘッダーのマクロと、ファイルの水準の宣言(reserved/gen.sh で作る) *)
let macros = table (lines Reserved.macros)
let decls = table (lines Reserved.decls)

let starts p s = String.length s >= String.length p && String.sub s 0 (String.length p) = p

(* 局所の名前で避けるもの。関数の中では、マクロとキーワードとランタイムの名前だけがぶつかる *)
let bad_local n =
  Hashtbl.mem keywords n || Hashtbl.mem macros n || starts "pn_" n || starts "PN_" n || starts "_" n
  || n = "clo" || n = "main"

(* ファイルの水準では、ヘッダーが宣言する名前(exit や free など)も避ける *)
let bad_file n = bad_local n || Hashtbl.mem decls n || starts "sara_" n

(* sara の名前を C の名前にする。Core が作る名前の % を取り、? は _q、' は _p にする *)
let mangle x =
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
        if starts "%" rest then String.sub rest 1 (String.length rest - 1) else rest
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

let new_fc ~def ~ind = { buf = Buffer.create 256; ind; locals = Hashtbl.create 16; consumed = S.empty; def }

(* 定数は起動時に一度だけ作る不滅の値。名前は値から: int_0, int_neg1, char_a, str_hello, str_1 … *)
let const g c =
  let key, base, init =
    match c with
    | Int n ->
        (* int64_t に入らない数は、10 進の文字列から起動時に大きな数を作る。名前は長くなりすぎないよう int_big *)
        let digits = Bigint.to_string (if Bigint.sign n < 0 then Bigint.neg n else n) in
        ( "i" ^ Bigint.to_string n,
          (if String.length digits > 19 then "int_big"
           else if Bigint.sign n < 0 then "int_neg" ^ digits else "int_" ^ digits),
          fun name ->
            match Bigint.to_int64_opt n with
            | Some v -> Printf.sprintf "%s = pn_const_int(%s);" name (c_int v)
            | None -> Printf.sprintf "%s = pn_const_big(%s);" name (c_string (Bigint.to_string n)) )
    | Char c ->
        let ascii_ok = (c >= Char.code 'a' && c <= Char.code 'z') || (c >= Char.code 'A' && c <= Char.code 'Z')
                       || (c >= Char.code '0' && c <= Char.code '9') in
        ( "c" ^ string_of_int c,
          (if ascii_ok then Printf.sprintf "char_%c" (Char.chr c) else Printf.sprintf "char_u%04X" c),
          fun name -> Printf.sprintf "%s = pn_const_char(%d);" name c )
    | Str s ->
        (* 短くて、空白を _ にすれば C の名前の続きになる字だけなら、その字を名前に使う(str_赤 など) *)
        let word =
          String.length s <= 24 && String.trim s = s
          && ident_ok ("x" ^ String.map (function ' ' -> '_' | ch -> ch) s)
        in
        let base =
          if s = "" then "str_empty"
          else if word then "str_" ^ String.map (function ' ' -> '_' | ch -> ch) s
          else begin
            g.strs <- g.strs + 1;
            Printf.sprintf "str_%d" g.strs
          end
        in
        ( "s" ^ s, base,
          fun name -> Printf.sprintf "%s = pn_const_str(%s, %d);" name (c_string s) (String.length s) )
  in
  match Hashtbl.find_opt g.consts key with
  | Some name -> name
  | None ->
      let name = file_name g base in
      Hashtbl.add g.consts key name;
      Hashtbl.replace g.statics name ();
      Buffer.add_string g.const_decls (Printf.sprintf "static pn_val %s;\n" name);
      Buffer.add_string g.const_inits ("  " ^ init name ^ "\n");
      name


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

(* 名前を使う。不滅の値はそのまま、持っていてあとで使わないなら移す、それ以外は dup *)
let use_var g fc env x =
  let c = lookup g env x in
  if Hashtbl.mem g.statics c then atom c
  else if (not (S.mem x env.after)) && List.mem c env.owned && not (S.mem c fc.consumed) then begin
    fc.consumed <- S.add c fc.consumed;
    { (atom c) with moves = S.singleton c }
  end
  else { (atom ("pn_dup(" ^ c ^ ")")) with reads = S.singleton c; dup_of = Some c }

(* 値をいま評価して、一時変数に入れる *)
let materialize ?(base = "tmp") g fc v =
  let n = local_name g fc base in
  emit fc "pn_val %s = %s;" n v.code;
  { (atom n) with fresh = true }

(* 値を読むための C の変数と、それを読み終えたら drop するか。
   移した変数や一時変数はそのまま使って最後に捨てる。pn_dup(x) なら、dup せずに x を借りて読む *)
let read_base g fc v =
  if v.fresh || (S.cardinal v.moves = 1 && S.mem v.code v.moves) then (v.code, true)
  else match v.dup_of with Some c -> (c, false) | None -> (materialize g fc v).code, true

(* 値を所有する C の変数(関数に渡して手放すため) *)
let own_base g fc v =
  if v.fresh || (S.cardinal v.moves = 1 && S.mem v.code v.moves) then v.code else (materialize g fc v).code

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

(* ---- 直接呼び ---- *)

(* e が、引数がちょうどそろった大域の定義の呼び出し(x a1 … ak)なら、その定義と引数 *)
let direct_call g env (e : core) : (direct * core list) option =
  let rec flat e acc = match e with App (f, a) -> flat f (a :: acc) | Var x -> Some (x, acc) | _ -> None in
  match flat e [] with
  | Some (x, args) when not (M.mem x env.vars) -> (
      match List.assoc_opt x g.globals with
      | Some c -> (
          match Hashtbl.find_opt g.directs c with
          | Some d when List.length args = d.arity -> Some (d, args)
          | _ -> None)
      | None -> None)
  | _ -> None

let caps_array (vs : v list) =
  if vs = [] then "nullptr" else Printf.sprintf "(pn_val[]){ %s }" (String.concat ", " (List.map (fun v -> v.code) vs))

(* ---- 式 ---- *)

let rec expr g fc env (e : core) : v =
  match e with
  | Var x -> use_var g fc env x
  | Const c -> atom (const g c)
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
      match direct_call g env e with
      | Some (d, args) ->
          let caps, last = direct_parts g fc env d args in
          combine ~call:true
            (Printf.sprintf "pn_direct(%s, %d, %s, %s)" d.dname (List.length caps) (caps_array caps) last.code)
            (caps @ [ last ])
      | None -> (
          match seq g fc env [ f; a ] with
          | [ vf; va ] -> combine ~call:true (Printf.sprintf "pn_apply(%s, %s)" vf.code va.code) [ vf; va ]
          | _ -> assert false))
  | Tuple [] -> atom "pn_unit" (* () は不滅の 0 個の組を 1 つだけ持つ *)
  | Tuple xs ->
      let vs = seq g fc env xs in
      combine ~call:false
        (Printf.sprintf "pn_tuple(%d, (pn_val[]){ %s })" (List.length vs) (String.concat ", " (List.map (fun v -> v.code) vs)))
        vs
  | Inject (s, tag, Tuple []) when s = sum1 && tag = tag1 -> atom "pn_tag1_unit"
  | Inject (s, tag, Tuple []) when s = sum1 && tag = tag2 -> atom "pn_tag2_unit"
  | Inject (s, tag, p) ->
      let vp = expr g fc env p in
      combine ~call:false (Printf.sprintf "pn_inject(%d, %d, %s)" s tag vp.code) [ vp ]
  | Proj (i, tup) ->
      let vt = expr g fc env tup in
      combine ~call:true (Printf.sprintf "pn_proj(%s, %d)" vt.code i) [ vt ]
  | Open (xs, t, k) ->
      let env' = open_tuple g fc env xs t k in
      let r = expr g fc env' k in
      close_scope g fc env env' r
  | Prim (p, ([ _; _ ] as args)) -> (
      match seq g fc env args with
      | [ va; vb ] -> combine ~call:true (Printf.sprintf "%s(%s, %s)" (prim_fn p) va.code vb.code) [ va; vb ]
      | _ -> assert false)
  | Prim ((Concat | CodePoint | LenBytes | ToStr) as p, [ a ]) ->
      let va = expr g fc env a in
      combine ~call:true (Printf.sprintf "%s(%s)" (prim_fn p) va.code) [ va ]
  | Prim (p, _) -> error ("演算の引数の数が合いません: " ^ prim_name p)
  | Lam (x, b) -> closure g fc env ~param:x ~body:b
  | Switch _ | Guard _ ->
      let r = local_name g fc "r" in
      branch g fc env ~res:(Some r) e;
      { (atom r) with fresh = true }
  | List [] -> atom "pn_nil" (* 空のリストは不滅の 1 つ *)
  | List xs ->
      let vs = seq g fc env xs in
      combine ~call:false
        (Printf.sprintf "pn_list(%d, (pn_val[]){ %s })" (List.length vs) (String.concat ", " (List.map (fun v -> v.code) vs)))
        vs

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
      let n = local_name g fc (mangle x) in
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
        let n = local_name g fc (mangle x) in
        emit fc "pn_val %s = %s;" n v.code;
        { env with vars = M.add x n env.vars; owned = n :: env.owned }
      end

(* 左から順に作る。あとの式で使う名前は、まだ移さない。
   どの値も C の式のまま返すが、評価の順番が変わらないよう、次のときは先の値を一時変数に入れる:
   あとの式が文を書いた(先の失敗しうる呼び出しは、その文より前に評価する。先の式が読む変数を
   あとの文が移したときも)、あとの式も失敗しうる呼び出しを持つ、あとの式が先の式の読む変数を移す *)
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
  let vt = expr g fc (later env (S.diff kfv (S.of_list xs))) t in
  let base, owned = read_base g fc vt in
  emit fc "pn_open_check(%s, %d);" base (List.length xs);
  let env, _ =
    List.fold_left
      (fun (env, i) x ->
        if S.mem x kfv then begin
          let n = local_name g fc (mangle x) in
          emit fc "pn_val %s = pn_dup(pn_field(%s, %d));" n base i;
          ({ env with vars = M.add x n env.vars; owned = n :: env.owned }, i + 1)
        end
        else (env, i + 1))
      (env, 1) xs
  in
  if owned then emit fc "pn_drop(%s);" base;
  env

(* 関数の末尾で値を返す。持っている変数を捨ててから return *)
and ret g fc env v =
  let to_drop = List.filter (fun c -> not (S.mem c fc.consumed)) env.owned in
  let v = settle g fc to_drop v in
  drops fc to_drop;
  emit fc "return %s;" v.code

(* 関数の末尾の位置。どの道も return で終わる *)
and tail_expr g fc env (e : core) : unit =
  match e with
  | App (Var ("%par_fork" | "%par_join"), _) -> ret g fc env (expr g fc env e)
  | App (f, a) -> (
      match direct_call g env e with
      | Some (d, args) ->
          let caps, last = direct_parts g fc env d args in
          ret g fc env
            (combine ~call:false
               (Printf.sprintf "pn_tailcall_direct(%s, %d, %s, %s)" d.dname (List.length caps) (caps_array caps) last.code)
               (caps @ [ last ]))
      | None -> (
          match seq g fc env [ f; a ] with
          | [ vf; va ] ->
              ret g fc env (combine ~call:false (Printf.sprintf "pn_tailcall(%s, %s)" vf.code va.code) [ vf; va ])
          | _ -> assert false))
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
  let c0 = fc.consumed and saved = fc.buf and ind0 = fc.ind in
  let outs =
    List.map
      (fun (d, f) ->
        fc.consumed <- c0;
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
  fc.buf <- saved;
  fc.ind <- ind0;
  List.map (fun (b, _, _) -> b) outs

and branch g fc env ~res e =
  match e with
  | Switch (s, arms, e) -> switch g fc env ~res s arms e
  | Guard (arms, e) -> guard g fc env ~res arms e
  | _ -> assert false

(* 和を受けて、構成子ごとに枝を分ける。
   Up と Down の2枝なら if / else、それ以外は switch。
   Up / Down の枝は、C では 上 / 下 と書く(生成するコードの先頭で PN_UP / PN_DOWN の別名にする)。
   宣言した和の枝は、名前から作った enum(PN_色_RED など)で書く。
   定数を左に置く(どの行も聞いているのは tag だから、上か下かを目で拾いやすい)。
   末尾の位置では、どの枝も return するので、最後の枝は else に入れずに続けて書く *)
and switch g fc env ~res s arms e =
  match arms, e with
  | a :: rest, None when List.for_all (fun (b : arm) -> b.sum = a.sum) rest -> switch_general g fc env ~res s arms
  | _ -> switch_mixed g fc env ~res s arms e

(* 枝の入口: 中身を名前に持ち(使うなら)、持っている和の値を捨てる *)
and arm_entry g fc env base owned (a : arm) =
  let env' =
    if S.mem a.bind (fv a.body) then begin
      let n = local_name g fc (mangle a.bind) in
      emit fc "pn_val %s = pn_dup(pn_payload(%s));" n base;
      { env with vars = M.add a.bind n env.vars; owned = n :: env.owned }
    end
    else env
  in
  if owned then emit fc "pn_drop(%s);" base;
  env'

and declare_res fc res = match res with Some r -> emit fc "pn_val %s;" r | None -> ()

and add_lines fc (b : Buffer.t) = Buffer.add_buffer fc.buf b

and switch_general g fc env ~res s arms =
  let vs = expr g fc (later env (arms_fv arms)) s in
  let base, owned = read_base g fc vs in
  (match arms with a :: _ -> emit fc "pn_check_sum(%s, %d);" base a.sum | [] -> ());
  let tail = res = None in
  let body a () = finish g fc env (arm_entry g fc env base owned a) ~res a.body in
  let find t = List.find_opt (fun (a : arm) -> a.tag = t) arms in
  let builtin =
    List.for_all (fun (a : arm) -> (a.tag = tag1 || a.tag = tag2) && a.name = Prelude.name_of_tag a.tag) arms
  in
  match (builtin, arms, find tag1, find tag2) with
  | true, [ _; _ ], Some u, Some d ->
      let bs = gen_arms g fc env ~res [ (1, body u); ((if tail then 0 else 1), body d) ] in
      declare_res fc res;
      emit fc "if (%s == pn_tag(%s)) {" (tag_label tag1) base;
      add_lines fc (List.nth bs 0);
      if tail then begin
        emit fc "}";
        add_lines fc (List.nth bs 1)
      end
      else begin
        emit fc "} else {";
        add_lines fc (List.nth bs 1);
        emit fc "}"
      end
  | _ ->
      let label = if builtin then fun (a : arm) -> tag_label a.tag else member_labels g arms in
      let bs = gen_arms g fc env ~res (List.map (fun a -> (1, body a)) arms) in
      declare_res fc res;
      emit fc "switch (pn_tag(%s)) {" base;
      List.iter2
        (fun (a : arm) b ->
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
   (和の番号, タグ)を 1 つずつ確かめる。else は、札をはがさず値そのものを受ける *)
and switch_mixed g fc env ~res s arms e =
  let all = Opt.all_arms arms e in
  let vs = expr g fc (later env (arms_fv all)) s in
  let base, owned = read_base g fc vs in
  emit fc "(void)pn_tag(%s);" base;
  let tail = res = None in
  let arm_body a () = finish g fc env (arm_entry g fc env base owned a) ~res a.body in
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
            let n = local_name g fc (mangle f.ebind) in
            emit fc "pn_val %s = pn_dup(%s);" n base;
            { env with vars = M.add f.ebind n env.vars; owned = n :: env.owned }
          end
        in
        finish g fc env env' ~res f.ebody
    | None -> emit fc "pn_fail(\"合う枝がありません\");"
  in
  let bs =
    gen_arms g fc env ~res (List.map (fun a -> (1, arm_body a)) arms @ [ ((if tail then 0 else 1), else_body) ])
  in
  declare_res fc res;
  List.iteri
    (fun i (a : arm) ->
      emit fc "%s (pn_is(%s, %d, %d)) {" (if i = 0 then "if" else "} else if") base a.sum a.tag;
      add_lines fc (List.nth bs i))
    arms;
  let last = List.nth bs (List.length arms) in
  if arms = [] then add_lines fc last
  else if tail then begin
    emit fc "}";
    add_lines fc last
  end
  else begin
    emit fc "} else {";
    add_lines fc last;
    emit fc "}"
  end

(* テストで腕を 1 本選ぶ。値(Up / Down)は作らずに、C の比較と空かどうかで分ける。
   全部の腕の引数を書いた順に作ってから、テストを全部調べる。2 つ以上成り立てば止まる。
   腕が 1 本なら、テストをそのまま if に書く。
   (:)? の腕は、受けてすぐ (h | t) に開くなら、先頭と残りを直接名前に持つ *)
and guard g fc env ~res (arms : garm list) e =
  let bodies_fv = List.fold_left (fun acc a -> S.union acc (S.remove a.gbind (fv a.gbody))) (fv e) arms in
  let single = match arms with [ _ ] -> true | _ -> false in
  (* 腕ごとに、成り立つかの C の式と、腕が持つ値:
     (:)? と unconsScalar? は聞いた相手(選ばれたら分ける)、sliceSpan? と fromCodePoint? は
     作った値(成り立たなければ nullptr) *)
  let test_of a vs =
    match a.test, vs with
    | (Eq | Lt), [ va; vb ] -> (a, Printf.sprintf "pn_%s_b(%s, %s)" (test_name a.test) va.code vb.code, None)
    | Uncons, [ vx ] ->
        let x = own_base g fc vx in
        (a, Printf.sprintf "pn_list_nonempty(%s)" x, Some x)
    | UnconsScalar, [ vx ] ->
        let x = own_base g fc vx in
        (a, Printf.sprintf "pn_str_nonempty(%s)" x, Some x)
    | SliceSpan, [ vs; vsp ] ->
        let n = local_name g fc (if S.mem a.gbind (fv a.gbody) then mangle a.gbind else "piece") in
        emit fc "pn_val %s = pn_slice_span(%s, %s);" n vs.code vsp.code;
        (a, n ^ " != nullptr", Some n)
    | FromCodePoint, [ vn ] ->
        let n = local_name g fc (if S.mem a.gbind (fv a.gbody) then mangle a.gbind else "ch") in
        emit fc "pn_val %s = pn_from_code_point(%s);" n vn.code;
        (a, n ^ " != nullptr", Some n)
    | _ -> error ("テストの引数の数が合いません: " ^ test_name a.test)
  in
  let as_bool (a, c, tx) =
    let n = local_name g fc "c" in
    emit fc "bool %s = %s;" n c;
    ((a, c, tx), n)
  in
  let tested, conds =
    if single then begin
      let a = List.hd arms in
      let t = test_of a (seq g fc (later env bodies_fv) a.args) in
      let _, c, _ = t in
      ([ t ], [ c ])
    end
    else if List.for_all (fun a -> not (List.exists may_fail a.args)) (List.tl arms) then begin
      (* 2 本目からの引数が失敗しないなら、腕ごとに引数を作ってすぐ調べる *)
      let rec go = function
        | [] -> []
        | a :: rest ->
            let rest_fv = fv_list (List.concat_map (fun a -> a.args) rest) in
            let t = test_of a (seq g fc (later env (S.union bodies_fv rest_fv)) a.args) in
            let b = as_bool t in
            b :: go rest
      in
      List.split (go arms)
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
      let ts = List.map (fun (a, vs) -> test_of a vs) (split arms vs) in
      List.split (List.map as_bool ts)
    end
  in
  if not single then
    emit fc "if (%s > 1) pn_fail(\"%s\");" (String.concat " + " (List.map (fun c -> "(int)" ^ c) conds)) Core.overlap;
  let tail = res = None in
  (* 選ばれなかった腕の値を捨てる(sliceSpan? の nullptr は捨てない) *)
  let drop_others keep =
    List.iter
      (fun (a, _, tx) ->
        match tx with
        | Some t when Some t <> keep ->
            if a.test = SliceSpan || a.test = FromCodePoint then emit fc "if (%s) pn_drop(%s);" t t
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
        let b = local_name g fc (mangle a.gbind) in
        emit fc "pn_val %s = pn_uncons_scalar(%s);" b tx;
        finish g fc env { env with vars = M.add a.gbind b env.vars; owned = b :: env.owned } ~res a.gbody
    | Some tx -> (
        match a.gbody with
        | Open ([ h; t ], Var y, k) when y = a.gbind && not (S.mem y (fv k)) ->
            let vh = local_name g fc (mangle h) in
            let vt = local_name g fc (mangle t) in
            emit fc "pn_val %s, %s;" vh vt;
            emit fc "pn_uncons_split(%s, &%s, &%s);" tx vh vt;
            let env' = { env with vars = M.add t vt (M.add h vh env.vars); owned = vt :: vh :: env.owned } in
            finish g fc env env' ~res k
        | _ ->
            let b = local_name g fc (mangle a.gbind) in
            emit fc "pn_val %s = pn_uncons_pair(%s);" b tx;
            finish g fc env { env with vars = M.add a.gbind b env.vars; owned = b :: env.owned } ~res a.gbody)
  in
  let else_body () =
    drop_others None;
    finish g fc env env ~res e
  in
  let bs =
    gen_arms g fc env ~res (List.map (fun t -> (1, arm_body t)) tested @ [ ((if tail then 0 else 1), else_body) ])
  in
  declare_res fc res;
  List.iteri
    (fun i c ->
      emit fc "%s (%s) {" (if i = 0 then "if" else "} else if") c;
      add_lines fc (List.nth bs i))
    conds;
  let last = List.nth bs (List.length conds) in
  if tail then begin
    emit fc "}";
    add_lines fc last
  end
  else begin
    emit fc "} else {";
    add_lines fc last;
    emit fc "}"
  end

(* 直接呼びの引数を、書いた順に評価する。使わない引数は、評価したあとで捨てる。
   返すのは、内側の関数が捕まえる値(名前の辞書順)と、最後の引数 *)
and direct_parts g fc env (d : direct) args : v list * v =
  let vs = seq g fc env args in
  let init = List.filteri (fun i _ -> i < d.arity - 1) vs in
  let last = List.nth vs (d.arity - 1) in
  let tagged = List.combine d.init_params init in
  List.iter
    (fun (x, (v : v)) ->
      if not (List.mem x d.capnames) then
        match v.dup_of with Some _ -> () | None -> emit fc "pn_drop(%s);" (own_base g fc v))
    tagged;
  (List.map (fun x -> List.assoc x tagged) d.capnames, last)

(* lam を C の関数に切り出して、使う名前を捕まえたクロージャを作る。
   定義(大域の名前)は捕まえず、呼ばれたときに C の大域変数から読む。rec の組の仲間も、そうしてたがいに呼べる。
   中の関数は外の関数より先に書くので、前方宣言は要らない *)
and closure ?fork g fc env ~param ~body : v =
  let free = S.remove param (fv body) in
  S.iter
    (fun x -> if not (M.mem x env.vars) && not (List.mem_assoc x g.globals) then error ("未定義の名前: " ^ x))
    free;
  let caps = List.filter (fun x -> M.mem x env.vars) (S.elements free) in
  let fname =
    match Hashtbl.find_opt g.directs fc.def with
    | Some d when d.inner_body == body && d.inner_param = param -> d.dname
    | _ -> file_name g (fc.def ^ "_fn")
  in
  let fc2 = new_fc ~def:fc.def ~ind:1 in
  let a = local_name g fc2 (mangle param) in
  (* 捕まえた名前は、入口で pn_take して自分のものにする(関数が共有されていなければ移す) *)
  let taken =
    List.mapi
      (fun i x ->
        let c = local_name g fc2 (mangle x) in
        emit fc2 "pn_val %s = pn_take(clo, %d);" c i;
        (x, c))
      caps
  in
  let vars = List.fold_left (fun m (x, c) -> M.add x c m) M.empty taken in
  let vars = M.add param a vars in
  tail_expr g fc2 { vars; owned = a :: List.rev_map snd taken; after = S.empty } body;
  let header =
    Printf.sprintf "static pn_val %s(pn_obj *%s, pn_val %s)" fname (if caps = [] then "" else "clo") a
  in
  Buffer.add_string g.fns (header ^ " {\n");
  Buffer.add_buffer g.fns fc2.buf;
  Buffer.add_string g.fns "}\n\n";
  (* --par のレーンは、クロージャを作らずに、関数と捕まえる値をレーンの入れ物に置く *)
  let make = match fork with None -> "pn_closure(" | Some lane -> "pn_fork(&" ^ lane ^ ", " in
  match caps with
  | [] -> atom (Printf.sprintf "%s%s, 0, nullptr)" make fname)
  | _ ->
      (* あとで使わない名前は、クロージャへ移す *)
      let vs = List.map (use_var g fc env) caps in
      combine ~call:false
        (Printf.sprintf "%s%s, %d, (pn_val[]){ %s })" make fname (List.length caps)
           (String.concat ", " (List.map (fun v -> v.code) vs)))
        vs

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

let generate ?(lib : (string * export list) option) ?(par = false) ~(source : string) (groups : group list) : string =
  Hashtbl.reset seen_enums;
  let g =
    {
      directs = Hashtbl.create 16;
      consts = Hashtbl.create 16;
      statics = table [ "pn_unit"; "pn_nil"; "pn_tag1_unit"; "pn_tag2_unit" ];
      const_decls = Buffer.create 256;
      const_inits = Buffer.create 256;
      members = Buffer.create 256;
      fns = Buffer.create 4096;
      globals = [];
      global_names = Hashtbl.create 64;
      file_names = Hashtbl.create 64;
      all_names = Hashtbl.create 256;
      strs = 0;
    }
  in
  (* 公開する関数の C の名前は外から見えるので、ほかの名前より先に取っておく *)
  (match lib with
   | Some (modname, exports) ->
       List.iter
         (fun n ->
           Hashtbl.replace g.file_names n ();
           Hashtbl.replace g.all_names n ())
         ((modname ^ "_leaks") :: (modname ^ "_free") :: List.map (fun e -> e.cname) exports)
   | None -> ());
  (* 定義の名前を先に全部決める(関数の中の名前が、あとの定義の名前とぶつからないように) *)
  let names =
    List.concat_map
      (fun { defs; _ } ->
        List.map
          (fun d ->
            let base = if d.name = "main" then "main_value" else mangle d.name in
            (d, file_name g base))
          defs)
      groups
  in
  let cname (d : def) = List.assq d names in
  (* 直接呼べる定義を先に調べる。Lam を 2 枚以上重ねた定義で、引数の名前が重ならず、
     いちばん内側の関数が捕まえる値が PN_MAX_DIRECT 個以下のもの *)
  let direct_order = ref [] in
  List.iter
    (fun { defs; _ } ->
      List.iter
        (fun (d : def) ->
          let rec peel = function
            | Lam (x, b) ->
                let ps, inner = peel b in
                (x :: ps, inner)
            | e -> ([], e)
          in
          let ps, inner = peel d.value in
          let k = List.length ps in
          if k >= 2 && List.length (List.sort_uniq compare ps) = k then begin
            let init = List.filteri (fun i _ -> i < k - 1) ps in
            let last = List.nth ps (k - 1) in
            let capnames = List.filter (fun x -> List.mem x init) (S.elements (S.remove last (fv inner))) in
            if List.length capnames <= 8 then begin
              let dname = file_name g (cname d ^ "_direct") in
              Hashtbl.replace g.directs (cname d)
                { arity = k; init_params = init; inner_param = last; inner_body = inner; capnames; dname };
              direct_order := dname :: !direct_order
            end
          end)
        defs)
    groups;
  let init = new_fc ~def:"" ~ind:1 in
  let global_decls = Buffer.create 256 in
  let empty = { vars = M.empty; owned = []; after = S.empty } in
  List.iter
    (fun { recursive; defs } ->
      List.iter
        (fun d ->
          let c = cname d in
          (* C の名前が sara の名前と違うときは、コメントに元の名前を書く(コメントを閉じる字だけ避ける) *)
          if c = d.name then Buffer.add_string global_decls (Printf.sprintf "static pn_val %s;\n" c)
          else
            Buffer.add_string global_decls
              (Printf.sprintf "static pn_val %s; /* %s */\n" c (String.map (function '*' | '/' -> '_' | ch -> ch) d.name)))
        defs;
      (* rec の組は、値を作る前に仲間の名前を全部見えるようにする(値は関数なので、作るときには読まない) *)
      if recursive then begin
        List.iter
          (fun d -> match d.value with Lam _ -> () | _ -> error (d.name ^ " は rec の組の定義なのに、関数ではありません"))
          defs;
        List.iter (fun d -> g.globals <- (d.name, cname d) :: g.globals) defs
      end;
      List.iter
        (fun d ->
          init.def <- cname d;
          let v = expr g init empty d.value in
          (* --par: 大域の値は、作ったらすぐ不滅にする(どのスレッドからも読むだけになる)。main は main のスレッドだけが使う *)
          if par && d.name <> "main" then emit init "%s = pn_global(%s);" (cname d) v.code
          else emit init "%s = %s;" (cname d) v.code;
          if not recursive then g.globals <- (d.name, cname d) :: g.globals)
        defs)
    groups;
  let main_global =
    match List.assoc_opt "main" g.globals, lib with
    | Some c, _ -> c
    | None, Some _ -> ""
    | None, None -> error "main がありません"
  in
  let b = Buffer.create 8192 in
  let add = Buffer.add_string b in
  (match lib with
   | None when par ->
       add (Printf.sprintf "/* sara2c --par が %s から生成した ISO C23 のコード(並列束のレーンを、ほかのスレッドでも動かす) */\n" source);
       add "/* ビルド: cc -std=c2x -O2 -pthread prog.c -o prog(スレッドの数は環境変数 PN_THREADS) */\n\n";
       add "#define PN_PAR 1\n"
   | None ->
       add (Printf.sprintf "/* sara2c が %s から生成した ISO C23 のコード */\n" source);
       add "/* ビルド: cc -std=c2x -O2 prog.c -o prog */\n\n"
   | Some (m, _) ->
       add (Printf.sprintf "/* sara2c --lib が %s から生成した ISO C23 のコード(ライブラリ。main はない) */\n" source);
       add (Printf.sprintf "/* ビルド: cc -std=c2x -O2 -c %s_sara.c(公開する関数は %s_sara.h に宣言してある) */\n\n" m m);
       add "#define PN_LIB 1\n");
  add Runtime.header;
  (* 1 番目と 2 番目の構成子の名前(標準が決める)。別名(標準が付けたもの)も同じ値の名前にする *)
  add (Printf.sprintf "\n/* 1 番目と 2 番目の構成子(%s と %s)の名前 */\nenum : uint8_t { %s = PN_TAG_1, %s = PN_TAG_2 };\n"
         (Prelude.name_of_tag tag1) (Prelude.name_of_tag tag2) (upper_label tag1) (upper_label tag2));
  (let alias t =
     match tag_label t with l when l = upper_label t -> None | l -> Some (l, upper_label t)
   in
   match List.filter_map alias [ tag1; tag2 ] with
   | [] -> ()
   | xs ->
       add (Printf.sprintf "enum : uint8_t { %s };\n"
              (String.concat ", " (List.map (fun (a, u) -> a ^ " = " ^ u) xs))));
  add "\n/* ---- 定数と大域変数 ---- */\n";
  Buffer.add_buffer b g.const_decls;
  Buffer.add_buffer b global_decls;
  if !direct_order <> [] then begin
    add "\n/* ---- 直接呼ぶ関数の宣言 ---- */\n";
    List.iter (fun n -> add (Printf.sprintf "static pn_val %s(pn_obj *, pn_val);\n" n)) (List.rev !direct_order)
  end;
  if Buffer.length g.members > 0 then begin
    add "\n/* ---- 宣言した和の構成子の番号 ---- */\n";
    Buffer.add_buffer b g.members
  end;
  add "\n/* ---- 関数 ---- */\n\n";
  Buffer.add_buffer b g.fns;
  add "static void sara_consts(void) {\n";
  Buffer.add_buffer b g.const_inits;
  add "}\n\n";
  add "static void sara_init(void) {\n";
  Buffer.add_buffer b init.buf;
  add "}\n\n";
  if lib = None then begin
    add "static void sara_cleanup(void) {\n";
    List.iter (fun (_, c) -> add (Printf.sprintf "  pn_drop(%s);\n" c)) names;
    add "}\n\n"
  end;
  add "/* ---- 構成子の名前の表(和ごと。0 番目は使わない) ---- */\n";
  List.iteri
    (fun i sum ->
      add (Printf.sprintf "static const char *const pn_names_%d[] = { nullptr%s };\n" (i + 1)
             (String.concat ""
                (List.map (fun (c : Prelude.ctor) -> ", " ^ c_string c.cname) (Prelude.members sum)))))
    (Prelude.sums ());
  match lib with
  | Some (modname, exports) ->
      add (Printf.sprintf "\n#include \"%s_sara.h\"\n" modname);
      add "\n/* 最初の呼び出しで 1 回だけ(pthread_once)。作った値は、このあと不滅になる */\n";
      add "static void sara_lib_setup(void) {\n";
      List.iteri (fun i _ -> add (Printf.sprintf "  pn_sum_names[%d] = pn_names_%d;\n" (i + 1) (i + 1)))
        (Prelude.sums ());
      add "  pn_init();\n  sara_consts();\n  sara_init();\n}\n";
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
          let apply arg =
            List.fold_left
              (fun f (i, k) -> Printf.sprintf "pn_apply(%s, %s)" f (arg i k))
              (Printf.sprintf "pn_dup(%s)" global) (List.mapi (fun i k -> (i + 1, k)) e.params)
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
      Buffer.contents b
  | None ->
  add "\nint main(void) {\n";
  (* 構成子の名前の表(pn_show が使う): 和ごとに、タグ(1 始まり)で引く *)
  List.iteri (fun i _ -> add (Printf.sprintf "  pn_sum_names[%d] = pn_names_%d;\n" (i + 1) (i + 1)))
    (Prelude.sums ());
  add "  pn_init();\n  sara_consts();\n  sara_init();\n";
  add (Printf.sprintf "  fputs(\"main = \", stdout);\n  pn_show(stdout, %s);\n  fputc('\\n', stdout);\n"
         main_global);
  add "  sara_cleanup();\n  return pn_finish();\n}\n";
  Buffer.contents b
