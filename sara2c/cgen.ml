(* cgen.ml -- Core から ISO C23 を生成する。
   値の所有権の約束(pn_rt.h と同じ):
   - expr が返す C の変数(や定数)は「所有している」値。使い終わったら drop する。
   - 変数を使うときは pn_dup して新しい参照を作る。ただし、持っている名前をそのあと使わないなら、
     dup せずに移す(Perceus と同じ。下の env.after)。捕まえた名前も、関数が共有されていなければ移す(pn_take)。
     こうすると、rev acc のように渡し続けるリストは持ち主が 1 人のままで、(:) がその場で書き込める。
   - 関数の末尾の位置(tail_expr)では、持っている名前を全部 drop してから
     pn_tailcall で return する。呼び出しは pn_apply のループが行うので、
     末尾再帰は C のスタックを積まない。 *)

open Core
module S = Set.Make (String)
module M = Map.Make (String)

exception Cgen_error of string

let error msg = raise (Cgen_error msg)

(* ---- 自由変数 ---- *)

let rec fv = function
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

type g = {
  mutable uid : int;
  consts : (string, string) Hashtbl.t; (* 定数の値 → C の名前 *)
  const_decls : Buffer.t;
  const_inits : Buffer.t;
  protos : Buffer.t;
  members : Buffer.t; (* 宣言した和の構成子の番号の名前(enum) *)
  fns : Buffer.t;
  mutable globals : (string * string) list; (* 定義の名前 → C の名前 *)
}

type fc = { buf : Buffer.t; mutable ind : int }

(* vars: Core の名前 → その値を指す C の式(借用)。owned: この関数が drop する変数。
   after: いま作っている式のあとで使う名前。持っている名前を、あとで使わないなら、最後に使うところで
   dup せずに移す(Perceus と同じ)。移したら C の変数に不滅の () を入れておくので、あとの drop は何もしない。
   どの枝で移したかを数えなくてよい *)
type env = { vars : string M.t; owned : string list; after : S.t }

let fresh g base =
  g.uid <- g.uid + 1;
  Printf.sprintf "%s%d" base g.uid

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

(* 定数は起動時に一度だけ作る不滅の値 *)
let const g c =
  let key, init =
    match c with
    | Int n ->
        ( "i" ^ Int64.to_string n,
          fun name -> Printf.sprintf "%s = pn_const_int(%s);" name (c_int n) )
    | Char c ->
        ( "c" ^ string_of_int c,
          fun name -> Printf.sprintf "%s = pn_const_char(%d);" name c )
    | Str s ->
        ( "s" ^ s,
          fun name ->
            Printf.sprintf "%s = pn_const_str(%s, %d);" name (c_string s)
              (String.length s) )
  in
  match Hashtbl.find_opt g.consts key with
  | Some name -> name
  | None ->
      let name = fresh g "k" in
      Hashtbl.add g.consts key name;
      Buffer.add_string g.const_decls (Printf.sprintf "static pn_val %s;\n" name);
      Buffer.add_string g.const_inits ("  " ^ init name ^ "\n");
      name

let lookup g env x =
  match M.find_opt x env.vars with
  | Some c -> c
  | None -> (
      match List.assoc_opt x g.globals with
      | Some c -> c
      | None -> error ("未定義の名前: " ^ x))

(* 不滅の定数(移してはいけない C の名前) *)
let is_static g c =
  List.mem c [ "pn_unit"; "pn_nil"; "pn_tag1_unit"; "pn_tag2_unit" ]
  || Hashtbl.fold (fun _ v acc -> acc || v = c) g.consts false

(* x をこのあと使わず、持っている(drop する予定の)名前なら、移せる *)
let movable g env x c =
  (not (S.mem x env.after)) && List.mem c env.owned && not (is_static g c)

(* 式 e を、あとで more の名前も使うとして作る *)
let later env more = { env with after = S.union more env.after }

let fv_list xs = List.fold_left (fun s e -> S.union s (fv e)) S.empty xs

let arms_fv arms = List.fold_left (fun acc (a : arm) -> S.union acc (S.remove a.bind (fv a.body))) S.empty arms

let drop_owned fc env = List.iter (fun v -> emit fc "pn_drop(%s);" v) env.owned

let prim_fn p = "pn_" ^ prim_name p

(* ---- 式 ---- *)

(* 値を計算して、その値を所有する C の変数(か不滅の定数)の名前を返す *)
let rec expr g fc env (e : core) : string =
  match e with
  | Var x ->
      let c = lookup g env x in
      let t = fresh g "t" in
      if movable g env x c then begin
        emit fc "pn_val %s = %s;" t c;
        emit fc "%s = pn_unit;" c
      end
      else emit fc "pn_val %s = pn_dup(%s);" t c;
      t
  | Const c -> const g c
  | Let (x, v, k) ->
      let tv = expr g fc (later env (S.remove x (fv k))) v in
      let env' = { env with vars = M.add x tv env.vars; owned = tv :: env.owned } in
      let r = expr g fc env' k in
      emit fc "pn_drop(%s);" tv;
      r
  | App (f, a) ->
      let tf = expr g fc (later env (fv a)) f in
      let ta = expr g fc env a in
      let t = fresh g "t" in
      emit fc "pn_val %s = pn_apply(%s, %s);" t tf ta;
      t
  | Tuple [] -> "pn_unit"   (* () は不滅の 0 個の組を 1 つだけ持つ *)
  | Tuple xs ->
      let ts = in_order g fc env xs in
      let t = fresh g "t" in
      emit fc "pn_val %s = pn_tuple(%d, (pn_val[]){ %s });" t (List.length ts)
        (String.concat ", " ts);
      t
  | Inject (s, tag, Tuple []) when s = sum1 && tag = tag1 -> "pn_tag1_unit"
  | Inject (s, tag, Tuple []) when s = sum1 && tag = tag2 -> "pn_tag2_unit"
  | Inject (s, tag, p) ->
      let tp = expr g fc env p in
      let t = fresh g "t" in
      emit fc "pn_val %s = pn_inject(%d, %d, %s);" t s tag tp;
      t
  | Proj (i, tup) ->
      let tt = expr g fc env tup in
      let t = fresh g "t" in
      emit fc "pn_val %s = pn_proj(%s, %d);" t tt i;
      t
  | Open (xs, t, k) ->
      let env', ts = open_tuple g fc env xs t k in
      let r = expr g fc env' k in
      List.iter (fun t -> emit fc "pn_drop(%s);" t) ts;
      r
  | Prim (p, [ a; b ]) ->
      let ta = expr g fc (later env (fv b)) a in
      let tb = expr g fc env b in
      let t = fresh g "t" in
      emit fc "pn_val %s = %s(%s, %s);" t (prim_fn p) ta tb;
      t
  | Prim ((Concat | CodePoint | LenBytes | ToStr) as p, [ a ]) ->
      let ta = expr g fc env a in
      let t = fresh g "t" in
      emit fc "pn_val %s = %s(%s);" t (prim_fn p) ta;
      t
  | Prim (p, _) -> error ("演算の引数の数が合いません: " ^ prim_name p)
  | Lam (x, b) -> closure g fc env ~param:x ~body:b
  | Switch (s, arms, e) -> switch g fc env ~tail:false s arms e
  | Guard (arms, e) -> guard g fc env ~tail:false arms e
  | List [] -> "pn_nil"   (* 空のリストは不滅の 1 つ *)
  | List xs ->
      let ts = in_order g fc env xs in
      let t = fresh g "t" in
      emit fc "pn_val %s = pn_list(%d, (pn_val[]){ %s });" t (List.length ts) (String.concat ", " ts);
      t

(* 左から順に作る。あとの式で使う名前は、まだ移さない *)
and in_order g fc env xs =
  let rec go = function
    | [] -> []
    | x :: rest ->
        let t = expr g fc (later env (fv_list rest)) x in
        t :: go rest
  in
  go xs

(* 束を開いて、成分を 1 つずつ名前に持つ(数が違えば実行時に止まる)。k は続き *)
and open_tuple g fc env xs t k =
  let tt = expr g fc (later env (S.diff (fv k) (S.of_list xs))) t in
  emit fc "pn_open_check(%s, %d);" tt (List.length xs);
  let ts =
    List.mapi
      (fun i _ ->
        let v = fresh g "t" in
        emit fc "pn_val %s = pn_dup(pn_field(%s, %d));" v tt (i + 1);
        v)
      xs
  in
  emit fc "pn_drop(%s);" tt;
  let vars = List.fold_left2 (fun m x v -> M.add x v m) env.vars xs ts in
  ({ env with vars; owned = List.rev_append ts env.owned }, ts)

(* 関数の末尾の位置。どの道も return で終わる *)
and tail_expr g fc env (e : core) : unit =
  match e with
  | App (f, a) ->
      let tf = expr g fc (later env (fv a)) f in
      let ta = expr g fc env a in
      drop_owned fc env;
      emit fc "return pn_tailcall(%s, %s);" tf ta
  | Let (x, v, k) ->
      let tv = expr g fc (later env (S.remove x (fv k))) v in
      tail_expr g fc { env with vars = M.add x tv env.vars; owned = tv :: env.owned } k
  | Open (xs, t, k) ->
      let env', _ = open_tuple g fc env xs t k in
      tail_expr g fc env' k
  | Switch (s, arms, e) -> ignore (switch g fc env ~tail:true s arms e)
  | Guard (arms, e) -> ignore (guard g fc env ~tail:true arms e)
  | _ ->
      let r = expr g fc env e in
      drop_owned fc env;
      emit fc "return %s;" r

(* 構成子の名前を、C の enum の名前にする: even → PN_EVEN。組ごとに enum を1つ出す。
   C の名前にならない字(' や末尾の ? など)を含むときや、同じ名前になってしまうとき
   (even と Even など)、PN_UP / PN_DOWN とぶつかるときは、PN_MEMBER_2 のように番号だけにする。
   stdio.h の EOF のようなマクロとぶつからないよう、PN_ を前につける *)
and member_labels g (arms : arm list) : arm -> string =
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

(* 和を受けて、構成子ごとに枝を分ける。
   Up と Down の2枝なら if / else、それ以外は switch。
   Up / Down の枝は、C では 上 / 下 と書く(生成するコードの先頭で PN_UP / PN_DOWN の別名にする)。
   宣言した和の枝は、名前から作った enum(PN_色_RED など)で書く。
   定数を左に置く(どの行も聞いているのは tag だから、上か下かを目で拾いやすい) *)
and switch g fc env ~tail s arms e : string =
  match arms, e with
  | a :: rest, None when List.for_all (fun (b : arm) -> b.sum = a.sum) rest -> switch_general g fc env ~tail s arms
  | _ -> switch_mixed g fc env ~tail s arms e

(* 別の和の構成子が並ぶ分岐(下のレーンの型を分ける)と、else のある分岐。
   (和の番号, タグ)を 1 つずつ確かめる。else は、札をはがさず値そのものを受ける *)
and switch_mixed g fc env ~tail s arms e : string =
  let all = Opt.all_arms arms e in
  let ts = expr g fc (later env (arms_fv all)) s in
  emit fc "(void)pn_tag(%s);" ts;
  let r = fresh g "r" in
  if not tail then emit fc "pn_val %s = nullptr;" r;
  let finish env' mine body =
    if tail then tail_expr g fc env' body
    else begin
      let v = expr g fc env' body in
      List.iter (fun b -> emit fc "pn_drop(%s);" b) mine;
      emit fc "%s = %s;" r v
    end
  in
  let indented f = fc.ind <- fc.ind + 1; f (); fc.ind <- fc.ind - 1 in
  List.iteri
    (fun i (a : arm) ->
      emit fc "%s (pn_is(%s, %d, %d)) {" (if i = 0 then "if" else "} else if") ts a.sum a.tag;
      indented (fun () ->
          let b = fresh g "b" in
          emit fc "pn_val %s = pn_dup(pn_payload(%s));" b ts;
          emit fc "pn_drop(%s);" ts;
          finish { env with vars = M.add a.bind b env.vars; owned = b :: env.owned } [ b ] a.body))
    arms;
  (match arms with [] -> emit fc "{" | _ -> emit fc "} else {");
  indented (fun () ->
      match e with
      | Some f -> finish { env with vars = M.add f.ebind ts env.vars; owned = ts :: env.owned } [ ts ] f.ebody
      | None -> emit fc "pn_fail(\"合う枝がありません\");");
  emit fc "}";
  if tail then (emit fc "unreachable();"; "") else r

(* テストで腕を 1 本選ぶ。値(Up / Down)は作らずに、C の比較と空かどうかで分ける。
   全部の腕の引数を書いた順に作ってから、テストを全部調べる。2 つ以上成り立てば止まる。
   (:)? の腕は、受けてすぐ (h | t) に開くなら、先頭と残りを直接名前に持つ *)
and guard g fc env ~tail (arms : garm list) e : string =
  let bodies_fv =
    List.fold_left (fun acc a -> S.union acc (S.remove a.gbind (fv a.gbody))) (fv e) arms
  in
  let ts = in_order g fc (later env bodies_fv) (List.concat_map (fun a -> a.args) arms) in
  let rec split arms ts =
    match arms with
    | [] -> []
    | a :: rest ->
        let n = List.length a.args in
        (a, List.filteri (fun i _ -> i < n) ts) :: split rest (List.filteri (fun i _ -> i >= n) ts)
  in
  (* 腕ごとに、成り立つかの C の変数と、腕が持つ値(所有):
     (:)? と unconsScalar? は聞いた相手(選ばれたら分ける)、sliceSpan? は切り出した Str(成り立たなければ nullptr) *)
  let tested =
    List.map
      (fun (a, ts) ->
        let c = fresh g "c" in
        match a.test, ts with
        | (Eq | Lt), [ ta; tb ] ->
            emit fc "bool %s = pn_%s_b(%s, %s);" c (test_name a.test) ta tb;
            (a, c, None)
        | Uncons, [ tx ] ->
            emit fc "bool %s = pn_list_nonempty(%s);" c tx;
            (a, c, Some tx)
        | UnconsScalar, [ tx ] ->
            emit fc "bool %s = pn_str_nonempty(%s);" c tx;
            (a, c, Some tx)
        | SliceSpan, [ ts; tsp ] ->
            let sl = fresh g "sl" in
            emit fc "pn_val %s = pn_slice_span(%s, %s);" sl ts tsp;
            emit fc "bool %s = %s != nullptr;" c sl;
            (a, c, Some sl)
        | FromCodePoint, [ tn ] ->
            let ch = fresh g "ch" in
            emit fc "pn_val %s = pn_from_code_point(%s);" ch tn;
            emit fc "bool %s = %s != nullptr;" c ch;
            (a, c, Some ch)
        | _ -> error ("テストの引数の数が合いません: " ^ test_name a.test))
      (split arms ts)
  in
  if List.length tested > 1 then
    emit fc "if (%s > 1) pn_fail(\"%s\");"
      (String.concat " + " (List.map (fun (_, c, _) -> "(int)" ^ c) tested))
      Core.overlap;
  let r = fresh g "r" in
  if not tail then emit fc "pn_val %s = nullptr;" r;
  let finish env' mine body =
    if tail then tail_expr g fc env' body
    else begin
      let v = expr g fc env' body in
      List.iter (fun b -> emit fc "pn_drop(%s);" b) mine;
      emit fc "%s = %s;" r v
    end
  in
  let indented f = fc.ind <- fc.ind + 1; f (); fc.ind <- fc.ind - 1 in
  (* 選ばれなかった腕の値を捨てる(sliceSpan? の nullptr は捨てない) *)
  let drop_others keep =
    List.iter
      (fun (a, _, tx) ->
        match tx with
        | Some t when Some t <> keep ->
            if a.test = SliceSpan || a.test = FromCodePoint then emit fc "if (%s) pn_drop(%s);" t t else emit fc "pn_drop(%s);" t
        | _ -> ())
      tested
  in
  List.iteri
    (fun i (a, c, tx) ->
      emit fc "%s (%s) {" (if i = 0 then "if" else "} else if") c;
      indented (fun () ->
          drop_others tx;
          match tx with
          | None -> finish { env with vars = M.add a.gbind "pn_unit" env.vars } [] a.gbody
          | Some tx when a.test = SliceSpan || a.test = FromCodePoint ->
              finish { env with vars = M.add a.gbind tx env.vars; owned = tx :: env.owned } [ tx ] a.gbody
          | Some tx when a.test = UnconsScalar ->
              let b = fresh g "b" in
              emit fc "pn_val %s = pn_uncons_scalar(%s);" b tx;
              finish { env with vars = M.add a.gbind b env.vars; owned = b :: env.owned } [ b ] a.gbody
          | Some tx -> (
              match a.gbody with
              | Open ([ h; t ], Var y, k) when y = a.gbind && not (S.mem y (fv k)) ->
                  let vh = fresh g "h" and vt = fresh g "t" in
                  emit fc "pn_val %s, %s;" vh vt;
                  emit fc "pn_uncons_split(%s, &%s, &%s);" tx vh vt;
                  let env' =
                    { env with vars = M.add t vt (M.add h vh env.vars); owned = vt :: vh :: env.owned }
                  in
                  finish env' [ vh; vt ] k
              | _ ->
                  let b = fresh g "b" in
                  emit fc "pn_val %s = pn_uncons_pair(%s);" b tx;
                  finish { env with vars = M.add a.gbind b env.vars; owned = b :: env.owned } [ b ] a.gbody)))
    tested;
  emit fc "} else {";
  indented (fun () ->
      drop_others None;
      finish env [] e);
  emit fc "}";
  if tail then (emit fc "unreachable();"; "") else r

and switch_general g fc env ~tail s arms : string =
  let ts = expr g fc (later env (arms_fv arms)) s in
  let tag_expr = Printf.sprintf "pn_tag(%s)" ts in
  let cond = Printf.sprintf "%s == %s" (tag_label tag1) tag_expr in
  let payload_expr = Printf.sprintf "pn_payload(%s)" ts in
  (* 構成子の正体は(和の番号, タグ) *)
  (match arms with
   | a :: _ -> emit fc "pn_check_sum(%s, %d);" ts a.sum
   | [] -> ());
  let r = fresh g "r" in
  if not tail then emit fc "pn_val %s = nullptr;" r;
  (* 1つの枝の中身。switch では末尾に break が要る *)
  let arm_body ~brk arm =
    let b = fresh g "b" in
    emit fc "pn_val %s = pn_dup(%s);" b payload_expr;
    emit fc "pn_drop(%s);" ts;
    let env' = { env with vars = M.add arm.bind b env.vars; owned = b :: env.owned } in
    if tail then tail_expr g fc env' arm.body
    else begin
      let v = expr g fc env' arm.body in
      emit fc "pn_drop(%s);" b;
      emit fc "%s = %s;" r v;
      if brk then emit fc "break;"
    end
  in
  let indented f = fc.ind <- fc.ind + 1; f (); fc.ind <- fc.ind - 1 in
  let find t = List.find_opt (fun a -> a.tag = t) arms in
  let builtin =
    List.for_all
      (fun (a : arm) -> (a.tag = tag1 || a.tag = tag2) && a.name = Prelude.name_of_tag a.tag)
      arms
  in
  (match (builtin, arms, find tag1, find tag2) with
   | true, [ _; _ ], Some u, Some d ->
       emit fc "if (%s) {" cond;
       indented (fun () -> arm_body ~brk:false u);
       emit fc "} else {";
       indented (fun () -> arm_body ~brk:false d);
       emit fc "}"
   | _ ->
       let label =
         if builtin then (fun (a : arm) -> tag_label a.tag)
         else member_labels g arms
       in
       emit fc "switch (%s) {" tag_expr;
       List.iter
         (fun arm ->
           emit fc "case %s: {" (label arm);
           indented (fun () -> arm_body ~brk:true arm);
           emit fc "}")
         arms;
       emit fc "default: pn_fail(\"合う枝がありません\");";
       emit fc "}");
  if tail then begin
    emit fc "unreachable();";
    ""
  end
  else r

(* lam を C の関数に切り出して、使う名前を捕まえたクロージャを作る。
   定義(大域の名前)は捕まえず、呼ばれたときに C の大域変数から読む。rec の組の仲間も、そうしてたがいに呼べる *)
and closure g fc env ~param ~body : string =
  let free = S.remove param (fv body) in
  S.iter
    (fun x ->
      if not (M.mem x env.vars) && not (List.mem_assoc x g.globals) then
        error ("未定義の名前: " ^ x))
    free;
  let caps = List.filter (fun x -> M.mem x env.vars) (S.elements free) in
  let fname = fresh g "fn" in
  let a = fresh g "a" in
  (* 捕まえた名前は、入口で pn_take して自分のものにする(関数が共有されていなければ移す)。引数が最後に勝つ *)
  let fc2 = { buf = Buffer.create 256; ind = 1 } in
  let taken =
    List.mapi
      (fun i x ->
        let c = fresh g "c" in
        emit fc2 "pn_val %s = pn_take(clo, %d);" c i;
        (x, c))
      caps
  in
  let vars = List.fold_left (fun m (x, c) -> M.add x c m) M.empty taken in
  let vars = M.add param a vars in
  tail_expr g fc2 { vars; owned = a :: List.rev_map snd taken; after = S.empty } body;
  let header =
    Printf.sprintf "static pn_val %s([[maybe_unused]] pn_obj *clo, pn_val %s)" fname a
  in
  Buffer.add_string g.protos (header ^ ";\n");
  Buffer.add_string g.fns (header ^ " {\n");
  Buffer.add_buffer g.fns fc2.buf;
  Buffer.add_string g.fns "}\n\n";
  let t = fresh g "t" in
  (match caps with
   | [] -> emit fc "pn_val %s = pn_closure(%s, 0, nullptr);" t fname
   | _ ->
       (* あとで使わない名前は、クロージャへ移す *)
       let moved = List.filter (fun x -> movable g env x (M.find x env.vars)) caps in
       emit fc "pn_val %s = pn_closure(%s, %d, (pn_val[]){ %s });" t fname
         (List.length caps)
         (String.concat ", "
            (List.map
               (fun x ->
                 let c = M.find x env.vars in
                 if List.mem x moved then c else "pn_dup(" ^ c ^ ")")
               caps));
       List.iter (fun x -> emit fc "%s = pn_unit;" (M.find x env.vars)) moved);
  t

(* ---- プログラム全体 ---- *)

let generate ~(source : string) (groups : group list) : string =
  Hashtbl.reset seen_enums;
  let g =
    {
      uid = 0;
      consts = Hashtbl.create 16;
      const_decls = Buffer.create 256;
      const_inits = Buffer.create 256;
      protos = Buffer.create 256;
      members = Buffer.create 256;
      fns = Buffer.create 4096;
      globals = [];
    }
  in
  let init = { buf = Buffer.create 1024; ind = 1 } in
  let global_decls = Buffer.create 256 in
  let empty = { vars = M.empty; owned = []; after = S.empty } in
  let count = ref 0 in
  List.iter
    (fun { recursive; defs } ->
      let named =
        List.map
          (fun d ->
            let gname = Printf.sprintf "g%d" !count in
            incr count;
            (* コメントの中なので、名前はそのまま書ける(UTF-8 も)。コメントを閉じる字だけ避ける *)
            let label = String.map (function '*' | '/' -> '_' | c -> c) d.name in
            Buffer.add_string global_decls (Printf.sprintf "static pn_val %s; /* %s */\n" gname label);
            (d, gname))
          defs
      in
      (* rec の組は、値を作る前に仲間の名前を全部見えるようにする(値は関数なので、作るときには読まない) *)
      if recursive then begin
        List.iter
          (fun (d, _) -> match d.value with Lam _ -> () | _ -> error (d.name ^ " は rec の組の定義なのに、関数ではありません"))
          named;
        List.iter (fun (d, gname) -> g.globals <- (d.name, gname) :: g.globals) named
      end;
      List.iter
        (fun (d, gname) ->
          let tv = expr g init empty d.value in
          emit init "%s = %s;" gname tv;
          if not recursive then g.globals <- (d.name, gname) :: g.globals)
        named)
    groups;
  let main_global =
    match List.assoc_opt "main" g.globals with
    | Some c -> c
    | None -> error "main がありません"
  in
  let b = Buffer.create 8192 in
  let add = Buffer.add_string b in
  add (Printf.sprintf "/* sara2c が %s から生成した ISO C23 のコード */\n" source);
  add "/* ビルド: cc -std=c2x -O2 prog.c -o prog */\n\n";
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
  add "\n/* ---- 宣言した和の構成子の番号 ---- */\n";
  Buffer.add_buffer b g.members;
  add "\n/* ---- 関数 ---- */\n";
  Buffer.add_buffer b g.protos;
  add "\n";
  Buffer.add_buffer b g.fns;
  add "static void sara_consts(void) {\n";
  Buffer.add_buffer b g.const_inits;
  add "}\n\n";
  add "static void sara_init(void) {\n";
  Buffer.add_buffer b init.buf;
  add "}\n\n";
  add "static void sara_cleanup(void) {\n";
  for i = 0 to !count - 1 do add (Printf.sprintf "  pn_drop(g%d);\n" i) done;
  add "}\n\n";
  add "/* ---- 構成子の名前の表(和ごと。0 番目は使わない) ---- */\n";
  List.iteri
    (fun i sum ->
      add (Printf.sprintf "static const char *const pn_names_%d[] = { nullptr%s };\n" (i + 1)
             (String.concat ""
                (List.map (fun (c : Prelude.ctor) -> ", " ^ c_string c.cname) (Prelude.members sum)))))
    (Prelude.sums ());
  add "\nint main(void) {\n";
  (* 構成子の名前の表(pn_show が使う): 和ごとに、タグ(1 始まり)で引く *)
  List.iteri (fun i _ -> add (Printf.sprintf "  pn_sum_names[%d] = pn_names_%d;\n" (i + 1) (i + 1)))
    (Prelude.sums ());
  add "  pn_init();\n  sara_consts();\n  sara_init();\n";
  add (Printf.sprintf "  fputs(\"main = \", stdout);\n  pn_show(stdout, %s);\n  fputc('\\n', stdout);\n"
         main_global);
  add "  sara_cleanup();\n  return pn_finish();\n}\n";
  Buffer.contents b
