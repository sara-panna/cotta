(* Core の型の検査。Core の木を、利用者のシグネチャを頼りに見る。
   正本は saralib-std の core/check.sara。ここはその写しで、run.sh の [検査の差分] で同じ結果になるかを確かめる。

   できることは「当てはめ」まで(型を推論して埋めることはしない。外から型が決まらない fn [ ] の型を埋めるのは
   sara2core(saralib-std の core/typing.sara)の仕事で、Core には埋めた型を書く予定。2026-12-13 の決め):
   - シグネチャのある定義は、本体をシグネチャの型で確かめる。シグネチャの型変数(A)は、本体の中では
     ほかの型と取り替えられない固い名前として扱う。
   - 定義を使うところでは、シグネチャの型変数に、渡された型を当てはめる(List A に List Int なら A は Int)。
   - fn [ x |-> … ] の x の型は、外から決める(定義の頭ならシグネチャ、uncons の腕なら (先頭 | 残り))。
   - わからないものは通さない(Core は検査を必要とする)。

   形は正本と同じ「集めて、解く」。集める(gather)は、式の型と、確かめること(item)の列を返して、失敗しない。
   解く(solve)は、確かめることを並んだ順に見て、最初に見つかったことで止まる。
   正本は型変数を生まれた場所で名付けるが、ここは ref の型変数(Types.fresh)のままにしている。
   集めるあいだは何も当てはめないので、どちらでも同じ順に同じことが起きる。 *)

open Core
open Types

exception Error of string

(* シグネチャの型変数を、本体の中では固い名前にする *)
let rec rigid t =
  match t with
  | TGen n -> TCon (n, [])
  | TVar _ -> t
  | TCon (n, xs) -> TCon (n, List.map rigid xs)
  | TList a -> TList (rigid a)
  | TFun (a, b) -> TFun (rigid a, rigid b)
  | TSum (a, b) -> TSum (rigid a, rigid b)
  | TTup l -> TTup (List.map (fun (n, t) -> (n, rigid t)) l)
  | TLane l -> TLane (List.map rigid l)

let int = TCon ("Int", [])
let str = TCon ("Str", [])
let chr = TCon ("Char", [])

let mismatch a b =
  let ctx = new_names () in
  raise (Error (Printf.sprintf "型が合いません: %s と %s" (show ctx a) (show ctx b)))

let unify_or_error a b = try unify a b with Mismatch _ -> mismatch a b

(* 下のレーンの中身 got が、want の並びの中にあるか。同じ名前の型と合わせる *)
let lane_fits want got =
  let ws = lane_of want in
  List.iter
    (fun g ->
      match prune g with
      | TVar _ -> ()
      | g ->
          let k = lane_key g in
          let head s = match String.index_opt s ' ' with Some i -> String.sub s 0 i | None -> s in
          (match List.find_opt (fun w -> head (lane_key w) = head k) ws with
           | Some w -> unify_or_error w g
           | None ->
               (match ws with
                | [ w ] -> unify_or_error w g
                | _ -> mismatch want g)))
    (lane_of got)

(* want(シグネチャなど、受ける側)に got(式)が入るか。2 レールの下のレーンは、got の並びが want に含まれればよい *)
let rec fits want got =
  match prune want, prune got with
  | TSum (wu, wd), TSum (gu, gd) -> fits wu gu; (match prune wd, prune gd with
                                                  | TVar _, _ | _, TVar _ -> unify_or_error wd gd
                                                  | _ -> lane_fits wd gd)
  | _ -> unify_or_error want got

(* 構成子の型(中身 => 和)。和の番号とタグから名前を引く *)
let ctor_type env s t =
  match List.find_opt (fun (c : Prelude.ctor) -> c.csumid = s && c.ctag = t) !Prelude.ctors with
  | None -> None
  | Some c -> Option.map instantiate (List.assoc_opt (c.csum ^ "." ^ c.cname) env.ctors)

(* 型に関数が入っているか(関数は比べられない) *)
let rec has_fun t =
  match prune t with
  | TFun _ -> true
  | TList a -> has_fun a
  | TTup l -> List.exists (fun (_, t) -> has_fun t) l
  | TSum (a, b) -> has_fun a || has_fun b
  | TLane l -> List.exists has_fun l
  | TCon (_, xs) -> List.exists has_fun xs
  | TVar _ | TGen _ -> false

(* 枝が、和の構成子を全部受けているか。受けていなければ、足りない構成子の名前 *)
let missing_arms ts (arms : arm list) : string option =
  let has s t = List.exists (fun (a : arm) -> a.sum = s && a.tag = t) arms in
  let of_sum name =
    List.find_map
      (fun (c : Prelude.ctor) -> if c.csum = name && not (has c.csumid c.ctag) then Some c.cname else None)
      !Prelude.ctors
  in
  match prune ts with
  | TSum _ -> if not (has sum1 tag1) then Some (Prelude.name_of sum1 tag1)
              else if not (has sum1 tag2) then Some (Prelude.name_of sum1 tag2) else None
  | TCon (name, _) -> of_sum name
  | TLane l -> List.find_map (fun t -> match prune t with TCon (n, _) -> of_sum n | _ -> None) l
  | _ -> None

(* 枝の型 ts を 1 つにまとめて、r にする。up と down は、2 レールのときに使う型変数 *)
let join (ts : ty list) r up down =
  let is_var t = match prune t with TVar _ -> true | _ -> false in
  match List.filter (fun t -> not (is_var t)) ts with
  | [] -> (match ts with t :: _ -> unify_or_error r t | [] -> ())
  | known ->
      if List.for_all (fun t -> match prune t with TSum _ -> true | _ -> false) known then begin
        let downs = ref [] in
        List.iter
          (fun t ->
            match prune t with
            | TSum (u, d) ->
                unify_or_error up u;
                if not (is_var d) then downs := d :: !downs
            | _ -> ())
          known;
        let sum = TSum (up, (match !downs with [] -> down | ds -> mk_lane ds)) in
        unify_or_error r sum;
        List.iter (fun t -> if is_var t then unify_or_error t sum) ts
      end else begin
        let k = List.hd known in
        List.iter (fun t -> unify_or_error k t) ts;
        unify_or_error r k
      end

(* ---- 集める ---- *)

(* 確かめること。解くときに、並んだ順に見る *)
type item =
  | Same of ty * ty                                    (* 同じ型 *)
  | Fits of ty * ty                                    (* 受ける側の型に、式の型が入る *)
  | Fail of string                                     (* 集めるときに見つかったこと *)
  | Pick of int * ty * ty                              (* 束の i 番目 *)
  | Unpack of int * ty * ty list                       (* 束を開く *)
  | Call of ty * ty * ty                               (* 呼ぶ: 関数、引数、結果 *)
  | Compare of test * ty * ty                          (* 比べる *)
  | Shape of ty * ty list * ty list * arm list * bool  (* 分ける: 値、枝の和、構成子の和の並び、枝、else がないか *)
  | Join of ty list * ty * ty * ty                     (* まとめる: 枝の型、結果、上、下 *)

(* lams: 名前に束縛した fn(Let (%…, Lam …))。引数の型は、呼ぶところで外から決める。
   中身は、束縛したところの locals と、引数の名前と本体(2026-12-13) *)
type scope = {
  env : env;
  locals : (string * ty) list;
  known : (string * ty) list;
  lams : (string * ((string * ty) list * string * core)) list;
}

(* 検査のあいだに名前へ結んだ型: (定義の名前, 局所の名前, 型)。局所の名前が "" なら、定義そのものの型。
   検査の結果には関わらない。sara2c が、生成する C の変数に型の名前を書くために読む(見た目だけに使う) *)
let bound : (string * string * ty) list ref = ref []
let bound_def = ref ""
let note x t = bound := (!bound_def, x, t) :: !bound

let with_local sc x t = note x t; { sc with locals = (x, t) :: sc.locals }

let is_made_name x = String.length x >= 1 && x.[0] = '%'

let lam_unknown x = Fail ("fn [ " ^ x ^ " |-> … ] の引数の型が、外から決まりません")

let rec gather sc e : ty * item list =
  match e with
  | Var x when not (List.mem_assoc x sc.locals) && List.mem_assoc x sc.lams ->
      (* 名前に束縛した fn を、呼ばずに使う: fn そのものとして見る *)
      let ls, y, b = List.assoc x sc.lams in
      gather { sc with locals = ls } (Lam (y, b))
  | Var x ->
      (match List.assoc_opt x sc.locals with
       | Some t -> (t, [])
       | None ->
           (match List.assoc_opt x sc.known with
            | Some t -> (instantiate t, [])
            | None -> (fresh (), [ Fail (x ^ " の型が決まりません(関数にはシグネチャが要ります)") ])))
  | Const (Int _) -> (int, [])
  | Const (Str _) -> (str, [])
  | Const (Char _) -> (chr, [])
  | Let (x, Lam (y, b), k) when is_made_name x ->
      (* コンパイラが名前に束縛した fn(枝の中の枝で、続きを何か所からも呼ぶとき)。
         引数の型は、呼ぶところで決める *)
      gather { sc with lams = (x, (sc.locals, y, b)) :: sc.lams } k
  | Let (x, v, k) ->
      let tv, iv = gather sc v in
      let tk, ik = gather (with_local sc x tv) k in
      (tk, iv @ ik)
  | App (f, a) when as_lam sc f <> None ->
      (* その場で呼ぶ fn: 引数の型が、fn の引数の型になる(let と同じ)。
         名前に束縛した fn(lams)と、fn を返す fn を呼んだもの(f () a)も同じ *)
      let sc', x, b, is = Option.get (as_lam sc f) in
      let ta, ia = gather sc a in
      let tb, ib = gather (with_local sc' x ta) b in
      (tb, is @ ia @ ib)
  | App (f, a) ->
      let tf, ifn = gather sc f in
      (match prune tf with
       | TFun (p, r) -> (r, ifn @ check sc a p)
       | _ ->
           let ta, ia = gather sc a in
           let r = fresh () in
           (r, ifn @ ia @ [ Call (tf, ta, r) ]))
  | Tuple xs ->
      let ts, is = gather_all sc xs in
      (TTup (List.map (fun t -> (None, t)) ts), is)
  | List xs ->
      let el = fresh () in
      (TList el, List.concat_map (fun x -> let t, i = gather sc x in i @ [ Same (el, t) ]) xs)
  | Inject (s, t, p) ->
      (match Option.map prune (ctor_type sc.env s t) with
       | Some (TFun (pt, res)) -> (res, check sc p pt)
       | _ -> let _, ip = gather sc p in (fresh (), ip))
  | Proj (i, t) ->
      let tt, it = gather sc t in
      let r = fresh () in
      (r, it @ [ Pick (i, tt, r) ])
  | Open (xs, t, k) ->
      let tt, it = gather sc t in
      let vs = List.map (fun _ -> fresh ()) xs in
      List.iter2 note xs vs;
      let tk, ik = gather { sc with locals = List.combine xs vs @ sc.locals } k in
      (tk, it @ [ Unpack (List.length xs, tt, vs) ] @ ik)
  | Lam (x, Open ([], Var y, k)) when x = y ->
      (* fn [ () |-> … ]: () で受けるので、引数の型が決まる *)
      let tk, ik = gather (with_local sc x (TTup [])) k in
      (TFun (TTup [], tk), ik)
  | Lam (x, _) -> (fresh (), [ lam_unknown x ])
  | Prim ((Add | Sub | Mul | Div | Mod), [ a; b ]) -> (int, check sc a int @ check sc b int)
  | Prim (Cons, [ h; t ]) ->
      let th, ih = gather sc h in
      (TList th, ih @ check sc t (TList th))
  | Prim (Concat, [ a ]) -> (str, check sc a (TList str))
  | Prim (CodePoint, [ a ]) -> (int, check sc a chr)
  | Prim (ToStr, [ a ]) -> (str, check sc a chr)
  | Prim (LenBytes, [ a ]) -> (int, check sc a str)
  | Prim (_, xs) -> let _, is = gather_all sc xs in (fresh (), is)
  | Switch (s, arms, fb) ->
      let ts, is = gather sc s in
      let sums, ress, bodies, ib = switch_arms sc arms in
      let r = fresh () and up = fresh () and down = fresh () in
      (match fb with
       | Some f ->
           let te, ie = gather (with_local sc f.ebind ts) f.ebody in
           (r, is @ [ Shape (ts, sums, ress, arms, false) ] @ ib @ ie @ [ Join (bodies @ [ te ], r, up, down) ])
       | None -> (r, is @ [ Shape (ts, sums, ress, arms, true) ] @ ib @ [ Join (bodies, r, up, down) ]))
  | Guard (arms, e) ->
      let parts =
        List.map
          (fun g ->
            let bt, ia = bind_of sc g.test g.args in
            let tb, ib = gather (with_local sc g.gbind bt) g.gbody in
            (tb, ia @ ib))
          arms
      in
      let te, ie = gather sc e in
      let r = fresh () and up = fresh () and down = fresh () in
      (r, List.concat_map snd parts @ ie @ [ Join (List.map fst parts @ [ te ], r, up, down) ])

(* 呼ぶと fn [ x |-> b ] になるもの: fn そのもの、名前に束縛した fn、それを呼んで fn が返るもの。
   本体を見る scope と、ここまでに確かめること *)
and as_lam sc f =
  match f with
  | Lam (x, b) -> Some (sc, x, b, [])
  | Var y when (not (List.mem_assoc y sc.locals)) && List.mem_assoc y sc.lams ->
      let ls, x, b = List.assoc y sc.lams in
      Some ({ sc with locals = ls }, x, b, [])
  | App (g, a) ->
      (match as_lam sc g with
       | Some (sc', x, Lam (x2, b2), is) ->
           let ta, ia = gather sc a in
           Some (with_local sc' x ta, x2, b2, is @ ia)
       | _ -> None)
  | _ -> None

(* 期待する型 want に合わせて見る。fn は、引数の型を外から決める *)
and check sc e want : item list =
  match e, prune want with
  | Lam (x, b), TFun (p, r) -> check (with_local sc x p) b r
  (* 束の期待する型は、成分ごとに渡す。fold_right ( fn [ (h | r) |-> … ] | fn [ () |-> … ] ) の腕の引数が、外から決まる。
     saralib-std の正本(core/check.sara)にはまだない *)
  | Tuple xs, TTup l when List.length xs = List.length l -> List.concat (List.map2 (fun x (_, t) -> check sc x t) xs l)
  | _ -> let t, is = gather sc e in is @ [ Fits (want, t) ]

and gather_all sc xs =
  let parts = List.map (gather sc) xs in
  (List.map fst parts, List.concat_map snd parts)

(* Switch の枝。枝の和の型、構成子の和の並び、本体の型、確かめること *)
and switch_arms sc (arms : arm list) =
  List.fold_right
    (fun (a : arm) (sums, ress, bodies, is) ->
      let ress =
        match ctor_type sc.env a.sum a.tag with
        | Some c -> (match c with TFun (_, r) -> r | r -> r) :: ress
        | None -> ress
      in
      match Option.map prune (ctor_type sc.env a.sum a.tag) with
      | Some (TFun (pt, res)) ->
          let tb, ib = gather (with_local sc a.bind pt) a.body in
          (res :: sums, ress, tb :: bodies, ib @ is)
      | _ -> (sums, ress, fresh () :: bodies, Fail "枝の構成子の型が決まりません" :: is))
    arms ([], [], [], [])

(* 腕が受け取るものの型。比べるテストは ()、Uncons は (先頭 | 残り) *)
and bind_of sc test args =
  match test, args with
  | Uncons, [ xs ] ->
      let el = fresh () in
      (TTup [ (None, el); (None, TList el) ], check sc xs (TList el))
  | UnconsScalar, [ s ] -> (TTup [ (None, chr); (None, str) ], check sc s str)
  | FromCodePoint, [ n ] -> (chr, check sc n int)
  | SliceSpan, [ s; sp ] -> (str, check sc s str @ check sc sp (TTup [ (None, int); (None, int) ]))
  | (Eq | Lt), [ a; b ] ->
      let ta, ia = gather sc a in
      let tb, ib = gather sc b in
      (TTup [], ia @ ib @ [ Compare (test, ta, tb) ])
  | _ -> let _, is = gather_all sc args in (fresh (), is)

(* ---- 解く ---- *)

let is_var t = match prune t with TVar _ -> true | _ -> false
let is_sum t = match prune t with TSum _ -> true | _ -> false

let step item =
  match item with
  | Same (a, b) -> unify_or_error a b
  | Fits (w, g) -> fits w g
  | Fail m -> raise (Error m)
  | Pick (i, tt, r) ->
      (match prune tt with
       | TTup l when i >= 1 && i <= List.length l -> unify_or_error r (snd (List.nth l (i - 1)))
       | TTup l -> raise (Error (Printf.sprintf "%d 番目を取ろうとしましたが、束の成分は %d つです" i (List.length l)))
       | TVar _ -> raise (Error "成分を取る束の型が決まりません")
       | t -> mismatch (TTup []) t)
  | Unpack (n, tt, vs) ->
      (match prune tt with
       | TTup l when List.length l = n -> unify_or_error (TTup (List.map (fun v -> (None, v)) vs)) (TTup l)
       | TTup l -> raise (Error (Printf.sprintf "%d つの名前で、%d つの束を開こうとしました" n (List.length l)))
       | TVar _ when n = 0 -> unify_or_error tt (TTup [])
       | TVar _ -> raise (Error "開く束の型が決まりません")
       | t -> mismatch (TTup (List.map (fun v -> (None, v)) vs)) t)
  | Call (tf, ta, r) ->
      (match prune tf with
       | TFun (p, res) -> fits p ta; unify_or_error r res
       | _ -> raise (Error "呼ぶ関数の型が決まりません"))
  | Compare (test, ta, tb) ->
      (try unify ta tb
       with Mismatch _ ->
         let ctx = new_names () in
         raise (Error (Printf.sprintf "型の違う値は比べられません: %s と %s" (show ctx ta) (show ctx tb))));
      (match test, prune ta with
       | _, TVar _ -> raise (Error "比べる値の型が決まりません")
       | Eq, t when has_fun t -> raise (Error "関数は比べられません")
       | Lt, TCon (n, xs) when List.mem n numeric || (n = "Str" && xs = []) -> ()
       | Lt, TCon ("Char", []) ->
           raise (Error "Char は < で比べません。順を比べるときは c -> codePoint で Int にします")
       | Lt, t -> raise (Error ("< で比べられるのは Int と Str だけです(" ^ show (new_names ()) t ^ ")"))
       | _ -> ())
  | Shape (ts, sums, ress, arms, need_all) ->
      (* 2 レールの和なら、分ける値の型を、枝の構成子の和の型にそろえる *)
      List.iter (fun res -> if is_sum ts && is_sum res then unify_or_error ts res) sums;
      (* 2 つ以上の和の構成子が並ぶなら、流れてくる値はそれらの型の並び(下のレーンの中身) *)
      let one_sum = match arms with a :: rest -> List.for_all (fun (b : arm) -> b.sum = a.sum) rest | [] -> false in
      (if one_sum then
         match prune ts with
         | TLane _ -> lane_fits ts (mk_lane ress)   (* 下のレーンの並びの一部を分ける(残りは else) *)
         | _ -> (match ress with r :: _ -> unify_or_error ts r | [] -> ())
       else if is_var ts then unify_or_error ts (mk_lane ress)
       else lane_fits ts (mk_lane ress));
      if is_var ts then raise (Error "分ける値の型が決まりません");
      if need_all then
        (match missing_arms ts arms with
         | Some c -> raise (Error (c ^ " の枝がありません"))
         | None -> ())
  | Join (ts, r, up, down) -> join ts r up down

let solve items = List.iter step items

(* 定義の行(エラーの場所)。ソースの中で「[rec] 名前 引数… :=」の行を探す *)
let line_of_def src name =
  let lines = String.split_on_char '\n' src in
  let words l = List.filter (( <> ) "") (String.split_on_char ' ' (String.trim l)) in
  let rec go i = function
    | [] -> 1
    | l :: rest ->
        let ws = match words l with "rec" :: ws -> ws | ws -> ws in
        (match ws with
         | n :: more when n = name && List.mem ":=" more -> i
         | _ -> go (i + 1) rest)
  in
  go 1 lines

(* 定義を上から順に確かめる。(行, メッセージ)
   - シグネチャのある定義は、本体をシグネチャの型で確かめる。
   - シグネチャのない関数(と、呼び合う組の定義)は、それだけでエラー(関数にはシグネチャが要る)。
   - シグネチャのない値の定義は、式から型を組み立てて、下の定義で使う。 *)
(* さらりのファイルのシグネチャ。隠されて付け替えた名前は、新しい名前で。(名前, 型) と (名前, (場所, ソース, 元の名前)) *)
let lib_sigs (libs : (string * string * (string * string) list) list) =
  List.concat_map
    (fun (rel, text, renames) ->
      List.map
        (fun (n, t) ->
          let n' = match List.assoc_opt n renames with Some y -> y | None -> n in
          ((n', t), (n', (rel, text, n))))
        (add_source empty text).sigs)
    libs
  |> List.split

let check_groups ?(libs = []) (src : string) (groups : Core.group list) : (int * string) option =
  let env = add_source (List.fold_left (fun e (_, t, _) -> add_source e t) (Lazy.force std_env) libs) src in
  let user = add_source empty src in
  let lsigs, lwhere = lib_sigs libs in
  (* 利用者が隠した名前のさらりのシグネチャは、利用者の定義には使わない(付け替えた名前のほうに付いている) *)
  let lsigs = List.filter (fun (n, _) -> not (List.mem_assoc n user.sigs)) lsigs in
  (* 標準の関数のうち、Core に足されたもの(map など)は、標準のシグネチャで知っている *)
  let defined = List.concat_map (fun (g : Core.group) -> List.map (fun (d : Core.def) -> d.name) g.defs) groups in
  let std_known =
    List.filter (fun (n, _) -> List.mem n defined && not (List.mem_assoc n user.sigs)) (Lazy.force std_env).sigs
  in
  let lib_known = List.filter (fun (n, _) -> List.mem n defined) lsigs in
  let known = ref (user.sigs @ lib_known @ std_known) in
  let sc () = { env; locals = []; known = !known; lams = [] } in
  bound := [];
  let is_fun = function Lam _ -> true | _ -> false in
  List.find_map
    (fun (g : Core.group) ->
      List.find_map
        (fun (d : Core.def) ->
          let at m =
            match List.assoc_opt d.name lwhere with
            | Some (rel, text, orig) when not (List.mem_assoc d.name user.sigs) ->
                Some (line_of_def text orig, "さらりの " ^ rel ^ " の " ^ orig ^ ": " ^ m)
            | _ -> Some (line_of_def src d.name, d.name ^ ": " ^ m)
          in
          (* 標準の関数(map など)は、標準のシグネチャで確かめる *)
          let own =
            match List.assoc_opt d.name user.sigs with
            | Some t -> Some t
            | None -> (match List.assoc_opt d.name lsigs with Some t -> Some t | None -> List.assoc_opt d.name (Lazy.force std_env).sigs)
          in
          bound_def := d.name;
          match own with
          | Some t -> note "" (rigid t); (try solve (check (sc ()) d.value (rigid t)); None with Error m -> at m)
          | None when is_fun d.value || g.recursive -> at "関数にはシグネチャが要ります"
          | None ->
              (try
                 let t, is = gather (sc ()) d.value in
                 solve is;
                 known := (d.name, t) :: !known;
                 note "" t;
                 None
               with Error m -> at m))
        g.defs)
    groups
