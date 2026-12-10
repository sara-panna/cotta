(* Core の型の検査。Core の木を、利用者のシグネチャを頼りに見る。
   正本は saralib-std の core/check.sara。ここはその写しで、run.sh の [検査の差分] で同じ結果になるかを確かめる。

   できることは「当てはめ」まで(ML の推論は使わない):
   - シグネチャのある定義は、本体をシグネチャの型で確かめる。シグネチャの型変数(A)は、本体の中では
     ほかの型と取り替えられない固い名前として扱う。
   - 定義を使うところでは、シグネチャの型変数に、渡された型を当てはめる(List A に List Int なら A は Int)。
   - fn [ x |-> … ] の x の型は、外から決める(定義の頭ならシグネチャ、uncons の腕なら (先頭 | 残り))。
   - シグネチャのない定義は検査しない。使うところでは「わからない」として通す。
   わからないもの(型変数のまま)は、何とでも合うものとして通す。エラーにするのは、確実に合わないときだけ。 *)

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

(* 枝ごとの結果を 1 つにまとめる。2 レールなら、上は同じ型、下は並びを足し合わせる *)
let join (ts : ty list) : ty =
  match List.filter (fun t -> match prune t with TVar _ -> false | _ -> true) ts with
  | [] -> (match ts with t :: _ -> t | [] -> fresh ())
  | known ->
      if List.for_all (fun t -> match prune t with TSum _ -> true | _ -> false) known then begin
        let up = fresh () in
        let downs = ref [] in
        List.iter
          (fun t ->
            match prune t with
            | TSum (u, d) ->
                unify_or_error up u;
                (match prune d with TVar _ -> () | d -> downs := d :: !downs)
            | _ -> ())
          known;
        let down = match !downs with [] -> fresh () | ds -> mk_lane ds in
        let r = TSum (up, down) in
        List.iter (fun t -> match prune t with TVar _ -> unify t r | _ -> ()) ts;
        r
      end else begin
        let r = List.hd known in
        List.iter (fun t -> unify_or_error r t) ts;
        r
      end

(* 構成子の型(中身 => 和)。和の番号とタグから名前を引く *)
let ctor_type env s t =
  match List.find_opt (fun (c : Prelude.ctor) -> c.csumid = s && c.ctag = t) !Prelude.ctors with
  | None -> None
  | Some c -> Option.map instantiate (List.assoc_opt (c.csum ^ "." ^ c.cname) env.ctors)

(* strict: Core は検査を必要とする(わからないものは通さない)。false は、ふつうのファイルの試し(わからないものは通す) *)
type scope = { env : env; locals : (string * ty) list; known : (string * ty) list; strict : bool }

let unknown sc what = if sc.strict then raise (Error what) else fresh ()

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

let rec synth sc e : ty =
  match e with
  | Var x ->
      (match List.assoc_opt x sc.locals with
       | Some t -> t
       | None ->
           (match List.assoc_opt x sc.known with
            | Some t -> instantiate t
            | None -> unknown sc (x ^ " の型が決まりません(関数にはシグネチャが要ります)")))
  | Const (Int _) -> int
  | Const (Str _) -> str
  | Let (x, v, k) -> let tv = synth sc v in synth { sc with locals = (x, tv) :: sc.locals } k
  | App (Lam (x, b), a) ->
      (* その場で呼ぶ fn: 引数の型が、fn の引数の型になる(let と同じ) *)
      let ta = synth sc a in
      synth { sc with locals = (x, ta) :: sc.locals } b
  | App (f, a) ->
      (match prune (synth sc f) with
       | TFun (p, r) -> check sc a p; r
       | tf ->
           if sc.strict then raise (Error "呼ぶ関数の型が決まりません");
           let ta = synth sc a and r = fresh () in
           unify_or_error tf (TFun (ta, r));
           r)
  | Tuple xs -> TTup (List.map (fun x -> (None, synth sc x)) xs)
  | List xs ->
      let el = fresh () in
      List.iter (fun x -> unify_or_error el (synth sc x)) xs;
      TList el
  | Inject (s, t, p) ->
      (match ctor_type sc.env s t with
       | Some (TFun (pt, res)) -> check sc p pt; res
       | _ -> ignore (synth sc p); fresh ())
  | Proj (i, t) ->
      (match prune (synth sc t) with
       | TTup l when i >= 1 && i <= List.length l -> snd (List.nth l (i - 1))
       | TTup l -> raise (Error (Printf.sprintf "%d 番目を取ろうとしましたが、束の成分は %d つです" i (List.length l)))
       | TVar _ -> unknown sc "成分を取る束の型が決まりません"
       | t -> mismatch (TTup []) t)
  | Open (xs, t, k) ->
      let tt = synth sc t in
      let parts =
        match prune tt with
        | TTup l when List.length l = List.length xs -> List.map snd l
        | TTup l ->
            raise (Error (Printf.sprintf "%d つの名前で、%d つの束を開こうとしました" (List.length xs) (List.length l)))
        | TVar _ when xs = [] -> unify tt (TTup []); []
        | TVar _ ->
            if sc.strict then raise (Error "開く束の型が決まりません");
            let ps = List.map (fun _ -> fresh ()) xs in
            unify tt (TTup (List.map (fun p -> (None, p)) ps));
            ps
        | t -> mismatch (TTup (List.map (fun _ -> (None, fresh ())) xs)) t
      in
      synth { sc with locals = List.combine xs parts @ sc.locals } k
  | Lam (x, Open ([], Var y, k)) when x = y ->
      (* fn [ () |-> … ]: () で受けるので、引数の型が決まる *)
      TFun (TTup [], synth { sc with locals = (x, TTup []) :: sc.locals } k)
  | Lam (x, b) ->
      if sc.strict then raise (Error ("fn [ " ^ x ^ " |-> … ] の引数の型が、外から決まりません"));
      let tx = fresh () in
      TFun (tx, synth { sc with locals = (x, tx) :: sc.locals } b)
  | Prim ((Add | Sub | Mul | Div | Mod), [ a; b ]) -> check sc a int; check sc b int; int
  | Prim (Cons, [ h; t ]) ->
      let th = synth sc h in
      check sc t (TList th);
      TList th
  | Prim (_, xs) -> List.iter (fun x -> ignore (synth sc x)) xs; fresh ()
  | Switch (s, arms, fb) ->
      let ts = synth sc s in
      let results = List.map (fun (a : arm) -> arm_type sc ts a) arms in
      (* 2 つ以上の和の構成子が並ぶなら、流れてくる値はそれらの型の並び(下のレーンの中身) *)
      let ress =
        List.filter_map (fun (a : arm) -> Option.map (function TFun (_, r) -> r | r -> r) (ctor_type sc.env a.sum a.tag)) arms
      in
      let sums = List.sort_uniq compare (List.map (fun (a : arm) -> a.sum) arms) in
      (match sums, prune ts with
       | [ _ ], TLane _ -> lane_fits ts (mk_lane ress)   (* 下のレーンの並びの一部を分ける(残りは else) *)
       | [ _ ], _ -> List.iter (fun r -> unify_or_error ts r) (match ress with r :: _ -> [ r ] | [] -> [])
       | _, TVar _ -> unify ts (mk_lane ress)
       | _ -> lane_fits ts (mk_lane ress));
      (match prune ts with
       | TVar _ -> ignore (unknown sc "分ける値の型が決まりません")
       | _ -> ());
      (if fb = None then
         match missing_arms ts arms with
         | Some c -> raise (Error (c ^ " の枝がありません"))
         | None -> ());
      let bodies = List.map (fun f -> f ()) results in
      let e = match fb with Some f -> [ synth { sc with locals = (f.ebind, ts) :: sc.locals } f.ebody ] | None -> [] in
      join (bodies @ e)
  | Guard (arms, e) ->
      let bodies =
        List.map
          (fun g ->
            let bind =
              match g.test, g.args with
              | (Eq | Lt), [ a; b ] ->
                  let ta = synth sc a and tb = synth sc b in
                  (try unify ta tb
                   with Mismatch _ ->
                     let ctx = new_names () in
                     raise (Error (Printf.sprintf "型の違う値は比べられません: %s と %s" (show ctx ta) (show ctx tb))));
                  (match g.test, prune ta with
                   | _, TVar _ -> ignore (unknown sc "比べる値の型が決まりません")
                   | Eq, t when has_fun t -> raise (Error "関数は比べられません")
                   | Lt, TCon (("Int" | "Str"), []) -> ()
                   | Lt, t when List.mem (match t with TCon (n, _) -> n | _ -> "") numeric -> ()
                   | Lt, t -> raise (Error ("< で比べられるのは Int と Str だけです(" ^ show (new_names ()) t ^ ")"))
                   | _ -> ());
                  TTup []
              | Uncons, [ xs ] ->
                  let el = fresh () in
                  check sc xs (TList el);
                  TTup [ (None, el); (None, TList el) ]
              | _, args -> List.iter (fun a -> ignore (synth sc a)) args; fresh ()
            in
            synth { sc with locals = (g.gbind, bind) :: sc.locals } g.gbody)
          arms
      in
      join (bodies @ [ synth sc e ])

(* 枝 1 つ。構成子の中身の型で受けて、本体の型を返す(本体は、和の型が決まってから見る) *)
and arm_type sc ts (a : arm) : unit -> ty =
  match ctor_type sc.env a.sum a.tag with
  | Some (TFun (pt, res)) ->
      (match prune ts, prune res with
       | (TSum _ as s), (TSum _ as r) -> unify_or_error s r
       | _ -> ());
      fun () -> synth { sc with locals = (a.bind, pt) :: sc.locals } a.body
  | _ -> fun () -> synth { sc with locals = (a.bind, unknown sc "枝の構成子の型が決まりません") :: sc.locals } a.body

(* 期待する型 want に合わせて見る。fn は、引数の型を外から決める *)
and check sc e want =
  match e, prune want with
  | Lam (x, b), TFun (p, r) -> check { sc with locals = (x, p) :: sc.locals } b r
  | _ -> fits want (synth sc e)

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
   - シグネチャのない値の定義は、式から型を組み立てて、下の定義で使う。
   - strict(Core は検査を必要とする)では、シグネチャのない関数はエラー *)
let check_groups ?(strict = false) (src : string) (groups : Core.group list) : (int * string) option =
  let env = add_source (Lazy.force std_env) src in
  let user = add_source empty src in
  let known = ref user.sigs in
  let sc () = { env; locals = []; known = !known; strict } in
  let is_fun = function Lam _ -> true | _ -> false in
  List.find_map
    (fun (g : Core.group) ->
      List.find_map
        (fun (d : Core.def) ->
          let at m = Some (line_of_def src d.name, d.name ^ ": " ^ m) in
          match List.assoc_opt d.name user.sigs with
          | Some t ->
              (try check (sc ()) d.value (rigid t); None with Error m -> at m)
          | None when is_fun d.value || g.recursive ->
              if strict then at "関数にはシグネチャが要ります" else None
          | None ->
              (try
                 let t = synth (sc ()) d.value in
                 known := (d.name, t) :: !known;
                 None
               with Error m -> if strict then at m else None))
        g.defs)
    groups
