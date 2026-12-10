(* Core の型の検査。Core の木を、利用者のシグネチャを頼りに見る。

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

type scope = { env : env; locals : (string * ty) list; known : (string * ty) list }

let rec synth sc e : ty =
  match e with
  | Var x ->
      (match List.assoc_opt x sc.locals with
       | Some t -> t
       | None -> (match List.assoc_opt x sc.known with Some t -> instantiate t | None -> fresh ()))
  | Const (Int _) -> int
  | Const (Str _) -> str
  | Let (x, v, k) -> let tv = synth sc v in synth { sc with locals = (x, tv) :: sc.locals } k
  | App (f, a) ->
      (match prune (synth sc f) with
       | TFun (p, r) -> check sc a p; r
       | tf ->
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
       | _ -> fresh ())
  | Open (xs, t, k) ->
      let tt = synth sc t in
      let parts =
        match prune tt with
        | TTup l when List.length l = List.length xs -> List.map snd l
        | TTup l ->
            raise (Error (Printf.sprintf "%d つの名前で、%d つの束を開こうとしました" (List.length xs) (List.length l)))
        | TVar _ ->
            let ps = List.map (fun _ -> fresh ()) xs in
            unify tt (TTup (List.map (fun p -> (None, p)) ps));
            ps
        | _ -> List.map (fun _ -> fresh ()) xs
      in
      synth { sc with locals = List.combine xs parts @ sc.locals } k
  | Lam (x, b) ->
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
       | [ _ ], _ -> List.iter (fun r -> unify_or_error ts r) (match ress with r :: _ -> [ r ] | [] -> [])
       | _, TVar _ -> unify ts (mk_lane ress)
       | _ -> lane_fits ts (mk_lane ress));
      let bodies = List.map (fun f -> f ()) results in
      let e = match fb with Some f -> [ synth { sc with locals = (f.ebind, ts) :: sc.locals } f.ebody ] | None -> [] in
      join (bodies @ e)
  | Guard (arms, e) ->
      let bodies =
        List.map
          (fun g ->
            let bind =
              match g.test, g.args with
              | (Eq | Lt), [ a; b ] -> unify_or_error (synth sc a) (synth sc b); TTup []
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
  | _ -> fun () -> synth { sc with locals = (a.bind, fresh ()) :: sc.locals } a.body

(* 期待する型 want に合わせて見る。fn は、引数の型を外から決める *)
and check sc e want =
  match e, prune want with
  | Lam (x, b), TFun (p, r) -> check { sc with locals = (x, p) :: sc.locals } b r
  | _ -> fits want (synth sc e)

(* 定義の行(エラーの場所)。ソースの中で「名前 :=」の行を探す *)
let line_of_def src name =
  let lines = String.split_on_char '\n' src in
  let rec go i = function
    | [] -> 1
    | l :: rest ->
        let t = String.trim l in
        let starts p = String.length t >= String.length p && String.sub t 0 (String.length p) = p in
        if starts (name ^ " :=") || starts ("rec " ^ name ^ " :=") || starts (name ^ " ") && starts name
           && (try let i = String.index t ':' in i + 1 < String.length t && t.[i + 1] = '=' with Not_found -> false)
           && List.hd (String.split_on_char ' ' t) = name
        then i
        else go (i + 1) rest
  in
  go 1 lines

(* シグネチャのある定義を、1 つずつ確かめる。(行, メッセージ) *)
let check_groups (src : string) (groups : Core.group list) : (int * string) option =
  let env = add_source (Lazy.force std_env) src in
  let user = add_source empty src in
  let known = user.sigs in
  let sc = { env; locals = []; known } in
  List.find_map
    (fun (g : Core.group) ->
      List.find_map
        (fun (d : Core.def) ->
          match List.assoc_opt d.name user.sigs with
          | None -> None
          | Some t ->
              (try check sc d.value (rigid t); None
               with Error m -> Some (line_of_def src d.name, d.name ^ ": " ^ m)))
        g.defs)
    groups
