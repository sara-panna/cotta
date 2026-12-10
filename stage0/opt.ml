(* opt.ml -- 標準(prelude.sara)の定義の展開と、展開でできたごみの片付け。

   糖衣(リストの <a, b>、(条件)?、ガード)の意味は、標準の中に sara で書いてある(std'cons、std'guard など)。
   コンパイラはそれらを「標準の定義の呼び出し」に展開して、ここでインライン展開する。
   遅延したい枝は、() を受ける関数(Lam)に包んで渡して、展開したあとの β 簡約で元の枝に戻る。

   片付けるのは、コンパイラが作った束縛(名前が % で始まるもの)だけ。利用者が付けた名前の束縛は変えない。
   % の名前は、標準の展開で作ったもの(%o)のほか、段のつなぎ(%x)、引数(%in)、枝の中身(%b)など。
   段のつなぎの Let や、構成子を関数にした (lam x (inject … x)) も片付くので、Core が元の sara と見比べられる形になる。
   - App (Lam (x, b), a)  →  Let (x, a, b)
   - Let (x, v, b)  で、x が 0 回: 捨てる(v が副作用なしのとき)
   - Let (x, v, b)  で、v が Var か () (0 個の組): 使う場所へ入れる
   - Let (x, v, b)  で、x が 1 回: v が副作用なしなら、使う場所へ入れる。
     副作用があるときは、評価の順序が変わらない位置(最初に評価される位置)のときだけ入れる
   どれも、名前の捕捉が起きないときだけ(展開した定義の束縛は、全部新しい名前にしてある)。 *)

open Core
module S = Set.Make (String)

let counter = ref 0
let fresh base = incr counter; Printf.sprintf "%%o%d%s" !counter base
let is_made x = String.length x >= 2 && x.[0] = '%'

(* 標準の定義(名前 → 値)。展開の対象 *)
let std_defs : (string * core) list ref = ref []

let rec fv = function
  | Var x -> S.singleton x
  | Const _ -> S.empty
  | Let (x, v, k) -> S.union (fv v) (S.remove x (fv k))
  | App (a, b) -> S.union (fv a) (fv b)
  | Tuple xs | Prim (_, xs) -> List.fold_left (fun s e -> S.union s (fv e)) S.empty xs
  | Inject (_, _, p) -> fv p
  | Proj (_, t) -> fv t
  | Switch (s, arms) ->
      List.fold_left (fun acc (a : arm) -> S.union acc (S.remove a.bind (fv a.body))) (fv s) arms
  | Lam (x, b) -> S.remove x (fv b)
  | Rec (f, x, b) -> S.remove f (S.remove x (fv b))

let rec bound = function
  | Var _ | Const _ -> S.empty
  | Let (x, v, k) -> S.add x (S.union (bound v) (bound k))
  | App (a, b) -> S.union (bound a) (bound b)
  | Tuple xs | Prim (_, xs) -> List.fold_left (fun s e -> S.union s (bound e)) S.empty xs
  | Inject (_, _, p) -> bound p
  | Proj (_, t) -> bound t
  | Switch (s, arms) ->
      List.fold_left (fun acc (a : arm) -> S.add a.bind (S.union acc (bound a.body))) (bound s) arms
  | Lam (x, b) -> S.add x (bound b)
  | Rec (f, x, b) -> S.add f (S.add x (bound b))

(* 束縛を全部新しい名前にして写す(展開のたびに) *)
let rec rename env e =
  let r = rename env in
  match e with
  | Var x -> (match List.assoc_opt x env with Some y -> Var y | None -> e)
  | Const _ -> e
  | Let (x, v, k) ->
      let y = fresh x in
      Let (y, r v, rename ((x, y) :: env) k)
  | App (a, b) -> App (r a, r b)
  | Tuple xs -> Tuple (List.map r xs)
  | Prim (p, xs) -> Prim (p, List.map r xs)
  | Inject (s, t, p) -> Inject (s, t, r p)
  | Proj (i, t) -> Proj (i, r t)
  | Switch (s, arms) ->
      Switch
        ( r s,
          List.map
            (fun (a : arm) ->
              let b = fresh a.bind in
              { a with bind = b; body = rename ((a.bind, b) :: env) a.body })
            arms )
  | Lam (x, b) ->
      let y = fresh x in
      Lam (y, rename ((x, y) :: env) b)
  | Rec (f, x, b) ->
      let f' = fresh f and x' = fresh x in
      Rec (f', x', rename ((x, x') :: (f, f') :: env) b)

(* x の出現の数と、Lam / Rec の中にあるものがあるか *)
let occ x e =
  let n = ref 0 and under = ref false in
  let rec go inside = function
    | Var y -> if y = x then (incr n; if inside then under := true)
    | Const _ -> ()
    | Let (_, v, k) -> go inside v; go inside k
    | App (a, b) -> go inside a; go inside b
    | Tuple xs | Prim (_, xs) -> List.iter (go inside) xs
    | Inject (_, _, p) -> go inside p
    | Proj (_, t) -> go inside t
    | Switch (s, arms) -> go inside s; List.iter (fun (a : arm) -> go inside a.body) arms
    | Lam (_, b) | Rec (_, _, b) -> go true b
  in
  go false e;
  (!n, !under)

let rec subst x v = function
  | Var y when y = x -> v
  | (Var _ | Const _) as e -> e
  | Let (y, a, k) -> Let (y, subst x v a, subst x v k)
  | App (a, b) -> App (subst x v a, subst x v b)
  | Tuple xs -> Tuple (List.map (subst x v) xs)
  | Prim (p, xs) -> Prim (p, List.map (subst x v) xs)
  | Inject (s, t, p) -> Inject (s, t, subst x v p)
  | Proj (i, t) -> Proj (i, subst x v t)
  | Switch (s, arms) ->
      Switch (subst x v s, List.map (fun (a : arm) -> { a with body = subst x v a.body }) arms)
  | Lam (y, b) -> Lam (y, subst x v b)
  | Rec (f, y, b) -> Rec (f, y, subst x v b)

(* 副作用も失敗もなく、評価の順序に関わらない式 *)
let rec pure = function
  | Var _ | Const _ | Lam _ | Rec _ -> true
  | Tuple xs -> List.for_all pure xs
  | Inject (_, _, p) -> pure p
  | _ -> false

(* x の唯一の出現が、評価でいちばん先に来る位置にあるとき、そこへ v を入れる。
   手前で評価されるものは、副作用のないものだけ(v の評価が、それらを追い越すため) *)
let rec place x v e : core option =
  let has c = S.mem x (fv c) in
  let in_list xs rebuild =
    let rec go acc = function
      | [] -> None
      | c :: rest ->
          if has c then Option.map (fun c' -> rebuild (List.rev_append acc (c' :: rest))) (place x v c)
          else if pure c then go (c :: acc) rest
          else None
    in
    go [] xs
  in
  match e with
  | Var y when y = x -> Some v
  | App (f, a) -> in_list [ f; a ] (function [ f'; a' ] -> App (f', a') | _ -> e)
  | Tuple xs -> in_list xs (fun xs' -> Tuple xs')
  | Prim (p, xs) -> in_list xs (fun xs' -> Prim (p, xs'))
  | Inject (s, t, p) -> Option.map (fun p' -> Inject (s, t, p')) (place x v p)
  | Proj (i, t) -> Option.map (fun t' -> Proj (i, t')) (place x v t)
  | Switch (s, arms) ->
      (* 枝の中の評価は、条件つきになるので、入れない *)
      if has s && not (List.exists (fun (a : arm) -> has a.body) arms) then
        Option.map (fun s' -> Switch (s', arms)) (place x v s)
      else None
  | Let (y, v1, k) ->
      if y = x then None
      else if has v1 then Option.map (fun v1' -> Let (y, v1', k)) (place x v v1)
      else if pure v1 && has k then Option.map (fun k' -> Let (y, v1, k')) (place x v k)
      else None
  | _ -> None

let std_value g = List.assoc_opt g !std_defs

let step e =
  match e with
  | Var g -> (match std_value g with Some v -> rename [] v | None -> e)
  | App (Lam (x, b), a) when is_made x -> Let (x, a, b)
  | App (Let (x, v, f), a) when is_made x && not (S.mem x (fv a)) -> Let (x, v, App (f, a))
  | Let (x, v, b) when is_made x ->
      let n, under = occ x b in
      let safe = S.is_empty (S.inter (fv v) (bound b)) && not (S.mem x (bound b)) in
      let atom = (match v with Var _ | Tuple [] -> true | _ -> false) in
      if n = 0 && pure v then b
      else if safe && n >= 1 && atom then subst x v b
      else if safe && n = 1 && (not under) && pure v then subst x v b
      else if safe && n = 1 && not under then
        (match place x v b with Some b' -> b' | None -> e)
      else e
  | _ -> e

let rec once e =
  let e =
    match e with
    | Var _ | Const _ -> e
    | Let (x, v, k) -> Let (x, once v, once k)
    | App (a, b) -> App (once a, once b)
    | Tuple xs -> Tuple (List.map once xs)
    | Prim (p, xs) -> Prim (p, List.map once xs)
    | Inject (s, t, p) -> Inject (s, t, once p)
    | Proj (i, t) -> Proj (i, once t)
    | Switch (s, arms) ->
        Switch (once s, List.map (fun (a : arm) -> { a with body = once a.body }) arms)
    | Lam (x, b) -> Lam (x, once b)
    | Rec (f, x, b) -> Rec (f, x, once b)
  in
  step e

(* 変わらなくなるまで。標準の定義どうしが呼び合っても、上限で止める *)
let simplify e =
  let rec go n e =
    let e' = once e in
    if e' = e || n >= 50 then e' else go (n + 1) e'
  in
  go 0 e

let rec mentions_std = function
  | Var g -> if std_value g <> None then Some g else None
  | Const _ -> None
  | Let (_, v, k) | App (v, k) -> (match mentions_std v with Some g -> Some g | None -> mentions_std k)
  | Tuple xs | Prim (_, xs) -> List.find_map mentions_std xs
  | Inject (_, _, p) | Proj (_, p) | Lam (_, p) | Rec (_, _, p) -> mentions_std p
  | Switch (s, arms) ->
      (match mentions_std s with
       | Some g -> Some g
       | None -> List.find_map (fun (a : arm) -> mentions_std a.body) arms)
