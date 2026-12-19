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

(* Switch の else を、枝と同じ形にして扱う(sum とタグが -1)。走査を枝と一緒に書くため *)
let else_arm (f : fallback) = { sum = -1; tag = -1; name = "else"; bind = f.ebind; body = f.ebody }
let all_arms arms e = arms @ Option.to_list (Option.map else_arm e)
let switch s (l : arm list) =
  let arms = List.filter (fun (a : arm) -> a.tag <> -1) l in
  let e = List.find_map (fun (a : arm) -> if a.tag = -1 then Some { ebind = a.bind; ebody = a.body } else None) l in
  Switch (s, arms, e)

let rec fv = function
  | Var x -> S.singleton x
  | Const _ -> S.empty
  | Let (x, v, k) -> S.union (fv v) (S.remove x (fv k))
  | App (a, b) -> S.union (fv a) (fv b)
  | Tuple xs | List xs | Prim (_, xs) -> List.fold_left (fun s e -> S.union s (fv e)) S.empty xs
  | Inject (_, _, p) -> fv p
  | Proj (_, t) -> fv t
  | Open (xs, t, k) -> S.union (fv t) (S.diff (fv k) (S.of_list xs))
  | Switch (s, arms, e) ->
      List.fold_left (fun acc (a : arm) -> S.union acc (S.remove a.bind (fv a.body))) (fv s) (all_arms arms e)
  | Lam (x, b) -> S.remove x (fv b)
  | Guard (arms, e) ->
      List.fold_left
        (fun acc g -> S.union acc (S.union (fvs g.args) (S.remove g.gbind (fv g.gbody))))
        (fv e) arms

and fvs xs = List.fold_left (fun s e -> S.union s (fv e)) S.empty xs

let rec bound = function
  | Var _ | Const _ -> S.empty
  | Let (x, v, k) -> S.add x (S.union (bound v) (bound k))
  | App (a, b) -> S.union (bound a) (bound b)
  | Tuple xs | List xs | Prim (_, xs) -> List.fold_left (fun s e -> S.union s (bound e)) S.empty xs
  | Inject (_, _, p) -> bound p
  | Proj (_, t) -> bound t
  | Open (xs, t, k) -> S.union (S.of_list xs) (S.union (bound t) (bound k))
  | Switch (s, arms, e) ->
      List.fold_left (fun acc (a : arm) -> S.add a.bind (S.union acc (bound a.body))) (bound s) (all_arms arms e)
  | Lam (x, b) -> S.add x (bound b)
  | Guard (arms, e) ->
      List.fold_left
        (fun acc g ->
          S.add g.gbind (List.fold_left (fun s x -> S.union s (bound x)) (S.union acc (bound g.gbody)) g.args))
        (bound e) arms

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
  | List xs -> List (List.map r xs)
  | Prim (p, xs) -> Prim (p, List.map r xs)
  | Inject (s, t, p) -> Inject (s, t, r p)
  | Proj (i, t) -> Proj (i, r t)
  | Open (xs, t, k) ->
      let ys = List.map fresh xs in
      Open (ys, r t, rename (List.combine xs ys @ env) k)
  | Switch (s, arms, e) ->
      switch (r s)
        (List.map
           (fun (a : arm) ->
             let b = fresh a.bind in
             { a with bind = b; body = rename ((a.bind, b) :: env) a.body })
           (all_arms arms e))
  | Lam (x, b) ->
      let y = fresh x in
      Lam (y, rename ((x, y) :: env) b)
  | Guard (arms, e) ->
      Guard
        ( List.map
            (fun g ->
              let b = fresh g.gbind in
              { g with args = List.map r g.args; gbind = b; gbody = rename ((g.gbind, b) :: env) g.gbody })
            arms,
          r e )

(* x の出現の数と、Lam の中にあるものがあるか *)
let occ x e =
  let n = ref 0 and under = ref false in
  let rec go inside = function
    | Var y -> if y = x then (incr n; if inside then under := true)
    | Const _ -> ()
    | Let (_, v, k) -> go inside v; go inside k
    | App (a, b) -> go inside a; go inside b
    | Tuple xs | List xs | Prim (_, xs) -> List.iter (go inside) xs
    | Inject (_, _, p) -> go inside p
    | Proj (_, t) -> go inside t
    | Open (_, t, k) -> go inside t; go inside k
    | Switch (s, arms, e) -> go inside s; List.iter (fun (a : arm) -> go inside a.body) (all_arms arms e)
    | Lam (_, b) -> go true b
    | Guard (arms, e) ->
        List.iter (fun g -> List.iter (go inside) g.args) arms;
        List.iter (fun g -> go inside g.gbody) arms;
        go inside e
  in
  go false e;
  (!n, !under)

let rec subst x v = function
  | Var y when y = x -> v
  | (Var _ | Const _) as e -> e
  | Let (y, a, k) -> Let (y, subst x v a, subst x v k)
  | App (a, b) -> App (subst x v a, subst x v b)
  | Tuple xs -> Tuple (List.map (subst x v) xs)
  | List xs -> List (List.map (subst x v) xs)
  | Prim (p, xs) -> Prim (p, List.map (subst x v) xs)
  | Inject (s, t, p) -> Inject (s, t, subst x v p)
  | Proj (i, t) -> Proj (i, subst x v t)
  | Open (ys, t, k) -> Open (ys, subst x v t, subst x v k)
  | Switch (s, arms, e) ->
      switch (subst x v s) (List.map (fun (a : arm) -> { a with body = subst x v a.body }) (all_arms arms e))
  | Lam (y, b) -> Lam (y, subst x v b)
  | Guard (arms, e) ->
      Guard (List.map (fun g -> { g with args = List.map (subst x v) g.args; gbody = subst x v g.gbody }) arms, subst x v e)

(* 副作用も失敗もなく、評価の順序に関わらない式 *)
let rec pure = function
  | Var _ | Const _ | Lam _ -> true
  | Tuple xs | List xs -> List.for_all pure xs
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
  | List xs -> in_list xs (fun xs' -> List xs')
  | Prim (p, xs) -> in_list xs (fun xs' -> Prim (p, xs'))
  | Inject (s, t, p) -> Option.map (fun p' -> Inject (s, t, p')) (place x v p)
  | Proj (i, t) -> Option.map (fun t' -> Proj (i, t')) (place x v t)
  | Open (ys, t, k) ->
      if List.mem x ys then None
      else if has t then Option.map (fun t' -> Open (ys, t', k)) (place x v t)
      else None
  | Switch (s, arms, e) ->
      (* 枝の中の評価は、条件つきになるので、入れない *)
      if has s && not (List.exists (fun (a : arm) -> has a.body) (all_arms arms e)) then
        Option.map (fun s' -> Switch (s', arms, e)) (place x v s)
      else None
  | Let (y, v1, k) ->
      if y = x then None
      else if has v1 then Option.map (fun v1' -> Let (y, v1', k)) (place x v v1)
      else if pure v1 && has k then Option.map (fun k' -> Let (y, v1, k')) (place x v k)
      else None
  | Guard (arms, e0) ->
      (* テストの引数は、腕を選ぶ前に全部評価する。腕の中と else は条件つきなので、入れない *)
      if has e0 || List.exists (fun g -> has g.gbody) arms then None
      else
        in_list (List.concat_map (fun g -> g.args) arms) (fun xs' ->
            let rec back arms xs =
              match arms with
              | [] -> []
              | g :: rest ->
                  let n = List.length g.args in
                  { g with args = List.filteri (fun i _ -> i < n) xs } :: back rest (List.filteri (fun i _ -> i >= n) xs)
            in
            Guard (back arms xs', e0))
  | _ -> None

let std_value g = List.assoc_opt g !std_defs

(* ---- 分岐の簡約 ----
   - 分かっている構成子への分岐: Switch (Inject (s, t, p), arms) → 合う枝だけ(Let (枝の名前, p, 本体))
   - 分岐の前の Let は外へ: Switch (Let (x, v, k), arms) → Let (x, v, Switch (k, arms))
   - 分岐の中の分岐(case-of-case): Switch (Switch (s0, 内の枝), 外の枝) → Switch (s0, 内の枝ごとに外の分岐)
     内の枝が構成子で終わるなら、外の枝のうち合うもの 1 つだけを入れる。(条件)? や ->? の展開で、
     Up / Down を作ってすぐ分け直していたものが、1 つの分岐になる。
     外の枝が 2 回以上写るときは、小さい枝だけにする(大きい枝を写すと、コードがふくらむ)。写しは名前を付け直す *)

let rec size = function
  | Var _ | Const _ -> 1
  | Let (_, v, k) | App (v, k) | Open (_, v, k) -> 1 + size v + size k
  | Tuple xs | List xs | Prim (_, xs) -> List.fold_left (fun n e -> n + size e) 1 xs
  | Inject (_, _, p) | Proj (_, p) | Lam (_, p) -> 1 + size p
  | Switch (s, arms, e) -> List.fold_left (fun n (a : arm) -> n + size a.body) (1 + size s) (all_arms arms e)
  | Guard (arms, e) ->
      List.fold_left (fun n g -> List.fold_left (fun n x -> n + size x) (n + size g.gbody) g.args) (1 + size e) arms

let rec ends_inject = function
  | Inject (s, t, _) -> Some (s, t)
  | Let (_, _, k) | Open (_, _, k) -> ends_inject k
  | _ -> None

(* 構成子で終わる式の、最後の Inject (s, t, p) を f s t p に置き換える *)
let rec put_into e f =
  match e with
  | Let (x, v, k) -> Let (x, v, put_into k f)
  | Open (xs, v, k) -> Open (xs, v, put_into k f)
  | Inject (s, t, p) -> f s t p
  | _ -> e

let small = 12

(* 内の分かれ道(Switch の枝、Guard の腕と else)の本体それぞれに、外の分岐を入れる。
   inner は(その道で束縛する名前, 本体)の列。入れたあとの本体の列を返す *)
let push_outer (inner : (string option * core) list) (outer : arm list) (oe : fallback option) : core list option =
  (* 構成子 (s, t) を受ける外の枝。なければ else(値そのものを受ける) *)
  let find s t =
    match List.find_opt (fun (o : arm) -> o.sum = s && o.tag = t) outer with
    | Some o -> Some o
    | None -> Option.map else_arm oe
  in
  let all = all_arms outer oe in
  let uses (o : arm) =
    List.fold_left
      (fun n (_, body) ->
        match ends_inject body with
        | None -> n + 1
        | Some (s, t) -> (match find s t with Some o' when o'.sum = o.sum && o'.tag = o.tag -> n + 1 | _ -> n))
      0 inner
  in
  let outer_fv = fv (Switch (Tuple [], outer, oe)) in
  let ok =
    List.for_all
      (fun (b, body) ->
        (match ends_inject body with None -> true | Some (s, t) -> find s t <> None)
        (* 内の道の束縛が、外の枝の自由な名前を捕まえないこと *)
        && S.is_empty
             (S.inter outer_fv (match b with Some b -> S.add b (bound body) | None -> bound body)))
      inner
    && List.for_all (fun (o : arm) -> uses o <= 1 || size o.body <= small) all
  in
  if not ok then None
  else begin
    let used = Hashtbl.create 8 in
    let take (o : arm) =
      if Hashtbl.mem used (o.sum, o.tag) then
        match rename [] (Switch (Tuple [], [ o ], None)) with
        | Switch (_, [ o' ], _) -> o'
        | _ -> o
      else (Hashtbl.add used (o.sum, o.tag) (); o)
    in
    Some
      (List.map
         (fun (_, body) ->
           match ends_inject body with
           | Some (s, t) ->
               let o = take (Option.get (find s t)) in
               (* else は札をはがさず、値そのものを受ける *)
               put_into body (fun s t p -> Let (o.bind, (if o.tag = -1 then Inject (s, t, p) else p), o.body))
           | None -> switch body (List.map take all))
         inner)
  end

let case_of_case s0 (inner : arm list) ie (outer : arm list) oe : core option =
  Option.map
    (fun bodies -> switch s0 (List.map2 (fun (a : arm) b -> { a with body = b }) (all_arms inner ie) bodies))
    (push_outer (List.map (fun (a : arm) -> (Some a.bind, a.body)) (all_arms inner ie)) outer oe)

(* 分岐の前のテスト: Switch (Guard (腕, else), 外の枝) → Guard (腕ごとに外の分岐, else にも外の分岐)。
   (:)? やセンサー (条件)? が Up / Down を作ってすぐ分け直していたものが、テストで直接分かれる *)
let case_of_guard (arms : garm list) e (outer : arm list) oe : core option =
  let inner = List.map (fun g -> (Some g.gbind, g.gbody)) arms @ [ (None, e) ] in
  Option.map
    (fun bodies ->
      let rec split arms bodies =
        match arms, bodies with
        | g :: rest, b :: bs -> let gs, e' = split rest bs in ({ g with gbody = b } :: gs, e')
        | [], [ e' ] -> ([], e')
        | _ -> assert false
      in
      let gs, e' = split arms bodies in
      Guard (gs, e'))
    (push_outer inner outer oe)

(* 引数の分かっているテストは、その場で調べる。分からなければ None *)
let known_test (g : garm) : core option option =
  match g.test, g.args with
  | Uncons, [ List (h :: t) ] when List.for_all pure (h :: t) -> Some (Some (Tuple [ h; List t ]))
  | Uncons, [ List [] ] -> Some None
  | Eq, [ Const a; Const b ] -> Some (if a = b then Some (Tuple []) else None)
  | Lt, [ Const (Int a); Const (Int b) ] -> Some (if Bigint.compare a b < 0 then Some (Tuple []) else None)
  | Lt, [ Const (Str a); Const (Str b) ] -> Some (if String.compare a b < 0 then Some (Tuple []) else None)
  | _ -> None

(* 枝が受けた値に、すぐ名前を付け直しているだけなら、枝で直接その名前で受ける
   (Up(%b) |-> %b -> n |-> … は Up(n) |-> …)。Lam の引数も同じ *)
let renamable (a : arm) =
  is_made a.bind
  && match a.body with Let (_, Var b, k) -> b = a.bind && not (S.mem b (fv k)) | _ -> false

let rename_arm (a : arm) =
  if renamable a then
    match a.body with Let (x, _, k) -> { a with bind = x; body = k } | _ -> a
  else a

let step e =
  match e with
  | Var g -> (match std_value g with Some v -> rename [] v | None -> e)
  | App (Lam (x, b), a) when is_made x -> Let (x, a, b)
  | App (Let (x, v, f), a) when is_made x && not (S.mem x (fv a)) -> Let (x, v, App (f, a))
  | Switch (Inject (s, t, p), arms, oe) ->
      (match List.find_opt (fun (a : arm) -> a.sum = s && a.tag = t) arms, oe with
       | Some a, _ -> Let (a.bind, p, a.body)
       | None, Some f -> Let (f.ebind, Inject (s, t, p), f.ebody)
       | None, None -> e)
  | Switch (Let (x, v, k), arms, oe) when not (S.mem x (fv (Switch (Tuple [], arms, oe)))) ->
      Let (x, v, Switch (k, arms, oe))
  | Switch (Open (xs, v, k), arms, oe) when not (List.exists (fun x -> S.mem x (fv (Switch (Tuple [], arms, oe)))) xs) ->
      Open (xs, v, Switch (k, arms, oe))
  (* 中身の分かっている束を開くなら、1 つずつの名前付けにする(数が違えば、止まるようにそのまま残す) *)
  | Open (xs, Tuple es, k) when List.length xs = List.length es ->
      List.fold_right2 (fun x e k -> Let (x, e, k)) xs es k
  (* 中身の分かっているリストに聞く・足すなら、その場で答えを作る(評価の順は先頭から、変わらない) *)
  | Guard (arms, e0) when List.for_all (fun g -> known_test g <> None) arms ->
      (* 全部の腕のテストが分かっていれば、選ぶ。2 つ以上成り立つときは、止まるようにそのまま残す *)
      (match List.filter_map (fun g -> Option.map (fun p -> (g, p)) (Option.get (known_test g))) arms with
       | [] -> e0
       | [ (g, p) ] -> Let (g.gbind, p, g.gbody)
       | _ -> e)
  | Prim (Cons, [ h; List t ]) -> List (h :: t)
  | Switch (Switch (s0, inner, ie), outer, oe) ->
      (match case_of_case s0 inner ie outer oe with Some e' -> e' | None -> e)
  | Switch (Guard (arms, e0), outer, oe) ->
      (match case_of_guard arms e0 outer oe with Some e' -> e' | None -> e)
  | Switch (s, arms, oe) when List.exists renamable (all_arms arms oe) ->
      switch s (List.map rename_arm (all_arms arms oe))
  | Guard (arms, e0) when List.exists (fun g -> renamable { sum = 0; tag = 0; name = ""; bind = g.gbind; body = g.gbody }) arms ->
      Guard
        ( List.map
            (fun g ->
              let a = rename_arm { sum = 0; tag = 0; name = ""; bind = g.gbind; body = g.gbody } in
              { g with gbind = a.bind; gbody = a.body })
            arms,
          e0 )
  | Lam (p, Let (x, Var p', k)) when is_made p && p = p' && not (S.mem p (fv k)) -> Lam (x, k)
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
    | List xs -> List (List.map once xs)
    | Prim (p, xs) -> Prim (p, List.map once xs)
    | Inject (s, t, p) -> Inject (s, t, once p)
    | Proj (i, t) -> Proj (i, once t)
    | Open (xs, t, k) -> Open (xs, once t, once k)
    | Switch (s, arms, oe) ->
        switch (once s) (List.map (fun (a : arm) -> { a with body = once a.body }) (all_arms arms oe))
    | Lam (x, b) -> Lam (x, once b)
    | Guard (arms, e0) ->
        Guard (List.map (fun g -> { g with args = List.map once g.args; gbody = once g.gbody }) arms, once e0)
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
  | Let (_, v, k) | App (v, k) | Open (_, v, k) -> (match mentions_std v with Some g -> Some g | None -> mentions_std k)
  | Tuple xs | List xs | Prim (_, xs) -> List.find_map mentions_std xs
  | Inject (_, _, p) | Proj (_, p) | Lam (_, p) -> mentions_std p
  | Switch (s, arms, oe) ->
      (match mentions_std s with
       | Some g -> Some g
       | None -> List.find_map (fun (a : arm) -> mentions_std a.body) (all_arms arms oe))
  | Guard (arms, e) ->
      (match List.find_map (fun g -> match List.find_map mentions_std g.args with
                                     | Some x -> Some x | None -> mentions_std g.gbody) arms with
       | Some x -> Some x
       | None -> mentions_std e)
