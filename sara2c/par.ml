(* sara2c --par: 並列束のレーンを、ほかのスレッドでも動かせる形に書き換える(Core から Core へ)。

   仕様では、並列束 ( a | b | c ) の各レーンは独立に計算する。重いレーン(呼び出しを含むもの)が 2 つ以上ある束を、次の形にする:

     ( a | b | c )   (a、b、c が重い)
     ==>  let %pt2 = %par_fork (fn [ %pu |-> b ]) in
          let %pt3 = %par_fork (fn [ %pu |-> c ]) in
          let %pv1 = a in
          let %pv2 = %par_join %pt2 in
          let %pv3 = %par_join %pt3 in
          ( %pv1 | %pv2 | %pv3 )

   - 最初の重いレーンより左のレーンは、先にその場で計算する(軽いので)。
   - 最初の重いレーンより右のレーンは、重ければレーン(%par_fork)にし、軽ければ、join の並びの中のその位置でその場で計算する。
     こうすると、エラーは、ふつうに左から右へ計算したときと同じ順に出る(ランタイムの pn_join が、左から順に受け取る)。
   - 失敗しない軽いレーン(名前、定数、関数を作るだけ)は、最後の束の中にそのまま残す。
   - %par_fork と %par_join は cgen が pn_fork と pn_join にする。% で始まる名前は利用者が書けない。 *)

open Core

let fork_name = "%par_fork"
let join_name = "%par_join"

let counter = ref 0

let fresh base =
  incr counter;
  Printf.sprintf "%%%s%d" base !counter

(* 呼び出しを含むか(関数の本体の中は数えない。関数を作るだけなら呼ばない) *)
let rec heavy = function
  | App _ -> true
  | Lam _ | Var _ | Const _ -> false
  | Let (_, v, k) -> heavy v || heavy k
  | Tuple xs | List xs | Prim (_, xs) -> List.exists heavy xs
  | Inject (_, _, p) | Proj (_, p) -> heavy p
  | Open (_, t, k) -> heavy t || heavy k
  | Switch (s, arms, e) ->
      heavy s || List.exists (fun (a : arm) -> heavy a.body) arms
      || (match e with Some f -> heavy f.ebody | None -> false)
  | Guard (arms, e) -> heavy e || List.exists (fun a -> List.exists heavy a.args || heavy a.gbody) arms

(* 評価すると失敗しうるか(cgen の may_fail と同じ) *)
let rec may_fail = function
  | Var _ | Const _ | Lam _ -> false
  | Tuple xs | List xs -> List.exists may_fail xs
  | Inject (_, _, p) -> may_fail p
  | Let (_, v, k) -> may_fail v || may_fail k
  | Open _ | App _ | Prim _ | Proj _ | Switch _ | Guard _ -> true

let rec rewrite (e : core) : core =
  match e with
  | Var _ | Const _ -> e
  | Let (x, v, k) -> Let (x, rewrite v, rewrite k)
  | App (a, b) -> App (rewrite a, rewrite b)
  | Tuple xs -> bundle (List.map rewrite xs)
  | List xs -> List (List.map rewrite xs)
  | Prim (p, xs) -> Prim (p, List.map rewrite xs)
  | Inject (s, t, p) -> Inject (s, t, rewrite p)
  | Proj (i, p) -> Proj (i, rewrite p)
  | Open (xs, t, k) -> Open (xs, rewrite t, rewrite k)
  | Lam (x, b) -> Lam (x, rewrite b)
  | Switch (s, arms, f) ->
      Switch
        ( rewrite s,
          List.map (fun (a : arm) -> { a with body = rewrite a.body }) arms,
          Option.map (fun f -> { f with ebody = rewrite f.ebody }) f )
  | Guard (arms, f) ->
      Guard (List.map (fun a -> { a with args = List.map rewrite a.args; gbody = rewrite a.gbody }) arms, rewrite f)

and bundle xs =
  if List.length (List.filter heavy xs) < 2 then Tuple xs
  else begin
    let lanes = List.mapi (fun i x -> (i, x)) xs in
    let first = fst (List.find (fun (_, x) -> heavy x) lanes) in
    (* 各レーンの、最後の束での形(名前か、元の式のまま) *)
    let slot = Array.of_list xs in
    let pre = ref [] and forks = ref [] and post = ref [] in
    List.iter
      (fun (i, x) ->
        if i < first then begin
          if may_fail x then begin
            let v = fresh "pv" in
            pre := (v, x) :: !pre;
            slot.(i) <- Var v
          end
        end
        else if i = first then begin
          let v = fresh "pv" in
          post := (v, x) :: !post;
          slot.(i) <- Var v
        end
        else if heavy x then begin
          let t = fresh "pt" and v = fresh "pv" in
          forks := (t, App (Var fork_name, Lam (fresh "pu", x))) :: !forks;
          post := (v, App (Var join_name, Var t)) :: !post;
          slot.(i) <- Var v
        end
        else if may_fail x then begin
          let v = fresh "pv" in
          post := (v, x) :: !post;
          slot.(i) <- Var v
        end)
      lanes;
    let body = Tuple (Array.to_list slot) in
    List.fold_right (fun (x, v) k -> Let (x, v, k)) (List.rev !pre @ List.rev !forks @ List.rev !post) body
  end

let program (groups : group list) : group list =
  List.map (fun (g : group) -> { g with defs = List.map (fun (d : def) -> { d with value = rewrite d.value }) g.defs }) groups
