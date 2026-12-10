(* Core を、sara の順で見せる。
   定義の名前は頭に、することは右と下に(パタン 2「したいことが先に見える」)。
   データが先で、することは -> の後ろ(パタン 3「矢印の先には関数」)。

     App (f, x)            x -> f              App (App (f, c), x) は x -> f c
     Let (x, v, k)         v -> x |->          続きは次の行
     Switch (s, arms)      s -> { Up(x) |-> … ; Down |-> … }
     Inject (和, タグ, p)  p -> Up
     Proj (i, t)           t.i / … -> _.i
     Lam (x, b)            fn [ x |-> b ]
     Tuple                 () / (a | b)
     Prim                  a = b、a + b など、sara の演算子

   コンパイラが作った名前(% で始まる)は、定義ごとに短くして見せる(%in50 → %in、%o251%b22 → %b)。
   % は sara の名前には使えないので、だれが付けた名前かが見て分かる。
   表示だけの決まりで、Core そのものは変えない。 *)

open Core

let width = 80

(* 表示の幅。日本語(3 バイト以上の字)は 2 と数える *)
let len s =
  let n = ref 0 in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b < 0x80 then incr n
      else if b >= 0xE0 then n := !n + 2
      else if b >= 0xC0 then incr n)
    s;
  !n

(* ---- 名前 ---- *)

(* 枝の中身を、そのまま流すだけの名前は _ で見せる(Down(%x) |-> %x -> Down は Down |-> _ -> Down) *)
let holes : (string, unit) Hashtbl.t = Hashtbl.create 16

let names : (string, string) Hashtbl.t = Hashtbl.create 16
let taken : (string, unit) Hashtbl.t = Hashtbl.create 16

let reset_names () = Hashtbl.reset names; Hashtbl.reset taken; Hashtbl.reset holes

let nm x =
  if Hashtbl.mem holes x then "_"
  else if String.length x < 2 || x.[0] <> '%' then x
  else
    match Hashtbl.find_opt names x with
    | Some n -> n
    | None ->
        let seg = String.sub x (String.rindex x '%' + 1) (String.length x - String.rindex x '%' - 1) in
        let rec strip s =
          let l = String.length s in
          if l > 0 && s.[l - 1] >= '0' && s.[l - 1] <= '9' then strip (String.sub s 0 (l - 1)) else s
        in
        let base = match strip seg with "" -> "t" | b -> b in
        let rec pick i =
          let c = "%" ^ base ^ if i = 1 then "" else string_of_int i in
          if Hashtbl.mem taken c then pick (i + 1) else c
        in
        let n = pick 1 in
        Hashtbl.replace taken n ();
        Hashtbl.replace names x n;
        n

(* 構成子の名前。同じ名前が 2 つ以上の和にあるときだけ、和の名前を付ける(Value.VInt) *)
let ctor s t =
  let n = Prelude.name_of s t in
  let sums =
    List.sort_uniq compare
      (List.filter_map (fun (c : Prelude.ctor) -> if c.cname = n then Some c.csum else None) !Prelude.ctors)
  in
  match List.find_opt (fun (c : Prelude.ctor) -> c.csumid = s) !Prelude.ctors with
  | Some c when List.length sums > 1 -> c.csum ^ "." ^ n
  | _ -> n

let op = function
  | Add -> "+" | Sub -> "-" | Mul -> "*" | Div -> "/" | Mod -> "mod"
  | Cons -> "(:)"

let test_op = function Eq -> "=" | Lt -> "<" | Uncons -> "(:)?"

(* ---- 式のかたち ---- *)

let rec uses x = function
  | Var y -> x = y
  | Const _ -> false
  | Let (y, v, k) -> uses x v || (y <> x && uses x k)
  | App (a, b) -> uses x a || uses x b
  | Tuple xs | List xs | Prim (_, xs) -> List.exists (uses x) xs
  | Inject (_, _, p) | Proj (_, p) -> uses x p
  | Open (ys, t, k) -> uses x t || ((not (List.mem x ys)) && uses x k)
  | Switch (s, arms, e) -> uses x s || List.exists (fun a -> a.bind <> x && uses x a.body) (Opt.all_arms arms e)
  | Lam (y, b) -> y <> x && uses x b
  | Guard (arms, e) ->
      uses x e || List.exists (fun g -> List.exists (uses x) g.args || (g.gbind <> x && uses x g.gbody)) arms

(* 流れの段。データ(頭)のあとに、することが並ぶ *)
type stage =
  | SFn of core * core list       (* 関数と、先に渡す設定(f c は SFn (f, [c])) *)
  | SName of string                (* 構成子、(:)、(:)? *)
  | SProj of int
  | SSwitch of arm list

let rec spine f acc = match f with App (g, c) -> spine g (c :: acc) | g -> (g, acc)

let rec chain e =
  match e with
  | App (f, a) -> let g, cs = spine f [] in let h, st = chain a in (h, st @ [ SFn (g, cs) ])
  | Inject (s, t, p) -> let h, st = chain p in (h, st @ [ SName (ctor s t) ])
  | Proj (_, Var _) -> (e, [])
  | Proj (i, t) -> let h, st = chain t in (h, st @ [ SProj i ])
  | Switch (s, arms, e) -> let h, st = chain s in (h, st @ [ SSwitch (Opt.all_arms arms e) ])
  | Guard ([ { test = Uncons; args = [ x ]; gbind; gbody } ], e) ->
      (* (:)? の腕で Up / Down に包むだけなら (:)?、すぐ分けるなら (:)? -> { Up(p) |-> … ; Down |-> … } と見せる *)
      let h, st = chain x in
      (match gbody, e with
       | Inject (s, t, Var p), Inject (s', t', Tuple []) when p = gbind && s = sum1 && t = tag1 && s' = sum1 && t' = tag2 ->
           (h, st @ [ SName "(:)?" ])
       | _ ->
           let up = { sum = sum1; tag = tag1; name = ""; bind = gbind; body = gbody }
           and down = { sum = sum1; tag = tag2; name = ""; bind = "%none"; body = e } in
           (h, st @ [ SName "(:)?"; SSwitch [ up; down ] ]))
  | Prim (Cons, [ a; b ]) -> (Tuple [ a; b ], [ SName "(:)" ])
  | _ -> (e, [])

let is_atom = function
  | Var _ | Const _ | Tuple _ | List _ | Proj (_, Var _) | Lam _ -> true
  | _ -> false

let rec count x = function
  | Var y -> if x = y then 1 else 0
  | Const _ -> 0
  | Let (y, v, k) -> count x v + if y = x then 0 else count x k
  | App (a, b) -> count x a + count x b
  | Tuple xs | List xs | Prim (_, xs) -> List.fold_left (fun n e -> n + count x e) 0 xs
  | Inject (_, _, p) | Proj (_, p) -> count x p
  | Open (ys, t, k) -> count x t + if List.mem x ys then 0 else count x k
  | Switch (s, arms, e) ->
      List.fold_left (fun n a -> n + if a.bind = x then 0 else count x a.body) (count x s) (Opt.all_arms arms e)
  | Lam (y, b) -> if y = x then 0 else count x b
  | Guard (arms, e) ->
      List.fold_left
        (fun n g -> n + List.fold_left (fun n a -> n + count x a) 0 g.args + if g.gbind = x then 0 else count x g.gbody)
        (count x e) arms

(* 枝の受けた名前が、本体の流れの頭に 1 回だけ出るなら、sara と同じく _ と書ける *)
let pat a =
  (* else は札をはがさず、値そのものを受ける(tag が -1。Opt.all_arms) *)
  let c = if a.tag = -1 then "else" else ctor a.sum a.tag in
  if not (uses a.bind a.body) then c
  else if
    String.length a.bind > 1 && a.bind.[0] = '%'
    && count a.bind a.body = 1
    && (match chain a.body with Var x, _ :: _ -> x = a.bind | _ -> false)
  then (Hashtbl.replace holes a.bind (); c)
  else c ^ "(" ^ nm a.bind ^ ")"

let names xs = "(" ^ String.concat " | " (List.map nm xs) ^ ")"

(* 受けてすぐ束を開くだけなら、受けるところで開く(CLet(%b) |-> %b -> (x | v) |-> は CLet(x | v) |->) *)
let opens_at x = function
  | Open (xs, Var y, k) when y = x && not (uses x k) -> Some (xs, k)
  | _ -> None

let arm_view a =
  match opens_at a.bind a.body with
  | Some (xs, k) when a.tag <> -1 -> (ctor a.sum a.tag ^ names xs, k)
  | _ -> (pat a, a.body)

let lam_view x b =
  match opens_at x b with
  | Some (xs, k) -> (names xs, k)
  | None -> (nm x, b)

(* 名前付け(Let、束を開く)は 1 行に詰めない(上から下へ読む)。受けるところで開くものは数えない *)
let rec has_let = function
  | Let _ | Open _ -> true
  | Var _ | Const _ -> false
  | App (a, b) -> has_let a || has_let b
  | Tuple xs | List xs | Prim (_, xs) -> List.exists has_let xs
  | Inject (_, _, p) | Proj (_, p) -> has_let p
  | Lam (x, b) -> has_let (snd (lam_view x b))
  | Switch (s, arms, e) -> has_let s || List.exists (fun a -> has_let (snd (arm_view a))) (Opt.all_arms arms e)
  | Guard (arms, e) -> has_let e || List.exists (fun g -> List.exists has_let g.args || has_let g.gbody) arms

(* ---- 1 行に書く ---- *)

let rec flat e =
  match e with
  | Var x -> nm x
  | Const (Int n) -> Int64.to_string n
  | Const (Str s) -> quote s
  | Tuple [] -> "()"
  | Tuple xs -> "(" ^ String.concat " | " (List.map flat xs) ^ ")"
  | List xs -> "<" ^ String.concat ", " (List.map flat xs) ^ ">"
  | Proj (i, Var x) -> nm x ^ "." ^ string_of_int i
  | App _ | Inject _ | Proj _ | Switch _ | Prim (Cons, _) | Guard ([ { test = Uncons; _ } ], _) ->
      let h, sts = chain e in
      String.concat " -> " (flat_head h :: List.map flat_stage sts)
  | Guard (arms, e) ->
      "{ " ^ String.concat " ; " (List.map flat_garm arms @ [ "else -> " ^ flat e ]) ^ " }"
  | Prim (p, [ a; b ]) -> flat_atom a ^ " " ^ op p ^ " " ^ flat_atom b
  | Prim (p, xs) -> flat (Tuple xs) ^ " -> " ^ prim_name p
  | Lam (x, b) -> let p, b = lam_view x b in "fn [ " ^ p ^ " |-> " ^ flat b ^ " ]"
  | Let (x, v, k) -> flat_head v ^ " -> " ^ nm x ^ " |-> " ^ flat k
  | Open (xs, t, k) -> flat_head t ^ " -> " ^ names xs ^ " |-> " ^ flat k


and flat_atom e = if is_atom e then flat e else "(" ^ flat e ^ ")"

and flat_head h = match h with Prim _ | Let _ | Open _ -> "(" ^ flat h ^ ")" | _ -> flat h

and flat_stage = function
  | SFn (g, []) -> flat_atom g
  | SFn (g, cs) -> String.concat " " (List.map flat_atom (g :: cs))
  | SName n -> n
  | SProj i -> "_." ^ string_of_int i
  | SSwitch arms -> "{ " ^ String.concat " ; " (List.map flat_arm arms) ^ " }"

and flat_arm a = let p, b = arm_view a in p ^ " |-> " ^ flat b

(* 腕の条件。比べる式は (a = b)?、聞くのは (xs -> (:)?)? *)
and cond g =
  match g.test, g.args with
  | (Eq | Lt), [ a; b ] -> "(" ^ flat_atom a ^ " " ^ test_op g.test ^ " " ^ flat_atom b ^ ")?"
  | _, args -> "(" ^ String.concat " | " (List.map flat args) ^ " -> " ^ test_op g.test ^ ")?"

(* 受け取るものを使う腕は (p) |-> で受ける *)
and garm_view g =
  if uses g.gbind g.gbody then (cond g ^ " -> " ^ nm g.gbind ^ " |->", g.gbody) else (cond g ^ " ->", g.gbody)

and flat_garm g = let c, b = garm_view g in c ^ " " ^ flat b

(* ---- 折り返す ----
   block ~ind ~col e は行の列を返す。1 行目は col の位置から続け(字下げは付けない)、
   2 行目からは字下げ込み。ind はその式の行の字下げ *)

let pad n = String.make n ' '

(* 前の行の列の最後の行に、文字列を足す *)
let add lines s =
  match List.rev lines with
  | last :: rest -> List.rev ((last ^ s) :: rest)
  | [] -> [ s ]

(* 前の行の列の最後の行に、次の行の列をつなぐ *)
let join a b =
  match b with
  | first :: rest -> add a first @ rest
  | [] -> a

let last_col ~col lines =
  match lines with
  | [ l ] -> col + len l
  | _ -> len (List.nth lines (List.length lines - 1))

let fits ~col e = (not (has_let e)) && col + len (flat e) <= width

let rec block ~ind ~col e =
  if fits ~col e then [ flat e ]
  else
    match e with
    | Let (x, v, k) -> binding ~ind ~col v (nm x) k
    | Open (xs, t, k) -> binding ~ind ~col t (names xs) k
    | Lam _ ->
        (* fn [ a |-> fn [ b |-> は 1 行目にまとめる *)
        let rec params e n acc =
          match e with
          | Lam (x, b) ->
              let p, b = lam_view x b in
              params b (n + 1) (acc ^ (if n = 0 then "" else " ") ^ "fn [ " ^ p ^ " |->")
          | b -> (acc, n, b)
        in
        let head, n, body = params e 0 "" in
        let bl = block ~ind:(ind + 2) ~col:(ind + 2) body in
        (head :: join [ pad (ind + 2) ] bl) @ [ pad ind ^ String.concat " " (List.init n (fun _ -> "]")) ]
    | Tuple xs ->
        (* 束は縦に積む。| と ) は ( の下にそろえる *)
        let ind = col in
        let lane i x =
          let l = block ~ind:(ind + 2) ~col:(ind + 2) x in
          join [ (if i = 0 then "( " else pad ind ^ "| ") ] l
        in
        List.concat (List.mapi lane xs) @ [ pad ind ^ ")" ]
    | List xs ->
        let ind = col in
        let item i x =
          let l = block ~ind:(ind + 2) ~col:(ind + 2) x in
          join [ (if i = 0 then "< " else pad ind ^ ", ") ] l
        in
        List.concat (List.mapi item xs) @ [ pad ind ^ ">" ]
    | App _ | Inject _ | Proj _ | Switch _ | Prim (Cons, _) | Guard ([ { test = Uncons; _ } ], _) ->
        let h, sts = chain e in
        let hl = head ~ind ~col h in
        List.fold_left (fun ls st -> stage ~ind ~col ls st) hl sts
    | Guard (arms, e0) ->
        (* 腕を縦に並べる。else が最後 *)
        let views = List.map garm_view arms @ [ ("else ->", e0) ] in
        let n = List.length views in
        let arm i (c, b) =
          let p = pad (ind + 2) ^ c in
          let body =
            match b with
            | Let _ | Open _ -> p :: join [ pad (ind + 4) ] (block ~ind:(ind + 4) ~col:(ind + 4) b)
            | b -> join [ p ^ " " ] (block ~ind:(ind + 2) ~col:(len p + 1) b)
          in
          if i < n - 1 then add body " ;" else body
        in
        ("{" :: List.concat (List.mapi arm views)) @ [ pad ind ^ "}" ]
    | Prim (p, [ a; b ]) ->
        let al = operand ~ind ~col a in
        let al = add al (" " ^ op p ^ " ") in
        join al (operand ~ind ~col:(last_col ~col al) b)
    | _ -> [ flat e ]

(* v -> x |-> の次の行に続き *)
and binding ~ind ~col v x k =
  let vl = add (head ~ind ~col v) (" -> " ^ x ^ " |->") in
  vl @ join [ pad ind ] (block ~ind ~col:ind k)

and operand ~ind ~col e =
  if is_atom e then block ~ind ~col e
  else if has_let e then
    (* 名前を付ける式は、括弧の中で行を分ける *)
    ("(" :: join [ pad (ind + 2) ] (block ~ind:(ind + 2) ~col:(ind + 2) e)) @ [ pad ind ^ ")" ]
  else add (join [ "(" ] (block ~ind ~col:(col + 1) e)) ")"

and head ~ind ~col h =
  match h with
  | Prim _ | Let _ | Open _ -> operand ~ind ~col h
  | _ -> block ~ind ~col h

(* 段を 1 つ足す。入れば同じ行に、入らなければ折る *)
and stage ~ind ~col ls st =
  let cur = last_col ~col ls in
  let s = flat_stage st in
  let short =
    match st with
    | SFn (g, cs) -> not (List.exists has_let (g :: cs))
    | SSwitch arms -> not (List.exists (fun a -> has_let (snd (arm_view a))) arms)
    | _ -> true
  in
  if short && cur + 4 + len s <= width then add ls (" -> " ^ s)
  else
    match st with
    | SSwitch arms ->
        let n = List.length arms in
        let arm i a =
          let pa, abody = arm_view a in
          let p = pad (ind + 2) ^ pa ^ " |->" in
          let body =
            match abody with
            | Let _ | Open _ -> p :: join [ pad (ind + 4) ] (block ~ind:(ind + 4) ~col:(ind + 4) abody)
            | b -> join [ p ^ " " ] (block ~ind:(ind + 2) ~col:(len p + 1) b)
          in
          if i < n - 1 then add body " ;" else body
        in
        add ls " -> {" @ List.concat (List.mapi arm arms) @ [ pad ind ^ "}" ]
    | _ when short && ind + 5 + len s <= width ->
        (* 次の行に入るなら、段の途中では折らずに段ごと次の行へ *)
        ls @ [ pad (ind + 2) ^ "-> " ^ s ]
    | SFn (g, cs) when cur + 4 + len (flat_atom g) <= width ->
        (* 設定が長いときは、設定だけを折る *)
        List.fold_left
          (fun ls c ->
            let cur = last_col ~col ls in
            if (not (has_let c)) && cur + 1 + len (flat_atom c) <= width then add ls (" " ^ flat_atom c)
            else join (add ls " ") (operand ~ind ~col:(cur + 1) c))
          (add ls (" -> " ^ flat_atom g))
          cs
    | _ -> ls @ [ pad (ind + 2) ^ "-> " ^ s ]

(* ---- 定義 ---- *)

let def ~prefix { name; value } =
  reset_names ();
  let first = prefix ^ name ^ " := " in
  (* fn [ … ] は ] を頭にそろえる。それ以外の続きの行は 1 段下げる *)
  let ind = match value with Lam _ -> 0 | _ -> 2 in
  add (join [ first ] (block ~ind ~col:(len first) value)) ";"

(* rec の組: 仲間が 1 つなら rec name := …;、2 つ以上なら rec a and b; と組を宣言してから 1 つずつ *)
let group_to_sara { recursive; defs } =
  let lines =
    match recursive, defs with
    | true, [ d ] -> def ~prefix:"rec " d
    | true, ds ->
        ("rec " ^ String.concat " and " (List.map (fun d -> d.name) ds) ^ ";")
        :: List.concat (List.map (fun d -> "" :: def ~prefix:"" d) ds)
    | false, ds -> List.concat (List.map (def ~prefix:"") ds)
  in
  String.concat "\n" lines
