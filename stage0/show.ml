(* Core を、sara の順で見せる。
   定義の名前は頭に、することは右と下に(パタン 2「したいことが先に見える」)。
   データが先で、することは -> の後ろ(パタン 3「矢印の先には関数」)。

     App (f, x)            x -> f              App (App (f, c), x) は x -> f c
     Let (x, v, k)         v -> x |->          続きは次の行
     Switch (s, arms, e)   s -> { Up(x) |-> … ; Down |-> … ; else(v) |-> … }
     Guard (腕, e)         { (a = b)? -> … ; (xs -> uncons)? -> p |-> … ; else -> … }
     Open (xs, t, k)       t -> (x | y) |->   続きは次の行
     Inject (和, タグ, p)  p -> 二択.Up(値を作る構成子には、いつも型を付ける)
     Proj (i, t)           t.i / … -> _.i
     Lam (x, b)            fn [ x |-> b ]
     Tuple                 () / (a | b)
     Prim                  a = b、a + b など、sara の演算子

   コンパイラが作った名前(% で始まる)は、定義ごとに短くして見せる(%in50 → %in、%o251%b22 → %b)。
   % の名前は、先頭に (*# core #*) の印があるファイルでだけ書けるので、だれが付けた名前かが見て分かる。
   表示だけの決まりで、Core そのものは変えない。
   Core の形をそのまま見せる。sara の糖衣には戻さない(Guard を (:)? と Up / Down の分岐に戻す、
   受けた名前を _ と書く、受けてすぐ開く束を Up(h | t) と書く、はしない)。使わない名前だけは書かない(Down |->) *)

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

let names : (string, string) Hashtbl.t = Hashtbl.create 16
let taken : (string, unit) Hashtbl.t = Hashtbl.create 16

let reset_names () = Hashtbl.reset names; Hashtbl.reset taken

let nm x =
  if String.length x < 2 || x.[0] <> '%' then x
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

(* 値を作る構成子は、いつも型を付けて書く(二択.Down)。Core にはシグネチャが残らないので、
   型を付けないと、読み直したときに位置から型が決まらない。枝の札は、流れてくる値の型で決まるので付けない *)
let ctor_q s t =
  match List.find_opt (fun (c : Prelude.ctor) -> c.csumid = s) !Prelude.ctors with
  | Some c -> c.csum ^ "." ^ Prelude.name_of s t
  | None -> Prelude.name_of s t

let op = function
  | Add -> "+" | Sub -> "-" | Mul -> "*" | Div -> "/" | Mod -> "mod"
  | Cons -> "(:)"
  | Concat -> "concat"
  | CodePoint -> "codePoint"
  | ToStr -> "toStr"
  | LenBytes -> "lenBytes"

let test_op = function
  | Eq -> "=" | Lt -> "<" | Uncons -> "uncons"
  | UnconsScalar -> "unconsScalar" | SliceSpan -> "sliceSpan" | FromCodePoint -> "fromCodePoint"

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

(* シグネチャの一番右に [ データ => 結果 ] と書いた定義: 名前 → 括弧の前の引数(設定)の数。
   書いた定義は、設定を並べて渡し(f c)、[ ] の中のデータだけを -> で流す形で見せる *)
let brackets : (string * int) list ref = ref []

(* 外の定義を指している呼び出し(受けた名前に隠されていないもの)。見せる前に、定義ごとに印を付ける *)
let marked : (core * (string * int)) list ref = ref []

let bracket_of e =
  match List.find_opt (fun (x, _) -> x == e) !marked with
  | Some (_, (g, n)) -> Some (g, n, snd (spine e []))
  | None -> None

let rec take n l = if n = 0 then ([], l) else match l with x :: r -> let a, b = take (n - 1) r in (x :: a, b) | [] -> ([], [])

(* 設定だけを渡した形(流さない): add 10 *)
let juxt e =
  match e with
  | App _ -> (match bracket_of e with Some (g, n, args) when List.length args <= n -> Some (g, args) | _ -> None)
  | _ -> None

let rec chain e =
  match e with
  | App _ when juxt e <> None -> (e, [])
  | App (f, a) ->
      (match bracket_of e with
       | Some (g, n, args) when List.length args > n + 1 ->
           (* 結果がまだ関数: (x -> g c) に、残りを渡す *)
           let first, rest = take (n + 1) args in
           let inner = List.fold_left (fun f c -> App (f, c)) (Var g) first in
           let cs, _ = take (List.length rest - 1) rest in
           let h, st = chain a in
           (h, st @ [ SFn (inner, cs) ])
       | _ -> let g, cs = spine f [] in let h, st = chain a in (h, st @ [ SFn (g, cs) ]))
  | Inject (s, t, p) -> let h, st = chain p in (h, st @ [ SName (ctor_q s t) ])
  | Proj (_, Var _) -> (e, [])
  | Proj (i, t) -> let h, st = chain t in (h, st @ [ SProj i ])
  | Switch (s, arms, e) -> let h, st = chain s in (h, st @ [ SSwitch (Opt.all_arms arms e) ])
  | Prim (Cons, [ a; b ]) -> (Tuple [ a; b ], [ SName "(:)" ])
  | Prim (Concat, [ a ]) -> let h, st = chain a in (h, st @ [ SName "concat" ])
  | _ -> (e, [])

let is_atom = function
  | Var _ | Const _ | Tuple _ | List _ | Proj (_, Var _) | Lam _ -> true
  | _ -> false

(* 枝の左辺。受けた名前を使わないときだけ、名前を書かない *)
let pat a =
  (* else は札をはがさず、値そのものを受ける(tag が -1。Opt.all_arms) *)
  let c = if a.tag = -1 then "else" else ctor a.sum a.tag in
  if not (uses a.bind a.body) then c else c ^ "(" ^ nm a.bind ^ ")"

let names xs = "(" ^ String.concat " | " (List.map nm xs) ^ ")"

let arm_view a = (pat a, a.body)

(* () で受ける fn(Lam (x, Open ([], x, 本体)))は fn [ () |-> 本体 ] と書く *)
let lam_view x b = match b with Open ([], Var y, k) when y = x -> ("()", k) | _ -> (nm x, b)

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

(* リストに聞くテスト(腕が 1 つの Uncons のガード)は、仕様の書き方
   xs -> uncons ( fn [ p |-> 上の腕 ] | fn [ () |-> 下の腕 ] ) で書く。Core の形はそのまま *)
let uncons_view = function
  | Guard ([ { test = Uncons; args = [ xs ]; gbind; gbody } ], e) ->
      Some (App (App (Var "uncons", Tuple [ Lam (gbind, gbody); Lam ("()", e) ]), xs))
  (* Str に聞くテストも同じ書き方: s -> unconsScalar ( … | … )、(s | span) -> sliceSpan ( … | … ) *)
  | Guard ([ { test = (UnconsScalar | FromCodePoint) as t; args = [ s ]; gbind; gbody } ], e) ->
      Some (App (App (Var (if t = UnconsScalar then "unconsScalar" else "fromCodePoint"), Tuple [ Lam (gbind, gbody); Lam ("()", e) ]), s))
  | Guard ([ { test = SliceSpan; args = [ s; sp ]; gbind; gbody } ], e) ->
      Some (App (App (Var "sliceSpan", Tuple [ Lam (gbind, gbody); Lam ("()", e) ]), Tuple [ s; sp ]))
  | _ -> None

let rec flat e =
  match uncons_view e with Some v -> flat v | None ->
  match e with
  | Var x -> nm x
  | Const (Int n) -> Bigint.to_string n
  | Const (Str s) -> quote s
  | Const (Char c) -> Core.quote_char c
  | Tuple [] -> "()"
  | Tuple xs -> "(" ^ String.concat " | " (List.map flat xs) ^ ")"
  | List xs -> "<" ^ String.concat ", " (List.map flat xs) ^ ">"
  | Proj (i, Var x) -> nm x ^ "." ^ string_of_int i
  | App _ when juxt e <> None ->
      (match juxt e with Some (g, args) -> String.concat " " (nm g :: List.map flat_arg args) | None -> assert false)
  | App _ | Inject _ | Proj _ | Switch _ | Prim ((Cons | Concat), _) ->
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

(* 関数に渡す引数。fn [ ] はカッコで包む(map fn [ … ] は「map fn」に見えるから) *)
and flat_arg e = match e with Lam _ -> "(" ^ flat e ^ ")" | _ -> flat_atom e

and flat_head h = match h with Prim _ | Let _ | Open _ -> "(" ^ flat h ^ ")" | _ -> flat h

and flat_stage = function
  | SFn (g, []) -> flat_atom g
  | SFn (g, cs) -> String.concat " " (flat_atom g :: List.map flat_arg cs)
  | SName n -> n
  | SProj i -> "_." ^ string_of_int i
  | SSwitch arms -> "{ " ^ String.concat " ; " (List.map flat_arm arms) ^ " }"

and flat_arm a = let p, b = arm_view a in p ^ " |-> " ^ flat b

(* 腕の条件。比べる式は (a = b)?、リストに聞くのは (xs -> uncons)? *)
and cond g =
  match g.test, g.args with
  | (Eq | Lt), [ a; b ] -> "(" ^ flat_atom a ^ " " ^ test_op g.test ^ " " ^ flat_atom b ^ ")?"
  | _, args -> "(" ^ String.concat " | " (List.map flat_head args) ^ " -> " ^ test_op g.test ^ ")?"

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
  match uncons_view e with Some v -> block ~ind ~col v | None ->
  if fits ~col e || juxt e <> None then [ flat e ]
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
    | App _ | Inject _ | Proj _ | Switch _ | Prim ((Cons | Concat), _) ->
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

and arg_operand ~ind ~col e =
  match e with Lam _ -> add (join [ "(" ] (block ~ind ~col:(col + 1) e)) ")" | _ -> operand ~ind ~col e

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
            if (not (has_let c)) && cur + 1 + len (flat_arg c) <= width then add ls (" " ^ flat_arg c)
            else join (add ls " ") (arg_operand ~ind ~col:(cur + 1) c))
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

(* rec の組: 仲間が 1 つなら rec name := …;、2 つ以上なら rec a and b; と組を宣言してから 1 つずつ。
   sigs は、利用者が書いたシグネチャ((名前の列, 文))。あれば定義の前にそのまま書き写す。
   呼び合う組は、組のシグネチャ(rec a : 型 and b : 型;)を組の宣言に使う *)
(* 呼び出しに印を付ける。env は受けた名前 *)
let rec mark env e =
  match e with
  | Var _ | Const _ -> ()
  | App (a, b) ->
      (match spine e [] with
       | Var g, _ when not (List.mem g env) ->
           Option.iter (fun n -> marked := (e, (g, n)) :: !marked) (List.assoc_opt g !brackets)
       | _ -> ());
      mark env a; mark env b
  | Let (x, v, k) -> mark env v; mark (x :: env) k
  | Lam (x, b) -> mark (x :: env) b
  | Open (xs, t, k) -> mark env t; mark (xs @ env) k
  | Tuple xs | List xs | Prim (_, xs) -> List.iter (mark env) xs
  | Inject (_, _, p) | Proj (_, p) -> mark env p
  | Switch (s, arms, fb) ->
      mark env s;
      List.iter (fun a -> mark (a.bind :: env) a.body) arms;
      Option.iter (fun f -> mark (f.ebind :: env) f.ebody) fb
  | Guard (arms, e) ->
      mark env e;
      List.iter (fun g -> List.iter (mark env) g.args; mark (g.gbind :: env) g.gbody) arms

let group_to_sara ?(sigs = []) { recursive; defs } =
  let sig_of names = List.find_map (fun (ns, text) -> if ns = names then Some text else None) sigs in
  let def ~prefix d =
    marked := [];
    mark [] d.value;
    Fun.protect ~finally:(fun () -> marked := []) (fun () -> def ~prefix d)
  in
  let with_sig ~prefix d =
    match sig_of [ d.name ] with
    | Some text -> (text :: def ~prefix d)
    | None -> def ~prefix d
  in
  let lines =
    match recursive, defs with
    | true, [ d ] -> with_sig ~prefix:"rec " d
    | true, ds ->
        (match sig_of (List.map (fun d -> d.name) ds) with
         | Some text -> [ text ]
         | None -> [ "rec " ^ String.concat " and " (List.map (fun d -> d.name) ds) ^ ";" ])
        @ List.concat (List.map (fun d -> "" :: def ~prefix:"" d) ds)
    | false, ds -> List.concat (List.map (with_sig ~prefix:"") ds)
  in
  String.concat "\n" lines
