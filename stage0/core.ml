(* PN stage0: 最小コア(Core)の型、S式への書き出し、インタプリタ。
   型検査はしないので、型の注釈は持ちません。

   値の約束
   - Up はタグ 1、Down はタグ 2。0 はどのタグでもない(使わない)
   - リストは Up (先頭, 残り) または Down ()   なので (:)? は何もしないで済む
   - 射影の番号は 1 始まり(PN の ① は proj 1)
   - 比較の演算は Up () か Down () を返す
   - Switch は Up / Down などのタグで分ける。Dispatch は、rec の組(相互再帰)で
     「どの仲間か」を整数の番号で選ぶ。タグと番号は別のもの
   - 番号は 1 始まり(Up = 1, Down = 2 も同じ)。左上を原点にして、右へ、下へ増える *)

type const =
  | Int of int64
  | Str of string

type prim =
  | Add | Sub | Mul | Div | Mod
  | Eq | Lt

type core =
  | Var of string
  | Let of string * core * core            (* 名前, 値, 続き *)
  | App of core * core
  | Unit
  | Tuple of core list
  | Inject of int * core                   (* タグ, 中身 *)
  | Switch of core * arm list
  | Dispatch of core * (int * string * core) list
      (* 番号の式, (仲間の番号(1 始まり), 仲間の名前, 本体)。名前は読み手向けの札で、評価には使わない *)
  | Proj of int * core
  | Lam of string * core                   (* 引数, 本体 *)
  | Rec of string * string * core          (* 自分の名前, 引数, 本体 *)
  | Const of const
  | Prim of prim * core list

and arm = { tag : int; bind : string; body : core }

type def = { name : string; value : core }

let up = 1
let down = 2

let prim_name = function
  | Add -> "add" | Sub -> "sub" | Mul -> "mul" | Div -> "div" | Mod -> "mod"
  | Eq -> "eq" | Lt -> "lt"

(* OCaml の %S は日本語を数字の列にしてしまうので、自分でエスケープする *)
let quote s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

type sexp = Atom of string | List of sexp list

let node head args = List (Atom head :: args)
let num n = Atom (string_of_int n)

let rec to_sexp = function
  | Var x -> node "var" [ Atom x ]
  | Let (x, v, k) -> node "let" [ Atom x; to_sexp v; to_sexp k ]
  | App (f, a) -> node "app" [ to_sexp f; to_sexp a ]
  | Unit -> node "unit" []
  | Tuple xs -> node "tuple" (List.map to_sexp xs)
  | Inject (t, p) -> node "inject" [ num t; to_sexp p ]
  | Switch (s, arms) -> node "switch" (to_sexp s :: List.map arm_to_sexp arms)
  | Dispatch (s, arms) ->
      node "dispatch"
        (to_sexp s
         :: List.map (fun (i, n, b) -> List [ num i; Atom n; to_sexp b ]) arms)
  | Proj (i, t) -> node "proj" [ num i; to_sexp t ]
  | Lam (x, b) -> node "lam" [ Atom x; to_sexp b ]
  | Rec (self, x, b) -> node "rec" [ Atom self; Atom x; to_sexp b ]
  | Const (Int n) -> node "const" [ Atom (Int64.to_string n) ]
  | Const (Str s) -> node "const" [ Atom (quote s) ]
  | Prim (p, args) ->
      node "prim" (Atom (prim_name p) :: List.map to_sexp args)

and arm_to_sexp { tag; bind; body } =
  List [ num tag; Atom bind; to_sexp body ]

(* 短い式は1行、長い式は折り返して字下げする *)
let rec flat = function
  | Atom a -> a
  | List xs -> "(" ^ String.concat " " (List.map flat xs) ^ ")"

let rec pretty indent s =
  let line = flat s in
  match s with
  | List xs when indent + String.length line > 72 ->
      (* 先頭に並ぶ語(def rev、lam xs など)は1行目に残す *)
      let rec split acc = function
        | Atom a :: rest -> split (a :: acc) rest
        | rest -> (List.rev acc, rest)
      in
      let head, rest = split [] xs in
      let pad = "\n" ^ String.make (indent + 2) ' ' in
      "(" ^ String.concat " " head
      ^ String.concat "" (List.map (fun x -> pad ^ pretty (indent + 2) x) rest)
      ^ ")"
  | _ -> line

let def_to_string { name; value } =
  pretty 0 (node "def" [ Atom name; to_sexp value ])

(* ---- インタプリタ ----
   末尾の位置(Let の続き、Switch の枝、App の本体)では eval を
   そのまま末尾呼び出しするので、末尾再帰はスタックを積まない。 *)

module Env = Map.Make (String)

type value =
  | VInt of int64
  | VStr of string
  | VUnit
  | VTuple of value array
  | VInject of int * value
  | VFun of string option * string * core * value Env.t
      (* 自分の名前(rec のとき), 引数, 本体, 定義時の環境 *)

exception Runtime_error of string

let fail msg = raise (Runtime_error msg)

let truth b = VInject ((if b then up else down), VUnit)

let overflow () = fail "整数があふれました"

let arith p a b =
  match p with
  | Add ->
      let r = Int64.add a b in
      if (a >= 0L) = (b >= 0L) && (r >= 0L) <> (a >= 0L) then overflow ();
      r
  | Sub ->
      let r = Int64.sub a b in
      if (a >= 0L) <> (b >= 0L) && (r >= 0L) <> (a >= 0L) then overflow ();
      r
  | Mul ->
      let r = Int64.mul a b in
      if (a = -1L && b = Int64.min_int)
         || (a <> 0L && Int64.div r a <> b) then overflow ();
      r
  | Div | Mod ->
      if b = 0L then fail "0 で割りました";
      if p = Div && a = Int64.min_int && b = -1L then overflow ();
      if p = Div then Int64.div a b else Int64.rem a b
  | Eq | Lt -> fail "算術ではありません"

let prim p args =
  match p, args with
  | Eq, [ VInt a; VInt b ] -> truth (Int64.equal a b)
  | Eq, [ VStr a; VStr b ] -> truth (String.equal a b)
  | Lt, [ VInt a; VInt b ] -> truth (Int64.compare a b < 0)
  | Lt, [ VStr a; VStr b ] -> truth (String.compare a b < 0)
  | (Add | Sub | Mul | Div | Mod), [ VInt a; VInt b ] -> VInt (arith p a b)
  | _ -> fail ("演算の引数が合いません: " ^ prim_name p)

let rec eval env = function
  | Var x ->
      (match Env.find_opt x env with
       | Some v -> v
       | None -> fail ("未定義の名前: " ^ x))
  | Let (x, v, k) ->
      let v = eval env v in
      eval (Env.add x v env) k
  | App (f, a) ->
      let f = eval env f in
      let a = eval env a in
      apply f a
  | Unit -> VUnit
  | Tuple xs -> VTuple (Array.of_list (List.map (eval env) xs))
  | Inject (t, p) -> VInject (t, eval env p)
  | Switch (s, arms) ->
      (match eval env s with
       | VInject (t, payload) ->
           (match List.find_opt (fun a -> a.tag = t) arms with
            | Some a -> eval (Env.add a.bind payload env) a.body
            | None -> fail "合う枝がありません")
       | _ -> fail "タグのない値は分岐できません")
  | Dispatch (s, arms) ->
      (match eval env s with
       | VInt n ->
           (match List.find_opt (fun (i, _, _) -> Int64.of_int i = n) arms with
            | Some (_, _, body) -> eval env body
            | None -> fail "合う仲間がありません")
       | _ -> fail "番号のない値では選べません")
  | Proj (i, t) ->
      (match eval env t with
       | VTuple xs when i >= 1 && i <= Array.length xs -> xs.(i - 1)
       | _ -> fail "射影できません")
  | Lam (x, b) -> VFun (None, x, b, env)
  | Rec (self, x, b) -> VFun (Some self, x, b, env)
  | Const (Int n) -> VInt n
  | Const (Str s) -> VStr s
  | Prim (p, args) -> prim p (List.map (eval env) args)

and apply f a =
  match f with
  | VFun (self, x, body, env) ->
      let env = match self with Some n -> Env.add n f env | None -> env in
      eval (Env.add x a env) body
  | _ -> fail "関数でない値を呼びました"

(* 定義を上から順に評価して、名前の表を作る *)
let run (defs : def list) =
  List.fold_left
    (fun env d -> Env.add d.name (eval env d.value) env)
    Env.empty defs

(* Up (先頭, 残り) が Down () まで続くものは <...> と表示する *)
let rec show v =
  let rec items acc = function
    | VInject (tag, VTuple [| h; t |]) when tag = up -> items (h :: acc) t
    | VInject (tag, VUnit) when tag = down -> Some (List.rev acc)
    | _ -> None
  in
  match v with
  | VInt n -> Int64.to_string n
  | VStr s -> quote s
  | VUnit -> "()"
  | VTuple xs ->
      "(" ^ String.concat " | " (Array.to_list (Array.map show xs)) ^ ")"
  | VFun _ -> "<関数>"
  | VInject (t, p) ->
      (match items [] v with
       | Some xs -> "<" ^ String.concat ", " (List.map show xs) ^ ">"
       | None -> (if t = up then "Up " else "Down ") ^ show p)

