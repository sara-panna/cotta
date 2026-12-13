(* coredata.ml -- Core と値を、sara のデータ(saralib-std の eval/core_eval.sara の型)として書き出す。
   差分テスト用: 同じ Core を core.ml と core_eval.sara の両方で動かして、結果を比べる。
   正本は core_eval.sara のほうで、ここは型の名前と形をそれに合わせる。

   書き出す形は、構成子を -> で流すだけの形(定数、名前、<…>、( … | … ) と、型名.構成子)。 *)

open Core

let str s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\t' -> Buffer.add_string b "\\t"
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let int n =
  if Int64.compare n 0L >= 0 then Int64.to_string n
  else if Int64.equal n Int64.min_int then "(0 - 9223372036854775807 - 1)"
  else "(0 - " ^ Int64.to_string (Int64.neg n) ^ ")"

let num n = int (Int64.of_int n)
let list xs = "<" ^ String.concat ", " xs ^ ">"
let tup xs = "(" ^ String.concat " | " xs ^ ")"
let ctor t c arg = "(" ^ arg ^ " -> " ^ t ^ "." ^ c ^ ")"
let bare t c = ctor t c "()"

let prim_ctor = function
  | Add -> "Add" | Sub -> "Sub" | Mul -> "Mul" | Div -> "Div" | Mod -> "Mod" | Cons -> "Cons"
  | Concat -> "Concat" | CodePoint -> "CodePoint" | LenBytes -> "LenBytes" | ToStr -> "ToStr"

let test_ctor = function
  | Eq -> "Eq" | Lt -> "Lt" | Uncons -> "Uncons" | UnconsScalar -> "UnconsScalar" | SliceSpan -> "SliceSpan" | FromCodePoint -> "FromCodePoint"

let rec core = function
  | Var x -> ctor "Core" "CVar" (str x)
  | Let (x, v, k) -> ctor "Core" "CLet" (tup [ str x; core v; core k ])
  | App (f, a) -> ctor "Core" "CApp" (tup [ core f; core a ])
  | Tuple xs -> ctor "Core" "CTuple" (list (List.map core xs))
  | List xs -> ctor "Core" "CList" (list (List.map core xs))
  | Inject (s, t, p) -> ctor "Core" "CInject" (tup [ num s; num t; core p ])
  | Switch (s, arms, e) ->
      let arm a = ctor "Arm" "Arm" (tup [ num a.sum; num a.tag; str a.bind; core a.body ]) in
      let fb = match e with
        | None -> bare "Fallback" "Stop"
        | Some { ebind; ebody } -> ctor "Fallback" "Fall" (tup [ str ebind; core ebody ]) in
      ctor "Core" "CSwitch" (tup [ core s; list (List.map arm arms); fb ])
  | Proj (i, t) -> ctor "Core" "CProj" (tup [ num i; core t ])
  | Open (xs, t, k) -> ctor "Core" "COpen" (tup [ list (List.map str xs); core t; core k ])
  | Lam (x, b) -> ctor "Core" "CLam" (tup [ str x; core b ])
  | Const (Int n) -> ctor "Core" "CInt" (int n)
  | Const (Str s) -> ctor "Core" "CStr" (str s)
  | Const (Char c) -> ctor "Core" "CChar" (num c)
  | Prim (p, args) -> ctor "Core" "CPrim" (tup [ bare "Prim" (prim_ctor p); list (List.map core args) ])
  | Guard (arms, e) ->
      let garm a =
        ctor "GArm" "GArm" (tup [ bare "Test" (test_ctor a.test); list (List.map core a.args); str a.gbind; core a.gbody ]) in
      ctor "Core" "CGuard" (tup [ list (List.map garm arms); core e ])

let group { recursive; defs } =
  ctor "Group" (if recursive then "Rec" else "Plain")
    (list (List.map (fun (d : def) -> ctor "Def" "Def" (tup [ str d.name; core d.value ])) defs))

let program groups = list (List.map group groups)

(* 値。関数を含むものは書き出さない(None)。関数の比べ方は、二つの実装で同じにならなくてよい *)
let rec value = function
  | VInt n -> Some (ctor "Value" "VInt" (int n))
  | VStr s -> Some (ctor "Value" "VStr" (str s))
  | VChar c -> Some (ctor "Value" "VChar" (num c))
  | VTuple xs -> Option.map (fun l -> ctor "Value" "VTuple" (list l)) (values (Array.to_list xs))
  | VList xs -> Option.map (fun l -> ctor "Value" "VList" (list l)) (values xs)
  | VInject (s, t, p) -> Option.map (fun p -> ctor "Value" "VInject" (tup [ num s; num t; p ])) (value p)
  | VFun _ -> None

and values xs =
  List.fold_right (fun x acc -> match value x, acc with Some v, Some l -> Some (v :: l) | _ -> None) xs (Some [])

(* core.ml の失敗の文面を、Fault の値にする。対応しないもの(あふれなど)は None *)
let fault msg =
  let after prefix =
    let n = String.length prefix in
    if String.length msg >= n && String.sub msg 0 n = prefix then Some (String.sub msg n (String.length msg - n))
    else None
  in
  match msg with
  | "0 で割りました" -> Some (bare "Fault" "DivByZero")
  | "整数があふれました" -> Some (bare "Fault" "Overflow")
  | "スタックがあふれました" -> Some (bare "Fault" "StackOverflow")
  | "関数は比べられません" -> Some (bare "Fault" "CompareFunction")
  | "(:) の残りがリストではありません" -> Some (bare "Fault" "ConsNotList")
  | "(:)? はリストにだけ聞けます" -> Some (bare "Fault" "UnconsNotList")
  | m when m = overlap -> Some (bare "Fault" "Overlap")
  | "合う枝がありません" -> Some (bare "Fault" "NoArm")
  | "タグのない値は分岐できません" -> Some (bare "Fault" "NotTagged")
  | "射影できません" -> Some (bare "Fault" "CannotProject")
  | "束でない値は開けません" -> Some (bare "Fault" "NotTuple")
  | "関数でない値を呼びました" -> Some (bare "Fault" "NotFunction")
  | _ ->
      match after "未定義の名前: ", after "演算の引数が合いません: " with
      | Some x, _ -> Some (ctor "Fault" "Unbound" (str x))
      | _, Some p -> Some (ctor "Fault" "BadArgs" (str p))
      | None, None ->
          (try Scanf.sscanf msg "束の成分の数が合いません: %d つの名前で、%d つの束を開こうとしました%!"
                 (fun n m -> Some (ctor "Fault" "OpenMismatch" (tup [ string_of_int n; string_of_int m ])))
           with _ ->
             let suffix = " は rec の組の定義なのに、関数ではありません" in
             if String.ends_with ~suffix msg then
               Some (ctor "Fault" "RecNotFunction" (str (String.sub msg 0 (String.length msg - String.length suffix))))
             else None)

let up v = "(" ^ v ^ " -> inU)"
let down f = "(" ^ f ^ " -> inD)"

(* 差分テストのスタックの深さの上限。core_eval.sara は sara の上で動くので、
   core.ml の 1000000 までは届かない(届く前に、外の sara のスタックがあふれる) *)
let limit = 10_000

(* プログラムの Core と、core.ml で動かした結果(want)を、sara の定義として書き出す。
   比べられないとき(結果が関数を含むなど)は None *)
let differential groups =
  let want =
    max_depth := limit;
    try
      let env = run groups in
      match Env.find_opt "main" env with
      | Some v -> Option.map up (value v)
      | None -> Some (down (ctor "Fault" "Unbound" (str "main")))
    with
    | Runtime_error m -> Option.map down (fault m)
    | Stack_overflow -> None
  in
  Option.map
    (fun w ->
      "prog : Group*;\nprog := " ^ program groups ^ ";\n\n"
      ^ "want : u'Value +| d'Fault;\nwant := " ^ w ^ ";\n\n"
      ^ "got := prog -> tryRun " ^ string_of_int limit ^ ";\n\n"
      ^ "main := got -> g |-> { (g = want)? -> \"同じ\" ; else -> \"違う\" };\n")
    want
