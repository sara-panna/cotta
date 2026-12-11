(* checkdata.ml -- Core の型の検査の差分テスト用。
   プログラムの Core、利用者のシグネチャ、構成子の表、ccheck.ml の結果を、
   saralib-std の core/check.sara のデータとして書き出す。正本は core/check.sara で、ここは型の名前と形をそれに合わせる。 *)

open Types

let ctor = Coredata.ctor
let bare = Coredata.bare
let str = Coredata.str
let list = Coredata.list
let tup = Coredata.tup

(* 型。決まっていない型変数は、検査の中で生まれる場所(2 つ以上の番号の列)とぶつからないよう、
   負の番号 1 つの列にする *)
let rec ty t =
  match prune t with
  | TVar { contents = Unbound n } -> ctor "Ty" "TVar" ("<0 - " ^ string_of_int (n + 1) ^ ">")
  | TVar _ -> assert false
  | TGen n -> ctor "Ty" "TGen" (str n)
  | TCon (n, xs) -> ctor "Ty" "TCon" (tup [ str n; list (List.map ty xs) ])
  | TList a -> ctor "Ty" "TList" (ty a)
  | TFun (a, b) -> ctor "Ty" "TFun" (tup [ ty a; ty b ])
  | TTup l -> ctor "Ty" "TTup" (list (List.map (fun (_, t) -> ty t) l))
  | TSum (a, b) -> ctor "Ty" "TSum" (tup [ ty a; ty b ])
  | TLane l -> ctor "Ty" "TLane" (list (List.map ty l))

let starts p s = String.length s >= String.length p && String.sub s 0 (String.length p) = p

let contains sub s =
  let n = String.length sub and m = String.length s in
  let rec go i = i + n <= m && (String.sub s i n = sub || go (i + 1)) in
  go 0

(* ccheck.ml の文面を、Problem の値にする。対応しないものは None *)
let problem msg =
  let unknown tag = Some (ctor "Problem" "Unknown" (str tag)) in
  if starts "型が合いません: " msg then Some (bare "Problem" "Mismatch")
  else if starts "型の違う値は比べられません" msg then Some (bare "Problem" "CompareDifferent")
  else if msg = "関数は比べられません" then Some (bare "Problem" "CompareFunction")
  else if starts "< で比べられるのは" msg then Some (bare "Problem" "LessType")
  else if contains "番目を取ろうとしましたが" msg then Some (bare "Problem" "ProjRange")
  else if contains "つの束を開こうとしました" msg then Some (bare "Problem" "OpenCount")
  else if msg = "関数にはシグネチャが要ります" then Some (bare "Problem" "NeedSignature")
  else if String.ends_with ~suffix:" の枝がありません" msg then
    Some (ctor "Problem" "MissingArm" (str (String.sub msg 0 (String.length msg - String.length " の枝がありません"))))
  else if String.ends_with ~suffix:" の型が決まりません(関数にはシグネチャが要ります)" msg then unknown "var"
  else if msg = "呼ぶ関数の型が決まりません" then unknown "call"
  else if msg = "成分を取る束の型が決まりません" then unknown "proj"
  else if msg = "開く束の型が決まりません" then unknown "open"
  else if starts "fn [ " msg && contains "の引数の型が、外から決まりません" msg then unknown "lam"
  else if msg = "分ける値の型が決まりません" then unknown "switch"
  else if msg = "比べる値の型が決まりません" then unknown "compare"
  else if msg = "枝の構成子の型が決まりません" then unknown "arm"
  else None

(* 「名前: 文面」を Failure にする *)
let failure m =
  match String.index_opt m ':' with
  | Some i when i + 1 < String.length m && m.[i + 1] = ' ' ->
      let name = String.sub m 0 i and msg = String.sub m (i + 2) (String.length m - i - 2) in
      Option.map (fun p -> "(" ^ ctor "Failure" "Failure" (tup [ str name; p ]) ^ " -> inD)") (problem msg)
  | _ -> None

let differential ?(libs = []) src groups =
  (* core/check.sara(正本)は、まだ Concat を知らない。知るまでは比べない *)
  if Core.groups_use_prim Core.Concat groups then None else
  (* fold_right の腕の引数は、束の期待する型を成分ごとに渡す規則で決まる。正本にはまだその規則がない *)
  if List.exists (fun (g : Core.group) -> List.exists (fun (d : Core.def) -> d.name = "fold_right") g.defs) groups then None else
  let env = add_source (List.fold_left (fun e (_, t, _) -> add_source e t) (Lazy.force std_env) libs) src in
  let user = add_source empty src in
  let ctors =
    List.map
      (fun (c : Prelude.ctor) ->
        let scheme =
          match List.assoc_opt (c.csum ^ "." ^ c.cname) env.ctors with
          | Some t -> ctor "Scheme" "Has" (ty t)
          | None -> bare "Scheme" "Lacks"
        in
        ctor "Ctor" "Ctor" (tup [ Coredata.num c.csumid; Coredata.num c.ctag; str c.csum; str c.cname; scheme ]))
      !Prelude.ctors
  in
  (* 標準の関数で Core に足されたもの(map など)は、標準のシグネチャも渡す(ccheck.ml の check_groups と同じ) *)
  let defined = List.concat_map (fun (g : Core.group) -> List.map (fun (d : Core.def) -> d.name) g.defs) groups in
  let std_sigs = List.filter (fun (n, _) -> List.mem n defined && not (List.mem_assoc n user.sigs)) env.sigs in
  (* さらり(saralib)から読んで Core に残った定義のシグネチャも(付け替えた名前で) *)
  let lib_sigs =
    List.filter (fun (n, _) -> List.mem n defined && not (List.mem_assoc n user.sigs)) (fst (Ccheck.lib_sigs libs))
  in
  let std_sigs = List.filter (fun (n, _) -> not (List.mem_assoc n lib_sigs)) std_sigs in
  let sigs = List.map (fun (n, t) -> tup [ str n; ty t ]) (user.sigs @ lib_sigs @ std_sigs) in
  let want =
    match Ccheck.check_groups ~libs src groups with
    | None -> Some "(() -> inU)"
    | Some (_, m) -> failure m
    | exception Mismatch _ -> None
  in
  Option.map
    (fun w ->
      "testProg : Group*;\ntestProg := " ^ Coredata.program groups ^ ";\n\n"
      ^ "testCtors : Ctor*;\ntestCtors := " ^ list ctors ^ ";\n\n"
      ^ "testSigs : (Str | Ty)*;\ntestSigs := " ^ list sigs ^ ";\n\n"
      ^ "testWant : u'() +| d'Failure;\ntestWant := " ^ w ^ ";\n\n"
      ^ "testGot := testProg -> checkProgram? testCtors testSigs;\n\n"
      ^ "main := testGot -> g |-> { (g = testWant)? -> \"同じ\" ; else -> \"違う\" };\n")
    want
