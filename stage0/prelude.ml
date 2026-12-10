(* prelude.ml -- 構成子の登録簿。
   パーサーは構成子の名前(Up、Down など)を知らない。名前は、type 宣言を読んだときにここへ登録される。
   標準(prelude.sara)が最初に読まれて、最初の和(二択)の 1 番目と 2 番目が Up と Down になる。

   タグは、その和の中の位置(1 始まり。左上から、右へ、下へ増える)。和ごとに 1 から振り直す。
   コンパイラが自分で作る2択(比較、条件、->? など)は、最初の和の 1 番目(成り立つ)と
   2 番目(成り立たない)を使う(core.ml の tag1 / tag2)。
   タグだけでは、どの和の構成子か分からないので、値には「和の番号」(宣言順、1 始まり)も持たせる。
   これは表示のための札で、分岐には使わない。 *)

exception Error of string

type ctor = {
  cname : string;                 (* 正式な名前 *)
  csum : string;                  (* どの和の構成子か *)
  csumid : int;                   (* 和の番号(宣言順、1 始まり。表示用の札) *)
  ctag : int;                     (* その和の中の位置(1 始まり) *)
  born : int;                     (* 宣言された順(上から下へ。これより上の位置からは見えない) *)
  mutable alias_born : (string * int) list;  (* 別名と、その宣言された順 *)
  mutable std_aliases : string list; (* そのうち、標準(prelude.sara)が付けたもの *)
}

let ctors : ctor list ref = ref []   (* 宣言順 *)
let loading_std = ref false

(* 宣言(型と別名)の通し番号。いまの位置から見える宣言は、番号が limit 以下のものだけ。
   下の宣言は、上の文の意味に影響しない(上から下へだけ伝わる) *)
let step = ref 0
let limit = ref max_int

let reset () = ctors := []; loading_std := false; step := 0; limit := max_int

let named c n =
  (c.cname = n && c.born <= !limit)
  || List.exists (fun (a, b) -> a = n && b <= !limit) c.alias_born

(* 名前(別名も)に当てはまる構成子を、宣言順に全部。別の和が同じ名前を持つことがある *)
let candidates n = List.filter (fun c -> named c n) !ctors

let sum_list cs = List.fold_left (fun acc c -> if List.mem c.csum acc then acc else acc @ [ c.csum ]) [] cs

(* 同じ名前の構成子が複数の型にあるときの案内。文脈で決めるか、型を明示する *)
let ambiguous n cs =
  let s = (match sum_list cs with s :: _ -> s | [] -> "型") in
  Error
    (n ^ " はどの型の構成子か決まりません(" ^ String.concat " / " (sum_list cs)
     ^ ")。型を明示して " ^ s ^ "." ^ n ^ " と書くか、シグネチャで決まる場所なら ." ^ n ^ " と書きます")

(* 名前の指す構成子を 1 つに決める。複数の型にあるときは、黙って選ばずエラーにする
   (人が取り違えないように) *)
let resolve n =
  match candidates n with
  | [] -> None
  | [ c ] -> Some c
  | cs -> raise (ambiguous n cs)

(* 型を明示した名前(色.Red): その型の構成子 *)
let ctor_in sum n =
  List.find_opt (fun c -> c.csum = sum && named c n) !ctors

(* 存在するかだけ(曖昧でもよい) *)
let find_pattern n = match candidates n with [] -> None | c :: _ -> Some c

let sums_of cs =
  List.fold_left (fun acc c -> if List.mem c.csum acc then acc else acc @ [ c.csum ]) [] cs

(* type 宣言: 和の名前と、構成子の名前を上から順に *)
let declare sum names =
  if List.exists (fun c -> c.csum = sum) !ctors then
    raise (Error (sum ^ " は定義済みの型です"));
  if List.length names > 255 then raise (Error "構成子が多すぎます(1つの和に 255 まで)");
  let id = List.length (sums_of !ctors) + 1 in
  incr step;
  if id > 255 then raise (Error "和が多すぎます(255 まで)");
  List.iteri
    (fun i n ->
      (* 同じ名前の構成子は、別の型になら宣言できる。同じ型の中や、別名とは重ならない *)
      if List.exists (fun c -> (c.csum = sum && c.cname = n) || List.mem_assoc n c.alias_born) !ctors then
        raise (Error (n ^ " は定義済みの構成子です"));
      ctors :=
        !ctors
        @ [ { cname = n; csum = sum; csumid = id; ctag = i + 1; born = !step; alias_born = []; std_aliases = [] } ])
    names

(* 別名を、決まった構成子に足す *)
let add_alias_ctor alias c =
  if candidates alias <> [] then raise (Error (alias ^ " は定義済みの構成子です"));
  incr step;
  c.alias_born <- c.alias_born @ [ (alias, !step) ];
  if !loading_std then c.std_aliases <- c.std_aliases @ [ alias ]

(* 別名を足す: alias := target; の形の定義 *)
let add_alias alias target =
  match resolve target with
  | None -> raise (Error (target ^ " は構成子ではありません"))
  | Some c -> add_alias_ctor alias c

(* 同じ和の構成子を、宣言順に *)
let members sum = List.filter (fun c -> c.csum = sum && c.born <= !limit) !ctors

(* 和の名前を、宣言順に(重複なし) *)
let sums () = sums_of (List.filter (fun c -> c.born <= !limit) !ctors)

(* 和の番号とタグから構成子の名前。見つからなければ「タグ3」のように *)
let name_of s t =
  match List.find_opt (fun c -> c.csumid = s && c.ctag = t) !ctors with
  | Some c -> c.cname
  | None -> "タグ" ^ string_of_int t

(* 最初の和(コンパイラが作る2択の和)の、タグから名前 *)
let name_of_tag t = name_of 1 t

(* 別名も含めて、構成子の名前として予約されているか *)
let reserved n = find_pattern n <> None

(* 式に書いた名前(上、Up など)から構成子。値を包む関数になる *)
let find_expr = resolve
