(* prelude.ml -- 構成子の登録簿。
   パーサーは構成子の名前(Up、Down など)を知らない。名前は、type 宣言を読んだときにここへ登録される。
   標準(prelude.pn)が最初に読まれて、最初の和(二択)の 1 番目と 2 番目が Up と Down になる。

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
  mutable aliases : string list;  (* 別名。枝にも式にも書ける *)
  mutable std_aliases : string list; (* そのうち、標準(prelude.pn)が付けたもの *)
}

let ctors : ctor list ref = ref []   (* 宣言順 *)
let loading_std = ref false

let reset () = ctors := []; loading_std := false

(* 枝や式の名前から構成子を探す(別名も) *)
let find_pattern n =
  List.find_opt (fun c -> c.cname = n || List.mem n c.aliases) !ctors

let sums_of cs =
  List.fold_left (fun acc c -> if List.mem c.csum acc then acc else acc @ [ c.csum ]) [] cs

(* type 宣言: 和の名前と、構成子の名前を上から順に *)
let declare sum names =
  if List.exists (fun c -> c.csum = sum) !ctors then
    raise (Error (sum ^ " は定義済みの型です"));
  if List.length names > 255 then raise (Error "構成子が多すぎます(1つの和に 255 まで)");
  let id = List.length (sums_of !ctors) + 1 in
  if id > 255 then raise (Error "和が多すぎます(255 まで)");
  List.iteri
    (fun i n ->
      if find_pattern n <> None then raise (Error (n ^ " は定義済みの構成子です"));
      ctors :=
        !ctors
        @ [ { cname = n; csum = sum; csumid = id; ctag = i + 1; aliases = []; std_aliases = [] } ])
    names

(* 別名を足す: alias := target; の形の定義 *)
let add_alias alias target =
  if find_pattern alias <> None then raise (Error (alias ^ " は定義済みの構成子です"));
  match find_pattern target with
  | None -> raise (Error (target ^ " は構成子ではありません"))
  | Some c ->
      c.aliases <- c.aliases @ [ alias ];
      if !loading_std then c.std_aliases <- c.std_aliases @ [ alias ]

(* 同じ和の構成子を、宣言順に *)
let members sum = List.filter (fun c -> c.csum = sum) !ctors

(* 和の名前を、宣言順に(重複なし) *)
let sums () = sums_of !ctors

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
let find_expr = find_pattern
