(* prelude.ml -- 標準が持つ構成子の表。
   パーサーは構成子の名前(Up、Down など)を知らない。枝の名前は、ここを引いて解決する。
   stage0 は型や宣言(type)を読めないので、表は OCaml のデータで持つ。
   宣言を読めるようになったら、標準の .pn ファイルに置き換える(形は同じ)。

   タグは、和の中の構成子の位置(1 始まり)。コンパイラが自分で作る2択(比較、条件、->? など)は、
   「二択」の 1 番目(成り立つ)と 2 番目(成り立たない)を使う(core.ml の tag1 / tag2)。 *)

type ctor = {
  cname : string;        (* 正式な名前 *)
  aliases : string list; (* 別名。枝にも式にも書ける *)
  fns : string list;     (* 式にだけ書ける別名(値を包む関数の名前) *)
  csum : string;         (* どの和の構成子か *)
  ctag : int;            (* 和の中の位置(1 始まり) *)
}

let ctors =
  [ { cname = "Up"; aliases = [ "上" ]; fns = [ "inU" ]; csum = "二択"; ctag = 1 };
    { cname = "Down"; aliases = [ "下" ]; fns = [ "inD" ]; csum = "二択"; ctag = 2 } ]

(* 枝の名前から構成子を探す *)
let find_pattern n =
  List.find_opt (fun c -> c.cname = n || List.mem n c.aliases) ctors

(* 式の中の名前から構成子を探す(値を包む関数になる) *)
let find_expr n =
  List.find_opt (fun c -> c.cname = n || List.mem n c.aliases || List.mem n c.fns) ctors

(* 標準が持っている名前は、定義や引数の名前に使えない *)
let reserved n = find_expr n <> None

(* 同じ和の構成子を、位置の順に *)
let members sum = List.filter (fun c -> c.csum = sum) ctors
