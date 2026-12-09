# stage0(さらさら記法)

OCaml 製のさらさら記法の最小処理系(字句・構文 → Core 展開 → 評価)。`pn-stage0.zip` から取り込み。

- `core.ml`: Core(最小コア)の型、S式表示、評価器
- `front.ml`: 字句解析、構文解析、Core への展開
- `pn.ml`: コマンドラインの入口
- `example.pn`: 例(`rev`、相互再帰の `even` / `odd`)

## ビルドと実行

OCaml 4.14 以上と dune が必要です(OCaml 4.14.1 / dune 3.14 で確認)。リポジトリのルートで:

```bash
dune build
./_build/default/stage0/pn.exe stage0/example.pn          # main の値を表示
./_build/default/stage0/pn.exe --core stage0/example.pn   # 展開した Core を S式で表示
```

Core を ISO C23 に変換するコンパイラは [`../sara2c`](../sara2c/README.md) にあります。

## 構成子と標準(prelude.pn)

パーサー・Core・ランタイムは、`Up` / `Down` という名前を知りません。名前は `stage0/prelude.pn`(実行ファイルに埋め込まれ、利用者のソースより先に読まれる)の中の `type` 宣言と別名で決まります。

```
type 二択 A B := Up A +| Down B;   (* 1 番目が Up、2 番目が Down *)
上 := Up;                          (* 定義が構成子の名前だけなら、その別名 *)
```

- タグは、その和の中の位置(1 始まり。左上から右へ、下へ増える)。和ごとに 1 から振り直す。標準の二択は Up=1・Down=2、利用者の `color` なら Red=1・Green=2・Blue=3。1 つの和に 255 個まで。
- タグだけでは、どの和の値か分からない(`Circle` も `Up` もタグ 1)。そこで値に「和の番号」(宣言順)も持たせる。これは `show` のための札で、分岐には使わない。リストの判定と表示も、和の番号が最初の和のときだけ。
- コンパイラが自分で作る2択(比較、`?`、`->?`、ガード)は、最初の和の 1 番目(成り立つ)と 2 番目を使う(`core.ml` の `tag1` / `tag2`)。
- 構成子の名前(別名を含む)は予約され、定義名・引数名には使えない。
- `show` / `pn_show` は、和の番号とタグで構成子の名前の表を引く(C では生成した `main` が `pn_sum_names` に入れる)。
- 制限: 型の引数・構成子の引数の型は読み飛ばすだけ(型検査なし)。構成子ごとの `type` の中身は、枝(`Red |-> …`)のすべてを書く必要がある。
