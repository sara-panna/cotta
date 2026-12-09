# stage0(さらさら記法)

OCaml 製のさらさら記法の最小処理系(字句・構文 → Core 展開 → 評価)。`pn-stage0.zip` から取り込み。

- `core.ml`: Core(最小コア)の型、S式表示、評価器
- `front.ml`: 字句解析、構文解析、Core への展開
- `pn.ml`: コマンドラインの入口
- `example.pn`: 例(`rev`、相互再帰の `even` / `odd`)

## ビルドと実行(未検証: 取り込み時の環境に OCaml がなかった)

OCaml 4.14 以上(`In_channel` を使用)。依存順は core → front → pn。

```bash
ocamlfind ocamlopt -package str core.ml front.ml pn.ml -o pn   # str が不要なら -package は省く
./pn example.pn          # main の値を表示
./pn --core example.pn   # 展開した Core を S式で表示
```
