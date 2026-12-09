# stage0(さらさら記法)

OCaml 製のさらさら記法の最小処理系(字句・構文 → Core 展開 → 評価)。`pn-stage0.zip` から取り込み。

- `core.ml`: Core(最小コア)の型、S式表示、評価器
- `front.ml`: 字句解析、構文解析、Core への展開
- `pn.ml`: コマンドラインの入口
- `example.sara`: 例(`rev`、相互再帰の `even` / `odd`)

## ビルドと実行

OCaml 4.14 以上と dune が必要です(OCaml 4.14.1 / dune 3.14 で確認)。リポジトリのルートで:

```bash
dune build
./_build/default/stage0/pn.exe stage0/example.sara          # main の値を表示
./_build/default/stage0/pn.exe --core stage0/example.sara   # 展開した Core を S式で表示
```

Core を ISO C23 に変換するコンパイラは [`../sara2c`](../sara2c/README.md) にあります。
