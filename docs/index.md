# cotta(パンナコッタ)

[English README](https://github.com/sara-panna/cotta#readme)

言語 sara(さらさら記法で書く言語)まわりの実装を置くリポジトリです。名前はパンナコッタから。

- `stage0/`: OCaml 製の sara の最小処理系(字句・構文 → Core 展開 → 評価)
- `sara2c/`: **さらに C** — Core から ISO C23 を出力するコンパイラ([README](https://github.com/sara-panna/cotta/blob/main/sara2c/README.md))
- `sara2typst/`: **sara を Typst に清書する変換器** — 紙面記法(2次元)の形で書き出す([README](https://github.com/sara-panna/cotta/blob/main/sara2typst/README.md))
- `reference/`: 旧実装の参考(Python 製 pipec v3.1)

記法は `sara-notation`、実装の仕様は `sara-lang` にあります。

ソースファイルの拡張子は `.sara` です(以前は `.pn`)。各ツールはファイルの拡張子を見ないので、古い `.pn` も読めます。
