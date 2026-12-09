# sara2c(さらに C)

さらさら記法のプログラムを **ISO C23** に変換するコンパイラです(OCaml 製)。
stage0 の字句・構文解析と Core への展開(`../stage0`)を使い、Core から C を出力します。
出力はランタイム込みの単体の C ファイルで、C23 のコンパイラだけでビルドできます。

```bash
dune build                                              # OCaml 4.14 以上と dune が必要
./_build/default/sara2c/sara2c.exe prog.sara -o prog.c    # 変換
cc -std=c2x -O2 prog.c -o prog                          # gcc 13 以上 / clang 18 以上
PN_STATS=1 ./prog                                       # main の値と、確保・解放・live を表示
```

`-std=c23` は gcc 14 以上と clang 18 以上で使えます。`-std=c2x` なら gcc 13 でも通ります。

## 生成するコード

- 値はすべてヒープ上の `pn_obj`(整数、文字列、unit、タプル、タグ付き値、クロージャ)。**参照カウント**で解放し、`PN_STATS=1` で `live=0` を確かめられます。
- 定数と `()`、`Up ()`、`Down ()` は不滅の値で、確保・解放の対象になりません。
- `lam` / `rec` は C の関数に切り出し、使う名前を捕まえたクロージャを作ります。`rec` の自分自身は呼ばれたクロージャから取るので、循環参照はできません。
- **末尾呼び出しはトランポリン**(`pn_tailcall` と `pn_apply` のループ)なので、C コンパイラの最適化に頼らず、末尾再帰はスタックを積みません(相互再帰 100 万段のテストあり)。
- `(a = b)?` や `(a < b)?` の分岐は、`Up ()` / `Down ()` を作らずに C の比較で分けます。
- 整数は `int64_t`。あふれは `ckd_add` / `ckd_sub` / `ckd_mul`(`<stdckdint.h>`、なければ `__builtin_*_overflow`)で検出して止めます。0 除算も止めます。
- 末尾でない再帰に備えて、起動時にスタックの上限を 256MiB まで上げ、あふれたら「実行時エラー: スタックがあふれました」で止まります(POSIX 系のみ)。
- 表示(`main = ...`)の書式は stage0 のインタプリタと同じです。

使っている C23 の機能: `nullptr`、`bool`、`[[noreturn]]`、`[[maybe_unused]]`、基底型つきの `enum`、`unreachable()`、`static_assert`、`<stdckdint.h>`。

## テスト

```bash
dune build && sh sara2c/tests/run.sh
```

`tests/*.sara` をインタプリタで実行した結果(標準出力、エラー出力、終了コード)と、sara2c で変換して gcc / clang でビルドした結果を比べます。`-Wall -Wextra -pedantic -Werror` で警告なしにビルドできること、正常終了する例で `live=0` になることも確かめます。

## 制約

- 入力の言語は stage0 が受け付ける範囲です(型検査なし。整数と文字列、タプル、リスト、`Up` / `Down` の分岐、ガード、`rec` / `and`)。
- 参照カウントは素朴な実装で、Perceus のような dup / drop の省略や再利用は未実装です。
- 値はすべて 1 個ずつヒープに置くので速くはありません(整数も箱に入ります)。
- 標準入出力などの I/O はありません。結果は `main` の値の表示だけです。
