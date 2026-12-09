# reference

現行仕様(SPEC v3.3)より前の実装。設計や実装方針の参考用で、そのまま使う想定ではない。

## pipec-v3.1-python (files4.zip)

Python 製のコンパイラ pipec(さらさら記法 v3.1 → 単体 C11)。HM 型推論、Perceus、64B セルのスラブアロケータ、fork-join プールなどを含む。

- 仕様 v3.3 との差: `mod`、`⊤`、`|->`、`*[ ... ]`、`in` / `∈`、`f x`、`.IDENT`、`f"..."` 未対応。`==` や後置 `*` の古い構文。整数は63bit、Float は binary32。出力は C11。
- zip には `examples/` と `tests/` が入っていない(`run.py` と README は参照しているが無い)。README の「35通過」は再現できない。
- 既知の不具合(以前の確認): `--run` にディレクトリなしのファイル名で `FileNotFoundError`、範囲外の整数リテラルが黙って化ける、掛け算のあふれが黙って回り込む。
