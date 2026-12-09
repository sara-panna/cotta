"""生成した .typ を Typst でコンパイルして PNG(か PDF)にする。
使い方: uv run --with typst python -I tests/compile.py 入力.typ 出力.png [ppi]"""
import sys, typst

src, out = sys.argv[1], sys.argv[2]
ppi = float(sys.argv[3]) if len(sys.argv) > 3 else 144.0
if out.endswith(".png"):
    typst.compile(src, output=out, format="png", ppi=ppi)
else:
    typst.compile(src, output=out)
