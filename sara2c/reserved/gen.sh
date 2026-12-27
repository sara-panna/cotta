#!/bin/sh
# pn.h と pn_rt.h(とそれが読むヘッダー)がファイルの水準で宣言する名前と、マクロの名前を書き出す。
# sara2c は、生成する C の名前がこれとぶつからないようにする(ぶつかれば後ろに _ をつける)。
# そのインクルードを変えたら、もう一度走らせる: sh sara2c/reserved/gen.sh
# 要るもの: clang と python3
set -eu
here=$(cd "$(dirname "$0")" && pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
cp "$here/../pn.h" "$here/../pn_rt.h" "$tmp/"
echo '#include "pn.h"' > "$tmp/pn_rt.c"
cat > "$tmp/decls.py" <<'PY'
import json, sys
names = set()
for c in json.load(sys.stdin).get("inner", []):
    k = c.get("kind")
    if k in ("FunctionDecl", "VarDecl", "TypedefDecl") and c.get("name"):
        names.add(c["name"])
    if k == "EnumDecl":
        for e in c.get("inner", []):
            if e.get("kind") == "EnumConstantDecl":
                names.add(e["name"])
for n in sorted(names):
    if not n.startswith("_"):
        print(n)
PY
clang -std=c2x -fsyntax-only -Xclang -ast-dump=json "$tmp/pn_rt.c" | python3 -I "$tmp/decls.py" > "$here/decls.txt"
clang -std=c2x -dM -E "$tmp/pn_rt.c" | awk '{ print $2 }' | sed 's/(.*//' | grep -v '^_' | LC_ALL=C sort -u > "$here/macros.txt"
