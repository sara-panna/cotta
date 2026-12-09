#!/usr/bin/env python3
"""stage0/unicode_ident.ml を作る。名前に使える字の表(Unicode の XID_Start / XID_Continue)。

C23 の識別子も、同じ XID_Start / XID_Continue(UAX #31)で決まっているので、
この表の字だけでできた名前は、そのまま C の名前にもなる。

使い方(リポジトリのルートで):
    python3 stage0/tools/gen_unicode_ident.py > stage0/unicode_ident.ml

Python の str.isidentifier() は XID_Start / XID_Continue で判定する。
Unicode の版は、使った Python の unicodedata.unidata_version になる(下に書き出す)。
"""
import sys
import unicodedata


def ranges(pred):
    out, lo = [], None
    for cp in range(0x110000):
        if 0xD800 <= cp <= 0xDFFF:  # サロゲートは字ではない
            ok = False
        else:
            ok = pred(cp)
        if ok and lo is None:
            lo = cp
        elif not ok and lo is not None:
            out.append((lo, cp - 1))
            lo = None
    if lo is not None:
        out.append((lo, 0x10FFFF))
    return out


def emit(name, rs):
    print(f"let {name} = [|")
    line = "  "
    for lo, hi in rs:
        item = f"0x{lo:X}; 0x{hi:X}; "
        if len(line) + len(item) > 78:
            print(line.rstrip())
            line = "  "
        line += item
    print(line.rstrip())
    print("|]\n")


start = ranges(lambda cp: chr(cp).isidentifier())
cont = ranges(lambda cp: ("a" + chr(cp)).isidentifier())

print(f"""(* unicode_ident.ml -- 自動生成。手で直さない。
   stage0/tools/gen_unicode_ident.py が作った(Unicode {unicodedata.unidata_version}, Python {sys.version.split()[0]})。
   名前に使える字の表: XID_Start と XID_Continue(UAX #31)。C23 の識別子と同じ決まり。
   表は [| 始め; 終わり; 始め; 終わり; ... |] の並びで、小さい順。 *)
""")
emit("start_ranges", start)
emit("continue_ranges", cont)
print("""let mem table cp =
  let lo = ref 0 and hi = ref (Array.length table / 2 - 1) in
  let found = ref false in
  while (not !found) && !lo <= !hi do
    let mid = (!lo + !hi) / 2 in
    if cp < table.(2 * mid) then hi := mid - 1
    else if cp > table.(2 * mid + 1) then lo := mid + 1
    else found := true
  done;
  !found

(* 名前の最初の字(_ も使える) *)
let is_start cp = cp = 0x5F || mem start_ranges cp

(* 名前の2字目から(' は front.ml が別に認める) *)
let is_continue cp = cp = 0x5F || mem continue_ranges cp""")
