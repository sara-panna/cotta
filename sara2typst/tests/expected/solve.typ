// sara2typst で生成した Typst ソース
// sara2typst のプレリュード: さらさら記法の紙面記法(2次元)を Typst の数式で描く部品。
// 数式の中から hole / arr / rail(...) のように呼ぶ。引数のコンマは comma、セミコロンは semi と書く。

// 穴 ◦、3本の矢印(→ ⇒ ↦)
#let hole = "◦"
#let arr = sym.arrow.r.long
#let maps = sym.arrow.r.bar
// →✓(成功側だけを進める矢印): 長い矢印の軸の上に ✓ を浮かせる
#let arrq = math.attach(math.limits(sym.arrow.r.long), t: sym.checkmark)
// 矢印の下に小さく書く型のメモ
#let arrt(ty) = math.attach(math.limits(sym.arrow.r.long), b: text(size: 0.75em, ty))

#let rows-of(rows) = rows.pos().map(r => if type(r) == array { r.join() } else { r })

// 数式の部品を、中身の大きさを測れるように1つの式にする
#let eqn(x) = math.equation(math.display(x))

// 並列束 ( a | b ): 要素を縦に積む(各行は独立した式)。行は a; b; c の形で渡す
#let bundle(..rows) = math.mat(
  delim: "(", align: left, row-gap: 0.5em,
  ..rows-of(rows).map(v => (math.display(v),)))

// 条件ガードと3択以上の直和: { } の腕を縦に並べる。行は 左, 記号, 右; の形で渡す
#let gcases(..rows) = math.mat(delim: ("{", none), align: left, column-gap: 0.6em,
  ..rows.pos().map(r => r.map(math.display)))

// センサーの2択: { の右上に T、右下に F の札(Up / Down)を置き、本文はその下の行から書く。
// { は本文の高さにあわせて伸ばす。
#let rail(tl, fl, up, down) = context {
  // T は本文の上、F は本文の下に置き、{ は全体の高さに伸ばす
  let body = align(left, stack(spacing: 10pt, v(14pt), eqn(up), eqn(down), v(14pt)))
  let h = measure(body).height + 6pt
  let brace = math.equation(math.lr(size: h, sym.brace.l))
  let tt = text(size: 0.85em, eqn(tl))
  let ff = text(size: 0.85em, eqn(fl))
  let shift = calc.max(measure(tt).width, measure(ff).width) - 3pt
  box(baseline: 50% - 4pt, grid(
    columns: 3, column-gutter: 3pt, align: (horizon, left, horizon),
    brace,
    box(height: h, stack(dir: ttb, tt, 1fr, ff)),
    box(inset: (left: -shift), body)))
}

// 屋根: 左の壁から右へ引く、右端の開いた直角。線の枠そのものを部品の大きさにする。
// tag は左肩の札(fn、*、↗ など)、init は左下の初期値。空にしたいときは "" を渡す。
#let roof(tag, body, init) = context {
  let inner = { set text(top-edge: "bounds", bottom-edge: "bounds"); eqn(body) }
  let m = measure(inner)
  let frame = box(
    width: m.width + 12pt, height: calc.max(24pt, m.height + 10pt),
    stroke: (top: 0.8pt, left: 0.8pt), align(center + horizon, inner))
  let col = 12pt
  let gap = 2.5pt
  let mark(v) = box(width: col, align(center, { set text(top-edge: "bounds", bottom-edge: "bounds"); v }))
  h(col + gap + 7pt)
  box({
    frame
    place(top + left, dx: -col - gap, dy: -2pt, mark(text(size: 10pt, tag)))
    place(bottom + left, dx: -col - gap, dy: 2pt, mark(text(size: 9pt, init)))
  })
}

// 定義: 本筋を上に、補足(where)を細い線の下に書く(脚注と同じ形)
#let sara-def(main, where: ()) = block(breakable: false, above: 1.2em, below: 1.2em, {
  main
  if where.len() > 0 {
    v(0.3em)
    line(length: 5em, stroke: 0.4pt + luma(90))
    v(0.2em)
    for w in where { w }
  }
})

// 型のシグネチャと型の宣言は、本文より控えめに出す
#let sara-sig(eq) = block(above: 1em, below: 0.3em, text(fill: luma(90), size: 0.9em, eq))

// コメント
#let sara-note(body) = block(above: 1em, below: 0.4em, text(fill: luma(110), size: 0.85em, body))

#set page(width: auto, height: auto, margin: 14pt)
#set text(font: ("New Computer Modern", "Noto Serif CJK JP", "IPAexMincho", "IPAGothic"), size: 12pt, lang: "ja")
#show math.equation.where(block: true): set align(left)
// 漢字は数式の矢印や括弧より上に寄るので、中央がそろうように下げる
#show regex("\p{Han}+"): set text(baseline: 1.47pt)

#sara-sig($ "solve" colon ( "a" colon "Float" bar.v "b" colon "Float" bar.v "c" colon "Float" ) arrow.r.double "Float"^* $)
#sara-def(
  $ "solve" colon.eq & hole \ & arr gcases(( D class("relation", "<.") 0.0 ) class("closing", "?"), arr, chevron.l chevron.r; ( D class("relation", "=.") 0.0 ) class("closing", "?"), arr, lr(chevron.l frac("negB", "twoA") chevron.r); "else", arr, D arr "sqrt" arr lr(chevron.l ( "negB" class("binary", "-.") hole ) comma ( "negB" class("binary", "+.") hole ) chevron.r) arr roof("*", frac(hole, "twoA"), "");) $,
  where: (
    $ D colon.eq & ( hole_"b" class("binary", "*.") hole_"b" ) class("binary", "-.") ( 4.0 class("binary", "*.") hole_"a" class("binary", "*.") hole_"c" ) $,
    $ "negB" colon.eq & 0.0 class("binary", "-.") hole_"b" $,
    $ "twoA" colon.eq & 2.0 class("binary", "*.") hole_"a" $,
  ),
)
