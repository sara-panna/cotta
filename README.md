# cotta 

![status](https://img.shields.io/badge/status-experimental-orange) ![OCaml](https://img.shields.io/badge/OCaml-4.14%2B-orange)

> **Tools for sara**: an interpreter, a compiler, and a converter to Typst.
> New here? Start at [sara-lang](https://github.com/sara-panna/sara-lang).

## The tools

```mermaid
flowchart LR
  S[".sara"] --> I["isara<br/>run / REPL"]
  S --> C["sara2c"] --> CF[".c"] --> CC["cc"] --> BIN["binary"]
  S --> T["sara2typst"] --> TF[".typ"] --> TY["typst"] --> PDF["PDF"]
```

| Directory | Tool | Output |
|---|---|---|
| `stage0/` | `isara` | runs the program; REPL |
| `sara2c/` | `sara2c` | ISO C23 (the first target; others are being considered) |
| `sara2typst/` | `sara2typst` | Typst source (the 2-D paper notation) |
| `reference/` | old compiler | for reference only |

## Try it

You need OCaml 4.14+ and dune.

```bash
dune build
./_build/default/stage0/isara.exe stage0/example.sara    # run main
./_build/default/stage0/isara.exe                        # REPL
```

<details>
<summary>Compile to C, or convert to Typst</summary>

```bash
./_build/default/sara2c/sara2c.exe prog.sara -o prog.c && cc -std=c2x prog.c -o prog
./_build/default/sara2typst/sara2typst.exe prog.sara -o prog.typ && typst compile prog.typ
```

</details>

> [!WARNING]
> Early and experimental. Signatures are checked (stage0's `check_source`, and `ccheck.ml` on Core), but types are not inferred: named functions keep the signatures you write. Filling in the type of a `fn [ ]` from how it is used inside its definition is planned (see `TODO.md` in sara-lang).

## Docs

In Japanese: [docs/index.md](docs/index.md) and the README in each tool's directory (ready for GitHub Pages, not published yet).

## Related

[sara-notation](https://github.com/sara-panna/sara-notation) · [sara-lang](https://github.com/sara-panna/sara-lang) · [saralib-std](https://github.com/sara-panna/saralib-std)

*cotta: Italian for "cooked", as in panna cotta.*

## License / ライセンス

[BlueOak-1.0.0](LICENSE) © NyanRus

When you share what you made with sara, including these two lines is enough:
sara で作ったものを配るときは、この2行を添えれば大丈夫です。

```
sara-panna/cotta & saralib-std : BlueOak-1.0.0
https://blueoakcouncil.org/license/1.0.0
```
