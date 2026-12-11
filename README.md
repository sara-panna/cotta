# cotta

Tools for **sara**, a pipeline-first language written in sara notation.

| Directory | Tool |
|---|---|
| `stage0/` | `isara`: interpreter and REPL (OCaml) |
| `sara2c/` | Compiler from sara to ISO C23. One output target for now; others (Rust, Go, ...) are being considered, not built |
| `sara2typst/` | Typesets sara as the 2-D paper notation, via Typst |
| `reference/` | The old Python compiler, kept for reference |

## Try it

You need OCaml 4.14+ and dune.

```bash
dune build
./_build/default/stage0/isara.exe stage0/example.sara                  # run main
./_build/default/stage0/isara.exe                                      # REPL
./_build/default/sara2c/sara2c.exe prog.sara -o prog.c && cc -std=c2x prog.c -o prog
./_build/default/sara2typst/sara2typst.exe prog.sara -o prog.typ        # then: typst compile prog.typ
```

Source files use the extension `.sara`.

## Status

Early and experimental. There is no type checker yet: signatures are read but not checked.

## Documentation

Written in Japanese. See [docs/index.md](docs/index.md) (set up for GitHub Pages, not published yet) and the READMEs in each tool's directory.

## Related

- [sara-notation](https://github.com/sara-panna/sara-notation): the notation, design thoughts
- [sara-lang](https://github.com/sara-panna/sara-lang): the language specification
- [saralib-std](https://github.com/sara-panna/saralib-std): libraries for sara, written in sara

*cotta*: Italian for "cooked", as in panna cotta. More in [names](https://github.com/sara-panna/sara-notation/blob/main/docs/names.md).
