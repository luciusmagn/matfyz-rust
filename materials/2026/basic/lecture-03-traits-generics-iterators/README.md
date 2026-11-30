# Traits, generics and iterators

Draft of the lecture following enums, patterns and error handling. 61 slides with 46 self-contained, compiler-checked examples.

- [HTML slides](index.html)
- [PDF slides](main.pdf)
- [Technical references](sources.md)

## Scope

Planned for 90 minutes, including examples and questions:

- Generic functions, data types, implementations and bounds: 12 minutes
- Trait definitions, contracts, coherence, conversions and associated types: 20 minutes
- Static dispatch, `impl Trait`, trait objects and `Sized`: 13 minutes
- Closures, captures and callable traits: 15 minutes
- Iterator protocols, ownership, lazy pipelines and fallible collection: 30 minutes

The lecture assumes ownership, borrowing, enums, pattern matching and `Option`/`Result`. Small independent examples connect those topics to generic APIs. Closures receive explicit coverage before the iterator pipelines. The lecture ends with an iterator borrowing its input, connecting the return type to the earlier dispatch material.

## Editing and building

Edit `lesson.md`. Use `##` headings, bullet lists and short Rust examples. The shared typography, syntax highlighting, keyboard navigation and Playground links come from `../introduction/`.

Run `./build.sh` here, or `./build.sh traits` from the repository root. Pandoc and Chromium produce `index.html` and `main.pdf`.

## Verification

Run from this directory:

```sh
sbcl --script ../lecture-01-ownership-borrowing/verify-examples.lisp lesson.md
node ../introduction/verify-browser.mjs index.html --no-shrink --screenshots
```

The example verifier uses Rust 1.88.0, edition 2021. Successful examples have checked stdout. Intentional compilation failures name their diagnostic code. Override the compiler with `--toolchain=VERSION`.

The browser checks cover four viewport sizes, full-size text, content bounds, Playground links, incremental bullets and print visibility. Preview screenshots are ignored by Git.
