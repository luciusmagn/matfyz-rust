# Traits, generics and iterators

This is the lecture after the enums lab. It has 38 slides and 28 Rust examples.

- [HTML slides](index.html)
- [PDF slides](main.pdf)
- [Technical references](sources.md)

## Scope

The lecture is planned for about 70 minutes, including examples and questions.

| Topic | Minutes |
| --- | ---: |
| Reuse across types, generic functions, structs and bounds | 12 |
| Trait implementations, conversions and associated types | 13 |
| Static dispatch, existential return types and trait objects | 9 |
| Closure syntax and captures | 11 |
| Iteration, ownership, lazy adapters and fallible collection | 25 |

Students should already know ownership, borrowing, pattern matching, `Option` and `Result`.

## Editing and building

Edit `lesson.md`. Use `##` headings, bullet lists and short Rust examples. The shared CSS and JavaScript are in `../introduction/`.

Run `./build.sh` here or `./build.sh traits` from the repository root. This builds `index.html` and `main.pdf` with Pandoc and Chromium.

## Verification

Run these commands from this directory:

```sh
sbcl --script ../lecture-01-ownership-borrowing/verify-examples.lisp lesson.md
node ../introduction/verify-browser.mjs index.html --no-shrink --screenshots
```

The first command compiles the examples with Rust 1.88.0 and edition 2021. It checks the output of successful programs and the diagnostic code of each program that should fail to compile. Use `--toolchain=VERSION` to select another compiler.

The second command checks the layout at four viewport sizes. It also checks the Playground links, bullet reveals and print layout. Git ignores the preview images.
