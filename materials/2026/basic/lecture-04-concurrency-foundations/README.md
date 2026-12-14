# Concurrency foundations

- [HTML slides](index.html)
- [PDF slides](main.pdf)

The lecture follows Traits, generics and iterators. It covers about 70 minutes, including examples and questions.

| Topic | Minutes |
| --- | ---: |
| Thread scheduling, `spawn`, `move` and scoped borrows | 15 |
| `Send`, `Sync` and shared ownership | 15 |
| Mutexes, critical sections and deadlock | 20 |
| Channels, shutdown and result ordering | 20 |

## Editing and building

Edit `lesson.md` and run `./build.sh` in this directory or `./build.sh concurrency` from the repository root. You need Pandoc and Chromium to build `index.html` and `main.pdf`. The shared CSS and JavaScript are in `../introduction/`.

## Verification

Run these commands from this directory:

```sh
timeout 30s sbcl --script ../lecture-01-ownership-borrowing/verify-examples.lisp lesson.md
node ../introduction/verify-browser.mjs index.html --no-shrink --screenshots
```

The first command checks output and expected compiler errors with Rust 1.88.0. The second checks the layout at four viewport sizes, keyboard navigation, Playground links and print layout. Git ignores the preview images.
