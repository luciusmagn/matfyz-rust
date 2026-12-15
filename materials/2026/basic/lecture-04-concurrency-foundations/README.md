# Concurrency foundations

- [HTML slides](index.html)
- [PDF slides](main.pdf)

The lecture follows Traits, generics and iterators. It covers about 70 minutes, including examples and questions.

| Topic | Minutes |
| --- | ---: |
| `spawn`, `move` and scoped borrows | 12 |
| `Send`, `Sync`, `Rc` and `Arc` | 13 |
| `Mutex`, `RwLock` and `Condvar` | 17 |
| Channels, shutdown and backpressure | 13 |
| Asynchronous programming, futures and `.await` | 15 |

## Editing and building

Edit `lesson.md` and run `./build.sh` in this directory or `./build.sh concurrency` from the repository root. You need Pandoc and Chromium to build `index.html` and `main.pdf`. The shared CSS and JavaScript are in `../introduction/`.

## Verification

Run these commands from this directory:

```sh
timeout 30s sbcl --script ../lecture-01-ownership-borrowing/verify-examples.lisp lesson.md
node ../introduction/verify-browser.mjs index.html --no-shrink --screenshots
```

The first command checks output and expected compiler errors with Rust 1.88.0. It uses Cargo for the two examples that depend on the `futures` crate. If the crate is already cached, you can set `CARGO_NET_OFFLINE=true`.

The second command checks the layout at four viewport sizes, keyboard navigation, Playground links and print layout. Git ignores the preview images.
