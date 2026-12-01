# Technical references

The examples use Rust 1.88.0 and edition 2021. The standard library and Rust Reference links point to the 1.88.0 documentation.

## Generics and trait implementations

- [Rust Book: generic data types](https://doc.rust-lang.org/book/ch10-01-syntax.html)
- [Rust Book: traits and bounds](https://doc.rust-lang.org/book/ch10-02-traits.html)
- [Rust Reference: generic parameters](https://doc.rust-lang.org/1.88.0/reference/items/generics.html)
- [Rust Reference: traits and associated items](https://doc.rust-lang.org/1.88.0/reference/items/traits.html)
- [Rust Reference: coherence and orphan rules](https://doc.rust-lang.org/1.88.0/reference/items/implementations.html#trait-implementation-coherence)
- [`Display`](https://doc.rust-lang.org/1.88.0/std/fmt/trait.Display.html)
- [`Debug`](https://doc.rust-lang.org/1.88.0/std/fmt/trait.Debug.html)
- [`Eq`](https://doc.rust-lang.org/1.88.0/std/cmp/trait.Eq.html)
- [`From` and the blanket implementation of `Into`](https://doc.rust-lang.org/1.88.0/std/convert/trait.From.html)

In `larger`, we compare the inputs by reference and return one input by value. `Ord` requires a total order. A `PartialOrd` bound would also allow the use of `>=`.

## Dispatch

- [Rust Reference: argument- and return-position `impl Trait`](https://doc.rust-lang.org/1.88.0/reference/types/impl-trait.html)
- [Rust RFC 1951: universal and existential `impl Trait`](https://rust-lang.github.io/rfcs/1951-expand-impl-trait.html#universals-any-versus-existentials-some)
- [Rust Reference: trait objects](https://doc.rust-lang.org/1.88.0/reference/types/trait-object.html)
- [Rust Reference: dyn compatibility](https://doc.rust-lang.org/1.88.0/reference/items/traits.html#dyn-compatibility)

## Closures

- [Rust Book: closures and capture modes](https://doc.rust-lang.org/book/ch13-01-closures.html)
- [Rust Reference: closure types and call traits](https://doc.rust-lang.org/1.88.0/reference/types/closure.html)
- [`Fn`](https://doc.rust-lang.org/1.88.0/std/ops/trait.Fn.html)
- [`FnMut`](https://doc.rust-lang.org/1.88.0/std/ops/trait.FnMut.html)
- [`FnOnce`](https://doc.rust-lang.org/1.88.0/std/ops/trait.FnOnce.html)

## Iterators

- [Rust Book: iterator processing](https://doc.rust-lang.org/book/ch13-02-iterators.html)
- [`Iterator`: required method, adapters and consumers](https://doc.rust-lang.org/1.88.0/std/iter/trait.Iterator.html)
- [`IntoIterator`](https://doc.rust-lang.org/1.88.0/std/iter/trait.IntoIterator.html)
- [Rust Reference: `for` expression desugaring](https://doc.rust-lang.org/1.88.0/reference/expressions/loop-expr.html#iterator-loops)
- [`FromIterator`](https://doc.rust-lang.org/1.88.0/std/iter/trait.FromIterator.html)
- [`Result`: fallible collection](https://doc.rust-lang.org/1.88.0/std/result/enum.Result.html#impl-FromIterator%3CResult%3CA,+E%3E%3E-for-Result%3CV,+E%3E)
