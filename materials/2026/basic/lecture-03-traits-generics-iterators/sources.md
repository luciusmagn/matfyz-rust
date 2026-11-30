# Technical references

Examples target Rust 1.88.0, edition 2021. Standard-library and Reference links below use the 1.88.0 documentation. The Rust Book links follow its current edition.

## Generics and trait implementations

- [Rust Book: generic data types](https://doc.rust-lang.org/book/ch10-01-syntax.html)
- [Rust Book: traits and bounds](https://doc.rust-lang.org/book/ch10-02-traits.html)
- [Rust Reference: generic parameters and const generics](https://doc.rust-lang.org/1.88.0/reference/items/generics.html)
- [Rust Reference: traits and associated items](https://doc.rust-lang.org/1.88.0/reference/items/traits.html)
- [Rust Reference: coherence and orphan rules](https://doc.rust-lang.org/1.88.0/reference/items/implementations.html#trait-implementation-coherence)
- [`Display`](https://doc.rust-lang.org/1.88.0/std/fmt/trait.Display.html), [`Debug`](https://doc.rust-lang.org/1.88.0/std/fmt/trait.Debug.html) and [`Eq`](https://doc.rust-lang.org/1.88.0/std/cmp/trait.Eq.html)
- [`From` and its blanket `Into` implementation](https://doc.rust-lang.org/1.88.0/std/convert/trait.From.html)
- [`Add`: generic right-hand operand and associated output](https://doc.rust-lang.org/1.88.0/std/ops/trait.Add.html)

`larger` takes ownership and returns an input by value, so it needs no `Copy` or `Clone` bound. The comparison operator borrows its operands. `Ord` expresses the example's total-order requirement, although `PartialOrd` would suffice to make the operator available. Trait laws such as the equality and ordering contracts are obligations of the implementation, not properties proved by the compiler.

The coherence slide gives the simple local-type case rather than the complete orphan-rule algorithm for generic trait arguments. Associated types are selected by an implementation; generic trait parameters participate in choosing that implementation. The `Source`, `Add` and iterator interface fragments deliberately omit unrelated items.

## Dispatch and type size

- [Rust Reference: argument- and return-position `impl Trait`](https://doc.rust-lang.org/1.88.0/reference/types/impl-trait.html)
- [Rust Reference: trait objects](https://doc.rust-lang.org/1.88.0/reference/types/trait-object.html)
- [Rust Reference: dyn compatibility](https://doc.rust-lang.org/1.88.0/reference/items/traits.html#dyn-compatibility)
- [`Sized`](https://doc.rust-lang.org/1.88.0/std/marker/trait.Sized.html)
- [`AsRef`](https://doc.rust-lang.org/1.88.0/std/convert/trait.AsRef.html)

The borrowed trait object does not require a heap allocation. The owned heterogeneous vector uses `Box` explicitly. The slides describe data and dispatch information without depending on a particular pointer layout or stable ABI. Monomorphization permits optimization but is not a promise about identical generated assembly or the absence of all runtime cost.

## Closures

- [Rust Book: closures and capture modes](https://doc.rust-lang.org/book/ch13-01-closures.html)
- [Rust Reference: closure types and call traits](https://doc.rust-lang.org/1.88.0/reference/types/closure.html)
- [`Fn`](https://doc.rust-lang.org/1.88.0/std/ops/trait.Fn.html), [`FnMut`](https://doc.rust-lang.org/1.88.0/std/ops/trait.FnMut.html) and [`FnOnce`](https://doc.rust-lang.org/1.88.0/std/ops/trait.FnOnce.html)
- [Rust Reference: function-pointer coercions](https://doc.rust-lang.org/1.88.0/reference/types/function-pointer.html)

Capture mode and calling capability are separate. A `move` closure can implement `Fn` when its body only reads its captures. Moving a non-`Copy` value out of the environment restricts the example to `FnOnce`. The mutable-capture example relies on the borrow ending after its last use, not on a special rule allowing simultaneous conflicting access.

## Iterators

- [Rust Book: iterator processing](https://doc.rust-lang.org/book/ch13-02-iterators.html)
- [`Iterator`: required method, adapters and consumers](https://doc.rust-lang.org/1.88.0/std/iter/trait.Iterator.html)
- [`IntoIterator`](https://doc.rust-lang.org/1.88.0/std/iter/trait.IntoIterator.html)
- [Rust Reference: `for` expression desugaring](https://doc.rust-lang.org/1.88.0/reference/expressions/loop-expr.html#iterator-loops)
- [`FromIterator`](https://doc.rust-lang.org/1.88.0/std/iter/trait.FromIterator.html)
- [`Result`: fallible collection](https://doc.rust-lang.org/1.88.0/std/result/enum.Result.html#impl-FromIterator%3CResult%3CA,+E%3E%3E-for-Result%3CV,+E%3E)
- [`FusedIterator`](https://doc.rust-lang.org/1.88.0/std/iter/trait.FusedIterator.html)

`map` receives `Item`, while `filter` and `find` inspect `&Item`. For a shared slice iterator, `Item` is already `&T`. The reference-pattern example therefore receives `&&i32`, then uses `copied` to construct owned output values.

The lazy example produces only the first mapped item. `by_ref` borrows the iterator instead of moving it into an adapter or consumer. Fallible collection consumes the failing item, leaves later items unvisited, and drops the partial output. The last example uses edition-2021-compatible `+ '_` to permit the hidden iterator type to retain the input borrow.
