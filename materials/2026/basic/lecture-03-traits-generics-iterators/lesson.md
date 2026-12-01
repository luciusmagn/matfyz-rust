# Programming in Rust · NPRG082

## [Traits]{.title-language} {#traits .title-slide data-preview="true"}

::: {.title-author}
Lukáš Hozda
:::

::: {.title-term}
Generics and iterators

NPRG082 · winter 2026/27
:::

## Reuse across types {#reuse-across-types data-preview="true"}

- We can use type parameters to write one function or type definition for a whole category of types.
- We can write `larger` once for both integers and strings because both support ordering.
- We use the same `Vec<T>` definition for `Vec<i32>` and `Vec<String>`.

## Polymorphism in other languages {#polymorphism-in-other-languages data-preview="true"}

- Class inheritance lets us pass derived objects by base class reference.
- C++ templates use the operations available on the substituted types.
- In Python, we can use any object that provides the methods we call. This is duck typing.
- In C, we can use structs and function pointers to invent a project-specific object system for the umpteenth time.
- Rust has no class inheritance or C++-style templates.

## Operations on an unknown type

```{.rust .runnable data-error="E0369"}
fn larger<T>(a: T, b: T) -> T {
    if a >= b { a } else { b }
}
fn main() {
    println!("{}", larger(3, 7));
}
```

- `<T>` declares a type parameter.
- The compiler checks the body independently of the calls.
- Without a bound on `T`, the compiler rejects `>=`.

## Trait bounds {#trait-bounds data-preview="true"}

```{.rust .runnable data-output="7 pear"}
fn larger<T: Ord>(a: T, b: T) -> T {
    if a >= b { a } else { b }
}
fn main() {
    let word = larger("apple", "pear");
    println!("{} {word}", larger(3, 7));
}
```

- `T: Ord` requires a total order, so we can use `>=`.
- We call this *trait-bounded polymorphism*.

## C++ templates and Rust traits {#template-requirements data-preview="true"}

```cpp
template<class T>
T larger(T a, T b) {
    return a >= b ? a : b;
}
```

- The C++ compiler checks whether `>=` works when it instantiates this template for a concrete type.
- In Rust, the type must implement `Ord`. Having methods with the right signatures is not enough.
- We implement a trait with an `impl Trait for Type` block.

## Type parameter identity

```{.rust .runnable data-error="E0308"}
fn pair<T>(left: T, right: T) -> (T, T) {
    (left, right)
}
fn main() {
    let _ = pair(1_u8, 2_u16);
}
```

- Both arguments must have the same type because both use `T`.
- We need two parameters, such as `T` and `U`, for independent types.

## Generic structs and implementations

```{.rust .runnable data-output="(true, 2)"}
struct Pair<T, U> { left: T, right: U }
impl<T, U> Pair<T, U> {
    fn swapped(self) -> Pair<U, T> {
        Pair { left: self.right, right: self.left }
    }
}
fn main() {
    let pair = Pair { left: 2, right: true }.swapped();
    println!("{:?}", (pair.left, pair.right));
}
```

## Where clauses

```{.rust .runnable data-output="7 7"}
use std::fmt::{Debug, Display};
fn describe<T>(value: &T)
where
    T: Display + Debug,
{
    println!("{value} {value:?}");
}
fn main() { describe(&7); }
```

- The `where` clause lists the bounds. The `+` requires both traits.

## Trait definitions

```rust
trait Named {
    fn name(&self) -> &str;
    fn is_anonymous(&self) -> bool {
        self.name().is_empty()
    }
}
```

- We declare required methods without a body.
- Default methods can call other methods of the trait.
- `Self` is the implementing type. `self` is the receiver value.

## Trait implementations

```{.rust .runnable data-output="Ada"}
trait Named { fn name(&self) -> &str; }
struct User { name: String }
impl Named for User {
    fn name(&self) -> &str { &self.name }
}
fn main() {
    let user = User { name: String::from("Ada") };
    println!("{}", user.name());
}
```

- We use `impl Trait for Type` to implement a trait.

## Default methods

```{.rust .runnable data-output="true"}
trait Named {
    fn name(&self) -> &str;
    fn is_anonymous(&self) -> bool {
        self.name().is_empty()
    }
}
impl Named for String {
    fn name(&self) -> &str { self }
}
fn main() { println!("{}", String::new().is_anonymous()); }
```

## Derived implementations

```{.rust .runnable data-output="true Point { x: 3, y: 4 }"}
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Point { x: i32, y: i32 }
fn main() {
    let a = Point { x: 3, y: 4 };
    let b = a;
    println!("{} {a:?}", a == b);
}
```

- The compiler derives these implementations from the fields.
- To derive `Copy`, all fields must implement `Copy`.

## Standard trait contracts

- Use `Display` for user-facing text and `Debug` for diagnostics.
- `PartialOrd` allows incomparable values. `Ord` requires a total order.
- `Eq` requires reflexive equality. A NaN is unequal to itself.
- Implementers must uphold these laws. The compiler checks the types.

## Coherence

- Two implementations cannot apply to the same trait and type.
- We can implement a local trait for a foreign type, such as `String`.
- We can also implement a foreign trait for a local type.

## Newtypes and formatting {#newtype-display data-preview="true"}

```{.rust .runnable data-output="42 ms"}
use std::fmt;
struct Millis(u64);
impl fmt::Display for Millis {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{} ms", self.0)
    }
}
fn main() { println!("{}", Millis(42)); }
```

- `Millis` is a newtype around `u64`. We can define separate formatting for it.

## Conversions with From

```{.rust .runnable data-output="42"}
struct Millis(u64);
impl From<u32> for Millis {
    fn from(value: u32) -> Self { Millis(u64::from(value)) }
}
fn main() {
    let time: Millis = 42_u32.into();
    println!("{}", time.0);
}
```

- Once we implement `From<T> for U`, we can use `Into<U>` on `T`.
- Use `TryFrom` if the conversion can fail.

## Associated types

```rust
trait Source {
    type Item;
    fn next(&mut self) -> Option<Self::Item>;
}
```

- In an implementation, we choose a type for `Item`.
- We refer to that type as `Self::Item` inside the trait.
- We can require a particular type with `S: Source<Item = u8>`.

## Static dispatch

- The compiler selects implementations for concrete types.
- It generates code for the concrete types that we use. This is monomorphization.
- The compiler can inline those calls. More versions can increase code size.

## Impl Trait in parameters

```{.rust .runnable data-output="3 true"}
fn show(value: impl std::fmt::Display) {
    print!("{value}");
}
fn main() {
    show(3); print!(" ");
    show(true);
}
```

- In a parameter, `impl Trait` is an anonymous type parameter.
- We can use a named parameter such as `T` to require two arguments of the same type.

## Impl Trait in return position

```{.rust .runnable data-output="7"}
fn value() -> impl std::fmt::Display { 7_u32 }
fn main() { println!("{}", value()); }
```

- We choose the concrete return type in the function body.
- Callers can use `Display` methods. They cannot use the result as a `u32`.

## A single hidden return type

```{.rust .runnable data-error="E0308"}
use std::fmt::Display;
fn value(flag: bool) -> impl Display {
    if flag { 7_u32 } else { "seven" }
}
fn main() { println!("{}", value(true)); }
```

- Both branches must return the same concrete type.
- We can use an enum or a trait object to choose the variant or implementation at runtime.

## Borrowed trait objects {#dynamic-dispatch data-preview="true"}

```{.rust .runnable data-output="7 seven"}
use std::fmt::Display;
fn show(value: &dyn Display) { print!("{value}"); }
fn main() {
    let number = 7;
    show(&number); print!(" ");
    show(&"seven");
}
```

- A `&dyn Display` consists of a data pointer and a vtable pointer.
- Methods are selected through the vtable at runtime.
- We can borrow a trait object without allocating on the heap.

## Owned trait objects

```{.rust .runnable data-output="7 seven "}
use std::fmt::Display;
fn main() {
    let values: Vec<Box<dyn Display>> = vec![
        Box::new(7_u32), Box::new("seven"),
    ];
    for value in values { print!("{value} "); }
}
```

- Each box owns a value. The concrete types can differ.
- We use `Box` for ownership. We use `dyn Display` for dynamic dispatch.

## Closure syntax

```{.rust .runnable data-output="7 4"}
fn main() {
    let add = |a: i32, b: i32| a + b;
    let length = |text: &str| { text.len() };
    println!("{} {}", add(3, 4), length("Rust"));
}
```

- Put the parameters between vertical bars.
- The compiler infers a concrete type for each parameter.

## Captured environment

```{.rust .runnable data-output="14 10"}
fn main() {
    let offset = 10;
    let add_offset = |value| value + offset;
    println!("{} {offset}", add_offset(4));
}
```

- Closures can borrow variables from their environment or take ownership of them.
- Here the closure reads `offset` through a shared borrow.

## Mutable captures

```{.rust .runnable data-output="[1, 2]"}
fn main() {
    let mut values = Vec::new();
    let mut push = |value| values.push(value);
    push(1);
    push(2);
    println!("{values:?}");
}
```

- We need mutable access to call `push` because it borrows `values` mutably.
- The borrow ends after the last call to `push`.

## Callable traits

- With `FnOnce`, we can call the closure by value.
- With `FnMut`, we can call it through `&mut`.
- With `Fn`, we can call it through `&`.
- `Fn` requires `FnMut`. `FnMut` requires `FnOnce`.

## Mutable callbacks

```{.rust .runnable data-output="2"}
fn twice<F: FnMut()>(mut f: F) { f(); f(); }
fn main() {
    let mut count = 0;
    twice(|| count += 1);
    println!("{count}");
}
```

- We use `FnMut` because `twice` calls `f` through mutable access.
- The closure increments the same counter on both calls.

## Move captures and repeated calls {#move-closure data-preview="true"}

```{.rust .runnable data-output="Ada Ada "}
fn twice<F: Fn()>(f: F) { f(); f(); }
fn main() {
    let name = String::from("Ada");
    let greet = move || print!("{name} ");
    twice(greet);
}
```

- With `move`, we capture values by value instead of borrowing them.
- `greet` implements `Fn` because it only borrows `name` during the call.

## Consuming a capture

```{.rust .runnable data-output="Ada"}
fn once<F: FnOnce() -> String>(f: F) -> String { f() }
fn main() {
    let name = String::from("Ada");
    let take_name = move || name;
    println!("{}", once(take_name));
}
```

- We move the `String` out of the closure when we return it.
- This closure only implements `FnOnce`.

## The Iterator interface

```rust
trait Iterator {
    type Item;
    fn next(&mut self) -> Option<Self::Item>;
    // Many provided methods use next().
}
```

- We call `next` to advance the iterator.
- If we get `Some(item)`, we have another item. A `for` loop ends at the first `None`.

## Manual iteration

```{.rust .runnable data-output="Some(10) Some(20) None"}
fn main() {
    let values = [10, 20];
    let mut iter = values.iter();
    println!("{:?} {:?} {:?}",
             iter.next(), iter.next(), iter.next());
}
```

- We get `&i32` values from this iterator. Calling `next` changes the iterator.

## A custom iterator {#custom-iterator data-preview="true"}

```{.rust .runnable data-output="[3, 2, 1]"}
struct Countdown(u8);
impl Iterator for Countdown {
    type Item = u8;
    fn next(&mut self) -> Option<u8> {
        if self.0 == 0 { return None; }
        let value = self.0;
        self.0 -= 1;
        Some(value)
    }
}
// The element type of the Vec is inferred.
fn main() { println!("{:?}", Countdown(3).collect::<Vec<_>>()); }
```

## IntoIterator and for

```rust
trait IntoIterator {
    type Item;
    type IntoIter: Iterator<Item = Self::Item>;
    fn into_iter(self) -> Self::IntoIter;
}
```

- In a `for` loop, Rust calls `IntoIterator::into_iter` on the expression after `in`.
- The loop calls `next` until it gets `None`.

## Owned iteration

```{.rust .runnable data-output="Ada Bea "}
fn main() {
    let names = vec![String::from("Ada"), String::from("Bea")];
    for name in names { print!("{name} "); }
}
```

- With `for name in names`, we consume the vector and get owned `String` values.

## Borrowed iteration

```{.rust .runnable data-output="Ada! Bea! 2"}
fn main() {
    let mut names = vec![String::from("Ada"), String::from("Bea")];
    for name in &mut names { name.push('!'); }
    for name in &names { print!("{name} "); }
    println!("{}", names.len());
}
```

- We get `&mut String` from `&mut names` and `&String` from `&names`.
- The corresponding methods on the vector are `iter_mut()` and `iter()`.

## Lazy adapters {#lazy-adapters data-preview="true"}

```{.rust .runnable data-output="ready map 1 [2]"}
fn main() {
    let doubled = [1, 2].into_iter().map(|value| {
        print!("map {value} ");
        value * 2
    });
    print!("ready ");
    let prefix: Vec<_> = doubled.take(1).collect();
    println!("{prefix:?}");
}
```

- `map` calls the closure as items are requested. Here we request one item.

## Map and filter

```{.rust .runnable data-output="[20, 40]"}
fn main() {
    let result: Vec<_> = (1..=4)
        .filter(|value| value % 2 == 0)
        .map(|value| value * 10)
        .collect();
    println!("{result:?}");
}
```

- We use `map` to transform each item.
- We use `filter` to keep items that pass a test on `&Item`.

## Reference layers {#reference-layers data-preview="true"}

```{.rust .runnable data-output="[20, 30]"}
fn main() {
    let values = [10, 20, 30];
    let selected: Vec<i32> = values.iter()
        .filter(|&&value| value >= 20)
        .copied()
        .collect();
    println!("{selected:?}");
}
```

- Here `Item` is `&i32`, so the predicate receives `&&i32`.
- With `copied()`, we get an `i32` from each `&i32`.

## Enumerate and zip

```{.rust .runnable data-output="[(0, ('a', 10)), (1, ('b', 20))]"}
fn main() {
    let pairs: Vec<_> = ['a', 'b', 'c'].into_iter()
        .zip([10, 20])
        .enumerate()
        .collect();
    println!("{pairs:?}");
}
```

- With `enumerate`, we get a zero-based index for each item.
- With `zip`, we get pairs until either input runs out.

## Collection and type inference

```{.rust .runnable data-output="[1, 2, 3] {1, 2, 3}"}
use std::collections::BTreeSet;
fn main() {
    let values = [3, 1, 3, 2];
    let sorted: BTreeSet<_> = values.into_iter().collect();
    let vector = sorted.iter().copied().collect::<Vec<_>>();
    println!("{vector:?} {sorted:?}");
}
```

- `collect` uses `FromIterator` for the requested output type.
- We can give that type in a binding or explicitly with `::<...>`.

## Consumers and folds

```{.rust .runnable data-output="(10, 3)"}
fn main() {
    let (sum, count) = [2, 3, 5].into_iter()
        .fold((0, 0), |(sum, count), value| {
            (sum + value, count + 1)
        });
    println!("{:?}", (sum, count));
}
```

- With `fold`, we update an accumulator for each item in order.
- For common operations, we can use `sum`, `count`, `min` or `max`.

## Short-circuiting consumers

```{.rust .runnable data-output="Some(4) Some(6)"}
fn main() {
    let mut values = [1, 4, 6].into_iter();
    let found = values.find(|value| *value % 2 == 0);
    println!("{found:?} {:?}", values.next());
}
```

- We can use `find`, `any` and `all` to stop as soon as the answer is known.
- These methods borrow the iterator mutably. We can then use it to get the rest of the items.

## Filtered parsing

```{.rust .runnable data-output="[10, 30]"}
fn main() {
    let values: Vec<u32> = ["10", "bad", "30"].into_iter()
        .filter_map(|text| text.parse().ok())
        .collect();
    println!("{values:?}");
}
```

- With `filter_map`, we keep the values in `Some` and skip the `None` results.
- Here we use `.ok()` to skip parse errors.

## Fallible collection {#fallible-collection data-preview="true"}

```{.rust .runnable data-output="true 30"}
fn main() {
    let mut texts = ["10", "bad", "30"].into_iter();
    let result: Result<Vec<u32>, _> = texts.by_ref()
        .map(str::parse::<u32>)
        .collect();
    println!("{} {}", result.is_err(), texts.next().unwrap());
}
```

- With `by_ref()`, we borrow the iterator mutably.
- We get the first error and can read `"30"` next.
