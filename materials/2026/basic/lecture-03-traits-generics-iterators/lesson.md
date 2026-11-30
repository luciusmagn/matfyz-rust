# Programming in Rust · NPRG082

## [Traits]{.title-language} {#traits .title-slide data-preview="true"}

::: {.title-author}
Lukáš Hozda
:::

::: {.title-term}
Generics and iterators

NPRG082 · winter 2026/27
:::

## Reusable abstractions

- Generic code: one definition for several concrete types
- Traits: operations and relationships required of those types
- Closures and iterators: generic computation over sequences
- Ownership and borrowing apply inside every abstraction

## Operations on an unknown type

```{.rust .runnable data-error="E0369"}
fn larger<T>(a: T, b: T) -> T {
    if a >= b { a } else { b }
}
fn main() {
    println!("{}", larger(3, 7));
}
```

- A generic body must be valid for every type allowed by its bounds
- `T` alone does not promise comparison

## Trait bounds {#trait-bounds data-preview="true"}

```{.rust .runnable data-output="7 pear"}
fn larger<T: Ord>(a: T, b: T) -> T {
    if a >= b { a } else { b }
}
fn main() {
    let word = larger(String::from("apple"),
                      String::from("pear"));
    println!("{} {word}", larger(3, 7));
}
```

- `Ord` supplies total ordering; the returned value is moved

## Type parameter identity

```{.rust .runnable data-error="E0308"}
fn pair<T>(left: T, right: T) -> (T, T) {
    (left, right)
}
fn main() {
    let _ = pair(1_u8, 2_u16);
}
```

- Each `T` in this call denotes the same concrete type
- Independent types need independent parameters, such as `T, U`

## Generic data types

```{.rust .runnable data-output="(2, true)"}
struct Pair<T, U> { left: T, right: U }
fn main() {
    let pair = Pair { left: 2, right: true };
    println!("{:?}", (pair.left, pair.right));
}
```

- `Pair<i32, bool>` and `Pair<i32, i32>` are distinct types
- Type inference determines arguments from construction and use

## Generic implementations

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

- `+` requires both traits; `where` keeps long bounds separate

## Const parameters

```{.rust .runnable data-output="3 5"}
fn length<T, const N: usize>(_: &[T; N]) -> usize {
    N
}
fn main() {
    println!("{} {}", length(&[1, 2, 3]),
                      length(&[false; 5]));
}
```

- Array length is part of its type; a slice length is a runtime value
- Generic parameters can describe types, constants and lifetimes

## Trait definitions

```rust
trait Named {
    fn name(&self) -> &str;
    fn is_anonymous(&self) -> bool {
        self.name().is_empty()
    }
}
```

- Required methods describe behaviour without fixing storage
- Default methods can use other methods of the trait
- `Self` is the implementing type; `self` is the receiver value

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

- `impl Trait for Type` differs from an inherent `impl Type`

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

## Conditional methods

```{.rust .runnable data-output="7"}
struct Slot<T>(T);
impl<T: std::fmt::Display> Slot<T> {
    fn print(&self) { println!("{}", self.0); }
}
fn main() { Slot(7).print(); }
```

- `Slot<T>` can store any sized `T`
- `print` is available only when `T: Display`

## Supertraits

```rust
trait Named { fn name(&self) -> &str; }
trait Greet: Named {
    fn greet(&self) {
        println!("Hello, {}", self.name());
    }
}
```

- Implementing `Greet` requires an implementation of `Named`
- This is a relationship between traits, not field inheritance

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

- Derivation generates trait implementations from the fields
- `Copy` requires copyable fields; `Clone` may perform arbitrary work

## Standard trait contracts

- `Display`: user-facing formatting; `Debug`: diagnostic formatting
- `PartialEq` and `Eq`: equality; `PartialOrd` and `Ord`: ordering
- `Eq` requires reflexive equality; `NaN` prevents this for floats
- Trait laws are implementation obligations, not compiler proofs

## Trait scope

```{.rust .runnable data-output="[7]"}
mod text {
    pub trait Bracketed { fn bracketed(&self) -> String; }
    impl Bracketed for i32 {
        fn bracketed(&self) -> String { format!("[{self}]") }
    }
}
fn main() {
    use text::Bracketed;
    println!("{}", 7.bracketed());
}
```

- Import the trait to use its methods

## Coherence

- A trait implementation must not overlap another applicable implementation
- The orphan rules restrict implementations involving foreign traits and types
- A local trait can be implemented for a foreign type
- For a foreign trait, a local implementing type is the simplest permitted case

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

- A local wrapper gives a foreign value a separate type and behaviour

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

- `From<T> for U` also provides `Into<U> for T`; use `TryFrom` for fallible conversion

## Blanket implementations

```{.rust .runnable data-output="7"}
use std::fmt::Display;
trait ToLine { fn to_line(&self) -> String; }
impl<T: Display> ToLine for T {
    fn to_line(&self) -> String { format!("{self}") }
}
fn main() { println!("{}", 7.to_line()); }
```

- One implementation covers every type satisfying its bounds
- Another overlapping implementation would be rejected

## Associated types

```rust
trait Source {
    type Item;
    fn next(&mut self) -> Option<Self::Item>;
}
```

- An implementation selects its `Item` type; `Self::Item` names it
- Bounds can fix that choice: `S: Source<Item = u8>`
- Unlike `Trait<T>`, `Item` is not another input for selecting an implementation

## Generic trait parameters

```rust
trait Add<Rhs = Self> {
    type Output;
    fn add(self, rhs: Rhs) -> Self::Output;
}
```

- Simplified `std::ops::Add`; `Rhs` defaults to `Self`
- `Rhs` selects an implementation; `Output` belongs to that implementation
- A type can implement `Add` for different right-hand operand types

## Static dispatch

- Generic calls use implementations selected for concrete types
- Monomorphization generates concrete versions of generic code
- This permits inlining and avoids a trait-object dispatch at that call
- More instantiations can increase compilation time and machine-code size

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

- Parameter-position `impl Trait` is an anonymous generic parameter
- A named `T` can express relationships between multiple arguments

## Impl Trait in return position

```{.rust .runnable data-output="7"}
fn value() -> impl std::fmt::Display { 7_u32 }
fn main() { println!("{}", value()); }
```

- The function chooses one concrete return type, hidden from callers
- Callers can use the promised traits, not assume the hidden type is `u32`
- There is no trait-object dispatch implied by this syntax

## A single hidden return type

```{.rust .runnable data-error="E0308"}
use std::fmt::Display;
fn value(flag: bool) -> impl Display {
    if flag { 7_u32 } else { "seven" }
}
fn main() { println!("{}", value(true)); }
```

- The branches must return the same concrete type
- Use an enum or trait object when runtime alternatives need different types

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

- `&dyn Display` carries a data pointer and a vtable reference
- Calls select methods at runtime through that vtable
- The borrow itself requires no heap allocation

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

- Elements share one pointer type but may own different concrete types
- Dynamic dispatch and owning allocation are separate choices

## Sized and unsized types

```{.rust .runnable data-output="5"}
fn bytes<T: AsRef<str> + ?Sized>(text: &T) -> usize {
    text.as_ref().len()
}
fn main() { println!("{}", bytes::<str>("hello")); }
```

- `Sized`: the type has a compile-time-known size
- Type parameters are `Sized` by default; `?Sized` relaxes that bound
- Indirection permits unsized `str`, slices and `dyn Trait`
- `AsRef<str>` supplies a cheap borrowed view as `str`

## Dyn compatibility

```{.rust .runnable data-error="E0038"}
trait Echo {
    fn echo<T>(&self, value: T) -> T;
}
fn use_echo(_: &dyn Echo) {}
fn main() {}
```

- Dispatchable methods cannot have type parameters
- Methods requiring `Self: Sized` can be excluded from object dispatch
- Other rules restrict `Self`, associated items and supertraits

## Closure syntax

```{.rust .runnable data-output="7 4"}
fn main() {
    let add = |a: i32, b: i32| a + b;
    let length = |text: &str| { text.len() };
    println!("{} {}", add(3, 4), length("Rust"));
}
```

- Parameters between `|...|`; an expression or block as the body
- Each closure expression has its own anonymous type

## Closure type inference

```{.rust .runnable data-error="E0308"}
fn main() {
    let identity = |value| value;
    let _ = identity(7_u32);
    let _ = identity("seven");
}
```

- Inference chooses a concrete parameter type for this closure
- A closure binding is not a generic function

## Captured environment

```{.rust .runnable data-output="14 10"}
fn main() {
    let offset = 10;
    let add_offset = |value| value + offset;
    println!("{} {offset}", add_offset(4));
}
```

- Captures can borrow shared, borrow mutably, or take ownership
- A closure has the state it captures as well as its callable code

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

- Calling this closure requires mutable access to its captured state
- The borrow of `values` ends after the last use of `push` here

## Callable traits

- `FnOnce(Args) -> R`: callable by consuming the closure
- `FnMut(Args) -> R`: callable through mutable access
- `Fn(Args) -> R`: callable through shared access
- `Fn` implies `FnMut`, which implies `FnOnce`
- Bounds express how a function may call its argument

## Mutable callbacks

```{.rust .runnable data-output="2"}
fn twice<F: FnMut()>(mut f: F) { f(); f(); }
fn main() {
    let mut count = 0;
    twice(|| count += 1);
    println!("{count}");
}
```

- Request only the calling capability needed by the function
- `FnMut` permits state changes between calls

## Move captures and repeated calls {#move-closure data-preview="true"}

```{.rust .runnable data-output="Ada Ada "}
fn twice<F: Fn()>(f: F) { f(); f(); }
fn main() {
    let name = String::from("Ada");
    let greet = move || print!("{name} ");
    twice(greet);
}
```

- `move` puts captured values into the closure
- Reading an owned capture does not move it out; this closure implements `Fn`

## Consuming a capture

```{.rust .runnable data-output="Ada"}
fn once<F: FnOnce() -> String>(f: F) -> String { f() }
fn main() {
    let name = String::from("Ada");
    let take_name = move || name;
    println!("{}", once(take_name));
}
```

- Returning the `String` moves it out of the environment
- This closure implements `FnOnce`, but neither `FnMut` nor `Fn`

## Function pointers

```{.rust .runnable data-output="8 8"}
fn double(value: i32) -> i32 { value * 2 }
fn main() {
    let named: fn(i32) -> i32 = double;
    let closure: fn(i32) -> i32 = |value| value * 2;
    println!("{} {}", named(4), closure(4));
}
```

- Noncapturing closures can coerce to function pointers
- A capturing closure needs somewhere to store its environment

## The Iterator interface

```rust
trait Iterator {
    type Item;
    fn next(&mut self) -> Option<Self::Item>;
    // Many provided methods use next().
}
```

- Simplified standard trait; `next` advances mutable iterator state
- `Some(item)` produces a value; `None` signals the end of this traversal
- General iterators need not keep returning `None`; `.fuse()` enforces that

## Manual iteration

```{.rust .runnable data-output="Some(10) Some(20) None"}
fn main() {
    let values = [10, 20];
    let mut iter = values.iter();
    println!("{:?} {:?} {:?}",
             iter.next(), iter.next(), iter.next());
}
```

- This iterator yields `&i32`; each call updates the iterator, not the array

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
// Collect into a Vec with an inferred element type.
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

- `for item in expression` obtains an iterator with `IntoIterator::into_iter`
- The loop repeatedly calls `next`, stopping at the first `None`
- Collections and their references can produce different iterator types

## Owned iteration

```{.rust .runnable data-output="Ada Bea "}
fn main() {
    let names = vec![String::from("Ada"), String::from("Bea")];
    for name in names { print!("{name} "); }
}
```

- `Vec<T>::into_iter` consumes the vector and yields owned `T` values
- Shared and mutable references support borrowed iteration instead

## Borrowed iteration

```{.rust .runnable data-output="Ada! Bea! 2"}
fn main() {
    let mut names = vec![String::from("Ada"), String::from("Bea")];
    for name in &mut names { name.push('!'); }
    for name in &names { print!("{name} "); }
    println!("{}", names.len());
}
```

- `iter()` yields `&T`; `iter_mut()` yields `&mut T`
- These borrows prevent conflicting use while they are still needed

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

## Pipeline evaluation

- Creating `map` or `filter` stores an iterator and its closure
- Pulling a result runs the required upstream operations
- `map`, `filter` and `take` do not allocate an intermediate collection
- Side effects happen during consumption, potentially for only part of the input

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

- `map` transforms each item; `filter` retains matching items
- `filter` calls its predicate with `&Item`, then yields the original item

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

- Here `Item = &i32`, so the predicate receives `&&i32`
- `copied()` turns `&T` into `T` for `Copy` types; `cloned()` uses `Clone`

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

- `enumerate` adds a zero-based index; `zip` pairs two input sequences
- `zip` stops producing pairs when either input ends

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

- `collect` uses `FromIterator`; its target type determines construction
- Turbofish `::<...>` supplies explicit generic arguments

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

- `fold` threads one accumulator through the items in order
- Other consumers include `sum`, `count`, `min`, `max` and `for_each`

## Short-circuiting consumers

```{.rust .runnable data-output="Some(4) Some(6)"}
fn main() {
    let mut values = [1, 4, 6].into_iter();
    let found = values.find(|value| *value % 2 == 0);
    println!("{found:?} {:?}", values.next());
}
```

- `find`, `any` and `all` stop when the answer is known
- They borrow the iterator mutably; unvisited items can be consumed later

## Reusing an iterator

```{.rust .runnable data-output="[0, 1] [2, 3, 4]"}
fn main() {
    let mut values = 0..5;
    let first: Vec<_> = values.by_ref().take(2).collect();
    let rest: Vec<_> = values.collect();
    println!("{first:?} {rest:?}");
}
```

- Many adapters take `self`; `by_ref()` supplies a mutable borrow instead
- Iterators describe a traversal state, not a reusable collection

## Infinite inputs

```{.rust .runnable data-output="[1, 2, 3, 4]"}
fn main() {
    let prefix: Vec<_> = (1..).take(4).collect();
    println!("{prefix:?}");
}
```

- A finite consumer can finish on an infinite input
- Adapter order matters: `filter(...).take(4)` needs four matching items
- If there are too few matches, that traversal may never finish

## Filtered parsing

```{.rust .runnable data-output="[10, 30]"}
fn main() {
    let values: Vec<u32> = ["10", "bad", "30"].into_iter()
        .filter_map(|text| text.parse().ok())
        .collect();
    println!("{values:?}");
}
```

- `filter_map` combines conversion with optional output
- Converting `Err` to `None` deliberately discards error information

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

- Collecting `Result` stops at the first `Err`
- Successfully parsed items are dropped when collection fails

## Returning a borrowed iterator

```{.rust .runnable data-output="[2, 4]"}
fn evens(values: &[i32]) -> impl Iterator<Item = i32> + '_ {
    values.iter().copied().filter(|value| value % 2 == 0)
}
fn main() {
    println!("{:?}", evens(&[1, 2, 3, 4]).collect::<Vec<_>>());
}
```

- The hidden iterator type combines adapters and closure state
- `+ '_` ties its permitted lifetime to the input borrow here

## Abstraction costs

- Static iterator pipelines can compile to a single loop
- Laziness avoids intermediate buffers, not work required for the result
- `collect::<Vec<_>>()` creates a collection; cloning may copy or allocate
- Trait-object calls use runtime dispatch unless the optimizer eliminates it

## Summary

- Type parameters describe variation; trait bounds state requirements
- Traits support defaults, associated types and reusable implementations
- Static and dynamic dispatch express different type and storage choices
- Closures combine callable code with captured state
- Iterators combine item types, ownership and lazy traversal
