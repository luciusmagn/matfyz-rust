# Programming in Rust · NPRG082

## [Concurrency]{.title-language} {#concurrency .title-slide data-preview="true"}

::: {.title-author}
Lukáš Hozda
:::

::: {.title-term}
Concurrency foundations

NPRG082 · winter 2026/27
:::

## Concurrency and parallelism {#concurrency-and-parallelism data-preview="true"}

```text
                   time →
One core           A1  B1  A2  B2

Two cores          A1  A2
                   B1  B2
```

- Work is concurrent if several tasks can be in progress at once
- Work runs in parallel if several tasks execute at the same instant
- A single core can run concurrent tasks by switching between them

## Thread scheduling

- Threads in a process share an address space and have separate stacks
- The operating system decides which threads run and when
- Steps within one thread are ordered. Without synchronization, the order between threads can vary

## Thread creation and joining {#thread-creation data-preview="true"}

```{.rust .runnable data-output="42"}
use std::thread;

fn main() {
    let worker = thread::spawn(|| 6 * 7);
    let answer = worker.join().unwrap();
    println!("{answer}");
}
```

- We get a `JoinHandle` from `spawn`
- We call `join` to wait for the worker and receive the result

## Thread completion

- If the worker returns, we get `Ok(value)` from `join`. If it panics and unwinds, we get `Err(payload)`
- If we drop the handle without joining, the thread is detached and can run on its own
- The process ends when `main` returns, even if some threads have not finished

## Overlapping work

```{.rust .runnable data-output="41"}
use std::thread;

fn main() {
    let a = thread::spawn(|| 4 * 4);
    let b = thread::spawn(|| 5 * 5);
    println!("{}", a.join().unwrap() + b.join().unwrap());
}
```

- Both threads are started before either `join`
- We collect `a` before `b`. Either worker may finish first

## Bounds on `spawn` {#spawn-bounds data-preview="true"}

```rust
pub fn spawn<F, T>(f: F) -> JoinHandle<T>
where
    F: FnOnce() -> T + Send + 'static,
    T: Send + 'static,
```

- The worker calls the closure once, so it may consume the captures
- Both the closure and the result cross a thread boundary, so both need `Send`
- The worker can outlive the caller. The closure and the result must satisfy `'static`

## Borrowed captures

```{.rust .runnable data-error="E0373"}
use std::thread;

fn main() {
    let word = String::from("rust");
    let worker = thread::spawn(|| word.len());
    println!("{}", worker.join().unwrap());
}
```

- The closure borrows the local `word` because `len` only needs `&self`
- The closure must satisfy the `'static` bound even if we plan to call `join` next

## Captures by value

```{.rust .runnable data-output="4"}
use std::thread;

fn main() {
    let word = String::from("rust");
    let worker = thread::spawn(move || word.len());
    println!("{}", worker.join().unwrap());
}
```

- With `move`, the closure owns the `String`

## The `'static` bound

- If `T: 'static`, a value of type `T` can outlive the scope that created it. We can still drop the value as usual
- If we capture a reference by value, we move or copy the reference. The data still belong to the same owner

## Scoped threads {#scoped-threads data-preview="true"}

```{.rust .runnable data-output="4 rust"}
use std::thread;
fn main() {
    let word = String::from("rust");
    let len = thread::scope(|s| {
        let worker = s.spawn(|| word.len());
        worker.join().unwrap()
    });
    println!("{len} {word}");
}
```

- The worker can borrow `word` because it must finish before the scope returns

## Disjoint mutable borrows

```{.rust .runnable data-output="[11, 2, 23, 4]"}
use std::thread;
fn main() {
    let mut nums = [1, 2, 3, 4];
    let (left, right) = nums.split_at_mut(2);
    thread::scope(|s| {
        s.spawn(|| left[0] += 10);
        s.spawn(|| right[0] += 20);
    });
    println!("{nums:?}");
}
```

- We give two threads exclusive access to different parts of `nums`

## Implicit joins

- In the slice example, we discard both scoped join handles
- Before returning from `scope`, Rust joins all threads that we did not join ourselves
- If an automatically joined thread panics, `scope` panics too

## `Send` and `Sync`

- `T: Send` means we can transfer a value of type `T` to another thread
- `T: Sync` means we can share `&T` between threads. In other words, `&T: Send`
- `Send` and `Sync` are auto traits. For ordinary structs, the fields determine whether the struct implements them

## `Rc<T>` across threads

```{.rust .runnable data-error="E0277"}
use std::{rc::Rc, thread};
fn main() {
    let n = Rc::new(42);
    let other = Rc::clone(&n);
    let worker = thread::spawn(move || *other);
    println!("{} {n}", worker.join().unwrap());
}
```

- Both owners would update the same reference count when dropped
- The count is not atomic, so `Rc<T>` is neither `Send` nor `Sync`

## Shared ownership with `Arc<T>` {#arc data-preview="true"}

```{.rust .runnable data-output="4 rust"}
use std::{sync::Arc, thread};
fn main() {
    let word = Arc::new(String::from("rust"));
    let other = Arc::clone(&word);
    let worker = thread::spawn(move || other.len());
    println!("{} {word}", worker.join().unwrap());
}
```

- With `Arc::clone`, we get another owner of the same allocation

## The bounds on `Arc<T>`

- `Arc` uses an atomic reference count, so threads can update the count concurrently
- To send or share an `Arc<T>` across threads, we also need `T: Send + Sync`
- We cannot share an `Arc<RefCell<T>>` between threads because `RefCell<T>` is not `Sync`

## Shared ownership and mutation

- Through a shared `Arc<T>`, we get `&T`. Several owners cannot each take `&mut T`
- A mutex can give each thread exclusive access to a value, one at a time
- We use `Arc<Mutex<T>>` if the threads need to own the same mutex. Scoped threads can instead share a reference to a mutex

## A shared counter {#shared-counter data-preview="true"}

```{.rust .runnable data-output="2"}
use std::{sync::{Arc, Mutex}, thread};
fn main() {
    let count = Arc::new(Mutex::new(0));
    let workers: Vec<_> = (0..2).map(|_| {
        let count = Arc::clone(&count);
        thread::spawn(move || {
            *count.lock().unwrap() += 1;
        })
    }).collect();
    for worker in workers { worker.join().unwrap(); }
    println!("{}", *count.lock().unwrap());
}
```

## Lock guards

```{.rust .runnable data-output="1"}
use std::sync::Mutex;

fn main() {
    let count = Mutex::new(0);
    let snapshot = {
        let mut guard = count.lock().unwrap();
        *guard += 1;
        *guard
    };
    println!("{snapshot}");
}
```

## Critical sections

- We get a `MutexGuard` after taking the lock. The lock is released when the guard is dropped
- A critical section is the code that runs while we hold a lock
- Operations that must be indivisible belong in the same critical section. A check under one lock acquisition and an update under another can race
- We can copy out what we need and release the lock before slow work such as I/O

## Data races and logic races

- A data race occurs if two threads access the same memory without synchronization, at least one access is a write and at least one is non-atomic
- Safe Rust rules out data races. We can still write logic that gives the wrong answer for some schedules

## A check followed by an update

- The balance is 10. Two threads each want to withdraw 8
- Both threads see 10 if they check the balance before either updates it. If they each subtract 8, the balance becomes −6
- With a lock around each access, there is no data race. To fix the logic race, we hold the lock across both the check and the update

## Deadlock and lock order {#deadlock data-preview="true"}

```text
Thread A                    Thread B
takes left                  takes right
waits for right             waits for left
```

- Neither thread can continue because each waits for a lock held by the other
- If both threads always acquire `left` before `right`, this cycle is impossible
- We can also release a lock before `join` if the worker needs that lock to finish

## Channels

- We send values between threads instead of mutating the same value
- In `std::sync::mpsc`, we can clone the sender for multiple producers. There is one receiver
- We pass the value to `send` by ownership. If the receiver has been dropped, we get the unsent value back in `SendError<T>`

## An owned message {#owned-message data-preview="true"}

```{.rust .runnable data-output="rust"}
use std::{sync::mpsc, thread};

fn main() {
    let (tx, rx) = mpsc::channel();
    let worker = thread::spawn(move || {
        let word = String::from("rust");
        tx.send(word).unwrap();
    });
    let word = rx.recv().unwrap();
    worker.join().unwrap();
    println!("{word}");
}
```

## Disconnection and shutdown {#channel-shutdown data-preview="true"}

```{.rust .runnable data-output="6"}
use std::{sync::mpsc, thread};

fn main() {
    let (tx, rx) = mpsc::channel();
    let producer = thread::spawn(move || {
        for n in 1..=3 { tx.send(n).unwrap(); }
    });
    let total: i32 = rx.into_iter().sum();
    producer.join().unwrap();
    println!("{total}");
}
```

## The end of a channel

- `recv` waits if the queue is empty and a sender still exists
- We receive any buffered values first. Once all senders are dropped and the queue is empty, `recv` returns `Err` and iteration ends

## Sender lifetime

```{.rust .runnable data-output="[42]"}
use std::{sync::mpsc, thread};
fn main() {
    let (tx, rx) = mpsc::channel();
    let copy = tx.clone();
    let worker = thread::spawn(move || copy.send(42).unwrap());
    drop(tx);
    let values: Vec<_> = rx.into_iter().collect();
    worker.join().unwrap();
    println!("{values:?}");
}
```

## A sender left in `main`

- The worker drops `copy` when it returns
- Without `drop(tx)`, the receiver would wait for another value after receiving `42`. The original sender would still be alive

## Bounded channels

- With `channel()`, the queue is unbounded, so a fast producer can use up memory
- With `sync_channel(n)`, a sender waits if all `n` slots are full. This is backpressure
- With `sync_channel(0)`, a send waits for a receive to take the value

## Receive and join order

```text
Main thread                 Worker
calls join                  calls send
waits for worker            waits for receive
```

- Here the channel has no buffer. The main thread would have to receive before it could join the worker
- A bounded channel with a full queue can cause the same cycle

## Input order and arrival order

- We receive messages from one producer in the order that it sent them
- With several producers, the order between producers depends on how the threads run
- We can send `(index, result)` and collect the pairs into a `BTreeMap`. We then read the results in key order

## Results in input order {#ordered-results data-preview="true"}

```{.rust .runnable data-output="{0: 9, 1: 1, 2: 4}"}
use std::{collections::BTreeMap, sync::mpsc, thread};
fn main() {
    let (tx, rx) = mpsc::channel();
    thread::scope(move |s| {
        for (i, n) in [3, 1, 2].into_iter().enumerate() {
            let tx = tx.clone();
            s.spawn(move || tx.send((i, n * n)).unwrap());
        }
    });
    println!("{:?}", BTreeMap::from_iter(rx));
}
```

<!-- We use an unbounded channel so the workers can send before main receives. -->
