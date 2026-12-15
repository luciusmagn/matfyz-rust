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

- Concurrency: several tasks can be in progress at once
- Parallelism: several tasks execute at the same instant

Rust can do both, usually both at once

## Thread creation and joining {#thread-creation data-preview="true"}

```{.rust .runnable data-output="42"}
use std::thread;

fn main() {
    let worker = thread::spawn(|| 6 * 7);
    println!("{}", worker.join().unwrap());
}
```

- `spawn` returns a `JoinHandle`
- We use `join` to wait for the worker and retrieve the result

## Detached threads

- If we drop the handle without joining, the thread is detached and can run on its own
- The process ends when `main` returns, even if some threads have not finished

## Trait bounds on `spawn` {#spawn-bounds data-preview="true"}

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

## Capture lifetimes

- The closure must satisfy the `'static` bound even if we plan to call `join` next
- If `T: 'static`, a value of type `T` can outlive the scope that created it. We can still drop the value as usual

All of these generally force us to use the `move` keyword we mentioned last lecture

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

- The worker can borrow `word` because the scoped threads must
  finish before the scope returns

## `Send` and `Sync`

- `T: Send` means we can transfer a value of type `T` to another thread
- `T: Sync` means we can share `&T` between threads. In other words, `&T: Send`
- `Send` and `Sync` are auto traits. For ordinary structs, the fields determine whether the struct implements them

## Shared ownership with `Rc<T>` {#rc data-preview="true"}

```{.rust .runnable data-output="4 rust"}
use std::rc::Rc;
fn main() {
    let word = Rc::new(String::from("rust"));
    let other = Rc::clone(&word);
    drop(word);
    println!("{} {other}", other.len());
}
```

- We clone the pointer, not the `String`. When we drop the last strong owner, we drop the `String`

## `Rc<T>` across threads

```{.rust .runnable data-error="E0277"}
use std::{rc::Rc, thread};
fn main() {
    let word = Rc::new(String::from("rust"));
    let other = Rc::clone(&word);
    let worker = thread::spawn(move || other.len());
    println!("{} {word}", worker.join().unwrap());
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

## Reference counting in `Rc<T>` and `Arc<T>`

- We use `Rc<T>` for shared ownership within one thread
- `Arc` uses an atomic reference count, so threads can update the count concurrently
- To send or share an `Arc<T>` across threads, we also need `T: Send + Sync`
- The atomic operations protect the count. We need separate synchronization if the owners want to mutate `T`

## Shared ownership and mutation

- Through a shared `Arc<T>`, we get `&T`. Several owners cannot each take `&mut T`
- A mutex can give each thread exclusive access to a value, one at a time
- We use `Arc<Mutex<T>>` if the threads need to own the same mutex.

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

## Shared reads and exclusive writes

- With an `RwLock<T>`, several threads can hold read guards at the same time
- We can acquire a write guard once all other guards have been dropped
- We get `&T` from a read guard and can get `&mut T` from a write guard

## Read and write guards {#rwlock data-preview="true"}

```{.rust .runnable data-output="42 true"}
use std::sync::RwLock;
fn main() {
    let lock = RwLock::new(42);
    let read = lock.read().unwrap();
    let other = lock.try_read().unwrap();
    println!("{} {}", *other, lock.try_write().is_err());
    drop((read, other));
    *lock.write().unwrap() += 1;
    assert_eq!(*lock.read().unwrap(), 43);
}
```

## Waiting for a condition

- We check the shared state while we hold the mutex
- `wait_while` releases the mutex as part of waiting. We hold the mutex again before we check the state
- We check the state before waiting and after every wakeup. A notification can arrive early, and a thread can wake without one

## A readiness flag {#condvar data-preview="true"}

```{.rust .runnable}
use std::{sync::{Condvar, Mutex}, thread};
fn main() {
    let (ready, cv) = (Mutex::new(false), Condvar::new());
    thread::scope(|s| {
        s.spawn(|| {
            *ready.lock().unwrap() = true;
            cv.notify_one();
        });
        let guard = ready.lock().unwrap();
        assert!(*cv.wait_while(guard, |r| !*r).unwrap());
    });
}
```

## Channels

- A lot of shared state can be eliminated by using channels
- In `std::sync::mpsc`, we can clone the sender for multiple producers. There is one receiver
- We pass the value to `send` by ownership. If the receiver has been dropped, we get the unsent value back in `SendError<T>`

## Messages {#owned-message data-preview="true"}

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
- We receive any buffered values first. Once all senders are dropped and the queue is empty, `recv` returns `Err`

## Bounded channels

- With `channel()`, the queue is unbounded, so a fast producer can use up memory
- With `sync_channel(n)`, a sender waits if all `n` slots are full. This is backpressure
- With `sync_channel(0)`, a send waits for a receive to take the value

## Waiting for a result {#waiting-for-a-result data-preview="true"}

- When we start an operation, we may have to wait for the result
- Any work that needs the result has to wait too
- We can do work that does not need the result during that wait

## Blocking

- If a call blocks, we cannot use that thread to do other work until the call returns
- We can do other work on a different thread while the call blocks

## Asynchronous programming {#asynchronous-programming data-preview="true"}

- In asynchronous programming, we can wait for an operation without blocking the thread
- We can use the same thread for other work while we wait for the result

## Work on one thread {#work-on-one-thread data-preview="true"}

```
A: operation in progress
B: work that does not need the result of A

                While A is pending    After A finishes

Blocking wait   Wait                  Use result, then run B
Async wait      Run B                 Use result
```

## Tasks and suspension {#tasks-and-suspension data-preview="true"}

- We divide the work into tasks. We use an async runtime to run them
- If a task cannot continue without a result, we can suspend that task and run another one on the same thread
- Once the result is ready, we can resume the suspended task from the same point
- Several tasks can be in progress even if we only run one at a time

## Futures in Rust

- A future is a value that represents work that can produce a result later
- When we call an `async fn`, we get a future. We do not run the body of the function at the time of the call
- We can await the future to run the work and get the result

## Waiting for a future {#waiting-for-a-future data-preview="true"}

- We use `.await` to get the result of a future
- If the result is ready, we use it immediately
- If we have to wait, the current task suspends. We continue past `.await` when the result is ready
- We can still block the thread if we call a blocking function from an async task

## `async fn` and `.await` {#async-await data-preview="true"}

```rust
async fn double(n: u32) -> u32 {
    n * 2
}

async fn double_plus_one(n: u32) -> u32 {
    let doubled = double(n).await;
    doubled + 1
}
```

- We get `43` when we await `double_plus_one(21)`
- When we await `double(n)`, we get the result without suspending
