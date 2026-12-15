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

- We send values between threads instead of mutating the same value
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

## Blocking and suspension

- If we call `recv` on an empty standard channel with live senders, the calling thread blocks
- If an async task suspends while waiting for I/O, the executor can run another task on the same thread
- A blocking call inside an async task still blocks the executor thread that runs it

## Futures from `async fn`

```{.rust .runnable data-output="future created"}
async fn work() {
    println!("work started");
}

fn main() {
    let future = work();
    println!("future created");
    drop(future);
}
```

- Calling `work()` creates a future. We do not run the function body until we poll the future

## Polling and wakeups

- We poll a future by calling `Future::poll`. We get `Poll::Ready(value)` when the result is available
- If we get `Poll::Pending`, we need a wakeup so the executor knows to poll again
- The future can register the `Waker` from the poll context with the operation it is waiting for

## Suspension at `.await`

- At `.await`, we poll the future we are waiting for. If it is ready, we continue with the result
- If it is pending, the surrounding future suspends at that point and returns `Pending`
- We keep the locals that we need after `.await` in the future so we can resume from that point

## Ready and pending futures {#async-poll data-preview="true"}

```{.rust .runnable data-output="Ready(42) Pending"}
use std::future::{Future, pending, ready};
use std::{pin::pin, task::{Context, Waker}};
fn main() {
    let mut done = pin!(async { ready(6).await * 7 });
    let mut waiting = pin!(async { pending::<i32>().await });
    let mut cx = Context::from_waker(Waker::noop());
    print!("{:?} ", done.as_mut().poll(&mut cx));
    println!("{:?}", waiting.as_mut().poll(&mut cx));
}
```

- We poll both futures once by hand. `pending()` is a test future that always returns `Pending`
