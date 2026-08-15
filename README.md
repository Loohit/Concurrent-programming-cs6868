# Concurrent Programming

Implementations of concurrent synchronization primitives and lock-free data structures in OCaml for **CS6868: Concurrent Programming**.

## Implementations

### Tree Lock

* Implemented a scalable tree-based lock using Peterson locks.
* Supports lock acquisition in **O(log n)** time.

### FIFO-Fair Batch Blocking Queue

* Implemented a FIFO-fair blocking queue with per-waiter condition variables.
* Supports atomic batch enqueue/dequeue operations.
* Handles head-of-line blocking while maintaining fairness.

### Lock-Free Atomic Snapshot

* Implemented a lock-free atomic snapshot using the **double-collect algorithm**.
* Uses an array of atomic registers to provide consistent snapshots under concurrent updates.

## Technologies

* OCaml
* Threads and synchronization
* Atomic operations
* Lock-free algorithms
* ThreadSanitizer
* Dune
