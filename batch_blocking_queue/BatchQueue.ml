
(*===========================================================================================================*)

(** Batch Bounded Blocking Queue

    A bounded blocking queue where enqueue and dequeue operate on
    batches of elements atomically, with strict FIFO fairness and
    head-of-line blocking for both enqueue and dequeue waiters.

    Uses a single mutex with per-waiter condition variables. *)

(** A blocked enqueuer waiting for enough free space. *)
type 'a enq_waiter = {
  items : 'a array;         (** The batch of items this thread wants to enqueue *)
  cond : Condition.t;       (** Private condition variable — signaled when this
                              waiter reaches the head and space may be available *)
}

(** A blocked dequeuer waiting for enough items. *)
type 'a deq_waiter = {
  amount : int;             (** Number of items this thread wants to dequeue *)
  cond : Condition.t;       (** Private condition variable — signaled when this
                              waiter reaches the head and items may be available *)
}

type 'a t = {
  mutex : Mutex.t;
  buffer : 'a Queue.t;      (** Items currently in the queue *)
  capacity : int;
  enq_waiters : 'a enq_waiter Queue.t;    (** FIFO queue of blocked enqueuers *)
  deq_waiters : 'a deq_waiter Queue.t;    (** FIFO queue of blocked dequeuers *)
}

(** [create capacity] initializes a new queue. Validate capacity, then
    initialize all fields of the ['a t] record. *)
let create capacity =
  if capacity <= 0 then
    invalid_arg "BatchQueue: capacity must be positive";
  {
    mutex = Mutex.create ();
    buffer = Queue.create ();
    capacity;
    enq_waiters = Queue.create ();
    deq_waiters = Queue.create ();
  }

(* -------------------------------- helpers ------------------------------------------------------ *)
let validate_enq_count q n =
  if n <= 0 then
    invalid_arg "BatchQueue: batch size must be positive";
  if n > q.capacity then
    invalid_arg "BatchQueue: batch size exceeds capacity"

let validate_deq_count q n =
  if n <= 0 then
    invalid_arg "BatchQueue: dequeue count must be positive";
  if n > q.capacity then
    invalid_arg "BatchQueue: dequeue count exceeds capacity"

let free_space q = q.capacity - Queue.length q.buffer

(** [notify q] signals head waiters if their requests can be satisfied.
    Must be called with the mutex held. *)
let notify q =
  (* Signal head enqueuer if enough space is free *)
  (if not (Queue.is_empty q.enq_waiters) then
    let w = Queue.peek q.enq_waiters in
    if free_space q >= Array.length w.items then
      Condition.signal w.cond);

  (* Signal head dequeuer if enough items are available *)
  (if not (Queue.is_empty q.deq_waiters) then
    let w = Queue.peek q.deq_waiters in
    if Queue.length q.buffer >= w.amount then
      Condition.signal w.cond)

(* ------------------------- enq, deq, try_enq and try_deq ------------------------------------------------------ *)

(** [enq q items] atomically enqueues all items. Algorithm:
1. Validate and lock the mutex (use [Fun.protect] for safe unlock).
2. If [enq_waiters] is non-empty OR not enough free space:
    - Create a waiter, push it to [enq_waiters], and loop on
      [Condition.wait] until this waiter is at the head of
      [enq_waiters] AND there is enough space.
    - Pop self from [enq_waiters].
3. Push all items into [buffer].
4. Call [notify]. *)
let enq q items =
  validate_enq_count q (Array.length items);
  Fun.protect ~finally:(fun () -> Mutex.unlock q.mutex) (fun () ->
    Mutex.lock q.mutex;

    (* If anyone is ahead of us OR not enough space, we must wait *)
    if not (Queue.is_empty q.enq_waiters) || free_space q < Array.length items then begin
      let waiter = { items; cond = Condition.create () } in
      Queue.push waiter q.enq_waiters;
      (* Wait until we are at the head AND have enough space *)
      while not (Queue.peek q.enq_waiters == waiter
                 && free_space q >= Array.length items) do
        Condition.wait waiter.cond q.mutex
      done;
      ignore (Queue.pop q.enq_waiters)
    end;

    (* Enqueue all items *)
    Array.iter (fun item -> Queue.push item q.buffer) items;
    notify q
  )

(** [deq q n] atomically dequeues [n] items. Symmetric to [enq]:
  wait on [deq_waiters] until at head AND enough items available. *)
let deq q n =
  validate_deq_count q n;
  Fun.protect ~finally:(fun () -> Mutex.unlock q.mutex) (fun () ->
    Mutex.lock q.mutex;

    (* If anyone is ahead of us OR not enough items, we must wait *)
    if not (Queue.is_empty q.deq_waiters) || Queue.length q.buffer < n then begin
      let waiter = { amount = n; cond = Condition.create () } in
      Queue.push waiter q.deq_waiters;
      (* Wait until we are at the head AND have enough items *)
      while not (Queue.peek q.deq_waiters == waiter
                 && Queue.length q.buffer >= n) do
        Condition.wait waiter.cond q.mutex
      done;
      ignore (Queue.pop q.deq_waiters)
    end;

    (* Dequeue n items *)
    let result = Array.init n (fun _ -> Queue.pop q.buffer) in
    notify q;
    result
  )

(** [try_enq q items] non-blocking enqueue. If no enqueuers are waiting
    ahead AND enough free space, enqueue and return [true]. Otherwise
    return [false] immediately (do not create a waiter). *)
let try_enq q items =
  validate_enq_count q (Array.length items);
  Fun.protect ~finally:(fun () -> Mutex.unlock q.mutex) (fun () ->
    Mutex.lock q.mutex;
    (* Only proceed if no waiters ahead and enough space *)
    if Queue.is_empty q.enq_waiters && free_space q >= Array.length items then begin
      Array.iter (fun item -> Queue.push item q.buffer) items;
      notify q;
      true
    end else
      false
  )

(** [try_deq q n] non-blocking dequeue. If no dequeuers are waiting
    ahead AND enough items, dequeue and return [Some items]. Otherwise
    return [None] immediately (do not create a waiter). *)
let try_deq q n =
  validate_deq_count q n;
  Fun.protect ~finally:(fun () -> Mutex.unlock q.mutex) (fun () ->
    Mutex.lock q.mutex;
    (* Only proceed if no waiters ahead and enough items *)
    if Queue.is_empty q.deq_waiters && Queue.length q.buffer >= n then begin
      let result = Array.init n (fun _ -> Queue.pop q.buffer) in
      notify q;
      Some result
    end else
      None
  )

let size q =
  Fun.protect ~finally:(fun () -> Mutex.unlock q.mutex) (fun () ->
    Mutex.lock q.mutex;
    Queue.length q.buffer
  )

let capacity q = q.capacity
