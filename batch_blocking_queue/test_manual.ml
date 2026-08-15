(** Manual concurrent tests for Batch Bounded Blocking Queue *)
module Q = BatchQueue
let printf = Printf.printf

(* ======================== assertions ======================================================= *)
let assert_array_eq a b msg =
  if a <> b then begin
    printf "FAIL: %s\n  expected: [|%s|]\n  got:      [|%s|]\n" msg
      (Array.to_list a |> List.map string_of_int |> String.concat "; ")
      (Array.to_list b |> List.map string_of_int |> String.concat "; ");
    exit 1
  end

let assert_eq ?(msg = "") expected got =
  if expected <> got then begin
    printf "FAIL [%s]: expected %d, got %d\n" msg expected got;
    exit 1
  end
 
let assert_bool ?(msg = "") b =
  if not b then begin printf "FAIL [%s]\n" msg; exit 1 end


(* ======================== tests =========================================================== *)
(** Test create, enq, deq, size, capacity in a single thread. *)
let test_sequential_basic () =
  (* basic capacity / size *)
  let q = Q.create 5 in
  assert_eq ~msg:"capacity" 5 (Q.capacity q);
  assert_eq ~msg:"initial size" 0 (Q.size q);
 
  (* enqueue a batch of 3 *)
  Q.enq q [|1; 2; 3|];
  assert_eq ~msg:"size after enq 3" 3 (Q.size q);
 
  (* enqueue a batch of 2 — fills queue *)
  Q.enq q [|4; 5|];
  assert_eq ~msg:"size after enq 2 more" 5 (Q.size q);
 
  (* dequeue 2: must be FIFO *)
  let got = Q.deq q 2 in
  assert_array_eq [|1; 2|] got "deq first 2";
  assert_eq ~msg:"size after deq 2" 3 (Q.size q);
 
  (* dequeue remaining 3 *)
  let got2 = Q.deq q 3 in
  assert_array_eq [|3; 4; 5|] got2 "deq last 3";
  assert_eq ~msg:"size after drain" 0 (Q.size q);
 
  (* enqueue then deq batch of 1 *)
  Q.enq q [|42|];
  let got3 = Q.deq q 1 in
  assert_array_eq [|42|] got3 "single-element roundtrip";
  assert_eq ~msg:"empty after single roundtrip" 0 (Q.size q);
 
  printf "test_sequential_basic: PASS\n"


(** Test that invalid arguments raise [Invalid_argument]. *)
let test_error_handling () =
  (* helper func *)
  let expect_invalid_arg f =
    try
      let _ = f () in
      failwith "Expected Invalid_argument, but no exception was raised"
    with
    | Invalid_argument _ -> ()
    | e -> failwith ("Unexpected exception: " ^ Printexc.to_string e)
  in

  (* ---- testing create ---- *)
  expect_invalid_arg (fun () -> ignore (Q.create 0));
  expect_invalid_arg (fun () -> ignore (Q.create (-1)));

  (* valid queue for further tests *)
  let q = Q.create 3 in

  (* ---- enq ---- *)
  expect_invalid_arg (fun () -> Q.enq q [||]);                (* size = 0 *)
  expect_invalid_arg (fun () -> Q.enq q [|1;2;3;4|]);         (* > capacity *)

  (* ---- try_enq ---- *)
  expect_invalid_arg (fun () -> ignore (Q.try_enq q [||]));
  expect_invalid_arg (fun () -> ignore (Q.try_enq q [|1;2;3;4|]));

  (* ---- deq ---- *)
  expect_invalid_arg (fun () -> ignore (Q.deq q 0));
  expect_invalid_arg (fun () -> ignore (Q.deq q 4));

  (* ---- try_deq ---- *)
  expect_invalid_arg (fun () -> ignore (Q.try_deq q 0));
  expect_invalid_arg (fun () -> ignore (Q.try_deq q 4));

  printf "test_error_handling: PASS\n"

(** Test that deq blocks until items arrive (and/or enq blocks until space frees). *)
let test_blocking_enq_deq () =
  (* ---- Test 1: deq blocks until items arrive ---- *)
  let q1 = Q.create 2 in
  let deq_result = Atomic.make None in

  let d1 = Domain.spawn (fun () ->
      let res = Q.deq q1 1 in
      Atomic.set deq_result (Some res)
    )
  in

  (* Give domain time to start and block *)
  Unix.sleepf 0.1;

  (* It should still be blocked *)
  (match Atomic.get deq_result with
   | None -> ()
   | Some _ -> failwith "deq did not block on empty queue");

  (* Now enqueue to unblock *)
  Q.enq q1 [|42|];

  Domain.join d1;

  (* Verify result *)
  (match Atomic.get deq_result with
   | Some [|42|] -> ()
   | _ -> failwith "deq returned wrong result or did not unblock");


  (* ---- Test 2: enq blocks until space frees ---- *)
  let q2 = Q.create 1 in

  Q.enq q2 [|1|];

  let enq_done = Atomic.make false in

  let d2 =
    Domain.spawn (fun () ->
      Q.enq q2 [|2|];  (* should block *)
      Atomic.set enq_done true
    )
  in

  Unix.sleepf 0.1;

  (* Should still be blocked *)
  if Atomic.get enq_done then
    failwith "enq did not block on full queue";

  (* Free space *)
  ignore (Q.deq q2 1);

  Domain.join d2;

  if not (Atomic.get enq_done) then
    failwith "enq did not unblock after space freed";

  (* Final sanity *)
  let res = Q.deq q2 1 in
  if res <> [|2|] then (* wrong becasue it's supposed to return [|1|] because it has to follow FIFO *)
    failwith "enq inserted wrong item after unblock";

  printf "test_blocking_enq_deq: PASS\n"

(** Test that a single producer/consumer pair sees items in FIFO order. *)
let test_fifo_single_producer_consumer () =
  let q = Q.create 10 in

  let input = [|1;2;3;4;5;6;7;8;9;10|] in

  (* Producer batches *)
  let prod_batches = [
    [|1;2|];
    [|3|];
    [|4;5;6|];
    [|7|];
    [|8;9;10|]
  ] in

  (* Consumer batch sizes *)
  let cons_batches = [1; 1; 2; 3; 1; 2] in

  let output = Array.make (Array.length input) 0 in

  (* Producer *)
  let prod =
    Domain.spawn (fun () ->
      List.iter (fun batch ->
        Q.enq q batch
      ) prod_batches
    )
  in

  (* Consumer *)
  let cons =
    Domain.spawn (fun () ->
      let idx = ref 0 in
      List.iter (fun k ->
        let res = Q.deq q k in
        Array.iter (fun x ->
          output.(!idx) <- x;
          incr idx
        ) res
      ) cons_batches
    )
  in

  Domain.join prod;
  Domain.join cons;

  (* Final check: strict FIFO *)
  if output <> input then
    failwith "FIFO violated under batched enq/deq";

  printf "test_fifo_single_producer_consumer: PASS\n"

(** Test dequeuer head-of-line blocking: deq(5) arrives before deq(2);
    even when 6 items are enqueued, deq(5) must be served first. *)
let test_dequeuer_head_of_line_blocking () =
  let q = Q.create 10 in

  let r1 = Atomic.make None in (* stores result of deq(5) *)
  let r2 = Atomic.make None in (* stores result of deq(2) *)

  (* First dequeuer wants 5 *)
  let d1 =
    Domain.spawn (fun () ->
      let res = Q.deq q 5 in
      Atomic.set r1 (Some res)
    )
  in

  (* Ensure d1 gets into queue first *)
  Unix.sleepf 0.1;

  (* Second dequeuer: wants 2 *)
  let d2 =
    Domain.spawn (fun () ->
      let res = Q.deq q 2 in
      Atomic.set r2 (Some res)
    )
  in

  Unix.sleepf 0.1;

  (* Now enqueue 6 items *)
  Q.enq q [|1;2;3;4;5;6|];

  (* Give some time for scheduling *)
  Unix.sleepf 0.1;

  (* At this point:
     - deq(5) SHOULD have completed
     - deq(2) should still be waiting (needs head to clear)
  *)

  (match Atomic.get r1 with
   | Some arr ->
       if Array.length arr <> 5 then
         failwith "deq(5) returned wrong size"
       else if arr <> [|1;2;3;4;5|] then
         failwith "deq(5) returned wrong array"
   | None ->
       failwith "deq(5) did not run first (HOL violation)");

  (match Atomic.get r2 with
   | None -> ()  (* correct: still blocked *)
   | Some _ ->
       failwith "deq(2) ran before deq(5) (HOL violated)");

  (* Now allow second dequeuer to proceed *)
  (* After d1 consumes 5, 1 item remains. not enough for deq(2) *)
  (* So we need one more item *)
  Q.enq q [|7|];

  Domain.join d1;
  Domain.join d2;

  (* Now d2 must complete *)
  (match Atomic.get r2 with
   | Some arr ->
       if Array.length arr <> 2 then
         failwith "deq(2) returned wrong size"
       else if arr <> [|6;7|] then
         failwith "deq(2) returned wrong array"
   | None ->
       failwith "deq(2) never completed");

  printf "test_dequeuer_head_of_line_blocking: PASS\n"

(** Test enqueuer head-of-line blocking: enq(3) arrives before enq(1);
    freeing 1 slot must NOT let enq(1) jump ahead. *)
let test_enqueuer_head_of_line_blocking () =
  let q = Q.create 3 in

  (* Fill queue completely *)
  Q.enq q [|1;2;3|];

  let enq1_done = Atomic.make false in  (* enq(3) *)
  let enq2_done = Atomic.make false in  (* enq(1) *)

  (* First enqueuer needs 3 slots *)
  let d1 =
    Domain.spawn (fun () ->
      Q.enq q [|4;5;6|];
      Atomic.set enq1_done true
    )
  in

  Unix.sleepf 0.1;

  (* Second enqueuer needs 1 slot *)
  let d2 =
    Domain.spawn (fun () ->
      Q.enq q [|7|];
      Atomic.set enq2_done true
    )
  in

  Unix.sleepf 0.1;

  (* Free only 1 slot *)
  ignore (Q.deq q 1);  (* queue now has 2 items, 1 free slot *)

  Unix.sleepf 0.1;

  (* ---- Critical check ---- *)
  (* enq(1) must NOT run before enq(3) *)
  if Atomic.get enq2_done then
    failwith "enq(1) jumped ahead of enq(3) (HOL violated)";

  (* enq(3) still cannot proceed (needs 3 slots) *)
  if Atomic.get enq1_done then
    failwith "enq(3) should still be blocked";

  (* Now free remaining space (total 3 slots free) *)
  ignore (Q.deq q 2);

  Unix.sleepf 0.1;

  (* Now enq 3 must have completed but not enq 1 *)
  if not (Atomic.get enq1_done) then
    failwith "enq(3) never completed";
    
  if (Atomic.get enq2_done) then
    failwith "enq(1) should not be completed";
    
  (* free one more slot *)
  ignore (Q.deq q 1);

  Unix.sleepf 0.1;
  
  (* Now enq 1 shoudl also be completed *)
  (* So check if both got completed *)
  if not (Atomic.get enq1_done) then
    failwith "enq(3) never completed";
    
  if not (Atomic.get enq2_done) then
    failwith "enq(1) should not be completed";
    
  Domain.join d1;
  Domain.join d2;

  printf "test_enqueuer_head_of_line_blocking: PASS\n"

(** Test that no items are lost or duplicated under concurrent access. *)
let test_no_lost_items () =
  let q = Q.create 20 in

  let items_per_producer = 50 in
  let total = 2 * items_per_producer in

  let output = Array.make total (-1) in
  let idx = Atomic.make 0 in

  (* producers *)
  let p1 =
    Domain.spawn (fun () ->
      for i = 0 to items_per_producer - 1 do
        Q.enq q [|i|];
        Domain.cpu_relax ()
      done
    )
  in

  let p2 =
    Domain.spawn (fun () ->
      for i = 0 to items_per_producer - 1 do
        Q.enq q [|items_per_producer + i|];
        Domain.cpu_relax ()
      done
    )
  in

  (* consumers *)
  let consumer =
    Domain.spawn (fun () ->
      for _ = 0 to total - 1 do
        let res = Q.deq q 1 in
        let pos = Atomic.fetch_and_add idx 1 in
        output.(pos) <- res.(0);
        Domain.cpu_relax ()
      done
    )
  in

  Domain.join p1;
  Domain.join p2;
  Domain.join consumer;

  Array.sort compare output;

  for i = 0 to total - 1 do
    if output.(i) <> i then
      failwith "Lost or duplicated items detected"
  done;

  printf "st_no_lost_items: PASS\n"

(** Test that a batch enqueue is not interleaved with another batch. *)
let test_batch_atomicity () =
  (* increase these numbers to make the test more rigorous *)
  let num_producers = 6 in
  let batches_per_producer = 100 in
  let batch_size = 6 in

  (* queue has size large enough to hold all the enqued values in it without blocking any enq *)
  let q = Q.create (num_producers*batches_per_producer*batch_size+4) in
  
  let total_batches = num_producers * batches_per_producer in
  let total_items = total_batches * batch_size in

  (* ---- Producers ---- *)
  (* 
      Each producer enqs an array of size batch_size having all elements equal.
      Each batch has unique elements in it, so we can identify interleavings in the final check.
  *)
  let producers =
    Array.init num_producers (fun p ->
      Domain.spawn (fun () ->
        for i = 0 to batches_per_producer - 1 do
          let value = p * batches_per_producer + i in
          let batch = Array.make batch_size value in
          Q.enq q batch;
          Domain.cpu_relax ()
        done
      )
    )
  in

  Array.iter Domain.join producers;

  (* ---- Collect everything ---- *)
  let output = Q.deq q total_items in

  (* ---- Verification ---- *)
  (*
    for batch_size = 3
    valid case: [|1;1;1;0;0;0|]
    invalid case: [|0;0;1;1;0;1|] (interleavings present)

    so equal elements must occur in one single contiguous block and that is what we check below
  *)
  for i = 0 to total_items / batch_size - 1 do
    let base = i * batch_size in
    let v = output.(base) in
    for j = 1 to batch_size - 1 do
      if output.(base + j) <> v then
        failwith "Batch atomicity violated: interleaving detected"
    done
  done;

  printf "test_batch_atomicity: PASS\n"

(** Stress test: multiple producers and consumers with many operations. *)
(* 
  - multiple producers and consumers
  - random batch sizes (but total number of produced items across all producers is fixed)
  - checks if lost of duplicate items
  - interleaving is encouraged through Domain.cpu_relax (to improve the chances of catching bugs)
*)
let test_stress () = 
  let q = Q.create 100 in

  let num_producers = 4 in
  let num_consumers = 4 in
  let items_per_producer = 500 in
  let batch_max = 5 in

  let total = num_producers * items_per_producer in

  (* Output array - stores the consumed products *)
  let output = Array.make total (-1) in

  (* ---- Producers ---- *)
  (* 
    Produce batches of random sizes but total number of items enqued by 
    all producers is fixed (= total) 
  *)
  let producers =
    Array.init num_producers (fun p ->
      Domain.spawn (fun () ->
        let base = p * items_per_producer in
        let i = ref 0 in
        while !i < items_per_producer do
          let k = min (1 + Random.int batch_max)
                      (items_per_producer - !i) in
          let batch = Array.init k (fun j -> base + !i + j) in
          Q.enq q batch;
          i := !i + k;
          Domain.cpu_relax ()
        done
      )
    )
  in

  (* ---- Consumers ---- *)
  let consumed = Atomic.make 0 in

  let consumers =
    Array.init num_consumers (fun _ ->
      Domain.spawn (fun () ->
        let rec loop () =
          let start = Atomic.get consumed in
          if start >= total then ()
          else begin
            let k = 1 + Random.int batch_max in
            let prev = Atomic.fetch_and_add consumed k in

            if prev < total then begin
              let actual_k = min k (total - prev) in
              let res = Q.deq q actual_k in

              Array.iteri (fun j x ->
                output.(prev + j) <- x
              ) res;

              Domain.cpu_relax ();
              loop ()
            end
          end
        in
        loop ()
      )
    )
  in

  (* ---- Wait ---- *)
  Array.iter Domain.join producers;
  Array.iter Domain.join consumers;

  (* ---- Verify ---- *)
  Array.sort compare output;

  for i = 0 to total - 1 do
    if output.(i) <> i then
      failwith "Stress test failed: lost or duplicated items"
  done;

  printf "test_stress: PASS\n"


(* =================================== main ===================================*)

let () =
  test_sequential_basic ();
  test_error_handling ();
  test_blocking_enq_deq ();
  test_fifo_single_producer_consumer ();
  test_dequeuer_head_of_line_blocking ();
  test_enqueuer_head_of_line_blocking ();
  test_no_lost_items ();
  test_batch_atomicity ();
  test_stress ();
  printf "\nAll manual tests passed!\n"
