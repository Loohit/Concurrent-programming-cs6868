(** Manual Concurrent Tests for Atomic Snapshot

    These tests verify basic correctness of the snapshot implementation
    using manual concurrent scenarios.

    Each test includes clear expectations - read the comments above each
    test function to understand what behavior is required.
*)

(** Test 1: Sequential operations

    WHAT TO IMPLEMENT:
    - Snapshot.create should initialize n registers with the given value
    - Snapshot.update should set a register to a new value
    - Snapshot.scan should return an array containing all register values

    EXPECTED BEHAVIOR:
    - Create a snapshot with 4 registers initialized to 0
    - Update each register to a different value (10, 20, 30, 40)
    - Scan should return exactly [| 10; 20; 30; 40 |]

    This test should PASS if your basic operations work correctly.
*)
let test_sequential () =
  let snapshot = Snapshot.create 4 0 in

  (* Updating values *)
  Snapshot.update snapshot 0 10;
  Snapshot.update snapshot 1 20;
  Snapshot.update snapshot 2 30;
  Snapshot.update snapshot 3 40;

  let snap = Snapshot.scan snapshot in

  assert (snap = [|10;20;30;40|]);

  if snap = [|10;20;30;40|] then
    Printf.printf "✓ PASSED: Sequential operations test successfully passed!\n"
  else 
    Printf.printf "✗ FAILED: Sequential operations test failed!\n"

(** Test 2: Concurrent updates, single scanner

    WHAT TO IMPLEMENT:
    - Snapshot.update must be thread-safe (use Atomic.set, not ref)
    - Multiple threads can update different registers simultaneously

    EXPECTED BEHAVIOR:
    - 4 domains each update their own register 100 times
    - Domain 0 writes values 0..100 to register 0
    - Domain 1 writes values 1000..1100 to register 1, etc.
    - Final scan should see a valid state where:
      * Register 0 has a value between 0 and 100
      * Register 1 has a value between 1000 and 1100
      * Register 2 has a value between 2000 and 2100
      * Register 3 has a value between 3000 and 3100

    This test should PASS if you use Atomic.t correctly (no data races).
*)
let test_concurrent_updates () =
  let snapshot = Snapshot.create 4 0 in

  (* Worker thread function *)
  let work ind lower upper =
    for i = lower to upper do
      Snapshot.update snapshot ind i
    done
  in

  let d1 = Domain.spawn (fun () -> work 0 0 100) in
  let d2 = Domain.spawn (fun () -> work 1 1000 1100) in
  let d3 = Domain.spawn (fun () -> work 2 2000 2100) in
  let d4 = Domain.spawn (fun () -> work 3 3000 3100) in

  Domain.join d1;
  Domain.join d2;
  Domain.join d3;
  Domain.join d4;

  let snap = Snapshot.scan snapshot in

  assert ((snap.(0)>=0 && snap.(0)<=100) &&
     (snap.(1)>=1000 && snap.(1)<=1100) &&
     (snap.(2)>=2000 && snap.(2)<=2100) &&
     (snap.(3)>=3000 && snap.(3)<=3100));

  if (snap.(0)>=0 && snap.(0)<=100) &&
     (snap.(1)>=1000 && snap.(1)<=1100) &&
     (snap.(2)>=2000 && snap.(2)<=2100) &&
     (snap.(3)>=3000 && snap.(3)<=3100) then
    Printf.printf "✓ PASSED: Concurrent updates test successfully passed!\n"
  else
    Printf.printf "✗ FAILED: Concurrent updates test failed!\n"


(** Test 3: Multiple concurrent scanners - THE CRITICAL TEST FOR DOUBLE-COLLECT

    WHAT TO IMPLEMENT:
    - Snapshot.scan must use the DOUBLE-COLLECT algorithm
    - This ensures every scan returns a LINEARIZABLE (consistent) snapshot

    EXPECTED BEHAVIOR:
    - One updater continuously writes i, i*10, i*100 to registers 0, 1, 2
    - 4 scanner threads each perform 50 scans while updates happen
    - EVERY scan must see a consistent state:
      * The iteration number visible in each register must be non-increasing
        left to right: r0 >= r1/10 >= r2/100
      * Example valid states: [0,0,0], [5,50,500], [23,230,2300]
      * Scans can see partially-written states (registers updated left to right)
      * Example valid states: [5,40,400], [5,50,400]
      * Example INVALID state: [5,50,600] (r2/100=6 > r0=5: never existed!)

    WHY THIS MATTERS:
    - Without double-collect, you might see [5, 50, 600] - a state that
      NEVER actually existed atomically
    - Double-collect guarantees you only see states that truly existed

    This test should PASS (all 200 scans consistent) ONLY if you implement
    the double-collect algorithm correctly. A naive scan will fail here.
*)
let test_concurrent_scans () =
  let snapshot = Snapshot.create 3 0 in
  let write_iterations = 100 in
  let scan_iterations = 50 in

  (* Writer thread function *)
  let write () = 
    for i = 1 to write_iterations do
      Snapshot.update snapshot 0 i;
      Domain.cpu_relax ();
      Snapshot.update snapshot 1 (10*i);
      Domain.cpu_relax ();
      Snapshot.update snapshot 2 (100*i)
    done
  in

  (* Scanner thread function *)
  let scanner () =
    for _ = 1 to scan_iterations do
      let scan = Snapshot.scan snapshot in
      let r1 = scan.(0) in
      let r2 = (scan.(1)/10) in
      let r3 = (scan.(2)/100) in
      begin
        assert (r1>=r2 && r2>=r3); (* if it fails, assert raises an exception *)
        if not (r1>=r2 && r2>=r3) then
          failwith "✗ FAILED: Concurrent scans test failed!\n"
      end
    done
  in

  let writer = Domain.spawn (fun () -> write ()) in
  let scan1 = Domain.spawn (fun () -> scanner ()) in
  let scan2 = Domain.spawn (fun () -> scanner ()) in
  let scan3 = Domain.spawn (fun () -> scanner ()) in
  let scan4 = Domain.spawn (fun () -> scanner ()) in

  Domain.join writer;
  Domain.join scan1;
  Domain.join scan2;
  Domain.join scan3;
  Domain.join scan4;
  
  Printf.printf "✓ PASSED: Concurrent scans test successfully passed!\n"


(** Test 4: High contention stress test

    WHAT TO IMPLEMENT:
    - Your implementation must handle many threads reading/writing simultaneously
    - No deadlocks, no crashes, no data races

    EXPECTED BEHAVIOR:
    - 8 threads run simultaneously for 1000 iterations each
    - Even-numbered threads write to registers
    - Odd-numbered threads scan continuously
    - Test should complete without hanging or crashing

    This test should PASS if your atomic operations are correct and your
    double-collect handles high contention gracefully.
*)
let test_high_contention () =
  let snapshot = Snapshot.create 4 0 in
  let iterations = 1000 in (* Scan iterations *)

  let worker id =
    if id mod 2 = 0 then
      (* Writer thread *)
      let reg = (id / 2) in
      for i = 1 to iterations do
        Snapshot.update snapshot reg i;
        Domain.cpu_relax ()
      done
    else
      (* Scanner thread *)
      for _ = 1 to iterations do
        ignore (Snapshot.scan snapshot);
        Domain.cpu_relax ()
      done
  in

  let domains =
    Array.init 8 (fun id -> Domain.spawn (fun () -> worker id))
  in

  Array.iter Domain.join domains;

  (* Finished the test without hanging or crashing *)
  Printf.printf "✓ PASSED: High contention stress test completed successfully!\n"

(** Main test runner *)
let () =
  test_sequential ();
  test_concurrent_updates ();
  test_concurrent_scans ();
  test_high_contention ();
  Printf.printf "All manual tests passed!\n%!"
