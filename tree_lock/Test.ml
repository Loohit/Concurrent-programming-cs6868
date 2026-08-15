  (* Test.ml
  *
  * Test suite for TreeLock implementation
  * Organized into: Unit Tests, Sequential Tests, and Concurrent Tests
  *)
 
(* helper function to get the ceiling of log2n *)
let ceil_log2 n =
 if n<=0 then invalid_arg "Input must be positive"
   else
   let rec helper acc power =
     if power >= n then acc
     else helper (acc + 1) (power lsl 1)
   in
   helper 0 1
 (** PART 1: UNIT TESTS - Testing Observable Properties **)
 
 (* Test calculate_depth produces correct tree depth *)
let test_calculate_depth () =
  Printf.printf "Unit Test 1: Tree depth calculation...\n%!";
  for num_threads = 1 to 72 do
    let tree = TreeLock.create num_threads in
    let expected_depth = ceil_log2 num_threads in
    let actual_depth = TreeLock.get_depth tree in
    if actual_depth = expected_depth then
      Printf.printf "  ✓ Passed: num_threads = %d, depth = %d\n%!" num_threads actual_depth
    else
      Printf.printf "  ✗ FAILED: num_threads = %d, expected depth = %d, got %d\n%!" num_threads expected_depth actual_depth
  done
  
  (* Test tree structure properties *)
  (* testing depth and number of nodes calculation *)
let test_tree_structure () =
  Printf.printf "Unit Test 2: Tree structure properties...\n%!";
  for num_threads = 1 to 72 do
    let tree = TreeLock.create num_threads in
    let expected_depth = ceil_log2 num_threads in
    let actual_depth = TreeLock.get_depth tree in
    let actual_num_nodes = TreeLock.get_num_nodes tree in
    let expected_num_nodes = (1 lsl expected_depth) - 1 in
    if actual_depth = expected_depth && actual_num_nodes = expected_num_nodes then
      Printf.printf "  ✓ Passed: num_threads = %d, depth = %d, num_nodes = %d\n%!" num_threads actual_depth actual_num_nodes
    else
      Printf.printf "  ✗ FAILED: num_threads = %d, expected depth = %d, got depth = %d, expected num_nodes = %d, got num_nodes = %d\n%!" num_threads expected_depth actual_depth expected_num_nodes actual_num_nodes
  done

(* Test boundary conditions *)
let test_boundary_conditions () =
  Printf.printf "Unit Test 3: Boundary conditions...\n%!";
  (* ---------1) single thread case--------------- *)
  (
    try
      let tree = TreeLock.create 1 in
      TreeLock.lock tree 0;
      TreeLock.unlock tree 0;
      let depth = TreeLock.get_depth tree in
      let num_nodes = TreeLock.get_num_nodes tree in
      if depth = 0 && num_nodes = 0 then
        Printf.printf "  ✓ Passed: single thread case (depth = %d, num_nodes = %d)\n%!" depth num_nodes
      else
        Printf.printf "  ✗ FAILED: single thread case (expected depth = 0, got %d, expected num_nodes = 0, got %d)\n%!" depth num_nodes
    with e ->
      Printf.printf "  ✗ FAILED: single thread case threw exception: %s\n%!" (Printexc.to_string e)
  );
  (* --------2) powers of 2 threads case------------- *)
  (
    let powers_of_2 = [1; 2; 4; 8; 16; 32; 64] in
    List.iter (fun n ->
      try
        let tree = TreeLock.create n in
        let expected_depth = int_of_float (ceil (log (float_of_int n) /. log 2.)) in
        let actual_depth = TreeLock.get_depth tree in
        let actual_num_nodes = TreeLock.get_num_nodes tree in
        let expected_num_nodes = (1 lsl expected_depth) - 1 in
        if actual_depth = expected_depth && actual_num_nodes = expected_num_nodes then
          Printf.printf "  ✓ Passed: n = %d, depth = %d, num_nodes = %d\n%!" n actual_depth actual_num_nodes
        else
          Printf.printf "  ✗ FAILED: n = %d, expected depth = %d, got depth = %d, expected num_nodes = %d, got num_nodes = %d\n%!" n expected_depth actual_depth expected_num_nodes actual_num_nodes
      with e ->
        Printf.printf "  ✗ FAILED: n = %d threw exception: %s\n%!" n (Printexc.to_string e)
    ) powers_of_2;
    );
    (* ------------3) non-powers of 2 threads case---------- *)
    (
      let non_powers_of_2 = [3; 5; 7; 9; 10; 12] in
      List.iter (fun n ->
        try
          let tree = TreeLock.create n in
          let expected_depth = int_of_float (ceil (log (float_of_int n) /. log 2.)) in
          let actual_depth = TreeLock.get_depth tree in
          let actual_num_nodes = TreeLock.get_num_nodes tree in
          let expected_num_nodes = (1 lsl expected_depth) - 1 in
          if actual_depth = expected_depth && actual_num_nodes = expected_num_nodes then
            Printf.printf "  ✓ Passed: n = %d, depth = %d, num_nodes = %d\n%!" n actual_depth actual_num_nodes
          else
            Printf.printf "  ✗ FAILED: n = %d, expected depth = %d, got depth = %d, expected num_nodes = %d, got num_nodes = %d\n%!" n expected_depth actual_depth expected_num_nodes actual_num_nodes
        with e ->
          Printf.printf "  ✗ FAILED: n = %d threw exception: %s\n%!" n (Printexc.to_string e)
      ) non_powers_of_2;
  );
  (* ----------------- 4) Invalid num_threads case----------- *)
  (
        let invalid_args = [0; -2; -5] in
        List.iter ( fun n ->
          try
            let _ = TreeLock.create n in
            Printf.printf "  ✗ Invalid n=%d did NOT raise exception\n%!" n
          with
          | Invalid_argument _ ->
            Printf.printf "  ✓ Invalid n=%d correctly raised exception\n%!" n
          | e ->
            Printf.printf "  ✗ Invalid n=%d wrong exception: %s\n%!"
              n (Printexc.to_string e)
        ) invalid_args
  );
  (* ----------- 5) Invalid thread IDs --------------*)
  (
    try
     let tree = TreeLock.create 4 in
     try
       TreeLock.lock tree 4;
       Printf.printf "  ✗ Invalid thread id did NOT raise exception\n%!"
     with
     | Invalid_argument _ ->
         Printf.printf "  ✓ Invalid thread id correctly raised exception\n%!"
     | e ->
         Printf.printf "  ✗ Wrong exception for invalid thread id: %s\n%!"
           (Printexc.to_string e)
    with e ->
     Printf.printf "  ✗ Unexpected failure during thread-id test: %s\n%!"
       (Printexc.to_string e)
  )
  


(** PART 2: SEQUENTIAL CORRECTNESS TESTS **)

(* Test single thread can lock/unlock *)
let test_single_thread () =
  Printf.printf "Sequential Test 1: Single thread lock/unlock...\n%!";
  (* Test: Creating a Treelock for a single thread and making it lock/unlock 1000 times *)
  let tree = TreeLock.create 1 in
  let iterations = 1000 in
  let counter = ref 0 in
  for _ = 1 to iterations do
    TreeLock.lock tree 0;
    counter := !counter + 1; (* critical section *)
    TreeLock.unlock tree 0
  done;
  if !counter = iterations then
    Printf.printf "  ✓ Passed: counter = %d (expected %d)\n%!" !counter iterations
  else
    Printf.printf "  ✗ FAILED: counter = %d (expected %d)\n%!" !counter iterations

(* Test multiple sequential acquisitions by different threads *)
let test_sequential_acquisitions () =
  Printf.printf "Sequential Test 2: Sequential acquisitions by multiple threads...\n%!";
  (* Test: Making each thread acquire the lock sequentially *)
  let num_threads = 8 in
  let tree = TreeLock.create num_threads in
  let counter = ref 0 in
  let iterations = 10000 in
  for i = 0 to iterations - 1 do
    TreeLock.lock tree (i mod num_threads);
    (* Critical section *)
    counter := !counter + 1;
    TreeLock.unlock tree (i mod num_threads)
  done;
  if !counter = iterations then
    Printf.printf "  ✓ Passed: counter = %d (expected %d)\n%!" !counter iterations
  else
    Printf.printf "  ✗ FAILED: counter = %d (expected %d)\n%!" !counter iterations

(** PART 3: CONCURRENT CORRECTNESS TESTS **)

(* Test 1: Basic functionality with 2 threads *)
let test_two_threads () =
  Printf.printf "Concurrent Test 1: Two threads...\n%!";
  let tree = TreeLock.create 2 in
  let counter = Atomic.make 0 in
  let iterations = 1000 in

  let worker thread_id =
    for _ = 1 to iterations do
      TreeLock.lock tree thread_id;
      (* Critical section *)
      let old_val = Atomic.get counter in
      Domain.cpu_relax (); (* Introduce some delay to test race conditions *)
      Atomic.set counter (old_val + 1);
      TreeLock.unlock tree thread_id
    done
  in

  let d1 = Domain.spawn (fun () -> worker 0) in
  let d2 = Domain.spawn (fun () -> worker 1) in

  Domain.join d1;
  Domain.join d2;

  let final = Atomic.get counter in
  let expected = 2 * iterations in
  if final = expected then
    Printf.printf "  ✓ Passed: counter = %d (expected %d)\n%!" final expected
  else
    Printf.printf "  ✗ FAILED: counter = %d (expected %d)\n%!" final expected
    
    (* Test 2: Four threads *)
let test_four_threads () =
  Printf.printf "Concurrent Test 2: Four threads...\n%!";
  let tree = TreeLock.create 4 in
  let counter = Atomic.make 0 in
  let iterations = 1000 in
    
  let worker thread_id =
    for _ = 1 to iterations do
      TreeLock.lock tree thread_id;
          (* Critical section *)
      let old_val = Atomic.get counter in
      Domain.cpu_relax (); (* Introduce some delay to test race conditions *)
      Atomic.set counter (old_val + 1);
      TreeLock.unlock tree thread_id
    done
  in

  (* Spwaning 4 threads *)
  let d1 = Domain.spawn (fun () -> worker 0) in
  let d2 = Domain.spawn (fun () -> worker 1) in
  let d3 = Domain.spawn (fun () -> worker 2) in
  let d4 = Domain.spawn (fun () -> worker 3) in

  Domain.join d1;
  Domain.join d2;
  Domain.join d3;
  Domain.join d4;

  let final = Atomic.get counter in
  let expected = 4 * iterations in
  if final = expected then
    Printf.printf "  ✓ Passed: counter = %d (expected %d)\n%!" final expected
  else
    Printf.printf "  ✗ FAILED: counter = %d (expected %d)\n%!" final expected
        
        
(* Test 3: Eight threads *)
let test_eight_threads () =
  Printf.printf "Concurrent Test 3: Eight threads...\n%!";
  let tree = TreeLock.create 8 in
  let counter = Atomic.make 0 in
  let iterations = 1000 in

  let worker thread_id =
    for _ = 1 to iterations do
      TreeLock.lock tree thread_id;
      (* Critical section *)
      let old_val = Atomic.get counter in
      Domain.cpu_relax (); (* Introduce some delay to test race conditions *)
      Atomic.set counter (old_val + 1);
      TreeLock.unlock tree thread_id
    done
  in
  

  (* spawning 8 threads *)
  let d1 = Domain.spawn (fun () -> worker 0) in
  let d2 = Domain.spawn (fun () -> worker 1) in
  let d3 = Domain.spawn (fun () -> worker 2) in
  let d4 = Domain.spawn (fun () -> worker 3) in
  let d5 = Domain.spawn (fun () -> worker 4) in
  let d6 = Domain.spawn (fun () -> worker 5) in
  let d7 = Domain.spawn (fun () -> worker 6) in
  let d8 = Domain.spawn (fun () -> worker 7) in

  Domain.join d1;
  Domain.join d2;
  Domain.join d3;
  Domain.join d4;
  Domain.join d5;
  Domain.join d6;
  Domain.join d7;
  Domain.join d8;

  let final = Atomic.get counter in
  let expected = 8 * iterations in
  if final = expected then
    Printf.printf "  ✓ Passed: counter = %d (expected %d)\n%!" final expected
  else
    Printf.printf "  ✗ FAILED: counter = %d (expected %d)\n%!" final expected
  

    (* Test 4: Non-power-of-two threads (5 threads) *)
let test_five_threads () =
    Printf.printf "Concurrent Test 4: Five threads...\n%!";
    let tree = TreeLock.create 5 in
    let counter = Atomic.make 0 in
    let iterations = 1000 in
  
    let worker thread_id =
      for _ = 1 to iterations do
        TreeLock.lock tree thread_id;
        (* Critical section *)
        let old_val = Atomic.get counter in
        Domain.cpu_relax (); (* Introduce some delay to test race conditions *)
        Atomic.set counter (old_val + 1);
        TreeLock.unlock tree thread_id
      done
    in
    

    (* spawning 5 threads *)
    let d1 = Domain.spawn (fun () -> worker 0) in
    let d2 = Domain.spawn (fun () -> worker 1) in
    let d3 = Domain.spawn (fun () -> worker 2) in
    let d4 = Domain.spawn (fun () -> worker 3) in
    let d5 = Domain.spawn (fun () -> worker 4) in
  
    Domain.join d1;
    Domain.join d2;
    Domain.join d3;
    Domain.join d4;
    Domain.join d5;
  
    let final = Atomic.get counter in
    let expected = 5 * iterations in
    if final = expected then
      Printf.printf "  ✓ Passed: counter = %d (expected %d)\n%!" final expected
    else
      Printf.printf "  ✗ FAILED: counter = %d (expected %d)\n%!" final expected

(* Test 5: Stress test - multiple increments per critical section *)
(* 5 counters are being incremented by 8 threads 500000 times *)
let test_stress () =
  Printf.printf "Concurrent Test 5: Stress testing with eight threads...\n%!";
  let num_threads = 8 in
  let tree = TreeLock.create num_threads in
  let num_counters = 5 in
  let counters = Array.init num_counters (fun _ -> Atomic.make 0) in
  let iterations = 500_000 in

  let worker thread_id =
    for _ = 1 to iterations do
      TreeLock.lock tree thread_id;
      (* Critical section *)
      for i = 0 to num_counters - 1 do
        let old_val = Atomic.get counters.(i) in
        Domain.cpu_relax (); (* Introduce some delay to test race conditions *)
        Atomic.set counters.(i) (old_val + 1);
      done;
      Domain.cpu_relax (); (* Introduce some delay to test race conditions *)
      TreeLock.unlock tree thread_id
    done
  in
  

  (* spawning and joining threads *)
  let domains = Array.init num_threads (fun i -> Domain.spawn (fun () -> worker i)) in
  Array.iter Domain.join domains;

  let final = Array.fold_left (fun acc c -> acc + Atomic.get c) 0 counters in
  let expected = num_counters * num_threads * iterations in
  if final = expected then
    Printf.printf "  ✓ Passed: counter = %d (expected %d)\n%!" final expected
  else
    Printf.printf "  ✗ FAILED: counter = %d (expected %d)\n%!" final expected


(* Test 6: Tree structure verification *)
let test_structure_verification () =
  (* testing depth and number of nodes in the tree calculations *)
  Printf.printf "Concurrent Test 6: Structure verification...\n%!";
  let test_cases = [1; 2; 3; 4; 5; 7; 8; 9; 16; 20] in

  List.iter (fun n ->
    try
      let tree = TreeLock.create n in

      let expected_depth = ceil_log2 n in
      let expected_nodes = (1 lsl expected_depth) - 1 in

      let actual_depth = TreeLock.get_depth tree in
      let actual_nodes = TreeLock.get_num_nodes tree in

      if actual_depth = expected_depth &&
         actual_nodes = expected_nodes then
        Printf.printf "  ✓ n=%d correct (depth=%d, nodes=%d)\n%!"
          n actual_depth actual_nodes
      else
        Printf.printf "  ✗ n=%d FAILED (depth=%d expected=%d, nodes=%d expected=%d)\n%!"
          n actual_depth expected_depth
          actual_nodes expected_nodes

    with
    | e -> Printf.printf "  ✗ n=%d EXCEPTION: %s\n%!" n (Printexc.to_string e)
    ) test_cases;

  Printf.printf "Structure verification complete.\n%!"

(* Test 7: Performance benchmark *)
(* Measuring lock and unlock performance *)
let test_performance () =
  Printf.printf "Concurrent Test 7: Performance benchmark...\n%!";
  let num_threads = 8 in
  let iterations = 50000 in
  let tree =TreeLock.create num_threads in
  
  let worker thread_id =
    for _ = 1 to iterations do
      TreeLock.lock tree thread_id;
      TreeLock.unlock tree thread_id
    done
  in

  let start_time = Unix.gettimeofday() in (* start the timer *)

  let domains = (* spawn threads *)
    Array.init num_threads (fun id ->
      Domain.spawn (fun () -> worker id)
    )
  in

  Array.iter Domain.join domains;

  let end_time = Unix.gettimeofday () in

  let elapsed = end_time -. start_time in

  let total_ops = float_of_int (num_threads * iterations) in
  let throughput = total_ops /. elapsed in

  Printf.printf "  Threads: %d\n%!" num_threads;
  Printf.printf "  Total operations: %.0f\n%!" total_ops;
  Printf.printf "  Time: %.4f seconds\n%!" elapsed;
  Printf.printf "  Throughput: %.0f ops/sec\n%!" throughput

(* Main test runner *)
let () =
  Printf.printf "=== TreeLock Test Suite ===\n\n%!";

  TreeLock.print_tree_info (TreeLock.create 8);
  Printf.printf "\n%!";

  (* Unit Tests *)
  Printf.printf "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n%!";
  Printf.printf "PART 1: UNIT TESTS\n%!";
  Printf.printf "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n\n%!";
  test_calculate_depth ();
  Printf.printf "\n%!";
  test_tree_structure ();
  Printf.printf "\n%!";
  test_boundary_conditions ();
  Printf.printf "\n%!";

  (* Sequential Tests *)
  Printf.printf "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n%!";
  Printf.printf "PART 2: SEQUENTIAL CORRECTNESS\n%!";
  Printf.printf "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n\n%!";
  test_single_thread ();
  Printf.printf "\n%!";
  test_sequential_acquisitions ();
  Printf.printf "\n%!";

  (* Concurrent Tests *)
  Printf.printf "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n%!";
  Printf.printf "PART 3: CONCURRENT CORRECTNESS\n%!";
  Printf.printf "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n\n%!";
  test_two_threads ();
  test_four_threads ();
  test_eight_threads ();
  test_five_threads ();
  test_stress ();
  test_structure_verification ();
  test_performance ();

  Printf.printf "\n=== Test Suite Complete ===\n%!"
