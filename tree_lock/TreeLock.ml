(* TreeLock.ml
 *
 * Tree-based lock implementation for n-thread mutual exclusion
 * Uses Peterson locks at each internal node of a binary tree
 *)

type t = {
  num_threads: int;  (* Total number of threads *)
  depth: int;        (* Depth of the tree *)
  nodes: PetersonNode.t array;  (* Array of Peterson lock nodes *)
}

(* returns the ceil of log2n *)
let ceil_log2 n =
  if n<=0 then invalid_arg "Input must be positive"
  else
  let rec helper acc power =
    if power >= n then acc
    else helper (acc + 1) (power lsl 1)
  in
  helper 0 1
  
  (* Calculate the depth of the tree needed for n threads *)
  (* Assuming that depth=0 when there's only 1 thread because lock is not needed *)
  let calculate_depth n =
  (* Depth = ceiling(log2(n)) *)
  if n <= 0 then invalid_arg "Number of threads must be positive"
  else ceil_log2 n

(* Convert thread_id to binary path representation *)
let thread_id_to_path thread_id depth =
  (* Returns array of 0s and 1s representing path from root to leaf *)
  if thread_id < 0 then invalid_arg "Thread ID must be non-negative"
  else
    (* binary representation of the thread_id gives the path *)
  let len = depth in
  Array.init len (fun i -> (thread_id lsr (len - 1 - i)) land 1)

(* Get index of node in array given path from root *)
let path_to_index path level =
  (* Level 0 is root (index 0)
     Left child of i is 2*i + 1
     Right child of i is 2*i + 2 *)
  if level < 0 || level >= Array.length path then invalid_arg "Invalid level"
  else
  (* start from the root (lvl=0) and go down till we reach the required level *)
  let rec helper acc lvl =
    if lvl = level then acc (* base case: reached the required level *)
    else
      let next_index = 2 * acc + 1 + path.(lvl) in
      helper next_index (lvl + 1)
  in helper 0 0 (* start from root index 0 and level 0 *)

(* Create a new TreeLock for a given number of threads *)
let create num_threads =
  if num_threads <= 0 then invalid_arg "Number of threads must be positive"
  else
  let depth = calculate_depth num_threads in
  (* Total nodes in a complete binary tree of given depth = 2^depth - 1 *)
  let num_nodes = (1 lsl depth) - 1 in 
  {
    num_threads;
    depth;
    nodes = Array.init num_nodes (fun _ -> PetersonNode.create ()); (* creating nodes of the tree *)
  }

(* start acquiring locks in the tree from leaf to root *)
let lock tree thread_id =
  (* helper function to acquire locks in the order from leaf to root 
      index is the index of the lock in nodes array *)
  if thread_id < 0 || thread_id >= tree.num_threads then invalid_arg "Invalid thread ID"
  else
    let path = thread_id_to_path thread_id tree.depth in
    let curr_level = tree.depth - 1 in  (* start from leaf level *)
    let rec acquire_lock level = 
      if level < 0 then () (* base case: reached above root, done *)
      else
      let index = path_to_index path level in
      let local_thread_id = path.(level) in
      PetersonNode.lock tree.nodes.(index) local_thread_id;
      (* if root is not yet reached, go to the parent and try to acquire the lock *)
      acquire_lock (level - 1)
    in
    acquire_lock curr_level

    

(* release locks in the order root to leaf *)
let unlock tree thread_id =
  if thread_id < 0 || thread_id >= tree.num_threads then invalid_arg "Invalid thread ID"
  else
  let path = thread_id_to_path thread_id tree.depth in
  (* helper function to release lock in the order root->leaf *)
  let rec release_lock lvl =
    if lvl >= tree.depth then () (* base case: reached below leaf, done *)
    else
    let index = path_to_index path lvl in
    let local_thread_id = path.(lvl) in
    PetersonNode.unlock tree.nodes.(index) local_thread_id;
    release_lock (lvl + 1) (* moving to the next lvl *)
    in
    release_lock 0 (* start from root *)
    

(* Additional utility functions for debugging and analysis *)

(* retruns the depth of the tree*)
let get_depth tree =
  tree.depth

(* returns the number of nodes in the tree *)
let get_num_nodes tree =
  (1 lsl tree.depth) - 1

(* prints the information of the tree *)
let print_tree_info tree =
  Printf.printf "depth: %d\n" tree.depth;
  Printf.printf "num_nodes: %d\n" (get_num_nodes tree);
  Printf.printf "num_threads: %d\n" tree.num_threads;
  flush stdout
