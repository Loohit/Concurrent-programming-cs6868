

(* * Atomic Snapshot Implementation using Double-Collect Algorithm *)

(** Type of atomic snapshot object *)
type 'a t = {
  registers : 'a Atomic.t array;  (* Array of atomic registers *)
  n : int;                         (* Number of registers *)
}

(* creates a snapshot object *)
let create _n _init_value = 
  if _n < 0 then
    failwith "Number of registers cannot be negative.\n"
  else
  {
    registers = Array.init _n (fun _ -> Atomic.make _init_value);
    n = _n;
  }

(* updates the value of the register at the given index *)
let update _snapshot _idx _value =
  if _idx >= _snapshot.n || _idx < 0 then
    failwith "Invalid index.\n"
  else
    Atomic.set _snapshot.registers.(_idx) _value

(** Helper: collect all register values *)
let collect _snapshot = 
  Array.init _snapshot.n (fun i -> Atomic.get _snapshot.registers.(i))

(** Scan using double-collect algorithm *)
let scan _snapshot =
  let rec helper () = 

    (* Read the entire array twice *)
    let snap1 = collect _snapshot in
    let snap2 = collect _snapshot in

    if Array.for_all2 (=) snap1 snap2 then
(* Both the reads have given the same array => array has not been modified after the first read *)
      snap1
    else
(* Array has been modified after the first read => try again *)
      helper ()
  in helper () 

let size _snapshot = _snapshot.n


(*----------------------------------------------------------------------------------------*)

(*RACY VERSION — FOR TSAN TESTING ONLY *)

(* type 'a t = {
  registers : 'a ref array;  (* Plain refs — NOT atomic *)
  n : int;
}

let create n init_value =
  {
    registers = Array.init n (fun _ -> ref init_value);
    n;
  }

let update snapshot idx value =
  (* No synchronization at all *)
  snapshot.registers.(idx) := value

let collect snapshot =
  Array.init snapshot.n (fun i ->
    !(snapshot.registers.(i))
  )

let scan snapshot =
  let rec helper () =
    let snap1 = collect snapshot in
    let snap2 = collect snapshot in
    if Array.for_all2 (=) snap1 snap2 then
      snap1
    else
      helper ()
  in
  helper ()

let size snapshot = snapshot.n *)

(*-------------------------------------------------------------------------------------*)

(* BONUS -------------------------------------------------*)
(* 

(* * Atomic Snapshot Implementation using gang of six Algorithm *)

(* 
   each cell contains the following information:
   value  = value stored in the register
   seq    = sequence number
   view   = a valid snapshot which it saw during update
*)
 type 'a cell = {
  value : 'a;
  seq   : int;
  view  : 'a array;
}

type 'a t = {
  n    : int;
  regs : 'a cell Atomic.t array;
}


(* constructs a snapshot object *)
let create n init =
  if n<=0 then
    failwith "Number of registers must be positive.\n"
  else
  let initial_view = Array.make n init in

  let regs = Array.init n (fun _ ->
      Atomic.make {
        value = init;
        seq = 0;
        view = Array.copy initial_view;
      })
  in
  { n; regs }

(* helper function: collect all register values *)
let collect snap =
  Array.init snap.n (fun i -> Atomic.get snap.regs.(i))

(* function to get a snapshot of the array *)
let scan snap =
  let moved = Array.make snap.n false in

  let rec loop () =
    (* try double collect first *)
    let a = collect snap in
    let b = collect snap in

    let consistent = ref true in
    let borrowed = ref None in

    for j = 0 to snap.n - 1 do
      (* if seq number has changed from a to b, then an update might have happened during collect *)
      if a.(j).seq <> b.(j).seq then begin
        consistent := false;
        if moved.(j) then
          borrowed := Some b.(j).view
        else
          moved.(j) <- true
      end
    done;

    (* if a=b, the snapshot is consistent and hence we can return the values of the array b *)
    if !consistent then
      Array.init snap.n (fun j -> b.(j).value)
    (* else it means a change must have happened *)
    else
      match !borrowed with
      | Some v -> Array.copy v
      | None -> loop ()
  in
  loop ()

(* function to update the value at a given index *)
let update snap i v =
  if i<0 || i>=snap.n then
    failwith "Invalid index.\n"

  else
  (* take a snapshot and store it *)
  let view = scan snap in
  let old = Atomic.get snap.regs.(i) in

  let new_cell = {
    value = v;
    seq = old.seq + 1;
    view = view;
  } in

  Atomic.set snap.regs.(i) new_cell

(* returns the size of the register array *)
let size _snapshot = _snapshot.n
 *)
