(* CSE 307 -- Assignment III, Part 1: Lazy Streams in OCaml
   Name: Benjamin Ng
   SBU ID: 116146294

   Replace every stub with a working implementation. You may add helper
   functions and add the `rec` keyword wherever you need it, but do NOT
   rename, remove, or change the type of anything declared here.

   Compile and run (OCaml 4.14.x):  ocaml streams.ml *)

(* ------------------------------------------------------------------ *)
(* 1.1  The stream type and primitives                                *)
(* ------------------------------------------------------------------ *)

type 'a stream =
  | Empty
  | Cons of 'a * 'a stream Lazy.t

let head (s : 'a stream) : 'a = match s with
  | Empty -> failwith "Stream is Empty"
  | Cons(head, _) -> head

let tail (s : 'a stream) : 'a stream = match s with
  | Empty -> failwith "Stream is Empty"
  | Cons(_, lazy Empty) -> failwith "Tail is Empty"
  | Cons(_, t) -> Lazy.force t

let take (n : int) (s : 'a stream) : 'a list =
  let rec take_rec a b =
    if a = 0 then [] else match b with
      | Empty -> []
      | Cons(h, t) -> if a = 1 then [h] else h :: take_rec (a-1) (Lazy.force t)
  in take_rec n s

let drop (n : int) (s : 'a stream) : 'a stream =
  let rec drop_rec a b = 
    if a = 0 then b else match b with
      | Empty -> Empty
      | Cons(_, t) -> drop_rec (a-1) (Lazy.force t)
  in drop_rec n s

(* ------------------------------------------------------------------ *)
(* 1.2  Higher-order stream combinators                               *)
(* ------------------------------------------------------------------ *)

let map (f : 'a -> 'b) (s : 'a stream) : 'b stream =
  let rec map_rec a b = match b with
    | Empty -> Empty
    | Cons (h,t) -> Cons (a h, lazy (map_rec a (Lazy.force t)))
  in map_rec f s

let filter (p : 'a -> bool) (s : 'a stream) : 'a stream =
  let rec flt_rec a b = match b with
    | Empty -> Empty
    | Cons (h,t) -> 
      if a h
      then Cons (h, lazy (flt_rec a (Lazy.force t)))
      else flt_rec a (Lazy.force t)
  in flt_rec p s 

let zip_with (f : 'a -> 'b -> 'c) (s1 : 'a stream) (s2 : 'b stream) : 'c stream =
  let rec zip_rec zip a b = match a with
    | Empty -> Empty
    | Cons (ah,at) -> match b with
      | Empty -> Empty
      | Cons (bh,bt) -> Cons ((zip ah bh), lazy (zip_rec zip (Lazy.force at) (Lazy.force bt)))
  in zip_rec f s1 s2

let iterate (f : 'a -> 'a) (x : 'a) : 'a stream =
  let rec itr_rec itr inp = 
    let fx = itr inp in
      Cons((fx), lazy(itr_rec itr (fx)))
  in Cons(x, lazy(itr_rec f x))

(* ------------------------------------------------------------------ *)
(* 1.3  Infinite stream constructions                                 *)
(* ------------------------------------------------------------------ *)

(* NOTE: naturals, fibs, and primes are values, not functions, so they are
   evaluated as soon as this file loads. Their stubs are therefore `Empty`
   rather than `failwith "TODO"` -- a failwith here would crash the whole
   file before anything else runs. *)

(* must use iterate *)
let naturals : int stream =
  iterate (fun x -> x + 1) 0

(* must use iterate, with a partial application or closure over k *)
let powers_of (k : int) : int stream =
  iterate (fun x -> x * k) 1

(* must use zip_with in a self-referential definition; must NOT use iterate *)
let fibs : int stream =
  let rec fibs_rec = 
  Cons(0, lazy (Cons (1, lazy (zip_with (+) fibs_rec (tail fibs_rec)))))
  in fibs_rec

(* sieve of Eratosthenes; must use filter; no hard-coded primes *)
let primes : int stream =
  let rec sieve s = match s with
  | Empty -> Empty
  | Cons (h,t) -> 
      Cons (h, lazy (sieve (filter (fun n -> n mod h <> 0) (Lazy.force t))))
  in sieve (drop 2 naturals)

(* ------------------------------------------------------------------ *)
(* 1.4  Test suite (ungraded; see Section 1.4 of the assignment)       *)
(* ------------------------------------------------------------------ *)

let () =
  (* TODO: your tests here *)
  ()