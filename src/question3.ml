(** CW1, QUESTION 3 **)

(* The type of (black-and-white) pictures *)
type pict = bool list list 

(* The type of descriptions of rows *)
type rdesc = int list

(* The type of complete (2D) nonogram descriptions *)
type nondesc = rdesc list * rdesc list

(* Remember to explain your solutions in comments below! *)

(* a (3 marks) *)

let validPict : pict -> bool = failwith "Not implemented"

let validNondesc : nondesc -> bool = failwith "Not implemented"


(* b (4 marks) *)

let checkPict : nondesc -> pict -> bool = failwith "Not implemented"

(* c (5 marks) *)

let nonSols1d : rdesc -> int -> bool list list = failwith "Not implemented"
