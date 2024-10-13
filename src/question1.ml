(** Question 1 **)

(* Function to append an element to the end of a list *)
let rec append x lst =
  match lst with
  | [] -> [x]
  | h::t -> h::(append x t) ;;

(* Function to get the size of a list *)
let rec size acc lst =
  match lst with
    | [] -> acc
    | _::t -> size (acc+1) t;;

(* a *)
(* shiftL : int -> 'a list -> 'a list *)
let rec shiftL n xs = 
  if n = 0 then xs
  else match xs with
    | [] -> []
    | h::t -> shiftL (n-1) (append h t);;
(* Base case: when n = 0 (no shift is needed), return the list as it is.
   Recursive case: if n > 0, then we match the list xs with the following cases:
     - If the list is empty, return an empty list.
     - If the list is not empty, we append the head of the list to the tail of the list and recursively call shiftL with n-1 (to reduce the shift count) and the new list. 
*)


(* shiftR : int -> 'a list -> 'a list *)
let shiftR n xs = 
  let size = size 0 xs in
  let nLeft = size - n in
    shiftL nLeft xs;;
(* 
  Since I don't know how to remove only the last element in a list,
  I am using the size helper function to get the size and minus it from the n value given as a parameter,
  Because it will equal the same to shiftL if I minus it 
*)

(* b *)
(*
  I am using a helper function to check if the list is shifted to the left by n
*)
let rec isShiftedLHelper n xs ys =
  if n = size 0 xs then (false,-1)
  else if shiftL n xs = ys then (true,n)
  else isShiftedLHelper (n+1) xs ys;;

(* isShiftedL : 'a list -> 'a list -> bool * int *)
let isShiftedL xs ys = isShiftedLHelper 0 xs ys;;
