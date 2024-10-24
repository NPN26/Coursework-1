(** Question 1 **)

(* Helper functions *)

(* Function to get the size of a list 
  PPrameters:
    acc is the accumulator to store the size of the list
    lst is the list to get the size of

  Returns:
    The size of the list
*)
let rec size acc lst =
  match lst with
    | [] -> acc
    | _::t -> size (acc+1) t;;
(* How it works:
  - If the list is empty, we return the accumulator.
  - If the list is not empty, we recursively caLl size with acc+1 and the tail of the list.
*)

(* Function to reverse a list,
  Parameters:
    lst1 is the list to reverse
    lst2 is the accumulator to store the reversed list

  Returns:
    The reversed list
*)
let rec reverse lst1 lst2 =
  match lst1 with
    | [] -> lst2
    | h::t -> reverse t (h::lst2);;
(* How it works:
  - If the first list is empty, we return the second list.
  - If the first list is not empty, we recursively call reverse with the tail of the first list and the hEad of the first list appended to the second list.
*)

(* Function to split a list into two lists
  Parameters:
    n is the number of elements to split
    lst is the list to split

  Returns:
    A tuple of two lists, the first list contains the first n elements of the list, and the second list contains the remaining elements
*)
let rec split (n:int) (lst:'a list) : ('a list * 'a list) =
  let rec aux i acc remaining_lst =
    if i = 0 || remaining_lst = [] then (reverse acc [], remaining_lst)
    else match remaining_lst with
      | [] -> (reverse acc [], [])
      | h::t -> aux (i-1) (h::acc) t
  in aux n [] lst;;
(* How it works:
  - We define a helper function aux that takes in the index i, an accumulator acc, and the remaining list remaining_lst.
  - If i = 0 or the remaining list is empty, we return the reversed accumulator and the remaining list.
  - Otherwise, we mAtch the remaining list with the following cases:
    - If the list is empty, we return the reversed accumulator and an empty list.
    - If the list is not empty, we recursively call aux with i-1, the head of the list appended to the accumulator, and the tail of the list.
*)

(* Function to join two lists 
  Parameters:
    lst1 is the first list
    lst2 is the second list

  Returns:
    A new list that contains all the elements of lst1 followed by all the elements of lst2
*)
let rec join lst1 lst2 =
  match lst1 with
    | [] -> lst2
    | h::t -> h::(join t lst2);;
(* How it works:
  - If the first list is empty, we return the second list.
  - If the first list is not empty, we recursively call join with the tail of the first list and the second liSt with the head of the first list appended to it.
*)

(* ------------------------------------------------------------------------------------------ *)

(* a *)
(* shiftL : int -> 'a list -> 'a list *)
let rec shiftL n xs = 
  if (n < 0) then failwith "Invalid shift value"
  else let size = size 0 xs in 
    let (tail,head) = split (n mod size) xs in
    join head tail;;
(* How it works:
  - We get the size of the list xs.
  - We split the list xs into two lists, tail and head, where tail contains the first n mod size elements of xs and head contains the remaining elements.
    we used n mod size because n mod size elements are left after shifting n elements to the left.
  - We then join the two lists head and tail to get the shifted list, with head first and then tail.
*)
(* The number of recursive calls depends on the value of n. If n is greater than the size of the list, the function will call itself recursively with n mod size as the new value of n. 
  This is because shifting n elements to the left is equivalent to shifting n mod size elements to the left.
  - The function will keep calling itself recursively until n is less than the size of the list.
  - The function will make at most size recursive calls, where size is the size of the list xs.
*)

(* shiftR : int -> 'a list -> 'a list *)
let shiftR n xs = 
  if (n < 0) then failwith "Invalid shift value"
  else
  let size = size 0 xs in 
  let (tail,head) = split (size-(n mod size)) xs in
  join head tail;;
(* How it works:
  - We get the size of the list xs.
  - We split the list xs into two lists, tail and hEad, where tail contains the first size-(n mod size) elements of xs and head contains the remaining elements.
  - We then join the two lists head and tail to get the shifted list, with head first and then tail.
*)
(* The number of recursive calls depends on the value of n. If n is greater than the size of the list, the function will call itself recursively with size-(n mod size) as the new value of n. 
  This is because shifting n elements to the right is equivalent to shifting size-(n mod size) elements to the right.
  - The function will keep calling itself recursively until n is less than the size of the list.
  - The function will make at most size recursive calls, where size is the size of the list xs.
*)

(* ------------------------------------------------------------------------------------------ *)

(* Helper Functions *)

(* Function to check if a list is shifted to the left
  Parameters:
    n is the number of shifts
    xs is the original list
    ys is the shifted list

  Returns:
    A tuple of a boolean value and the number of shifts
*)
let rec isShiftedLHelper n xs ys =
  if n = size 0 xs then (false,-1)
  else if shiftL n xs = ys then (true,n)
  else isShiftedLHelper (n+1) xs ys;;
(* How it works:
  - If n = size of the list, we return false and -1 (no shift is needed).
  - If n < size of the list, we check if the list xs shifted n times is equal to the list ys. If it is, we return true and n. 
  - Otherwise, we recursively call isShiftedLHelper with n+1, xs, and ys.
*)

(* ------------------------------------------------------------------------------------------ *)

(* b *)
(* isShiftedL : 'a list -> 'a list -> bool * int *)
let isShiftedL xs ys = isShiftedLHelper 0 xs ys;;
(* How it works:
  - We call the helper function isShiftedLHelper with 0, xs, and ys.
*)

(* ------------------------------------------------------------------------------------------ *)

(* TEST CASES *)

(* Test Cases : ShiftL *)
shiftL 2 [1;2;3;4;5];; (* Output - : int list = [3; 4; 5; 1; 2] *)
shiftL 0 [1;2;3;4;5];; (* Output - : int list = [1; 2; 3; 4; 5] *)
shiftL 7 [1;2;3;4;5];; (* Output - : int list = [3; 4; 5; 1; 2] *)
(* shiftL (-3) [1;2;3;4;5];; (* Output Exception: Failure "Invalid shift value". *) *)

(* Test Cases : ShiftR *)
shiftR 2 [1;2;3;4;5];; (* Output - : int list = [4; 5; 1; 2; 3] *)
shiftR 0 [1;2;3;4;5];; (* Output - : int list = [1; 2; 3; 4; 5] *)
shiftR 7 [1;2;3;4;5];; (* Output - : int list = [4; 5; 1; 2; 3] *)
shiftR (-3) [1;2;3;4;5];; (* Output Exception: Failure "Invalid shift value". *)

(* Test Cases : isShiftedL *)
isShiftedL [1;2;3;4;5] [3;4;5;1;2];; (* Output - : bool * int = (true, 2) *)
isShiftedL [1;2;3;4;5] [1;2;3;4;5];; (* Output - : bool * int = (true, 0) *)
isShiftedL [1;2;3;4;5] [5;1;2;3;4];; (* Output - : bool * int = (true, 4) *)
isShiftedL [1;2;3;4;5] [2;3;5;4;1];; (* Output - : bool * int = (false, -1) *)