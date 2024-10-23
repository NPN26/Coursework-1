(** CW1, QUESTION 3 **)

(* The type of (black-and-white) pictures *)
type pict = bool list list 

(* The type of descriptions of rows *)
type rdesc = int list

(* The type of complete (2D) nonogram descriptions *)
type nondesc = rdesc list * rdesc list

(* Remember to explain your solutions in comments below! *)

(* ------------------------------------------------------------------------------------------ *)

(** Helper Functions **)

(* Function to get the size of a list 
  Parameters:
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
  - If the list is not empty, we recursively call size with acc+1 and the tail of the list.
*)

(* Function to check if all elements in a list satisfy a condition
  Parameters:
    f is the condition to check
    lst is the list to check

  Returns:
    True if all elements in the list satisfy the condition, false otherwise
*)
let rec all f lst =
  match lst with
  | [] -> true
  | h::t -> f h && all f t;;
(* How it works:
  - If the list is empty, we return true.
  - If the list is not empty, we check if the head of the list satisfies the condition and recursively call all with the condition and the tail of the list.
*)

(* ------------------------------------------------------------------------------------------ *)

(** a (3 marks) **)
(* validPict : pict -> bool *)
let validPict (p:pict) : bool = 
  match p with
  | [] -> true
  | h::t -> 
    let row_size = size 0 h in
    all (fun x -> size 0 x = row_size) t &&
    all (fun row -> all (fun x -> x = true || x = false) row) p;;
(* How it works:
  - If the picture is empty, we return true.
  - If the picture is not empty, we get the size of the first row.
  - We check if all rows have the same size as the first row and if all elements in the picture are either true or false.
*)

(* validNondesc : nondesc -> bool *)
let validNondesc ((row,column):nondesc) : bool =
  all (fun lst -> all (fun x -> x >= 0) lst) row &&
  all (fun lst -> all (fun x -> x >= 0) lst) column;;
(* How it works:
  - We check if all elements in the row and column descriptions are greater than or equal to 0.
*)

(* ------------------------------------------------------------------------------------------ *)

(** Helper Functions **)

(* Function to append an element to a list
  Parameters:
    x is the element to append
    lst is the list to append to

  Returns:
    The list with the element appended to it
*)
let rec append x lst =
  match lst with
  | [] -> [x]
  | h::t -> h::(append x t) ;;
(* How it works:
  - If the list is empty, we return a list with the element x.
  - If the list is not empty, we recursively call append with the element x and the tail of the list.
*)

(* Function to get the first element of a list
  Parameters:
    lst is the list to get the first element of

  Returns:
    The first element of the list
*)
let firstEle lst = 
  match lst with
  | [] -> failwith "Empty list"
  | h::_ -> h;;
(* How it works:
  - If the list is empty, we raise an exception.
  - If the list is not empty, we return the first element of the list.
*)

(* Function to get the tail of a list
  Parameters:
    lst is the list to get the tail of

  Returns:
    The tail of the list
*)
let tl lst = 
  match lst with
  | [] -> []
  | _::t -> t;;
(* How it works:
  - If the list is empty, we return an empty list.
  - If the list is not empty, we return the tail of the list.
*)

(* Function to map a function to a list
  Parameters:
    f is the function to map
    lst is the list to map the function to

  Returns:
    The list with the function mapped to it
*)
let rec map f lst =
  match lst with
  | [] -> []
  | h::t -> f h :: map f t;;
(* How it works:
  - If the list is empty, we return an empty list.
  - If the list is not empty, we apply the function f to the head of the list and recursively call map with the function f and the tail of the list.
*)

(* Function to get the element at an index in a list
  Parameters:
    lst is the list to get the element from
    index is the index of the element to get

  Returns:
    The element at the index in the list
*)
let rec eleIndex lst index =
  match lst with
  | [] -> failwith "Index out of bounds"
  | h::t -> if index = 0 then h else eleIndex t (index-1);;
(* How it works:
  - If the list is empty, we raise an exception.
  - If the list is not empty, we check if the index is 0.
  - If the index is 0, we return the head of the list.
  - If the index is not 0, we recursively call eleIndex with the tail of the list and the index-1.
*)

(* Function to reverse a list
  Parameters:
    lst1 is the list to reverse
    lst2 is the accumulator to store the reversed list

  Returns:
    The reversed list
*)
let rec rev lst1 lst2 =
  match lst1 with
  | [] -> lst2
  | h::t -> rev t (h::lst2);;
(* How it works:
  - If the first list is empty, we return the second list.
  - If the first list is not empty, we recursively call rev with the tail of the first list and the head of the first list appended to the second list.
*)

(* Function to check if all elements in two lists satisfy a condition
  Parameters:
    p is the condition to check
    l1 is the first list to check
    l2 is the second list to check

  Returns:
    True if all elements in both lists satisfy the condition, false otherwise
*)
let rec all2 p l1 l2 =
  match (l1, l2) with
  | ([], []) -> true
  | (a1::l1, a2::l2) -> p a1 a2 && all2 p l1 l2
  | (_, _) -> false;;
(* How it works:
  - If both lists are empty, we return true.
  - If both lists are not empty, we check if the head of both lists satisfy the condition and recursively call all2 with the condition and the tails of both lists.
  - If the lists are not the same size, we return false.
*)

(* Function to get the range of numbers from start to stop
  Parameters:
    start is the starting number
    stop is the stopping number

  Returns:
    A list of numbers from start to stop
*)
let rec range start stop =
  if start >= stop then []
  else start :: range (start + 1) stop
(* How it works:
  - If the start number is greater than or equal to the stop number, we return an empty list.
  - If the start number is less than the stop number, we return a list with the start number and recursively call range with start+1 and stop.
*)

(* Function to check if a list is empty
  Parameters:
    lst is the list to check

  Returns:
    True if the list is empty, false otherwise
*)
let rec boolToDesc lst count acc =
  match lst with
  | [] -> if count = 0 then rev acc [] else rev (count :: acc) []
  | h::t -> if h then boolToDesc t (count+1) acc else boolToDesc t 0 (if count = 0 then acc else count :: acc);;
(* How it works:
  - If the list is empty, we check if the count is 0.
  - If the count is 0, we return the reversed accumulator.
  - If the count is not 0, we return the reversed accumulator with the count appended to it.
  - If the list is not empty, we check if the head of the list is true.
  - If the head of the list is true, we recursively call boolToDesc with the tail of the list, count+1, and the accumulator.
  - If the head of the list is false, we recursively call boolToDesc with the tail of the list, 0, and the accumulator with the count appended to it if the count is not 0.
*)

(* Function to check if a list is empty
  Parameters:
    lst is the list to check

  Returns:
    True if the list is empty, false otherwise
*)
let checkRow (desc: rdesc) (row: bool list): bool =
  all2 (fun x y -> x = y) desc (if boolToDesc row 0 [] = [] then [0] else boolToDesc row 0 []) && 
  all2 (fun x y -> x = y) (if boolToDesc row 0 [] = [] then [0] else boolToDesc row 0 []) desc;;
(* How it works:
  - We check if all elements in the row description are equal to the row.
  - We check if all elements in the row are equal to the row description.
*)

(* Function to check if a list is empty
  Parameters:
    lst is the list to check

  Returns:
    True if the list is empty, false otherwise
*)
let checkCol (desc: rdesc) (p: pict) (col_index: int): bool =
  let col = map (fun x -> eleIndex x col_index) p in
    checkRow desc col;;
(* How it works:
  - We get the column at the col_index.
  - We check if the column description is equal to the column.
*)

(* ------------------------------------------------------------------------------------------ *)

(* b (4 marks) *)
(* checkPict : nondesc -> pict -> bool *)
let checkPict ((row_descs, col_descs): nondesc) (p: pict): bool = 
  validPict p && validNondesc (row_descs, col_descs) &&
  all2 checkRow row_descs p &&
  all2 (fun desc col_index -> checkCol desc p col_index) col_descs (range 0 (size 0 col_descs));;
(* How it works:
  - We check if the picture is valid and the nonogram description is valid.
  - We check if all rows in the picture satisfy the row descriptions.
  - We check if all columns in the picture satisfy the column descriptions.
*)

(* ------------------------------------------------------------------------------------------ *)

(* Helper Functions *)

(* Function to get the power of a number
  Parameters:
    x is the base
    y is the exponent

  Returns:
    x raised to the power of y
*)
let rec pow x y =
  if y = 0 then 1
  else x * pow x (y-1);;
(* How it works:
  - If the exponent is 0, we return 1.
  - If the exponent is not 0, we return the base multiplied by the base raised to the power of the exponent-1.
*)

(* Function to append two lists
  Parameters:
    lst1 is the first list
    lst2 is the second list

  Returns:
    A new list that contains all the elements of lst1 followed by all the elements of lst2
*)
let rec appendList lst1 lst2 =
  match lst1 with
  | [] -> lst2
  | h::t -> h :: appendList t lst2;;
(* How it works:
  - If the first list is empty, we return the second list.
  - If the first list is not empty, we append the head of the first list to the second list and recursively call appendList with the tail of the first list and the second list.
*)

(* Function to filter a list
  Parameters:
    f is the condition to filter
    lst is the list to filter

  Returns:
    A new list that contains all the elements of lst that satisfy the condition f
*)
let rec filter f lst =
  match lst with
  | [] -> []
  | h::t -> if f h then h::filter f t else filter f t;;
(* How it works:
  - If the list is empty, we return an empty list.
  - If the list is not empty, we check if the head of the list satisfies the condition f.
  - If the head of the list satisfies the condition f, we return a list with the head of the list and recursively call filter with the condition f and the tail of the list.
  - If the head of the list does not satisfy the condition f, we recursively call filter with the condition f and the tail of the list.
*)

(* Function to generate all possible combinations of a list of booleans
  Parameters:
    n is the number of elements in the list
    acc is the accumulator to store the combinations

  Returns:
    A list of all possible combinations of the list of booleans
*)
let rec generate_combinations (n:int) (acc:bool list list) : bool list list =
  if n = 0 then acc
  else appendList (generate_combinations (n-1) (map (fun x -> true::x) acc)) 
  (generate_combinations (n-1) (map (fun x -> false::x) acc));;
(* How it works:
  - If the number of elements is 0, we return the accumulator.
  - If the number of elements is not 0, we append the accumulator with all possible combinations of the list with true and all possible combinations of the list with false.
*)

(* ------------------------------------------------------------------------------------------ *)

(* c (5 marks) *)
(* nonSols1d : rdesc -> int -> bool list list *)
let nonSols1d (row_desc: rdesc) (column_count : int) : pict = 
  let combinations = generate_combinations column_count [[]] in 
    filter (fun x -> checkRow row_desc x) combinations;;
(* How it works:
  - We generate all possible combinations of the list of booleans.
  - We filter the combinations to get all possible solutions that satisfy the row description.
*)

(* ------------------------------------------------------------------------------------------ *)

(* TEST CASES *)

(* Test Cases : validPict *)
validPict [[true;false;true];[false;true;false]];; (* Output - : bool = true *)
validPict [[true;false;true];[false;true]];; (* Output - : bool = false *)
(* validPict [[true;false;true];[false;true;1]];; (* Output Error: This expression has type int but an expression was expected of type bool *) *)

(* Test Cases : validNondesc *)
validNondesc ([[1]; [2]; [1; 2]; [3]], [[2]; [1; 1]; [3]; [2]]);; (* Output - : bool = true *)
validNondesc ([[1]; [2]; [1; 2]; [3]], [[2]; [1; 1]; [3]; [-2]]);; (* Output - : bool = false *)
validNondesc ([[1]; [2]; [1; 2]; [3]], [[2]; [1; 1]; [-2]]);; (* Output - : bool = false *)

(* Test Cases : checkPict *)
checkPict ([[1]; [2]; [1; 2]; [3]], [[2]; [1; 1]; [3]; [2]]) [[false;true;false;false];[false;false;true;true];[true;false;true;true];[true;true;true;false]];; (* Output - : bool = true *)
checkPict ([[1]; [2]; [1; 2]; [3]], [[2]; [1; 1]; [3]; [2; 1]]) [[false;true;false;false];[false;false;true;true];[true;false;true;true];[true;true;true;false]];; (* Output - : bool = false *)

(* Test Cases : nonSols1d *)
nonSols1d [1;1] 4;; (* Output - : pict = [[false; true; false; true]; [true; false; false; true]; [true; false; true; false]] *)
nonSols1d [1; 2] 4;; (* Output - : pict = [[true; false; true; true]] *)
nonSols1d [1; 2] 3;; (* Output - : pict = [] *)
nonSols1d [3] 2;; (* Output - : pict = [] *)