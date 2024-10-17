(** CW1, QUESTION 3 **)

(* The type of (black-and-white) pictures *)
type pict = bool list list 

(* The type of descriptions of rows *)
type rdesc = int list

(* The type of complete (2D) nonogram descriptions *)
type nondesc = rdesc list * rdesc list

(* Remember to explain your solutions in comments below! *)

(* a (3 marks) *)

let rec size acc lst =
  match lst with
    | [] -> acc
    | _::t -> size (acc+1) t;;

let rec all f lst =
  match lst with
  | [] -> true
  | h::t -> f h && all f t;;

(* validPict : pict -> bool *)
let validPict (p:pict) : bool = 
  match p with
  | [] -> true
  | h::t -> 
    let row_size = size 0 h in
    all (fun x -> size 0 x = row_size) t &&
    all (fun row -> all (fun x -> x = true || x = false) row) p;;

(* validNondesc : nondesc -> bool *)
let validNondesc ((row,column):nondesc) : bool =
  all (fun lst -> all (fun x -> x >= 0) lst) row &&
  all (fun lst -> all (fun x -> x >= 0) lst) column;;


let rec append x lst =
  match lst with
  | [] -> [x]
  | h::t -> h::(append x t) ;;

let firstEle lst = 
  match lst with
  | [] -> failwith "Empty list"
  | h::_ -> h;;

let tl lst = 
  match lst with
  | [] -> []
  | _::t -> t;;

let rec map f lst =
  match lst with
  | [] -> []
  | h::t -> f h :: map f t;;

let rec eleIndex lst index =
  match lst with
  | [] -> failwith "Index out of bounds"
  | h::t -> if index = 0 then h else eleIndex t (index-1);;

let rec rev lst1 lst2 =
  match lst1 with
  | [] -> lst2
  | h::t -> rev t (h::lst2);;

let rec all2 p l1 l2 =
  match (l1, l2) with
  | ([], []) -> true
  | (a1::l1, a2::l2) -> p a1 a2 && all2 p l1 l2
  | (_, _) -> false;;

let rec range start stop =
  if start >= stop then []
  else start :: range (start + 1) stop

let rec boolToDesc lst count acc =
  match lst with
  | [] -> if count = 0 then rev acc [] else rev (count :: acc) []
  | h::t -> if h then boolToDesc t (count+1) acc else boolToDesc t 0 (if count = 0 then acc else count :: acc);;
(* b (4 marks) *)

let checkRow (desc: rdesc) (row: bool list): bool =
  all2 (fun x y -> x = y) desc (if boolToDesc row 0 [] = [] then [0] else boolToDesc row 0 []) && 
  all2 (fun x y -> x = y) (if boolToDesc row 0 [] = [] then [0] else boolToDesc row 0 []) desc;;

let checkCol (desc: rdesc) (p: pict) (col_index: int): bool =
  let col = map (fun x -> eleIndex x col_index) p in
    checkRow desc col;;

(* checkPict : nondesc -> pict -> bool *)
let checkPict ((row_descs, col_descs): nondesc) (p: pict): bool = 
  validPict p && validNondesc (row_descs, col_descs) &&
  all2 checkRow row_descs p &&
  all2 (fun desc col_index -> checkCol desc p col_index) col_descs (range 0 (size 0 col_descs));;


let pict1 = [[false;true;false;false];[false;false;true;true];[true;false;true;true];[true;true;true;false]];;
let desc1 = ([[1]; [2]; [1; 2]; [3]], [[2]; [1; 1]; [3]; [2]]);;
checkPict desc1 pict1;;

(* c (5 marks) *)

let rec pow x y =
  if y = 0 then 1
  else x * pow x (y-1);;

let rec appendList lst1 lst2 =
  match lst1 with
  | [] -> lst2
  | h::t -> h :: appendList t lst2;;

let rec filter f lst =
  match lst with
  | [] -> []
  | h::t -> if f h then h::filter f t else filter f t;;

let rec generate_combinations (n:int) (acc:bool list list) : bool list list =
  if n = 0 then acc
  else appendList (generate_combinations (n-1) (map (fun x -> true::x) acc)) 
  (generate_combinations (n-1) (map (fun x -> false::x) acc));;

(* nonSols1d : rdesc -> int -> bool list list *)
let nonSols1d (row_desc: rdesc) (column_count : int) : pict = 
  let combinations = generate_combinations column_count [[]] in 
    filter (fun x -> checkRow row_desc x) combinations;;


