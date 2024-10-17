(** CW2, QUESTION 2 **)

(* a (3 marks) *)

(* Provide definitions below! Remember to include comments to justify your solutions. *)
type suit = Heart | Diamond | Club | Spade;;
type rank = Ace | Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten | Jack | Queen | King;;
type card = rank * suit;;

(* validSuit : suit -> bool *)
let validSuit s = match s with
  | Heart | Diamond | Club | Spade -> true;;

(* validRank : rank -> bool *)
let validRank r = match r with
  | Ace | Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten | Jack | Queen | King -> true;;

(* validCard : card -> bool *)
let validCard card = match card with
  | (r,s) -> validRank r && validSuit s;;

(* b (3 marks) *)

(* parseSuit : string -> suit *)
let parseSuit stringSuit = match stringSuit with
  | "H" -> Heart
  | "D" -> Diamond
  | "C" -> Club
  | "S" -> Spade
  | _ -> failwith "Invalid suit";;

(* parseRank : string -> rank *)
let parseRank stringRank = match stringRank with
  | "A" -> Ace
  | "2" -> Two
  | "3" -> Three
  | "4" -> Four
  | "5" -> Five
  | "6" -> Six
  | "7" -> Seven
  | "8" -> Eight
  | "9" -> Nine
  | "T" -> Ten
  | "J" -> Jack
  | "Q" -> Queen
  | "K" -> King
  | _ -> failwith "Invalid rank";;

(* parseCard : string -> card *)
let parseCard stringCard = 
  let suit = parseSuit (String.sub stringCard 1 1) in
  let rank = parseRank (String.sub stringCard 0 1) in
  (rank,suit);;

(* c (4 marks) *)

(* Helper functions :D *)
let rec map f lst = 
  match lst with
  | [] -> []
  | h::t -> (f h) :: map f t;;

let rec filter f lst = 
  match lst with
  | [] -> []
  | h::t -> if f h 
    then h::filter f t 
    else filter f t;;

let rankValue r =
  match r with
  | Ace -> 1 | Two -> 2 | Three -> 3 | Four -> 4 | Five -> 5 | Six -> 6 | Seven -> 7
  | Eight -> 8 | Nine -> 9 | Ten -> 10 | Jack -> 11 | Queen -> 12 | King -> 13;;
let rec cardListHelperT (hrank : int ) (trumpsuit : suit) (isTrumpCard : bool) (hrankIndex : int) (index : int) (cardList : card list) : int = 
  match cardList with
  | [] -> hrankIndex
  | h::t -> 
      let rank, suit = h in
      if (isTrumpCard)
      then if (suit = trumpsuit) 
        then if (rankValue rank) > hrank 
          then cardListHelperT (rankValue rank) trumpsuit true index (index+1) t
          else cardListHelperT hrank trumpsuit true hrankIndex (index+1) t 
        else cardListHelperT hrank trumpsuit true hrankIndex (index+1) t
      else if (suit = trumpsuit) 
        then cardListHelperT (rankValue rank) trumpsuit true index (index+1) t 
        else if (rankValue rank) > hrank 
          then cardListHelperT (rankValue rank) trumpsuit false index (index+1) t 
          else cardListHelperT hrank trumpsuit false hrankIndex (index+1) t;;

let rec cardListHelper (hrank : int ) (hrankIndex : int) (index : int) (cardList : card list) : int = 
  match cardList with
  | [] -> hrankIndex
  | h::t -> 
      let rank, suit = h in
      if (rankValue rank) > hrank 
      then cardListHelper (rankValue rank) index (index+1) t
      else cardListHelper hrank hrankIndex (index+1) t;;

(* winner : suit option -> card list -> int *)
let winner trumpSuit cardList = 
  let parseCardList = map parseCard cardList in
  match trumpSuit with
  | None -> cardListHelper 1 0 0 parseCardList
  | Some suit -> cardListHelperT 1 suit false 0 0 parseCardList;;

