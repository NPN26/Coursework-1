(** CW2, QUESTION 2 **)

(* a (3 marks) *)

(* Provide definitions below! Remember to include comments to justify your solutions. *)
(*
  The type suit is defined as a variant type with four constructors: Heart, Diamond, Club, and Spade.
  The type rank is defined as a variant type with thirteen constructors: Ace, Two, Three, Four, Five, Six, Seven, Eight, Nine, Ten, Jack, Queen, and King.
  The type card is defined as a tuple of rank and suit.
*)
(* 
  Design Choices for Suit, Rank, and Card

  Rationale:
  1. Suit:
     - Rationale: Suits are a fundamental part of a deck of cards and are limited to four distinct values (Hearts, Diamonds, Clubs, Spades). Using a variant type ensures that only valid suits can be represented.
     - Ease of Use: Variant types in OCaml are easy to pattern match, making it straightforward to write functions that operate on suits.
     - Precision of Representation: Using a variant type ensures that only the four valid suits can be represented, eliminating the possibility of invalid suits.

  2. Rank:
     - Rationale: Ranks in a deck of cards range from 2 to 10, plus the face cards (Jack, Queen, King) and Ace. Using a variant type for face cards and an integer for numeric cards provides a clear and precise representation.
     - Ease of Use: Pattern matching on variant types for face cards and using integerS for numeric cards simplifies the implementation of functions that operate on ranks.
     - Precision of Representation: This approach ensures that only valid ranks can be represented, preventing invalid ranks from being used.

  3. Card:
     - Rationale: A card is a combination of a suit and a rank. Using a record type to represent a card allows for a clear and structured representation.
     - Ease of Use: Records in OCaml provide named fields, making it easy to access the suit and rank of a card. This improves code readability and maintainability.
     - Precision of Representation: By using a record type with specific fields for suit and rank, we ensure that each card has exactly one suit and one rank, maintaining the integrity of the card representation.
*)
type suit = Heart | Diamond | Club | Spade;; 
type rank = Ace | Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten | Jack | Queen | King;;
type card = rank * suit;;

(* validSuit : suit -> bool *)
let validSuit s = match s with
  | Heart | Diamond | Club | Spade -> true;;
(* How it works:
  - We match the suit s with the four constructors: Heart, Diamond, Club, and Spade.
  - If the suit is one of the four constructors, we return true.
*)

(* validRank : rank -> bool *)
let validRank r = match r with
  | Ace | Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten | Jack | Queen | King -> true;;
(* How it works:
  - We match the rank r with the thirteen constructors: Ace, Two, Three, Four, Five, Six, Seven, Eight, Nine, Ten, Jack, Queen, and King.
  - If the rank is one of the thirteen constructors, we return true.
*)

(* validCard : card -> bool *)
let validCard card = match card with
  | (r,s) -> validRank r && validSuit s;;
(* How it works:
  - We match the card with the tuple (r,s).
  - We check if the rank r and suit s are valid.
  - If both the rank and suit are valid, we return true.
*)

(* ------------------------------------------------------------------------------------------ *)

(* b (3 marks) *)

(* parseSuit : string -> suit *)
let parseSuit stringSuit = match stringSuit with
  | "H" -> Heart
  | "D" -> Diamond
  | "C" -> Club
  | "S" -> Spade
  | _ -> failwith "Invalid suit";;
(* How it works:
  - We match the stringSuit with the four possible suits: "H", "D", "C", and "S".
  - If the stringSuit is one of the four suits, we return the corresponding suit.
  - If the stringSuit is not one of the four suits, we raise an exception with the message "Invalid suit".
*)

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
(* How it works:
  - We match the stringRank with the thirteen possible ranks: "A", "2", "3", "4", "5", "6", "7", "8", "9", "T", "J", "Q", and "K".
  - If the stringRank is one of the thirteen ranks, we return the corresponding rank.
  - If the stringRank is not one of the thirteen ranks, we raise an exception with the message "Invalid rank".
*)

(* parseCard : string -> card *)
let parseCard stringCard = 
  if String.length stringCard > 2 then failwith "Invalid card"
  else
    let suit = parseSuit (String.sub stringCard 1 1) in
    let rank = parseRank (String.sub stringCard 0 1) in
    (rank,suit);;
(* How it works:
  - We get the suit by calling parseSuit with the second character of the stringCard.
  - We get the rank by calling parseRank with the first character of the stringCard.
  - We return the tuple of rank and suit.
*)

(* ------------------------------------------------------------------------------------------ *)

(* Helper functions :D *)

(* Function to apply a function to each element of a list 
  Parameters:
    f is the function to apply
    lst is the list of elements

  Returns:
    A new list with the function applied to each element
*)
let rec map f lst = 
  match lst with
  | [] -> []
  | h::t -> (f h) :: map f t;;
(* How it works:
  - If the list is empty, we return an empty list.
  - If the list is not empty, we apply the function f to the head of the lisT and recursively call map with f and the tail of the list.
*)

(* Function to get the rank value of a card 
  Parameters:
    r is the rank of the card

  Returns:
    The integer value of the rank
*)
let rankValue r =
  match r with
  | Ace -> 1 | Two -> 2 | Three -> 3 | Four -> 4 | Five -> 5 | Six -> 6 | Seven -> 7
  | Eight -> 8 | Nine -> 9 | Ten -> 10 | Jack -> 11 | Queen -> 12 | King -> 13;;
(* How it works:
  - We match the rank r with the thirteen possible ranks.
  - We return the corresponding integer value of the rank.
*)

(* Function to get the index of the highest card in a list that has a Trump suit 
  Parameters:
    hrank is the highest rank value
    hrankIndex is the index of the highest rank value
    index is the current index
    cardList is the list of cards

  Returns:
    The index of the highest card in the list
*)
let rec cardListHelperT (hrank : int ) (trumpsuit : suit) (isTrumpCard : bool) (hrankIndex : int) (index : int) (cardList : card list) : int = 
  match cardList with
  | [] -> hrankIndex
  | h::t -> 
      let rank, suit = h in
      if suit = trumpsuit then
        if isTrumpCard || (rankValue rank) > hrank then
          cardListHelperT (rankValue rank) trumpsuit true index (index+1) t
        else
          cardListHelperT hrank trumpsuit true hrankIndex (index+1) t
      else if isTrumpCard then
        cardListHelperT hrank trumpsuit true hrankIndex (index+1) t
      else if (rankValue rank) > hrank then
        cardListHelperT (rankValue rank) trumpsuit false index (index+1) t
      else
        cardListHelperT hrank trumpsuit false hrankIndex (index+1) t;;
(* How it works:
  - If the cardList is empty, we return the index of the highest rank value.
  - We get the rank and suit of the head of the cardList.
  - If the suit of the card is the trump suit, we check 
      if the card is a trump card or 
        if the rank is higher than the highest rank value.
  - If the card is a trump card or the rank is higher than the highest rank value, we recursively call cardListHelperT with the new highest rank value, the trump suit, true fOr isTrumpCard, the current index, and the tail of the cardList.
  - If the card is not a trump card, we recursively call cardListHelperT with the current highest rank value, the trump suit, true for isTrumpCard, the highest rank index, the current index, and the tail of the cardList.
  - If the card is not a trump card and the rank is not higher than the highest rank value, we recursively call cardListHelperT with the current highest rank value, the trump suit, true for isTrumpCard, the highest rank index, the current index, and the tail of the cardList.
*)

(* Function to get the index of the highest card in a list 
  Parameters:
    hrank is the highest rank value
    hrankIndex is the index of the highest rank value
    index is the current index
    cardList is the list of cards

  Returns:
    The index of the highest card in the list
*)
let rec cardListHelper (hrank : int ) (hrankIndex : int) (index : int) (cardList : card list) : int = 
  match cardList with
  | [] -> hrankIndex
  | h::t -> 
      let rank, suit = h in
      if (rankValue rank) > hrank 
      then cardListHelper (rankValue rank) index (index+1) t
      else cardListHelper hrank hrankIndex (index+1) t;;
(* How it works:
  - If the cardList is empty, we return the index of the highest rank value.
  - We get the rank and suit of the head of the cardList.
  - If the rank of the card is higher than the highest rank value, we recursively call cardListHelper with the new highest rank value, the current index, and the tail of the cardList.
  - If the rank of the card is not higher than the highest rank value, we recursively call cardListHelper with the current highest rank value, the highest rank index, the current index, and the tail of the cardList.
*)

let winnerStringCard trumpSuit cardList = 
  let parseCardList = map parseCard cardList in
  match trumpSuit with
  | None -> cardListHelper 1 0 0 parseCardList
  | Some suit -> cardListHelperT 1 suit false 0 0 parseCardList;;

(* ------------------------------------------------P------------------------------------------ *)

(* c (4 marks) *)
(* winner : suit option -> card list -> int *)
let winner trumpSuit cardList =
  match trumpSuit with
  | None -> cardListHelper 1 0 0 cardList
  | Some suit -> cardListHelperT 1 suit false 0 0 cardList;;
(* How it works:
  - We match the trumpSuit with the option type.
  - If the trumpSuit is None, we call cardListHelper with the initial highest rank value 1, the initial highest rank index 0, the initial index 0, and the parsed cardList.
  - If the trumpSuit is Some suit, we call cardListHelperT with the initial highest rank value 1, the trump suit, false for isTrumpCard, the initial highest rank index 0, the initial index 0, and the parsed cardList.
*)

(* ------------------------------------------------------------------------------------------ *)

(* TEST CASES *)

(* Test Cases : validSuit *)
validSuit Heart;; (* Output - : bool = true *) 
validSuit Diamond;; (* Output - : bool = true *)
(* validSuit Ace;; (* Output Error: This variant expression is expected to have type suit, There is no constructor Ace within type suit *) *)

(* Test Cases : validCard *)
validCard (Ace,Heart);; (* Output - : bool = true *)
validCard (Jack,Spade);; (* Output - : bool = true *)
(* validCard (2,Club);; (* Output Error: This expression has type int but an expression was expected of type rank *) *)

(* Test Cases : parseSuit *)
parseSuit "H";; (* Output - : suit = Heart *)
parseSuit "D";; (* Output - : suit = Diamond *)
(* parseSuit "X";; (* Output Exception: Failure "Invalid suit". *) *)

(* Test Cases : parseCard *)
parseCard "2H";; (* Output - : card = (Two, Heart) *) 
parseCard "QD";; (* Output - : card = (Queen, Diamond) *)
(* parseCard "10H";; (* Output Exception: Failure "Invalid card". *) *)
(* parseCard "2X";; (* Output Exception: Failure "Invalid suit". *) *)

(* Test Cases : Winner *)
winner (Some Heart) [(Ace,Heart);(Jack,Spade);(Ten,Diamond);(King,Club)];; (* Output - : int = 0 *)
winner (Some Spade) [(Ace,Heart);(King,Heart);(Ten,Diamond);(Queen,Club)];; (* Output - : int = 1 *)
winner (Some Heart) [(Ace,Heart);(Jack,Spade);(Ten,Diamond);(King,Club);(Three,Heart)];; (* Output - : int = 4 *)
winner None [(Ace,Heart);(Jack,Spade);(Ten,Diamond);(King,Club)];; (* Output - : int = 3 *)

