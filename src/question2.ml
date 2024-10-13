(** CW2, QUESTION 2 **)

(* a (3 marks) *)

(* Provide definitions below! Remember to include comments to justify your solutions. *)
type suit = Heart | Diamond | Club | Spade;;
type card = 
  | Ace of suit 
  | One of suit 
  | Two of suit 
  | Three of suit 
  | Four of suit 
  | Five of suit 
  | Six of suit 
  | Seven of suit 
  | Eight of suit 
  | Nine of suit 
  | Ten of suit 
  | Jack of suit 
  | Queen of suit 
  | King of suit;;

(* validSuit : suit -> bool *)
let validSuit s = match s with
  | Heart | Diamond | Club | Spade -> true;;

(* validCard : card -> bool *)
let validCard card = match card with
  | Ace s | One s | Two s | Three s | Four s | Five s | Six s | Seven s | Eight s | Nine s | Ten s | Jack s | Queen s | King s -> validSuit s;;

(* b (3 marks) *)

(* parseSuit : string -> suit *)
let parseSuit stringSuit = match stringSuit with
  | "H" -> Heart
  | "D" -> Diamond
  | "C" -> Club
  | "S" -> Spade
  | _ -> failwith "Invalid suit";;

(* parseCard : string -> card *)
let parseCard stringCard = 
  let suit = parseSuit (String.sub stringCard 1 1) in
    let value = int_of_string (String.sub stringCard 0 1) in
      match value with
      | 1 -> One suit
      | 2 -> Two suit
      | 3 -> Three suit
      | 4 -> Four suit
      | 5 -> Five suit
      | 6 -> Six suit
      | 7 -> Seven suit
      | 8 -> Eight suit
      | 9 -> Nine suit
      | 10 -> Ten suit
      | 11 -> Jack suit
      | 12 -> Queen suit
      | 13 -> King suit
      | _ -> failwith "Invalid card";;

(* c (4 marks) *)

(* winner : suit option -> card list -> int *)

(* c (4 marks) *)

(* winner : suit option -> card list -> int *)
let winner = failwith "Not implemented"
