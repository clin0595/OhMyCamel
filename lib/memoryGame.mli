type card = {
  value : int;
  flipped : bool;
  matched : bool;
}

type t

val size_of_grid : int

val init : unit -> t
(** [init ()] returns a new shuffled game state *)

val get_card : int -> int -> t -> card
(** [get_card row col state] returns the card at (row,col) *)

val determine_win : t -> bool
(** [determine_win state] true if all cards are matched *)
