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

val flip : int * int -> t -> t * bool option
(** [flip (row,col) state] reveals the card at row and column. Returns
    (new_state, match_result) where match_result is, None : this was the first
    pick (waiting for second), Some true : two cards flipped and they match,
    Some false : two cards flipped and they don't match *)

val hide : t -> t
(** [hide state] hides any revealed but unmatched cards *)

val reset : unit -> t
(** [reset state] returns a fresh shuffled state (same as init) *)
