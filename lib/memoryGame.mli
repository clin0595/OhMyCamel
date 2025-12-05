type card = {
  value : int;
  flipped : bool;
  matched : bool;
}
(** A single card in the memory-matching game.

    Abstraction function: A [card] represents one tile on the game board.
    - [value] is the card’s pair identifier.
    - [flipped] indicates whether the card is revealed to the player.
    - [matched] indicates whether the card's matching pair was found and
      revealed.

    Representation invariant:
    - [value] is a nonnegative integer representing the card’s identity. Cards
      with equal values form a matching pair.
    - If [matched = true], then [flipped = true]. (A card that has been
      permanently matched must always be face-up.)
    - If [matched = false], the card may be either flipped or unflipped. *)

type t

val attempts : int ref
(** [attempts] is the number of attempts made *)

val size_of_grid : int
(** [size_of_grid] is the size of the grid *)

val reward_given : bool ref
(** [reward_given] is a boolean of whether the reward is given to the player or
    not *)

val init : unit -> t
(** [init ()] returns a new shuffled game state *)

val get_card : int -> int -> t -> card
(** [get_card row col state] returns the card at (row,col) *)

val get_attempts : unit -> int
(** [get_attempts ()] returns the number of attempts made, where flipping two
    cards is one attempt *)

val determine_win : t -> bool
(** [determine_win state] true if all cards are matched *)

val determine_coins : unit -> int
(** [determine_coins ()] return the numbe rof coins the player won depending on
    the attempts made *)

val flip : int * int -> t -> t * bool option
(** [flip (row,col) state] reveals the card at row and column. Returns
    (new_state, match_result) where match_result is, None : this was the first
    pick (waiting for second), Some true : two cards flipped and they match,
    Some false : two cards flipped and they don't match *)

val hide : t -> t
(** [hide state] hides any revealed but unmatched cards *)

val reset : unit -> t
(** [reset state] returns a fresh shuffled state (same as init) *)
