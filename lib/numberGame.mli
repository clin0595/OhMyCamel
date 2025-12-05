type game_info = {
  correct_number : int;
  mutable attempts_remaining : int;
}
(** The type [game_info] encapsulates the entire state of the number guessing
    game, including the correct number to be guessed and the number of attempts
    remaining.

    Abstraction function: an number-guessing game where the hidden correct
    answer is [correct_number] (in 0..9) and the player has [attempts_remaining]
    guesses left.

    Representation invariant:
    - [correct_number] is an integer in the valid range (0..9).
    - [attempts_remaining] is an integer between 0 and the initial max attempts
      (0..3 inclusive). *)

type result =
  | Correct of int
  | Incorrect of int
  | Game_over of int
      (** The type [result] represents the outcome of a player's guess in the
          number guessing game. It can be one of three variants: Correct (with
          the number of attempts taken), Incorrect (with the number of attempts
          remaining), or Game_over (with the correct number).

          Abstraction function:
          - [Correct n] represents that the guess was correct and the game
            awards `n` coins.
          - [Incorrect r] represents that the guess was wrong and [r] attempts
            remain.
          - [Game_over c] represents that the game has ended and the correct
            number is [c].

          Representation invariant:
          - All contained integers are finite (attempts remaining are >= 0,
            correct numbers in 0..9). *)

val initial_game_info : unit -> game_info
(** [initial_game_info ()] returns the initial state of the number guessing game
*)

val guess_logic : game_info -> int -> result
(** [guess_logic game_info guess] takes in the current [game_info] and the
    player's [guess], returning a [result] based on whether the guess is
    correct, incorrect, or if the game is over. It also updates the
    [attempts_remaining] in [game_info] accordingly. *)
