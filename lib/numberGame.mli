type game_info = {
  correct_number : int;
  mutable attempts_remaining : int;
}
(**[result] represents the result after each user guess. Correct includes the
   number of coins the game rewards the player. Incorrect includes the number of
   tries left remaining. Game_over includes the correct number chosen by the
   computer.*)
type result =
  | Correct of int
  | Incorrect of int
  | Game_over of int

(* val number : int (** [number] is the random generated number that the
   computer chooses. It ranges from [0...9]*) *)

val initial_game_info : unit -> game_info
val guess_logic : game_info -> int -> result
