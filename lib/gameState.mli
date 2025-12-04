type t =
  | Home
  | NumberGame
  | TargetGame
  | Shop
  | Inventory
  | PetCare
  | GameOver
  | CamelGame
  | MatchingGame

val get_state : unit -> t
(**[get_state] returns the current game state*)

val set_state : t -> unit
(**[set_state new_state] sets the current game state to [state]*)
