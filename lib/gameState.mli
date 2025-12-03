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
val set_state : t -> unit
