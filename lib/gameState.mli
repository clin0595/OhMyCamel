type t =
  | Home
  | NumberGame
  | ClickingGame
  | Shop
  | PetCare
  | GameOver
  | CamelGame

val get_state : unit -> t
val set_state : t -> unit
