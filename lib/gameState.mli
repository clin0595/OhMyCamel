type t =
  | Home
  | NumberGame
  | ClickingGame
  | Shop
  | PetCare
  | GameOver

val get_state : unit -> t
val set_state : t -> unit
