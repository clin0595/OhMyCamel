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

(**[current_state] is the current game state*)
let current_state = ref Home

let get_state () = !current_state
let set_state new_state = current_state := new_state
