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

let current_state = ref Home
let get_state () = !current_state
let set_state new_state = current_state := new_state
