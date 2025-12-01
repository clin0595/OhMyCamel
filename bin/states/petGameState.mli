open Game_logic

val pet_game_run : Camel.pet ref -> int ref -> int ref -> string ref -> unit
(** [pet_game_run pet day actions_remaining pet_message] runs the pet simulator,
    adding all the action instructions the user could do for the camel*)

val state_of_game :
  (Pet_state.MyCamel.pet_action -> unit) -> string ref -> string ref -> unit
(** [stats_of_key message] updates the state of the game depending on the key
    pressed*)
