open Game_logic

val run_inventory : Pet_state.MyCamel.t ref -> int ref -> string ref -> unit
(**[run_inventory] runs the inventory state, allowing the player to view and use
   items in their inventory *)
