(**[state] is the current state of the game*)
type state =
  | Menu
  | Ongoing
  | EndGame

(**[direction] is the direction in which a flick target has to be flicked*)
type direction =
  | Left
  | Right
  | Up
  | Down

(**[click_type] is the type of click the user inputs*)
type click_type =
  | Click
  | Release

type target = {
  point : int;
  location : Raylib.Vector2.t;
  radius : float;
  flick : direction option;
  mutable life : float;
  mutable clicked : bool;
}
(**[target] is the target in the game.*)

type combo = {
  number : int;
  mutable remaining_time : float;
}
(**[combo] is the combo in the game that is to be drawn to view.*)

type game_state = {
  mutable score : int;
  mutable combo : int;
  mutable time : float;
  mutable spawn_timer : float;
  mutable spawn_interval : float;
  mutable remaining_lives : int;
  mutable current_targets : target list;
  mutable state : state;
  mutable point_click : Raylib.Vector2.t;
  mutable release_click : Raylib.Vector2.t;
  mutable current_combos : combo list;
}
(**[game_state] is the current state of the game. It contains info on the
   current score, combo count, time till the spawn interval is reduced, time
   till next target spawns, lives, the targets present in the game, the current
   state, the most recent click and point at which the click was released, and
   all present combos.*)

val med_target : target
(**[med_target] is a 50 point target of radius 50 and a life of 3*)

val right_flick : target
(**[right_flick] is a flick target with the flick direction [Right]*)

val detect_flick : float -> direction option
(**[detect_flick] detects the direction the user is flicking*)

val set_click : int -> int -> click_type -> unit
(**[set_click x y click] sets the click at position (x,y) to a new Vector*)

val generate_target : unit -> unit
(**[generate_target] creates a random target*)

val process_targets : float -> unit
(**[process_targets] updates all active targets by subtracting some amount of
   life every frame*)

val check_success_targets : target list -> direction option -> unit
(**[check_success_targets target_lst flick] checks if a target has been
   successfully hit*)

val remove_dead_targets : unit -> unit
(**[remove_dead_targets] removes all active targets with life less than or equal
   to 0*)

val get_current_combos : unit -> combo list
(**[get_current_combos] is the list of all active combos*)

val remove_faded_combo : unit -> unit
(**[remove_faded_combo] removes all active combo with [remaining_time] less than
   or equal to 0*)

val process_combos : float -> unit
(**[process_combo frame_time] updates all active combos by subtracting some
   amount of remaining time every frame*)

val get_score : unit -> int
(**[get_score] is the player's current score*)

val get_combo : unit -> int
(**[get_combo] is the player's current combo*)

val get_remaining_lives : unit -> int
(**[get_remaining_lives] is the player's amount of lives left*)

val get_current_targets : unit -> target list
(**[get_current_targets] is the list of all active targets*)

val get_state : unit -> state
(**[get_state] is the current state of the game*)

val set_state : state -> unit
(**[set_state state] sets the current state of the game to state*)

val adjust_spawn_time : float -> unit
(**[adjust_spawn_time] decreased the interval between each target spawn*)

val get_spawn_interval : unit -> float
(**[get_spawn_interval] is the interval between each target spawn*)

val calculate_earnings : unit -> int
(**[calculate_earnings] is the amount the player earned*)

val reset_game : unit -> unit
(**[reset_game] resets the game*)

val direction_to_string : direction option -> string
(**[direction_to_string direction] returns string representation of [direction]*)

val set_spawn_interval : float -> unit
(**[set_spawn_interval interval] sets the target spawn interval to [interval].
   For use in testing.*)

val add_target : target -> unit
(**[add_target t] adds target [t] onto list of active targets. Used for testing.*)
