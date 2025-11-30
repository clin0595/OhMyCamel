type state =
  | Menu
  | Ongoing
  | EndGame

type direction =
  | Left
  | Right
  | Up
  | Down

type target = {
  point : int;
  location : Raylib.Vector2.t;
  radius : float;
  flick : direction option;
  mutable life : float;
  mutable clicked : bool;
}

type combo = {
  number : int;
  mutable remaining_time : float;
}

type click_type =
  | Click
  | Release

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

val flick_threshold : float
val med_target : target
val right_flick : target
val set_click : click_type -> unit
val detect_flick : unit -> direction option
val check_success_targets : target list -> direction option -> unit
val add_points : int -> int -> unit
val calculate_earnings : unit -> int
val get_score : unit -> int
val get_remaining_lives : unit -> int
val get_current_targets : unit -> target list
val remove_dead_targets : unit -> unit
val get_state : unit -> state
val set_state : state -> unit
val get_current_combos : unit -> combo list
val generate_target : unit -> unit
val process_targets : unit -> unit
val remove_faded_combo : unit -> unit
val adjust_spawn_time : unit -> unit
val reset_game : unit -> unit
