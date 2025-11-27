type camel_state = {
  x : float;
  mutable y : float;
  mutable velocity : float;
  mutable on_ground : bool;
}

type obstacle = {
  mutable x : float;
  y : float;
  mutable width : float;
  mutable height : float;
  mutable speed : float;
}

type game_state =
  | Playing
  | GameOver
  | Won

type game_info = {
  camel : camel_state;
  mutable score : int;
  mutable game_over : bool;
  obstacles : obstacle list ref;
  game : game_state;
}

val camel_jump : camel_state -> unit
(** [camel_jump camel] makes the camel jump if it is on the ground *)

val initial_game_info : unit -> game_info
(** [initial_game_info ()] returns the initial state of the camel game *)

val make_obstacle : float -> float -> obstacle
(** [make_obstacle width height] creates a new obstacle *)

val move_obstacle : unit -> bool
(** [move_obstacle ()] checks if enough time has passed to spawn a new obstacle,
    returns true if a spawn should occur *)

val move_obstacles : obstacle list -> unit
(** [move_obstacles obstacles] moves each obstacle in [obstacles] to the left by
    its speed *)

val delete_obstacles : obstacle list -> obstacle list
(** [delete_obstacles obstacles] removes obstacles that have moved off the
    screen *)

val init_game_timer : unit -> unit
(** [init_game_timer ()] initializes the game timer at the start of the game *)

val get_remaining_time : unit -> float
(** [get_remaining_time ()] returns the remaining time in seconds *)

val pause_timer : unit -> unit
(** [pause_timer ()] freezes the timer at its current elapsed time *)

val reset_timer : unit -> unit
(** [reset_timer ()] resets the timer for a new game *)

val get_coins_earned : unit -> int
(** [get_coins_earned ()] returns the coins earned based on elapsed time *)

val game_won : unit -> bool
(** [game_won ()] returns true if the timer has reached zero *)

val check_collision : camel_state -> obstacle list -> bool
(** [check_collision camel obstacles] checks if the camel has collided with any
    obstacles in [obstacles] *)
