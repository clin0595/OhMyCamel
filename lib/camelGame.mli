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

type game_info = {
  camel : camel_state;
  mutable score : int;
  mutable game_over : bool;
  obstacles : obstacle list ref;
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
