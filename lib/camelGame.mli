type camel_state = {
  x : float;
  mutable y : float;
  mutable velocity : float;
  mutable on_ground : bool;
}
(** The type [camel_state] represents the state of the camel in the game. It
    includes the camel's position (x, y), its vertical velocity, and whether it
    is currently on the ground. *)

type obstacle = {
  mutable x : float;
  y : float;
  mutable width : float;
  mutable height : float;
  mutable speed : float;
}
(** The type [obstacle] represents an obstacle in the game. It includes the
    obstacle's position (x, y), its dimensions (width, height), and its speed of
    movement. *)

type game_state =
  | Playing
  | GameOver
  | Won
      (** The type [game_state] represents the overall state of the game. It can
          be in one of three states: Playing, GameOver, or Won. *)

type game_info = {
  camel : camel_state;
  mutable score : int;
  mutable game_over : bool;
  obstacles : obstacle list ref;
  game : game_state;
}
(** The type [game_info] encapsulates the entire state of the camel game,
    including the camel's state, the current score, whether the game is over,
    the list of obstacles, and the overall game state. *)

val camel_jump : camel_state -> unit
(** [camel_jump camel] makes the camel jump if it is on the ground *)

val initial_game_info : unit -> game_info
(** [initial_game_info ()] returns the initial state of the camel game *)

val make_obstacle : float -> float -> obstacle
(** [make_obstacle width height] creates a new obstacle *)

val spawn_obstacle : unit -> bool
(** [spawn_obstacle ()] checks if enough time has passed to spawn a new
    obstacle, returns true if a spawn should occur *)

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

val game_won : unit -> bool
(** [game_won ()] returns true if the timer has reached zero *)

val check_collision : camel_state -> obstacle list -> bool
(** [check_collision camel obstacles] checks if the camel has collided with any
    obstacles in [obstacles] *)
