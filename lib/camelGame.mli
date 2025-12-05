type camel_state = {
  x : float;
  mutable y : float;
  mutable velocity : float;
  mutable on_ground : bool;
}
(** The type [camel_state] represents the state of the camel in the game.
    Includes the camel's horizontal position [x], vertical position [y], the
    current vertical [velocity], and whether the camel is [on_ground].

    Abstraction function: a camel whose screen coordinates are (x,y), moving
    vertically with [velocity], and which is considered on the ground iff
    [on_ground] is true.

    Representation invariant:
    - [x], [y], and [velocity] are finite floats.
    - [on_ground] is true exactly when [y] equals the game's ground Y coordinate
      (example: 400.0) or when the camel is on the ground. *)

type obstacle = {
  mutable x : float;
  y : float;
  mutable width : float;
  mutable height : float;
  mutable speed : float;
}
(** The type [obstacle] represents an obstacle in the game.

    Abstraction function: an on-screen obstacle whose top-left position is
    (x,y), with size (width,height) and that moves left at [speed] pixels per
    update.

    Representation invariant:
    - [width] and [height] are non-negative floats.
    - [speed] is a non-negative finite float.
    - [x] and [y] are finite floats. *)

type game_state =
  | Playing
  | GameOver
  | Won
      (** The type [game_state] represents the overall state of the game. It can
          be in one of three states: Playing, GameOver, or Won. *)

(** Abstraction function / representation for [game_state]: AF(Playing) = the
    game is actively running. AF(GameOver) = the player has lost. AF(Won) = the
    player has won (timer expired with success). No additional representation
    invariants beyond the finite enumerated variants apply. *)

type game_info = {
  camel : camel_state;
  mutable score : int;
  mutable game_over : bool;
  obstacles : obstacle list ref;
  game : game_state;
}
(** The type [game_info] encapsulates the entire state of the camel game.

    Abstraction function: the full game state consisting of the camel's physical
    state, an integer score, a flag indicating whether the game is over, the
    current list of obstacles, and the abstract [game] state.

    Representation invariant:
    - [score] is a non-negative integer.
    - [obstacles] is a reference to a list of obstacles.
    - [camel] represents the camel's state, which satisfies camel_state's rep
      invariant.
    - [game_over] is consistent with [game]: when [game] is GameOver then
      [game_over] should be true; otherwise [game_over] is false. *)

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
