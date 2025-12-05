(** The type [state] represents the overall state of the game. It can be in one
    of three states: [Menu], [Ongoing], or [EndGame].

    Abstraction function / representation for [state]: AF(Menu) = the game is in
    the main menu. AF(Ongoing) = the game is currently being played. AF(EndGame)
    = the game has concluded. No additional representation invariants beyond the
    finite enumerated variants apply. *)
type state =
  | Menu
  | Ongoing
  | EndGame

(** The type [direction] represents a flick direction or the direction at which
    the sure must flick their mouse. It can be one of four direction: [Left],
    [Right], [Up] or [Down].

    Abstraction function / representation for [direction]: AF(Left) = A mouse
    flick in the left direction. AF(Right) = A mouse flick in the right
    direction. AF(Up) = A mouse flick in the up direction. AF(Down) = A mouse
    flick in the down direction. No additional representation invariants beyond
    the finite enumerated variants apply. *)
type direction =
  | Left
  | Right
  | Up
  | Down

(** The type [click_type] represents a click performed by the user. It can be
    one of two different clicks: [Click] or [Release].

    Abstraction function / representation for [click_type]: AF(Click) = The left
    mouse button is down. AF(Release) = The left mouse button is released. No
    additional representation invariants beyond the finite enumerated variants
    apply. *)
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
(** A single target in the target game.

    Abstraction function: A target centered at [location] with a radius of
    [radius]. The target awards [point] amounts of points when successfully
    clicked or flicked in the correct direction specified by [flick]. The target
    despawns after [life] reaaches 0. When a user successfully clicks a target,
    [clicked] is true.

    Representation invariant:
    - [point] is a finite integer
    - [location] is a [Vector2] with [Vector2.x] and [Vector2.y] within the size
      of the game window
    - [radius] and [life] are finite floats
    - [flick] is a [Direction]
    - [clicked] is true when the user successfully clicks or flicks on the
      target *)

type combo = {
  number : int;
  mutable remaining_time : float;
}
(** A single combo number in the target game.

    Abstraction function: A combo with the number [number] that is drawn on the
    view for a set amount of time determined by [remaining_time]. When
    [remaining_time] hits 0, the combo is removed from view.

    Representation invariant:
    - [number] is a finite integer
    - [remaining_time] is a finite float *)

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
