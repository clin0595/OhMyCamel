type camel_state = {
  x : float;
  mutable y : float;
  mutable velocity : float;
  mutable on_ground : bool;
}
(** [camel_state] represents the state of the camel in the game, including its
    position, velocity, and whether it is on the ground. *)

type obstacle = {
  mutable x : float;
  y : float;
  mutable width : float;
  mutable height : float;
  mutable speed : float;
}

(** [game_state] represents the current state of the game. Can be Playing,
    GameOver, or Won. *)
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
(** [game_info] represents the overall state of the camel game, including the
    camel, score, game status, and obstacles. *)

(** [initial_game_info ()] initializes the game state for the camel game. *)
let initial_game_info () =
  {
    camel = { x = 140.; y = 430.; velocity = 0.; on_ground = true };
    score = 0;
    game_over = false;
    obstacles = ref [];
    game = Playing;
  }

(** [last_spawn_time] keeps track of the last time an obstacle was spawned *)
let last_spawn_time = ref 0.0

(** [game_start_time] keeps track of when the game started *)
let game_start_time = ref 0.0

(** [game_paused_time] tracks the elapsed time when game is paused (None =
    running) *)
let game_paused_time = ref None

(** [game_duration] is the total duration of the game in seconds *)
let game_duration = 30.0

(** [gravity] represents the gravitational force applied to the camel *)
let gravity = 0.7

(** [ground_y] represents the y-coordinate of the ground *)
let ground_y = 450.0

(** [make_obstacle width height] creates a new obstacle with the given width and
    height at the starting x position. *)
let make_obstacle width height =
  { x = 1500.0; y = ground_y; width; height; speed = 7.0 }

(** [camel_jump camel] makes the camel jump if it is on the ground *)
let camel_jump camel =
  camel.velocity <- camel.velocity +. gravity;
  camel.y <- camel.y +. camel.velocity;

  if camel.y >= ground_y then (
    camel.y <- ground_y;
    camel.velocity <- 0.;
    camel.on_ground <- true)

(** [move_obstacles obstacles] moves all obstacles to the left by their speed *)
let move_obstacles obstacles =
  List.iter (fun o -> o.x <- o.x -. o.speed) obstacles

(** [next_spawn_delay] tracks the next spawn delay (random between 1.0 and 4.0
    seconds) *)
let next_spawn_delay = ref 0.5

let move_obstacle () =
  let now = Unix.gettimeofday () in
  if now -. !last_spawn_time >= !next_spawn_delay then (
    last_spawn_time := now;
    (* Pick a new random delay between 1.0 and 4.0 seconds *)
    next_spawn_delay := 1.0 +. Random.float 2.0;
    true)
  else false

(**[delete_obstacles] removes obstacles that have moved off the screen *)
let delete_obstacles obstacles =
  List.filter (fun o -> o.x +. o.width > 0.) obstacles

(** [init_game_timer ()] initializes the game timer *)
let init_game_timer () =
  game_start_time := Unix.gettimeofday ();
  last_spawn_time := Unix.gettimeofday ()

(** [get_elapsed_time ()] returns the elapsed time in seconds *)
let get_elapsed_time () =
  match !game_paused_time with
  | Some paused_elapsed -> paused_elapsed
  | None -> Unix.gettimeofday () -. !game_start_time

(** [get_remaining_time ()] returns the remaining time in seconds *)
let get_remaining_time () = max 0.0 (game_duration -. get_elapsed_time ())

(** [pause_timer ()] freezes the timer at its current elapsed time *)
let pause_timer () =
  if !game_paused_time = None then
    game_paused_time := Some (Unix.gettimeofday () -. !game_start_time)

(** [reset_timer ()] resets the timer for a new game *)
let reset_timer () = game_paused_time := None

(** [get_coins_earned ()] returns the coins earned based on elapsed time *)
let get_coins_earned () = int_of_float (get_elapsed_time ())

(** [game_won ()] returns true if the timer has reached zero *)
let game_won () = get_remaining_time () <= 0.0

(**[check_collision] checks if the camel has collided with any obstacles *)
let check_collision (camel : camel_state) (obstacles : obstacle list) : bool =
  let camel_left = camel.x
  and camel_top = camel.y
  and camel_right = camel.x +. 50.0
  and camel_bottom = camel.y +. 30.0 in

  List.exists
    (fun o ->
      let o_left = o.x
      and o_top = o.y
      and o_right = o.x +. o.width
      and o_bottom = o.y +. o.height in

      not
        (camel_right < o_left || camel_left > o_right || camel_bottom < o_top
       || camel_top > o_bottom))
    obstacles
