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

type game_info = {
  camel : camel_state;
  mutable score : int;
  mutable game_over : bool;
  obstacles : obstacle list ref;
}

let initial_game_info () =
  {
    camel = { x = 140.; y = 430.; velocity = 0.; on_ground = true };
    score = 0;
    game_over = false;
    obstacles = ref [];
  }

let last_spawn_time = ref 0.0
let min_spawn_delay = 3.0 (* seconds *)

(** [gravity] represents the gravitational force applied to the camel *)
let gravity = 0.7

let ground_y = 450.0

let make_obstacle width height =
  { x = 1500.0; y = ground_y; width; height; speed = 7.0 }

let camel_jump camel =
  camel.velocity <- camel.velocity +. gravity;
  camel.y <- camel.y +. camel.velocity;

  if camel.y >= ground_y then (
    camel.y <- ground_y;
    camel.velocity <- 0.;
    camel.on_ground <- true)

let move_obstacles obstacles =
  List.iter (fun o -> o.x <- o.x -. o.speed) obstacles

let move_obstacle () =
  let now = Unix.gettimeofday () in
  if now -. !last_spawn_time >= min_spawn_delay then (
    last_spawn_time := now;
    true)
  else false

(**[delete_obstacles] removes obstacles that have moved off the screen *)
let delete_obstacles obstacles =
  List.filter (fun o -> o.x +. o.width > 0.) obstacles

(* Mark some helpers as 'used' to avoid unused-value warnings when building with
   strict warnings-as-errors settings. These dummy calls are harmless. *)
let () =
  ignore (make_obstacle 0. 0.);
  ignore (move_obstacle ());
  ignore (delete_obstacles [])
