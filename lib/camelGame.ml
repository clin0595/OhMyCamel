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

let initial_game_info () =
  {
    camel = { x = 140.; y = 400.; velocity = 0.; on_ground = true };
    score = 0;
    game_over = false;
    obstacles = ref [];
    game = Playing;
  }

let last_spawn_time = ref 0.0
let game_start_time = ref 0.0
let game_paused_time = ref None
let game_duration = 30.0
let gravity = 0.7
let ground_y = 400.0

let make_obstacle width height =
  { x = 1500.0; y = 420.0; width; height; speed = 7.0 }

let camel_jump camel =
  camel.velocity <- camel.velocity +. gravity;
  camel.y <- camel.y +. camel.velocity;

  if camel.y >= ground_y then (
    camel.y <- ground_y;
    camel.velocity <- 0.;
    camel.on_ground <- true)

let move_obstacles obstacles =
  List.iter (fun o -> o.x <- o.x -. o.speed) obstacles

let next_spawn_delay = ref 0.5
let next_spawn_delay = ref 0.5

let spawn_obstacle () =
  let now = Unix.gettimeofday () in
  if now -. !last_spawn_time >= !next_spawn_delay then (
    last_spawn_time := now;
    next_spawn_delay := 1.0 +. Random.float 2.0;
    true)
  else false

let delete_obstacles obstacles =
  List.filter (fun o -> o.x +. o.width > 0.) obstacles

let init_game_timer () =
  game_start_time := Unix.gettimeofday ();
  last_spawn_time := Unix.gettimeofday ()

let get_elapsed_time () =
  match !game_paused_time with
  | Some paused_elapsed -> paused_elapsed
  | None -> Unix.gettimeofday () -. !game_start_time

let get_remaining_time () = max 0.0 (game_duration -. get_elapsed_time ())

let pause_timer () =
  if !game_paused_time = None then
    game_paused_time := Some (Unix.gettimeofday () -. !game_start_time)

let reset_timer () = game_paused_time := None
let game_won () = get_remaining_time () <= 0.0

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
