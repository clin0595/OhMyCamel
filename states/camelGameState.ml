open Raylib
open Game_logic

(** [load] loads required images *)
let load () = ()

(** [draw_background ()] draws the background for the camel game *)
let draw_background () =
  draw_rectangle 0 0 1300 800 Color.blue;
  draw_rectangle 0 450 1300 350 Color.brown

let draw_camel (camel : CamelGame.camel_state) =
  (* Draw camel as a rectangle *)
  draw_rectangle (int_of_float camel.x) (int_of_float camel.y) 50 30 Color.black

(** [draw_obstacle] draws an obstacle on the screen *)
let draw_obstacle (obstacle : CamelGame.obstacle) =
  draw_rectangle (int_of_float obstacle.x) (int_of_float obstacle.y)
    (int_of_float obstacle.width)
    (int_of_float obstacle.height)
    Color.green

(** [camel_game_run ()] runs the camel game, updating the game state accordingly
*)
let camel_game_info = ref (CamelGame.initial_game_info ())

(** [camel_game_run ()] runs the camel game, updating the game state accordingly
*)
let camel_game_run () =
  draw_background ();
  (* draw camel *)
  draw_camel !camel_game_info.camel;

  (* jump input: set velocity when pressing space *)
  if is_key_pressed Key.Space && !camel_game_info.camel.on_ground then (
    let c = !camel_game_info.camel in
    c.velocity <- -15.0;
    c.on_ground <- false);

  (* update camel physics *)
  CamelGame.camel_jump !camel_game_info.camel;

  (* spawn new obstacle if spawn timer elapsed *)
  let obs_list = !(!camel_game_info.obstacles) in
  if CamelGame.move_obstacle () then
    !camel_game_info.obstacles := CamelGame.make_obstacle 40.0 50.0 :: obs_list;

  (* move and clean up obstacles *)
  let current_obstacles = !(!camel_game_info.obstacles) in
  CamelGame.move_obstacles current_obstacles;
  let remaining = CamelGame.delete_obstacles current_obstacles in
  !camel_game_info.obstacles := remaining;

  (* draw obstacles *)
  List.iter draw_obstacle !(!camel_game_info.obstacles);

  if is_key_pressed Key.H then GameState.set_state Home
