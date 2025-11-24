open Raylib
open Game_logic

type state =
  | Menu
  | Ongoing
  | EndGame

type target = {
  (* point : int; *)
  location : Vector2.t;
  radius : float;
  mutable life : float;
  mutable clicked : bool;
}

let time = ref 0.
let spawn_timer = ref 0.
let spawn_interval = ref 1.
let life = ref 5

let hard_target =
  { location = Vector2.create 0. 0.; radius = 30.; life = 2.; clicked = false }

let med_target =
  { location = Vector2.create 0. 0.; radius = 50.; life = 3.; clicked = false }

let easy_target =
  { location = Vector2.create 0. 0.; radius = 70.; life = 4.; clicked = false }

let current_targets = ref []
let current_state = ref Menu
let point_click = ref (Vector2.create 0. 0.)

let random_target x y =
  let random_num = Random.int 3 in
  match random_num with
  | 0 -> { easy_target with location = Vector2.create x y }
  | 1 -> { med_target with location = Vector2.create x y }
  | _ -> { hard_target with location = Vector2.create x y }

let generate_target () =
  if !spawn_timer >= !spawn_interval then (
    let target_x = float_of_int (200 + Random.int 901) in
    let target_y = float_of_int (200 + Random.int 401) in

    let new_target = random_target target_x target_y in
    current_targets := new_target :: !current_targets;
    spawn_timer := 0.0)

let rec check_for_collision target_lst =
  match target_lst with
  | [] -> ()
  | h :: t ->
      if
        check_collision_point_circle h.location
          (Raylib.get_mouse_position ())
          h.radius
      then (
        h.life <- 0.;
        h.clicked <- true)
      else check_for_collision t

let process_click () =
  if is_mouse_button_pressed MouseButton.Left then
    if !current_state = Ongoing then (
      point_click :=
        Vector2.create
          (float_of_int (get_mouse_x ()))
          (float_of_int (get_mouse_y ()));
      check_for_collision !current_targets)

let remove_dead_targets () =
  current_targets :=
    List.filter
      (fun t ->
        if t.life <= 0. && not t.clicked then life := !life - 1;
        t.life > 0.)
      !current_targets

let process_targets () =
  List.iter
    (fun t ->
      draw_circle
        (int_of_float (Vector2.x t.location))
        (int_of_float (Vector2.y t.location))
        t.radius Color.pink;
      t.life <- t.life -. Raylib.get_frame_time ();
      remove_dead_targets ())
    !current_targets

let main_menu () =
  draw_text "Game Name Here" 260 200 75 Color.darkgray;
  draw_text "When game begins click on the targets" 260 300 40 Color.darkgray;
  draw_text "to score points" 260 360 40 Color.darkgray;
  draw_text "Press Space to Start" 260 420 40 Color.darkgray;
  if is_key_pressed Key.Space then current_state := Ongoing

let game_play () =
  time := !time +. Raylib.get_frame_time ();
  if !time > 5. then (
    if !spawn_interval > 0.5 then spawn_interval := !spawn_interval -. 0.1;
    time := 0.);
  spawn_timer := !spawn_timer +. Raylib.get_frame_time ();
  print_float !spawn_timer;
  generate_target ();
  process_targets ();
  process_click ();
  if !life <= 0 then current_state := EndGame

let game_over () =
  let reset_game () =
    current_state := Menu;
    time := 0.;
    spawn_interval := 1.;
    life := 5;
    current_targets := []
  in
  draw_text "Game Over" 260 300 40 Color.darkgray;
  if is_key_pressed Key.H then reset_game ()

let run_game () =
  if !current_state = Menu then main_menu ();
  if !current_state = Ongoing then game_play ();
  if !current_state = EndGame then game_over ();
  if is_key_pressed Key.H then GameState.set_state Home
