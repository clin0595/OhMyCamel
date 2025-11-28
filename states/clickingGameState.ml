open Raylib
open Game_logic

type state =
  | Menu
  | Ongoing
  | EndGame

type target = {
  point : int;
  location : Vector2.t;
  radius : float;
  mutable life : float;
  mutable clicked : bool;
}

type combo = {
  number : int;
  mutable remaining_time : float;
}

let combo = ref 0
let time = ref 0.
let spawn_timer = ref 0.
let spawn_interval = ref 1.
let life = ref 5
let bg_tex : Texture.t option ref = ref None

let load () =
  let bg_image = load_image "assets/target_game_bg.png" in
  let bg_image_tex = load_texture_from_image bg_image in
  unload_image bg_image;
  bg_tex := Some bg_image_tex

let make_target point radius life =
  { point; location = Vector2.create 0. 0.; radius; life; clicked = false }

let hard_target = make_target 100 30. 1.
let med_target = make_target 50 50. 2.
let easy_target = make_target 20 70. 3.
let current_targets = ref []
let current_state = ref Menu
let point_click = ref (Vector2.create 0. 0.)
let current_combos = ref []

let random_target x y =
  let random_num = Random.int 3 in
  match random_num with
  | 0 -> { easy_target with location = Vector2.create x y }
  | 1 -> { med_target with location = Vector2.create x y }
  | _ -> { hard_target with location = Vector2.create x y }

let random_location () =
  let target_x = float_of_int (200 + Random.int 901) in
  let target_y = float_of_int (200 + Random.int 401) in
  (target_x, target_y)

let rec check_overlap target_lst new_target =
  match target_lst with
  | [] -> false
  | h :: t ->
      if
        check_collision_circles h.location h.radius new_target.location
          new_target.radius
      then true
      else check_overlap t new_target

let rec generate_target () =
  if !spawn_timer >= !spawn_interval then
    let new_target_loc = random_location () in
    let new_target = random_target (fst new_target_loc) (snd new_target_loc) in
    if not (check_overlap !current_targets new_target) then (
      current_targets := new_target :: !current_targets;
      spawn_timer := 0.0)
    else generate_target ()

let rec check_for_collision target_lst =
  match target_lst with
  | [] -> combo := 0
  | h :: t ->
      if
        check_collision_point_circle h.location
          (Raylib.get_mouse_position ())
          h.radius
      then (
        h.life <- 0.;
        h.clicked <- true;
        combo := !combo + 1;
        current_combos :=
          { number = !combo; remaining_time = 1.0 } :: !current_combos)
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
        if t.life <= 0. && not t.clicked then (
          life := !life - 1;
          combo := 0)
        else if t.life <= 0. && t.clicked then
          ClickingGame.add_points t.point !combo;
        t.life > 0.)
      !current_targets

let draw_target t =
  let circle r color =
    draw_circle
      (int_of_float (Vector2.x t.location))
      (int_of_float (Vector2.y t.location))
      r color
  in
  circle t.radius Color.white;
  circle (t.radius -. 5.0) Color.pink;
  draw_ring
    (Vector2.create (Vector2.x t.location) (Vector2.y t.location))
    (t.radius +. (t.life *. 15.0))
    (t.radius -. 6.0 +. (t.life *. 15.0))
    0.0 360.0 48 Color.pink

let process_targets () =
  List.iter
    (fun t ->
      draw_target t;
      t.life <- t.life -. Raylib.get_frame_time ();
      remove_dead_targets ())
    !current_targets

let draw_combos () =
  List.iter
    (fun c ->
      let fading_color =
        Color.create 255 0 136 (int_of_float (c.remaining_time *. 255.))
      in
      draw_text (string_of_int c.number) 1150 60 100 fading_color;
      c.remaining_time <- c.remaining_time -. Raylib.get_frame_time ())
    !current_combos

let remove_faded_combo () =
  current_combos := List.filter (fun c -> c.remaining_time > 0.) !current_combos

let main_menu () =
  draw_text "Game Name Here" 260 200 75 Color.darkgray;
  draw_text "When game begins click on the targets" 260 300 40 Color.darkgray;
  draw_text "to score points" 260 360 40 Color.darkgray;
  draw_text "Press Space to Start" 260 420 40 Color.darkgray;
  if is_key_pressed Key.Space then current_state := Ongoing

let draw_healthbar () =
  let health_color =
    if !life > 3 then Color.green
    else if !life > 1 then Color.yellow
    else Color.red
  in
  draw_rectangle 0 0 (260 * !life) 10 health_color

let game_play () =
  time := !time +. Raylib.get_frame_time ();
  if !time > 5. then (
    if !spawn_interval > 0.5 then spawn_interval := !spawn_interval -. 0.1;
    time := 0.);
  spawn_timer := !spawn_timer +. Raylib.get_frame_time ();
  print_float !spawn_timer;
  draw_texture (Option.get !bg_tex) 0 0 Color.white;
  draw_text
    ("Score: " ^ string_of_int (ClickingGame.get_score ()))
    60 60 50 Color.white;
  draw_healthbar ();
  generate_target ();
  process_targets ();
  process_click ();
  draw_combos ();
  remove_faded_combo ();
  if !life <= 0 then current_state := EndGame

let game_over () =
  let reset_game () =
    current_state := Menu;
    time := 0.;
    spawn_interval := 1.;
    life := 5;
    current_targets := [];
    combo := 0;
    ClickingGame.process_end_game ();
    ClickingGame.reset_score ()
  in
  draw_text "Game Over" 260 300 40 Color.darkgray;
  if is_key_pressed Key.P then reset_game ()

let run_game () =
  if !current_state = Menu then main_menu ();
  if !current_state = Ongoing then game_play ();
  if !current_state = EndGame then game_over ();
  if is_key_pressed Key.P then GameState.set_state PetCare
