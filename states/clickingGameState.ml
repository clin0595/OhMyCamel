open Raylib
open Game_logic

type state =
  | Menu
  | Ongoing
  | EndGame

type direction =
  | Left
  | Right
  | Up
  | Down

type target = {
  point : int;
  location : Vector2.t;
  radius : float;
  flick : direction option;
  mutable life : float;
  mutable clicked : bool;
}

type combo = {
  number : int;
  mutable remaining_time : float;
}

let flick_threshold = 2500.0
let combo = ref 0
let time = ref 0.
let spawn_timer = ref 0.
let spawn_interval = ref 1.
let life = ref 5
let bg_tex : Texture.t option ref = ref None
let up_arrow_tex : Texture.t option ref = ref None
let down_arrow_tex : Texture.t option ref = ref None
let right_arrow_tex : Texture.t option ref = ref None
let left_arrow_tex : Texture.t option ref = ref None

let load_helper image_path bind =
  let image = load_image image_path in
  let tex = load_texture_from_image image in

  unload_image image;
  bind := Some tex

let load () =
  load_helper "assets/target_game/target_game_bg.png" bg_tex;

  load_helper "assets/target_game/up_arrow.png" up_arrow_tex;
  load_helper "assets/target_game/down_arrow.png" down_arrow_tex;
  load_helper "assets/target_game/left_arrow.png" left_arrow_tex;
  load_helper "assets/target_game/right_arrow.png" right_arrow_tex

let make_flick_target direction =
  {
    point = 100;
    location = Vector2.create 0. 0.;
    radius = 50.;
    flick = Some direction;
    life = 10.;
    clicked = false;
  }

let make_click_target point radius life =
  {
    point;
    location = Vector2.create 0. 0.;
    radius;
    flick = None;
    life;
    clicked = false;
  }

let hard_target = make_click_target 100 30. 2.
let med_target = make_click_target 50 50. 3.
let easy_target = make_click_target 20 70. 4.
let left_flick = make_flick_target Left
let right_flick = make_flick_target Right
let up_flick = make_flick_target Up
let down_flick = make_flick_target Down
let current_targets = ref []
let current_state = ref Menu
let point_click = ref (Vector2.create 0. 0.)
let release_click = ref (Vector2.create 0. 0.)
let current_combos = ref []

let random_target x y =
  let random_click_target () =
    let random_target = Random.int 3 in
    match random_target with
    | 0 -> { easy_target with location = Vector2.create x y }
    | 1 -> { med_target with location = Vector2.create x y }
    | _ -> { hard_target with location = Vector2.create x y }
  in
  let random_flick_target () =
    let random_target = Random.int 4 in
    match random_target with
    | 0 -> { down_flick with location = Vector2.create x y }
    | 1 -> { up_flick with location = Vector2.create x y }
    | 2 -> { right_flick with location = Vector2.create x y }
    | _ -> { left_flick with location = Vector2.create x y }
  in
  let target_type = Random.int 3 in
  match target_type with
  | 0 -> random_click_target ()
  | 1 -> random_click_target ()
  | _ -> random_flick_target ()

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

let detect_flick () =
  let dx = Vector2.x !release_click -. Vector2.x !point_click in
  let dy = Vector2.y !release_click -. Vector2.y !point_click in
  print_endline
    ("click "
    ^ string_of_float (Vector2.x !point_click)
    ^ ", "
    ^ string_of_float (Vector2.y !point_click));
  print_endline
    ("release "
    ^ string_of_float (Vector2.x !release_click)
    ^ ", "
    ^ string_of_float (Vector2.y !release_click));
  print_endline ("dx" ^ string_of_float dx);
  print_endline ("dy" ^ string_of_float dy);
  if abs_float dx > 20. || abs_float dy > 20. then (
    let dist = sqrt ((dx *. dx) +. (dy *. dy)) in
    let dt = Raylib.get_frame_time () in
    let speed = dist /. dt in
    print_endline ("speed" ^ string_of_float speed);
    if dt = 0. then None
    else if speed > flick_threshold then
      let x_flick = if dx > 0. then Some Right else Some Left in
      let y_flick = if dy > 0. then Some Down else Some Up in
      if abs_float dx > abs_float dy then x_flick else y_flick
    else None)
  else None

let rec check_success_targets target_lst flick =
  match target_lst with
  | [] -> combo := 0
  | h :: t ->
      if check_collision_point_circle h.location !point_click h.radius then
        if h.flick = flick || h.flick = None then (
          h.life <- 0.;
          h.clicked <- true;
          combo := !combo + 1;
          current_combos :=
            { number = !combo; remaining_time = 1.0 } :: !current_combos)
        else combo := 0
      else check_success_targets t flick

let print_flick = function
  | Some Left -> print_endline "left"
  | Some Right -> print_endline "right"
  | Some Up -> print_endline "up"
  | Some Down -> print_endline "dwn"
  | _ -> print_endline "none"

let process_click () =
  let set_click click =
    if !current_state = Ongoing then
      click :=
        Vector2.create
          (float_of_int (get_mouse_x ()))
          (float_of_int (get_mouse_y ()))
  in
  if is_mouse_button_pressed MouseButton.Left then set_click point_click;
  if is_mouse_button_down MouseButton.Left then set_click release_click;
  if Raylib.is_mouse_button_released MouseButton.Left then (
    let flick = detect_flick () in
    print_flick flick;
    check_success_targets !current_targets flick)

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

let draw_arrow direction x y =
  let draw_arrow tex = draw_texture (Option.get !tex) x y Color.white in
  match direction with
  | Up -> draw_arrow up_arrow_tex
  | Down -> draw_arrow down_arrow_tex
  | Left -> draw_arrow left_arrow_tex
  | Right -> draw_arrow right_arrow_tex

let draw_target t =
  let circle r color =
    draw_circle
      (int_of_float (Vector2.x t.location))
      (int_of_float (Vector2.y t.location))
      r color
  in
  let base_target color =
    circle t.radius Color.white;
    circle (t.radius -. 5.0) color;
    draw_ring
      (Vector2.create (Vector2.x t.location) (Vector2.y t.location))
      (t.radius +. (t.life *. 15.0))
      (t.radius -. 6.0 +. (t.life *. 15.0))
      0.0 360.0 48 color
  in
  match t.flick with
  | None -> base_target Color.pink
  | Some d ->
      base_target Color.blue;
      draw_arrow d
        (int_of_float (Vector2.x t.location -. t.radius))
        (int_of_float (Vector2.y t.location -. t.radius))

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
    if !spawn_interval > 0.7 then spawn_interval := !spawn_interval -. 0.1;
    time := 0.);
  spawn_timer := !spawn_timer +. Raylib.get_frame_time ();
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
