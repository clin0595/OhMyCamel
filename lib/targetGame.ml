type state =
  | Menu
  | Ongoing
  | EndGame

type direction =
  | Left
  | Right
  | Up
  | Down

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

type combo = {
  number : int;
  mutable remaining_time : float;
}

type game_state = {
  mutable score : int;
  mutable combo : int;
  mutable time : float;
  mutable spawn_timer : float;
  mutable spawn_interval : float;
  mutable remaining_lives : int;
  mutable current_targets : target list;
  mutable state : state;
  mutable point_click : Raylib.Vector2.t;
  mutable release_click : Raylib.Vector2.t;
  mutable current_combos : combo list;
}

let current_state =
  {
    score = 0;
    combo = 0;
    time = 0.;
    spawn_timer = 0.;
    spawn_interval = 1.;
    remaining_lives = 5;
    current_targets = [];
    state = Menu;
    point_click = Raylib.Vector2.create 0. 0.;
    release_click = Raylib.Vector2.create 0. 0.;
    current_combos = [];
  }

let flick_threshold = 2500.0

let make_flick_target direction =
  {
    point = 100;
    location = Raylib.Vector2.create 0. 0.;
    radius = 50.;
    flick = Some direction;
    life = 10.;
    clicked = false;
  }

let make_click_target point radius life =
  {
    point;
    location = Raylib.Vector2.create 0. 0.;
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

let random_target x y =
  let random_click_target () =
    let random_target = Random.int 3 in
    match random_target with
    | 0 -> { easy_target with location = Raylib.Vector2.create x y }
    | 1 -> { med_target with location = Raylib.Vector2.create x y }
    | _ -> { hard_target with location = Raylib.Vector2.create x y }
  in
  let random_flick_target () =
    let random_target = Random.int 4 in
    match random_target with
    | 0 -> { down_flick with location = Raylib.Vector2.create x y }
    | 1 -> { up_flick with location = Raylib.Vector2.create x y }
    | 2 -> { right_flick with location = Raylib.Vector2.create x y }
    | _ -> { left_flick with location = Raylib.Vector2.create x y }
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
        Raylib.check_collision_circles h.location h.radius new_target.location
          new_target.radius
      then true
      else check_overlap t new_target

let rec generate_target () =
  if current_state.spawn_timer >= current_state.spawn_interval then
    let new_target_loc = random_location () in
    let new_target = random_target (fst new_target_loc) (snd new_target_loc) in
    if not (check_overlap current_state.current_targets new_target) then (
      current_state.current_targets <-
        new_target :: current_state.current_targets;
      current_state.spawn_timer <- 0.0)
    else generate_target ()

let process_targets () =
  List.iter
    (fun t -> t.life <- t.life -. Raylib.get_frame_time ())
    current_state.current_targets

let detect_flick () =
  let dx =
    Raylib.Vector2.x current_state.release_click
    -. Raylib.Vector2.x current_state.point_click
  in
  let dy =
    Raylib.Vector2.y current_state.release_click
    -. Raylib.Vector2.y current_state.point_click
  in
  if abs_float dx > 20. || abs_float dy > 20. then
    let dist = sqrt ((dx *. dx) +. (dy *. dy)) in
    let dt = Raylib.get_frame_time () in
    let speed = dist /. dt in
    if dt = 0. then None
    else if speed > flick_threshold then
      let x_flick = if dx > 0. then Some Right else Some Left in
      let y_flick = if dy > 0. then Some Down else Some Up in
      if abs_float dx > abs_float dy then x_flick else y_flick
    else None
  else None

let rec check_success_targets target_lst flick =
  match target_lst with
  | [] -> current_state.combo <- 0
  | h :: t ->
      if
        Raylib.check_collision_point_circle h.location current_state.point_click
          h.radius
      then
        if h.flick = flick || h.flick = None then (
          h.life <- 0.;
          h.clicked <- true;

          current_state.combo <- current_state.combo + 1;
          current_state.current_combos <-
            { number = current_state.combo; remaining_time = 1.0 }
            :: current_state.current_combos)
        (*Combo resets if wrong flick direction*)
          else current_state.combo <- 0
      else check_success_targets t flick

let set_click click =
  if current_state.state = Ongoing then
    let new_click =
      Raylib.Vector2.create
        (float_of_int (Raylib.get_mouse_x ()))
        (float_of_int (Raylib.get_mouse_y ()))
    in
    match click with
    | Click -> current_state.point_click <- new_click
    | Release -> current_state.release_click <- new_click

let compute_combo_multiplier combo = (float_of_int (combo / 5) *. 0.1) +. 1.0

let add_points point combo =
  current_state.score <-
    current_state.score
    + int_of_float (float_of_int point *. compute_combo_multiplier combo)

let remove_dead_targets () =
  current_state.current_targets <-
    List.filter
      (fun t ->
        if t.life <= 0. && not t.clicked then (
          current_state.remaining_lives <- current_state.remaining_lives - 1;
          current_state.combo <- 0)
        else if t.life <= 0. && t.clicked then
          add_points t.point current_state.combo;
        t.life > 0.)
      current_state.current_targets

let remove_faded_combo () =
  current_state.current_combos <-
    List.filter (fun c -> c.remaining_time > 0.) current_state.current_combos

let calculate_earnings () = 2 * (1 + (current_state.score / 1000))
let get_score () = current_state.score
let get_remaining_lives () = current_state.remaining_lives
let get_current_targets () = current_state.current_targets
let get_state () = current_state.state
let set_state state = current_state.state <- state
let get_current_combos () = current_state.current_combos

let adjust_spawn_time () =
  (*Generates target faster as time passes*)
  current_state.time <- current_state.time +. Raylib.get_frame_time ();
  if current_state.time > 5. then (
    if current_state.spawn_interval > 0.7 then
      current_state.spawn_interval <- current_state.spawn_interval -. 0.1;
    current_state.time <- 0.);
  current_state.spawn_timer <-
    current_state.spawn_timer +. Raylib.get_frame_time ()

let reset_game () =
  Inventory.earn (calculate_earnings ());
  current_state.state <- Menu;
  current_state.time <- 0.;
  current_state.spawn_interval <- 1.;
  current_state.remaining_lives <- 5;
  current_state.current_targets <- [];
  current_state.combo <- 0;
  current_state.score <- 0
