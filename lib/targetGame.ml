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
(**[game_state] is the current state of the game. It contains info on the
   current score, combo count, time till the spawn interval is reduced, time
   till next target spawns, lives, the targets present in the game, the current
   state, the most recent click and point at which the click was released, and
   all present combos.*)

(**[current_state] is the current [game_state] of the game*)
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

(**[change_threshold] is the minimum change in x or y for a flick to be
   registered*)
let change_threshold = 20.

(**[minimum_spawn_interval] is the shortest amount of time the interval between
   each target spawn can be*)
let minimum_spawn_interval = 0.6

(**[time_before_interval_deduction] is the amount of time that must pass before
   the target spawn interval is decreased*)
let time_before_interval_deduction = 5.

(**[make_flick_target direction] creates a new flick target with the flick
   direction of [direction]*)
let make_flick_target direction =
  {
    point = 100;
    location = Raylib.Vector2.create 0. 0.;
    radius = 50.;
    flick = Some direction;
    life = 10.;
    clicked = false;
  }

(**[make_click_target point radius life] creates a new click target worth
   [point] points with a radius of [radius], a life of [life]*)
let make_click_target point radius life =
  {
    point;
    location = Raylib.Vector2.create 0. 0.;
    radius;
    flick = None;
    life;
    clicked = false;
  }

(**[hard_target] is a 100 point target of radius 30 and a life of 2*)
let hard_target = make_click_target 100 30. 2.

let med_target = make_click_target 50 50. 3.

(**[easy_target] is a 20 point target of radius 70 and a life of 4*)
let easy_target = make_click_target 20 70. 4.

(**[left_flick] is a flick target with the flick direction [Left]*)
let left_flick = make_flick_target Left

let right_flick = make_flick_target Right

(**[up_flick] is a flick target with the flick direction [Up]*)
let up_flick = make_flick_target Up

(**[down_flick] is a flick target with the flick direction [Down]*)
let down_flick = make_flick_target Down

(**[random_target x y] returns a random click or flick target with a center at
   (x,y)*)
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

(**[random_location] returns a random location*)
let random_location () =
  let target_x = float_of_int (200 + Random.int 901) in
  let target_y = float_of_int (200 + Random.int 401) in
  (target_x, target_y)

(**[check_overlap target_lst new_target] returns [true] if [new_target] over
   laps with an active target, [false] otherwise*)
let rec check_overlap target_lst new_target =
  match target_lst with
  | [] -> false
  | h :: t ->
      if
        Raylib.check_collision_circles h.location h.radius new_target.location
          new_target.radius
      then true
      else check_overlap t new_target

let detect_flick frame_time =
  let dx =
    Raylib.Vector2.x current_state.release_click
    -. Raylib.Vector2.x current_state.point_click
  in
  let dy =
    Raylib.Vector2.y current_state.release_click
    -. Raylib.Vector2.y current_state.point_click
  in
  if abs_float dx > change_threshold || abs_float dy > change_threshold then
    let dt = frame_time in

    if dt = 0. then None
    else
      let x_flick = if dx > 0. then Some Right else Some Left in
      let y_flick = if dy > 0. then Some Down else Some Up in
      if abs_float dx > abs_float dy then x_flick else y_flick
  else None

let set_click x y click =
  if current_state.state = Ongoing then
    let new_click = Raylib.Vector2.create (float_of_int x) (float_of_int y) in
    match click with
    | Click -> current_state.point_click <- new_click
    | Release -> current_state.release_click <- new_click

let rec generate_target () =
  if current_state.spawn_timer >= current_state.spawn_interval then
    let new_target_loc = random_location () in
    let new_target = random_target (fst new_target_loc) (snd new_target_loc) in
    if not (check_overlap current_state.current_targets new_target) then (
      current_state.current_targets <-
        new_target :: current_state.current_targets;
      current_state.spawn_timer <- 0.0)
    else generate_target ()

let process_targets frame_time =
  List.iter
    (fun t -> t.life <- t.life -. frame_time)
    current_state.current_targets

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

(**[compute_combo_multiplier] is the score multiplier that increases with combo*)
let compute_combo_multiplier combo = (float_of_int (combo / 5) *. 0.1) +. 1.0

(**[add_points] adds the total point after multipliers to [score]*)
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

let get_current_combos () = current_state.current_combos

let remove_faded_combo () =
  current_state.current_combos <-
    List.filter (fun c -> c.remaining_time > 0.) current_state.current_combos

let process_combos frame_time =
  List.iter
    (fun c -> c.remaining_time <- c.remaining_time -. frame_time)
    current_state.current_combos

let get_score () = current_state.score
let get_combo () = current_state.combo
let get_remaining_lives () = current_state.remaining_lives
let get_current_targets () = current_state.current_targets
let get_state () = current_state.state
let set_state state = current_state.state <- state

let adjust_spawn_time frame_time =
  current_state.time <- current_state.time +. frame_time;
  if current_state.time > time_before_interval_deduction then (
    if current_state.spawn_interval > minimum_spawn_interval then
      current_state.spawn_interval <- current_state.spawn_interval -. 0.1;
    current_state.time <- 0.);
  current_state.spawn_timer <- current_state.spawn_timer +. frame_time

let get_spawn_interval () = current_state.spawn_interval
let calculate_earnings () = 3 * (1 + (current_state.score / 1000))

let reset_game () =
  Inventory.earn (calculate_earnings ());
  current_state.state <- Menu;
  current_state.time <- 0.;
  current_state.spawn_interval <- 1.;
  current_state.remaining_lives <- 5;
  current_state.current_targets <- [];
  current_state.combo <- 0;
  current_state.score <- 0

let direction_to_string = function
  | Some Up -> "up"
  | Some Down -> "down"
  | Some Left -> "left"
  | Some Right -> "right"
  | None -> "none"

let set_spawn_interval interval = current_state.spawn_interval <- interval

let add_target t =
  current_state.current_targets <- t :: current_state.current_targets
