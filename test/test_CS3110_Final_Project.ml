open OUnit2
open Game_logic
open CamelGame
open TargetGame

let camel_game_test =
  "Test Suite for Camel Game"
  >::: [
         ( "CamelGame: initial_game_info has expected defaults" >:: fun _ ->
           let initial_info = CamelGame.initial_game_info () in
           assert_equal 140.0 initial_info.camel.x;
           assert_equal 400.0 initial_info.camel.y;
           assert_equal true initial_info.camel.on_ground;
           assert_equal 0 initial_info.score;
           assert_equal false initial_info.game_over;
           assert_equal 0 (List.length !(initial_info.obstacles));
           match initial_info.game with
           | CamelGame.Playing -> ()
           | _ -> assert_failure "Expected Playing state" );
         ( "CamelGame: make_obstacle sets starting x and speed " >:: fun _ ->
           let obst = CamelGame.make_obstacle 50.0 30.0 in
           assert_equal 1500.0 obst.x;
           assert_equal 420.0 obst.y;
           assert_equal 50.0 obst.width;
           assert_equal 30.0 obst.height;
           assert_equal 7.0 obst.speed );
         ( "CamelGame: move_obstacles moves obstacles left by their speed "
         >:: fun _ ->
           let obst = CamelGame.make_obstacle 10.0 10.0 in
           let before = obst.x in
           CamelGame.move_obstacles [ obst ];
           assert_equal true (obst.x < before);
           assert_equal true (abs_float (before -. obst.x -. obst.speed) < 1e-6)
         );
         ( "CamelGame: delete_obstacles removes off-screen obstacles"
         >:: fun _ ->
           let on_screen =
             { x = 100.0; y = 420.0; width = 20.0; height = 20.0; speed = 1. }
           in
           let off_screen =
             { x = -50.0; y = 420.0; width = 20.0; height = 20.0; speed = 1. }
           in
           let filtered =
             CamelGame.delete_obstacles [ on_screen; off_screen ]
           in
           assert_equal 1 (List.length filtered);
           assert_equal true (List.exists (fun o -> o.x = on_screen.x) filtered)
         );
         ( "CamelGame: check_collision detects overlapping obstacles"
         >:: fun _ ->
           let initial_info = CamelGame.initial_game_info () in
           let camel = initial_info.camel in
           let obst =
             { x = 170.; y = 410.; width = 30.; height = 30.; speed = 5. }
           in
           assert_equal true (CamelGame.check_collision camel [ obst ]) );
         ( "CamelGame: check_collision returns false when no overlap "
         >:: fun _ ->
           let initial_info = CamelGame.initial_game_info () in
           let camel = initial_info.camel in
           let obst =
             { x = 1000.; y = 410.; width = 30.; height = 30.; speed = 5. }
           in
           assert_equal false (CamelGame.check_collision camel [ obst ]) );
         ( "CamelGame: camel_jump when in-air increases y" >:: fun _ ->
           let initial_info = CamelGame.initial_game_info () in
           let camel = initial_info.camel in
           camel.y <- 350.;
           camel.on_ground <- false;
           camel.velocity <- 0.;
           CamelGame.camel_jump camel;
           assert_equal true (camel.y > 350.);
           assert_equal true (not camel.on_ground) );
         ( "CamelGame: camel_jump resets to ground" >:: fun _ ->
           let initial_info = CamelGame.initial_game_info () in
           let camel = initial_info.camel in
           camel.on_ground <- true;
           camel.velocity <- 0.;
           camel.y <- 400.;
           CamelGame.camel_jump camel;
           assert_equal 400.0 camel.y;
           assert_equal 0.0 camel.velocity;
           assert_equal true camel.on_ground );
         ( "CamelGame: init_game_timer initializes the timer" >:: fun _ ->
           CamelGame.init_game_timer ();
           let remaining = CamelGame.get_remaining_time () in
           assert_equal true (remaining > 0.0) );
         ( "CamelGame: get_remaining_time returns valid value" >:: fun _ ->
           CamelGame.init_game_timer ();
           let remaining = CamelGame.get_remaining_time () in
           assert_equal true (remaining >= 0.0);
           assert_equal true (remaining <= 30.0) );
         ( "CamelGame: pause_timer pauses timer" >:: fun _ ->
           CamelGame.init_game_timer ();
           let before_pause = CamelGame.get_remaining_time () in
           CamelGame.pause_timer ();
           let after_pause = CamelGame.get_remaining_time () in
           assert_equal true (abs_float (before_pause -. after_pause) < 0.1) );
         ( "CamelGame: reset_timer resets paused timer" >:: fun _ ->
           CamelGame.init_game_timer ();
           CamelGame.pause_timer ();
           CamelGame.reset_timer ();
           let remaining = CamelGame.get_remaining_time () in
           assert_equal true (remaining > 0.0) );
         ( "CamelGame: game_won returns false if timer did not end" >:: fun _ ->
           CamelGame.init_game_timer ();
           CamelGame.reset_timer ();
           assert_equal false (CamelGame.game_won ()) );
         ( "CamelGame: spawn_obstacle runs" >:: fun _ ->
           let _ = CamelGame.spawn_obstacle () in
           () );
       ]

let number_game_test =
  "Test Suite for Number Game"
  >::: [
         ( "NumberGame: initial_game_info sets attempts to 3" >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           assert_equal initial_info.attempts_remaining 3 );
         ( "NumberGame: correct guess on first try should leave 3 attempts \
            left remaining and award 13 coins"
         >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           let correct_num = initial_info.correct_number in
           match NumberGame.guess_logic initial_info correct_num with
           | NumberGame.Correct coins ->
               assert_equal coins 13;
               assert_equal initial_info.attempts_remaining 3
           | _ -> assert_failure "Expected Correct result" );
         ( "NumberGame: correct guess on second try should leave 2 attempts \
            left remaining and award 12 coins"
         >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           let correct_num = initial_info.correct_number in
           let _ =
             NumberGame.guess_logic initial_info
               (if correct_num = 0 then 1 else 0)
           in
           match NumberGame.guess_logic initial_info correct_num with
           | NumberGame.Correct coins ->
               assert_equal coins 12;
               assert_equal initial_info.attempts_remaining 2
           | _ -> assert_failure "Expected Correct result" );
         ( "NumberGame: incorrect guess first try should leave 1 attempt left \
            remaining and award 11 coins"
         >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           let wrong_guess = if initial_info.correct_number = 0 then 5 else 0 in
           match NumberGame.guess_logic initial_info wrong_guess with
           | NumberGame.Incorrect remaining ->
               assert_equal remaining 2;
               assert_equal initial_info.attempts_remaining 2
           | _ -> assert_failure "Expected Incorrect result" );
         ( "NumberGame: incorrect guess second try" >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           let wrong_num = if initial_info.correct_number = 0 then 1 else 0 in
           let _ = NumberGame.guess_logic initial_info wrong_num in
           match
             NumberGame.guess_logic initial_info
               (if wrong_num = 0 then 1 else 0)
           with
           | NumberGame.Incorrect remaining ->
               assert_equal remaining 1;
               assert_equal initial_info.attempts_remaining 1
           | _ -> assert_failure "Expected Incorrect result" );
         ( "NumberGame: game over after three wrong guesses" >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           let wrong_num = if initial_info.correct_number = 0 then 1 else 0 in
           let another_wrong =
             if initial_info.correct_number = 1 then 2 else 1
           in
           let yet_another_wrong =
             if initial_info.correct_number = 2 then 3 else 2
           in
           let _ = NumberGame.guess_logic initial_info wrong_num in
           let _ = NumberGame.guess_logic initial_info another_wrong in
           match NumberGame.guess_logic initial_info yet_another_wrong with
           | NumberGame.Game_over correct ->
               assert_equal correct initial_info.correct_number;
               assert_equal initial_info.attempts_remaining 0
           | _ -> assert_failure "Expected Game_over result" );
         ( "NumberGame: attempts decrement correctly" >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           assert_equal initial_info.attempts_remaining 3;
           let wrong_guess = if initial_info.correct_number = 0 then 5 else 0 in
           let _ = NumberGame.guess_logic initial_info wrong_guess in
           assert_equal initial_info.attempts_remaining 2;
           let _ =
             NumberGame.guess_logic initial_info
               (if wrong_guess = 0 then 1 else 0)
           in
           assert_equal initial_info.attempts_remaining 1 );
         ( "NumberGame: correct number is in valid range" >:: fun _ ->
           for _ = 1 to 10 do
             let initial_info = NumberGame.initial_game_info () in
             assert_equal true
               (initial_info.correct_number >= 0
               && initial_info.correct_number <= 9)
           done );
       ]

(**[generate_target_five] generates 5 random targets*)
let generate_target_five () =
  TargetGame.set_spawn_interval 0.;
  for _ = 1 to 5 do
    TargetGame.generate_target ()
  done

(**[sucessful_click t] successfully clicks on target [t]*)
let sucessful_click t =
  TargetGame.set_click
    (int_of_float (Raylib.Vector2.x t.location))
    (int_of_float (Raylib.Vector2.y t.location))
    Click;
  let x =
    if t.flick = Some Left then -50 else if t.flick = Some Right then 50 else 0
  in
  let y =
    if t.flick = Some Up then -50 else if t.flick = Some Down then 50 else 0
  in

  TargetGame.set_click
    (int_of_float (Raylib.Vector2.x t.location) + x)
    (int_of_float (Raylib.Vector2.y t.location) + y)
    Release;
  check_success_targets [ t ] (TargetGame.detect_flick 0.16)

(**[simulate_game] simulates a game where 5 targets are generated and all 5 are
   successfully clicked*)
let simulate_game () =
  TargetGame.set_state Ongoing;
  generate_target_five ();
  List.iter (fun t -> sucessful_click t) (TargetGame.get_current_targets ())

let target_game_test =
  "Test Suite target game"
  >::: [
         ( "Flicks only past a certain speed and distance threshold are \
            registered"
         >:: fun _ ->
           TargetGame.set_state Menu;
           let create_test x y x' y' time expected =
             TargetGame.set_click x y Click;
             TargetGame.set_click x' y' Release;
             assert_equal ~printer:direction_to_string expected
               (detect_flick time)
           in
           (*Clicks does not register in Menu State*)
           create_test 1 1 10000 10000 1. None;
           (*Clicks only registers in Menu State*)
           TargetGame.set_state Ongoing;
           (*Change in movement is not enough to register as a flick*)
           create_test 0 0 10 0 0.016 None;
           (*No change in time*)
           create_test 0 0 10 0 0. None;
           (*valid flicks*)
           create_test 0 0 50 0 0.016 (Some Right);
           create_test 0 0 (-50) 0 0.016 (Some Left);
           create_test 50 50 50 0 0.016 (Some Up);
           create_test 0 0 0 50 0.016 (Some Down) );
         ( "generated targets do not overlap active targets" >:: fun _ ->
           generate_target_five ();
           let targets = TargetGame.get_current_targets () in
           List.iteri
             (fun i t ->
               List.iteri
                 (fun j t' ->
                   if i < j then
                     assert_bool "collision detected"
                       (not
                          (Raylib.check_collision_circles t.location t.radius
                             t'.location t'.radius)))
                 targets)
             targets );
         ( "target life reduces based on time passed" >:: fun _ ->
           generate_target_five ();
           TargetGame.process_targets 2.;
           let get_original_health t =
             match t.radius with
             | 30. -> 2.
             | 50. -> if t.flick <> None then 10. else 3.
             | _ -> 4.
           in
           List.iter
             (fun t ->
               assert_equal ~printer:string_of_float
                 (get_original_health t -. 2.)
                 t.life)
             (TargetGame.get_current_targets ()) );
         ( "successfully clicked or flicked targets are flagged and removed"
         >:: fun _ ->
           TargetGame.set_state Ongoing;
           generate_target_five ();
           List.iter
             (fun t ->
               sucessful_click t;
               assert_bool "click not detected" t.clicked)
             (TargetGame.get_current_targets ());
           TargetGame.remove_dead_targets ();
           assert_bool "not empty" (get_current_targets () = []) );
         ( "Unsuccessful clicked or flicked targets are not flagged and removed"
         >:: fun _ ->
           TargetGame.set_state Ongoing;
           generate_target_five ();
           List.iter
             (fun t ->
               TargetGame.set_click (-5000) (-5000) Click;
               TargetGame.set_click (-5000) (-5000) Release;
               check_success_targets [ t ] (TargetGame.detect_flick 0.16);
               assert_bool "click detected" (not t.clicked))
             (TargetGame.get_current_targets ());
           TargetGame.remove_dead_targets ();
           assert_bool "empty" (get_current_targets () <> []) );
         ( "Combos's remaining life decreases over time and are removed when \
            remaining time hits 0"
         >:: fun _ ->
           simulate_game ();
           let test_combo time =
             TargetGame.process_combos time;
             List.iter
               (fun c ->
                 assert_equal ~printer:string_of_float (1.0 -. time)
                   c.remaining_time)
               (TargetGame.get_current_combos ())
           in
           (*combo removed when remaining time hits 0*)
           test_combo 1.0;
           TargetGame.remove_faded_combo ();
           simulate_game ();
           test_combo 0.2 );
         ( "Score updates based on the points earned and current combo"
         >:: fun _ ->
           simulate_game ();
           let score =
             List.fold_left
               (fun acc t -> acc + t.point)
               0
               (TargetGame.get_current_targets ())
           in
           TargetGame.remove_dead_targets ();
           assert_equal ~printer:string_of_int
             (int_of_float
                (float_of_int score
                *. ((float_of_int (TargetGame.get_combo () / 5) *. 0.1) +. 1.0)
                ))
             (TargetGame.get_score ()) );
         ( "player lives decreases when target's life reaches 0 and is not \
            successfully clicked"
         >:: fun _ ->
           generate_target_five ();
           TargetGame.process_targets 10.0;
           remove_dead_targets ();
           assert_equal ~printer:string_of_int 0
             (TargetGame.get_remaining_lives ()) );
         ( "adjust_spawn_time decreases spawn time after a certain amount of \
            time"
         >:: fun _ ->
           TargetGame.adjust_spawn_time 5.1;
           assert_equal ~printer:string_of_float 0.9
             (TargetGame.get_spawn_interval ()) );
         ( "calculate_earnings returns the correct amount of coins earned"
         >:: fun _ ->
           simulate_game ();
           TargetGame.remove_dead_targets ();
           assert_equal ~printer:string_of_int
             (3 * (1 + (TargetGame.get_score () / 1000)))
             (TargetGame.calculate_earnings ()) );
         ( "Earnings are sucessfully added to balance" >:: fun _ ->
           simulate_game ();
           TargetGame.remove_dead_targets ();
           let earnings = TargetGame.calculate_earnings () in
           TargetGame.reset_game ();
           assert_equal ~printer:string_of_int earnings
             (Inventory.getBalance ()) );
       ]

let tests =
  "test suite" >::: [ camel_game_test; number_game_test; target_game_test ]

let _ = run_test_tt_main tests
