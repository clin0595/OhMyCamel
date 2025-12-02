open OUnit2
open Game_logic
open CamelGame

let tests =
  "Test Suite for lib"
  >::: [
         ( "NumberGame: initial_game_info sets attempts to 3" >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           assert_equal initial_info.attempts_remaining 3 );
         ( "NumberGame: correct guess on first try" >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           let correct_num = initial_info.correct_number in
           match NumberGame.guess_logic initial_info correct_num with
           | NumberGame.Correct coins ->
               assert_equal coins (10 + 3);
               assert_equal initial_info.attempts_remaining 3
           | _ -> assert_failure "Expected Correct result" );
         ( "NumberGame: correct guess on second try" >:: fun _ ->
           let initial_info = NumberGame.initial_game_info () in
           let correct_num = initial_info.correct_number in
           let _ =
             NumberGame.guess_logic initial_info
               (if correct_num = 0 then 1 else 0)
           in
           match NumberGame.guess_logic initial_info correct_num with
           | NumberGame.Correct coins ->
               assert_equal coins (10 + 2);
               assert_equal initial_info.attempts_remaining 2
           | _ -> assert_failure "Expected Correct result" );
         ( "NumberGame: incorrect guess first try" >:: fun _ ->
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
           let another_wrong = if wrong_num = 0 then 2 else 0 in
           let yet_another_wrong = if another_wrong = 0 then 3 else 0 in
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
             assert_bool
               (Printf.sprintf "correct_number %d should be in [0,9]"
                  initial_info.correct_number)
               (initial_info.correct_number >= 0
               && initial_info.correct_number <= 9)
           done );
         ( "CamelGame: initial_game_info has expected defaults (camel)"
         >:: fun _ ->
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
         ( "CamelGame: make_obstacle sets starting x and speed (camel)"
         >:: fun _ ->
           let obst = CamelGame.make_obstacle 50.0 30.0 in
           assert_equal 1500.0 obst.x;
           assert_equal 420.0 obst.y;
           assert_equal 50.0 obst.width;
           assert_equal 30.0 obst.height;
           assert_equal 7.0 obst.speed );
         ( "CamelGame: move_obstacles moves obstacles left by their speed \
            (camel)"
         >:: fun _ ->
           let obst = CamelGame.make_obstacle 10.0 10.0 in
           let before = obst.x in
           CamelGame.move_obstacles [ obst ];
           assert_bool "x decreased" (obst.x < before);
           assert_bool "moved by speed"
             (abs_float (before -. obst.x -. obst.speed) < 1e-6) );
         ( "CamelGame: delete_obstacles removes off-screen obstacles (camel)"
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
           assert_bool "keeps on-screen"
             (List.exists (fun o -> o.x = on_screen.x) filtered) );
         ( "CamelGame: check_collision detects overlapping obstacle (camel)"
         >:: fun _ ->
           let initial_info = CamelGame.initial_game_info () in
           let camel = initial_info.camel in
           let obst =
             { x = 170.; y = 410.; width = 30.; height = 30.; speed = 5. }
           in
           assert_bool "collision reported"
             (CamelGame.check_collision camel [ obst ]) );
         ( "CamelGame: check_collision returns false when no overlap (camel)"
         >:: fun _ ->
           let initial_info = CamelGame.initial_game_info () in
           let camel = initial_info.camel in
           let obst =
             { x = 1000.; y = 410.; width = 30.; height = 30.; speed = 5. }
           in
           assert_bool "no collision"
             (not (CamelGame.check_collision camel [ obst ])) );
         ( "CamelGame: camel_jump when in-air increases y (camel)" >:: fun _ ->
           let initial_info = CamelGame.initial_game_info () in
           let camel = initial_info.camel in
           camel.y <- 350.;
           camel.on_ground <- false;
           camel.velocity <- 0.;
           CamelGame.camel_jump camel;
           assert_bool "y increased" (camel.y > 350.);
           assert_bool "still not on ground" (not camel.on_ground) );
         ( "CamelGame: camel_jump on ground resets to ground (camel)"
         >:: fun _ ->
           let initial_info = CamelGame.initial_game_info () in
           let camel = initial_info.camel in
           camel.on_ground <- true;
           camel.velocity <- 0.;
           camel.y <- 400.;
           CamelGame.camel_jump camel;
           assert_equal 400.0 camel.y;
           assert_equal 0.0 camel.velocity;
           assert_equal true camel.on_ground );
         ( "CamelGame: Camel.stat can be created (camel)" >:: fun _ ->
           let _s = { Camel.max = 100; current = 80; min = 0 } in
           () );
       ]

let _ = run_test_tt_main tests
