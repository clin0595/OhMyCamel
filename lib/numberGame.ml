type game_info = {
  correct_number : int;
  mutable attempts_remaining : int;
}

type result =
  | Correct of int
  | Incorrect of int
  | Game_over of int

let initial_game_info =
  let number = Random.int 10 in
  { correct_number = number; attempts_remaining = 3 }

let guess_logic (info : game_info) user_guess =
  if user_guess = info.correct_number then Correct 3
  else (
    info.attempts_remaining <- info.attempts_remaining - 1;
    if info.attempts_remaining = 0 then Game_over info.correct_number
    else Incorrect info.attempts_remaining)
