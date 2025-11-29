let score = ref 0
let process_end_game () = Inventory.earn (1 + (!score / 1000))
let compute_combo_multiplier combo = (float_of_int (combo / 5) *. 0.1) +. 1.0

let add_points point combo =
  score :=
    !score
    + (2 * int_of_float (float_of_int point *. compute_combo_multiplier combo))

let get_score () = !score
let reset_score () = score := 0
