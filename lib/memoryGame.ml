type card = {
  value : int;
  flipped : bool;
  matched : bool;
}

type t = {
  grid : card array array;
  first_pair : (int * int) option;
}

let () = Random.self_init ()
let attempts = ref 0
let size_of_grid = 4
let reward_given = ref false

(* lst is the list of cards avaliable, since this is a four by four grid there
   are 8 unique cards *)
let shuffle_cards lst =
  let arr = Array.of_list lst in
  let len = Array.length arr in
  for i = len - 1 downto 1 do
    let j = Random.int (i + 1) in
    let temp = arr.(i) in
    arr.(i) <- arr.(j);
    arr.(j) <- temp
  done;
  Array.to_list arr

let grid_of_list lst =
  let arr =
    Array.make_matrix size_of_grid size_of_grid
      { value = 0; flipped = false; matched = false }
  in
  List.iteri
    (fun i v ->
      let row = i / size_of_grid in
      let col = i mod size_of_grid in
      arr.(row).(col) <- { value = v; flipped = false; matched = false })
    lst;
  arr

let init () =
  Random.self_init ();
  let cards = List.init (size_of_grid * 2) (fun i -> i) in
  let pairs_in_grid = cards @ cards |> shuffle_cards in
  { grid = grid_of_list pairs_in_grid; first_pair = None }

let get_card row col state = state.grid.(row).(col)
let get_attempts () = !attempts

let determine_win state =
  let len = size_of_grid in
  let matched_all = ref true in
  for r = 0 to len - 1 do
    for c = 0 to len - 1 do
      if not state.grid.(r).(c).matched then matched_all := false
    done
  done;
  !matched_all

let determine_coins () =
  if !attempts == 8 then 30
  else if !attempts <= 12 then 15
  else if !attempts <= 16 then 10
  else if !attempts <= 25 then 5
  else 2

let flip (row, col) state =
  let card = state.grid.(row).(col) in
  if card.flipped || card.matched then (state, None)
  else
    let grid = Array.map Array.copy state.grid in
    grid.(row).(col) <- { card with flipped = true };
    match state.first_pair with
    | None -> ({ grid; first_pair = Some (row, col) }, None)
    | Some (r, c) ->
        let card1 = grid.(row).(col) in
        let card2 = grid.(r).(c) in
        attempts := !attempts + 1;
        if card1.value = card2.value then (
          grid.(row).(col) <- { card1 with matched = true };
          grid.(r).(c) <- { card2 with matched = true };
          ({ grid; first_pair = None }, Some true))
        else ({ grid; first_pair = None }, Some false)

(* Hide the unmatched cards again *)
let hide state =
  let grid = Array.map Array.copy state.grid in
  for r = 0 to size_of_grid - 1 do
    for c = 0 to size_of_grid - 1 do
      let card = grid.(r).(c) in
      if card.flipped && not card.matched then
        grid.(r).(c) <- { card with flipped = false }
    done
  done;
  { grid; first_pair = None }

let reset () =
  attempts := 0;
  reward_given := false;
  init ()
