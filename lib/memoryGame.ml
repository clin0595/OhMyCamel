type card = {
  value : int;
  flipped : bool;
  matched : bool;
}

type t = { grid : card array array }

let () = Random.self_init ()
let size_of_grid = 4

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
  { grid = grid_of_list pairs_in_grid }

let get_card row col state = state.grid.(row).(col)

let determine_win state =
  let len = size_of_grid in
  let matched_all = ref true in
  for r = 0 to len - 1 do
    for c = 0 to len - 1 do
      if not state.grid.(r).(c).matched then matched_all := false
    done
  done;
  !matched_all
