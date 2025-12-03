open Camel

module MyCamel = struct
  type t = pet

  type pet_action =
    | Play
    | Feed
    | Clean
    | UseItem of Item.item
    | EndTurn

  let update_stat stat change =
    let new_current = max stat.min (min stat.max (stat.current + change)) in
    stat.current <- new_current;
    stat

  let create name =
    {
      name;
      happiness = { max = 100; current = 100; min = 0 };
      hunger = { max = 100; current = 100; min = 0 };
      hygiene = { max = 100; current = 100; min = 0 };
    }

  let feed pet amount =
    let _ = update_stat pet.hunger amount in
    pet

  let play pet amount =
    let _ = update_stat pet.happiness amount in
    pet

  let clean pet amount =
    let _ = update_stat pet.hygiene amount in
    pet

  let use_item pet item =
    let _ = update_stat pet.hunger (Item.food_stat item) in
    let _ = update_stat pet.happiness (Item.happiness_stat item) in
    let _ = update_stat pet.hygiene (Item.hygiene_stat item) in
    pet

  let decrease_stat pet =
    let _ = update_stat pet.hunger (-5) in
    let _ = update_stat pet.happiness (-5) in
    let _ = update_stat pet.hygiene (-5) in
    pet

  let is_alive pet =
    pet.hunger.current > 0 && pet.happiness.current > 0
    && pet.hygiene.current > 0

  let get_name pet = pet.name
  let get_food pet = pet.hunger.current
  let get_happy pet = pet.happiness.current
  let get_clean pet = pet.hygiene.current
end
