open Camel

module MyCamel = struct
  type t = pet

  (**[pet_action] represents the different actions a player can take with their
     pet, including playing mini-games, using items, or ending the turn*)

  type pet_action =
    | PlayNumber
    | PlayMatching
    | PlayCamel
    | PlayTarget
    | UseItem of Item.item
    | EndTurn

  (**[update_stat stat change] updates [stat] by [change] amount, ensuring the
     new value stays within the bounds of [stat.min] and [stat.max]*)
  let update_stat stat change =
    let new_current = max stat.min (min stat.max (stat.current + change)) in
    stat.current <- new_current;
    stat

  (**[create name] creates a new pet with [name] and all stats (happiness,
     hunger, hygiene) initialized to 100*)
  let create name =
    {
      name;
      happiness = { max = 100; current = 100; min = 0 };
      hunger = { max = 100; current = 100; min = 0 };
      hygiene = { max = 100; current = 100; min = 0 };
    }

  (**[use_item pet item] applies the effects of [item] to [pet], updating the
     pet's hunger, happiness, and hygiene stats based on the item's stat values*)
  let use_item pet item =
    let _ = update_stat pet.hunger (Item.food_stat item) in
    let _ = update_stat pet.happiness (Item.happiness_stat item) in
    let _ = update_stat pet.hygiene (Item.hygiene_stat item) in
    pet

  (**[decrease_stat pet] decreases all of [pet]'s stats (hunger, happiness,
     hygiene) by 5 at the end of each turn*)
  let decrease_stat pet =
    let _ = update_stat pet.hunger (-5) in
    let _ = update_stat pet.happiness (-5) in
    let _ = update_stat pet.hygiene (-5) in
    pet

  (**[is_alive pet] returns true if all of [pet]'s stats (hunger, happiness,
     hygiene) are greater than 0, false otherwise*)
  let is_alive pet =
    pet.hunger.current > 0 && pet.happiness.current > 0
    && pet.hygiene.current > 0

  (**getter functions*)
  let get_name pet = pet.name

  let get_food pet = pet.hunger.current
  let get_happy pet = pet.happiness.current
  let get_clean pet = pet.hygiene.current
end
