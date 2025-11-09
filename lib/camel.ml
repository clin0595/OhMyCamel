type stat = {
  max : int;
  mutable current : int;
  min : int;
}

let health = { max = 100; current = 100; min = 0 }
let hunger = { max = 100; current = 100; min = 0 }
let hygiene = { max = 100; current = 100; min = 0 }
