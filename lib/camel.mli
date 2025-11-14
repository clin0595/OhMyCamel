type stat = {
  max : int;
  mutable current : int;
  min : int;
}

type pet = {
  name : string;
  happiness : stat;
  hunger : stat;
  hygiene : stat;
}
