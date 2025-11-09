type stat = {
  max : int;
  mutable current : int;
  min : int;
}

val health : stat
val hunger : stat
val hygiene : stat
