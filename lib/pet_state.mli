open Camel

module MyCamel : sig
  type t = pet

  val update_stat : Camel.stat -> int -> Camel.stat
  val create : string -> t
  val use_item : t -> Item.item -> t
  val decrease_stat : t -> t
  val is_alive : t -> bool
  val get_name : t -> string
  val get_food : t -> int
  val get_happy : t -> int
  val get_clean : t -> int

  type pet_action =
    | PlayNumber
    | PlayMatching
    | PlayCamel
    | PlayTarget
    | UseItem of Item.item
    | EndTurn
end
