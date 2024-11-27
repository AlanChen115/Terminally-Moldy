open Utility

type t

val make_enemy : ?position:coordinate -> ?direction:direction -> int -> t
(**[make_enemy enemy_type] will make the default enemy of type [enemy_type]*)

val move : t -> direction -> t
(**[move direction entity] is the [entity] after it has moved in that
   [direction]*)

val get_sprite : t -> image
(**[get_sprite entity] is the sprite of the entity*)

val get_position : t -> coordinate
(**[get_position entity] is the position of the entity*)

val enemy_choose_action : t -> coordinate -> t
(**[enemy_choose_action enemy] is the [enemy] after it has done a specific
   action*)
