open Utilities.Utility

type projectile = {
  position : coordinate;
  velocity : int * direction;
  damage : int;
  lifespan : int;
  sprite_sheet : (direction * string) list;
}

let create_projectile ?(position = (0, 0)) ?(velocity = (1, Right))
    ?(damage = 1) ?(lifespan = 4)
    ?(sprite_sheet = [ (Up, "^"); (Down, "v"); (Left, "<"); (Right, ">") ]) () =
  { position; velocity; damage; lifespan; sprite_sheet }

let tick_projectile p =
  let speed, dir = p.velocity in
  let x, y = p.position in
  let new_pos =
    match dir with
    | Up -> (x, y - speed)
    | Down -> (x, y + speed)
    | Left -> (x - speed, y)
    | Right -> (x + speed, y)
  in
  { p with position = new_pos; lifespan = p.lifespan - 1 }

let get_position p = p.position
let get_damage p = p.damage

let get_sprite p =
  let updated = List.filter (fun x -> fst x = snd p.velocity) p.sprite_sheet in
  if List.is_empty updated then failwith "missing sprite direction for bullet"
  else snd (List.hd updated)

let get_direction p = snd p.velocity
let get_lifespan p = p.lifespan
