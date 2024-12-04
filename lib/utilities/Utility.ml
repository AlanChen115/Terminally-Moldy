type coordinate = int * int
type image = string * string

type directionalImage = {
  upSprite : string * string;
  rightSprite : string * string;
  downSprite : string * string;
  leftSprite : string * string;
}

type direction =
  | Up
  | Down
  | Left
  | Right
