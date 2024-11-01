module Player = 
struct
  type color = B|W
  type t = {c:color;mutable score:int;mutable eaten:int}
end