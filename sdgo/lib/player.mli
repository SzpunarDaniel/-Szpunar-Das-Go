module Player : 
sig
  type color = B|W
  type t = {c:color;mutable score:float}
  val deepCopy : t -> t
end