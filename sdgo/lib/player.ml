module Player = 
struct
  type color = B|W
  type score = Score of int
  type eaten = Eaten of int
  type t = {c:color;s:score;m:eaten}
end