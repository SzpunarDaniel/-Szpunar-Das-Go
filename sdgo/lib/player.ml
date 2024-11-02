module Player = 
struct
  type color = B|W
  type t = {c:color;mutable score:float}

  (* deepCopy player renvoie une copie profonde d'un joueur *)
  let deepCopy player = {c=player.c;score=player.score}
end