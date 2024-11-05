module Player = 
struct
  type color = B|W (*Couleur noire (B) ou blanche (W)*)
  type t = {c:color;mutable score:float} (*Le score est modifiable*)

  (* deepCopy player renvoie une copie profonde d'un joueur *)
  let deepCopy player = {c=player.c;score=player.score}
end