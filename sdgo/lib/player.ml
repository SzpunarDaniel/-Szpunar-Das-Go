module Player = 
struct
  type color = B|W (*Couleur noire (B) ou blanche (W)*)
  type t = {c:color;mutable score:float} (*Le score est modifiable*)

  (* deepCopy player renvoie une copie profonde d'un joueur *)
  let deepCopy player = {c=player.c;score=player.score}
end

(* Tests *)

(*deepCopy*)
let%test "deepCopy" =
  let player = {Player.c=Player.B;score=0.} in 
  let copy = Player.deepCopy player in 
  (player != copy) && (player = copy)