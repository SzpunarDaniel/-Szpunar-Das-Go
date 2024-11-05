
module Error = 
struct
  type t = IllegalMove|OutOfBounds|WrongInput

  (** wrongMove game_state (x,y) renvoie une erreur en fonction de la position (x,y) dans le tableau de jeu.
  Les erreurs possibles sont : OutOfBounds (la position est hors du tableau) ou IllegalMove (la position n'est pas disponible) *)
  let wrongMove gamestate (x,y : int*int) : t = 
    let (_,jeu,_,_) = gamestate in
      let n = Array.length jeu in 
        if x < 0 || x >= n || y < 0 || y >= n then OutOfBounds else IllegalMove (*Si les coordonnées sont hors du tableau alors il y a une erreur OutOfBounds sinon IllegalMove*)

end

(* Tests *)
open Player

(*wrongMove : cas où la position n'est pas libre *)
let%test "wrongMove : illegalmove" =
  let player = {Player.c = Player.B; score = 0.0} in
  let board = Array.make_matrix 9 9 None in
  let gamestate = (board, board, player, player) in
  board.(1).(1) <- Some Player.B;
  Error.wrongMove gamestate (1, 1) = IllegalMove

(*wrongMove : cas hors goban *)
let%test "wrongMove :outofbounds" =
  let player = {Player.c = Player.B; score = 0.0} in
  let board = Array.make_matrix 9 9 None in
  let gamestate = (board, board, player, player) in
  Error.wrongMove gamestate (-1, -1) = OutOfBounds