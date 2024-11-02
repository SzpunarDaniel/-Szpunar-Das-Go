open State
open Player

module Endgame =
struct
  (* let chooseDeadStones (board : State.game_board) : State.game_board = *) (* Permet aux joueurs de choisir les pierres mortes *)
  (* let calculTerritoires (board : State.game_board) (player : Player.t) : int =  *) (* Renvoie la taille des territoires de player *)

  (* updateScorePlayer board player compte le nombre de pierres associees a player, 
  et renvoie le player avec son score mis a jour (c'est a dire son score additionne au nombre de pierres qu'il a pose) *)
  let updateScorePlayer (board : State.game_board) (player : Player.t) : Player.t =
    player.score <- 
      player.score +. 
        Array.fold_left (fun x y -> x +. Array.fold_left (fun a b -> 
                                          match b with 
                                          |Some Player.B -> if player.c = Player.B then a +. 1. else a +. 0. 
                                          |Some Player.W -> if player.c = Player.W then a +. 1. else a +. 0.
                                          |_ -> a +. 0.) 0. y) 
                        0. board;
    player

  let updateScore (gamestate : State.game_state) : State.game_state = (* calcul le score des joueurs et modifie le score des joueurs *)
    let (oldBoard,board,p1,p2) = gamestate in (oldBoard, board, updateScorePlayer board p1, updateScorePlayer board p2) (* n'a que le nombre de pierres posées + komi pour le moment *)

end 