open State
open Player

(* A SUPPRIMER LES OPEN, UNIQUEMENT POUR DEBUG *)
open Utilities
(* open Play
open Error *)

module Endgame =
struct
  (* let chooseDeadStones (board : State.game_board) : State.game_board = *) (* Permet aux joueurs de choisir les pierres mortes *)
  (* let calculTerritoires (board : State.game_board) (player : Player.t) : int =  *) (* Renvoie la taille des territoires de player *)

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








  (* A SUPPRIMER, TESTS DE DEBUG *)
  let test =
    let gamestate = State.init 19 in
      let (_,g,_,_) = gamestate in
        for i = 0 to 18 do
          g.(0).(i) <- Some Player.B;
          g.(18).(i) <- Some Player.B;
          g.(i).(0) <- Some Player.B;
          g.(i).(18) <- Some Player.B;
        done;

        for i = 1 to 17 do
          for j = 1 to 17 do
            g.(i).(j) <- Some Player.W;
          done;
        done;

        g.(10).(10) <- None;

        Utilities.display(Utilities.view gamestate);
        (* match (Utilities.act (Play.Place(10,10)) gamestate) with
        |Next a -> Utilities.display (Utilities.view a);
        |Error e -> (match e with |Error.OutOfBounds -> print_string "OOB"; |Error.IllegalMove -> print_string "IM"; |_ -> print_string "ID";)
        |Endgame _ -> print_string "vainqueur ?"; *)

end 