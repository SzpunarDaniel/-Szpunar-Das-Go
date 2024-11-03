open State
open Player
open Play

module Endgame =
struct
  (* let chooseDeadStones (board : State.game_board) : State.game_board = *) (* Permet aux joueurs de choisir les pierres mortes *)
  (* let calculTerritoires (board : State.game_board) (player : Player.t) : int =  *) (* Renvoie la taille des territoires de player *)

  let rec auxCountAreas (board : (Player.color option) Array.t Array.t) (coord : int * int) (player : Player.t) (liste : (int*int) List.t): (((int*int) List.t)*bool) = 
    (
      if (List.mem coord liste || (let n=(Array.length board) in ((fst coord)>n-1 || (fst coord)<0 || (snd coord)>n-1 || (snd coord)<0))) then ([],true) (*case déjà parcourue ou hors zone de jeu*)
      else 
      (
        match (board.(fst coord)).(snd coord) with
        |None-> 
          (
            let list = coord::liste in 
              let g = (auxCountAreas board ((fst coord),((snd coord)-1)) player list) in (*Vérifie si les cases autour sont mortelles (g=case à sa gauche)*)
                if (snd g) && not(List.mem ((fst coord),(snd coord)+1) (fst g)) then
                  (
                    let d = (auxCountAreas board ((fst coord),(snd coord)+1) player list) in (*d=case à sa droite*)
                      if (snd d) && not(List.mem ((fst coord)-1,(snd coord)) (fst g)) && not(List.mem ((fst coord)-1,(snd coord)) (fst d)) then
                        (
                          let h = (auxCountAreas board ((fst coord)-1,(snd coord)) player list) in (*h= case au dessus*)
                            if (snd h) && not(List.mem ((fst coord)+1,(snd coord)) (fst g)) && not(List.mem ((fst coord)+1,(snd coord)) (fst d)) && not(List.mem ((fst coord)+1,(snd coord)) (fst h)) then
                              (
                                let b = (auxCountAreas board ((fst coord)+1,(snd coord)) player list) (*b= case en dessous*)
                                  in ((Play.simplify (List.concat [[coord];(fst b);(fst h);(fst d);(fst g)])), (snd b) && (snd h) && (snd d) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement mangées et vérifie si chaque case autour nuit à sa survie*)
                              

                              ) else ((Play.simplify (List.concat [[coord];(fst h);(fst d);(fst g)])), (snd h) && (snd d) && (snd g))


                        ) else if (snd d) && not(List.mem ((fst coord)+1,(snd coord)) (fst g)) && not(List.mem ((fst coord)+1,(snd coord)) (fst d)) then
                          (
                            let b = (auxCountAreas board ((fst coord)+1,(snd coord)) player list) (*b= case en dessous*)
                              in ((Play.simplify (List.concat [[coord];(fst b);(fst d);(fst g)])), (snd b) && (snd d) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement mangées et vérifie si chaque case autour nuit à sa survie*)
                          ) else ((Play.simplify (List.concat [[coord];(fst d);(fst g)])), (snd d) && (snd g))


                  ) else if (snd g) && not(List.mem ((fst coord)-1,(snd coord)) (fst g)) then
                    (
                      let h = (auxCountAreas board ((fst coord)-1,(snd coord)) player list) in (*h= case au dessus*)
                        if (snd h) && (not(List.mem ((fst coord)+1,(snd coord)) (fst g)) && not(List.mem ((fst coord)+1,(snd coord)) (fst h))) then
                          (
                            let b = (auxCountAreas board ((fst coord)+1,(snd coord)) player list) (*b= case en dessous*)
                              in ((Play.simplify (List.concat [[coord];(fst b);(fst h);(fst g)])), (snd b) && (snd h) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement mangées et vérifie si chaque case autour nuit à sa survie*)
                          ) else ((Play.simplify (List.concat [[coord];(fst h);(fst g)])), (snd h) && (snd g))

                    ) 
                    else if (snd g) && not(List.mem ((fst coord)+1,(snd coord)) (fst g)) then
                    (
                      let b = (auxCountAreas board ((fst coord)+1,(snd coord)) player list) (*b= case en dessous*)
                        in ((Play.simplify (List.concat [[coord];(fst b);(fst g)])), (snd b) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement mangées et vérifie si chaque case autour nuit à sa survie*)
                    ) else ((Play.simplify (List.concat [[coord];(fst g)])), (snd g))
          )
        |Some c when c = player.c -> ([],true)
        | _ -> ([],false) 
      )
    )

let countAreas (board : State.game_board) (player : Player.t) : float =
  let res = ref [] in 
  let n = Array.length board in
    for i=0 to n-1 do
      for j=0 to n-1 do
        if (board.(i)).(j) = (Some player.c) then 
        (
          let g = (auxCountAreas board ((i),((j)-1)) player []) (*g=case à sa gauche*)
          and d = (auxCountAreas board ((i),(j)+1) player []) (*d=case à sa droite*)
          and h = (auxCountAreas board ((i)-1,(j)) player []) (*h= case au dessus*)
          and b = (auxCountAreas board ((i)+1,(j)) player []) (*b= case en dessous*)
          in (
            if (snd g) then res:=(List.concat [!res;(fst g)]); (*Si le pion à gauche a été tué alors ajoute les pions à tuer dans la liste*)
            if (snd d) then res:=(List.concat [!res;(fst d)]);
            if (snd h) then res:=(List.concat [!res;(fst h)]);
            if (snd b) then res:=(List.concat [!res;(fst b)]);
          )
        )
      done;
    done;
    let listeunique = (Play.simplify !res) in (
      float_of_int (List.length listeunique) (* renvoie board destitué des pions morts de listeunique *)
    )

   (* updateScorePlayer board player compte le nombre de pierres associees a player, 
  et renvoie le player avec son score mis a jour (c'est a dire son score additionne au nombre de pierres qu'il a pose) *)
  let updateScorePlayer (board : State.game_board) (player : Player.t) : Player.t =
    player.score <- 
      player.score +. 
        countAreas board player +.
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