open State
open Player
open Outcome
open Input_receiver
open View

module Endgame =
struct

  (*auxCountAreas board coord player liste vérifie si une zone du goban 'board' appartient au joueur 'player' à partir de coordonnées 'coord' et 
  renvoie la liste des élément parcourus 'liste' (Donc la liste de la zone conquise) et un booléen vérifiant si la zone a été conquise*)
  let rec auxCountAreas (board : State.game_board) (coord : int * int) (player : Player.t) (liste : (int*int) List.t): (((int*int) List.t)*bool) = 
    (
      (*Intersection déjà parcourue ou hors zone de jeu alors considérée comme pierre du pierre du joueur*)
      if (List.mem coord liste || (let n=(Array.length board) in ((fst coord)>n-1 || (fst coord)<0 || (snd coord)>n-1 || (snd coord)<0))) then ([],true)
      else 
      (
        match (board.(fst coord)).(snd coord) with
        |None-> (*L'intersection est libre alors possiblement appartenant à un joueur , on regarde autour*)
          (
            let list = coord::liste in (*Ajoute l'intersection à la liste des intersections parcourues*)
              let g = (auxCountAreas board ((fst coord),((snd coord)-1)) player list) in (*Vérifie si les intersections autour sont conquises (g=case à sa gauche)*)
                if (snd g) && not(List.mem ((fst coord),(snd coord)+1) (fst g)) then (*Vérifie si on doit visiter l'intersection de droite , donc si celle de gauche est conquise et que celle de droite n'est pas encore visitée*)
                  (
                    let d = (auxCountAreas board ((fst coord),(snd coord)+1) player list) in (*d=intersection à sa droite*)
                      if (snd d) && not(List.mem ((fst coord)-1,(snd coord)) (fst g)) && not(List.mem ((fst coord)-1,(snd coord)) (fst d)) then
                        (
                          let h = (auxCountAreas board ((fst coord)-1,(snd coord)) player list) in (*h= intersection au dessus*)
                            if (snd h) && not(List.mem ((fst coord)+1,(snd coord)) (fst g)) && not(List.mem ((fst coord)+1,(snd coord)) (fst d)) && not(List.mem ((fst coord)+1,(snd coord)) (fst h)) then
                              (
                                let b = (auxCountAreas board ((fst coord)+1,(snd coord)) player list) (*b= intersection en dessous*)
                                  in ((State.simplify (List.concat [[coord];(fst b);(fst h);(fst d);(fst g)])), (snd b) && (snd h) && (snd d) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement conquises et vérifie si chaque intersection autour est conquise (donc conquiert l'intersection actuelle)*)
                              

                              ) else ((State.simplify (List.concat [[coord];(fst h);(fst d);(fst g)])), (snd h) && (snd d) && (snd g)) (*Pas besoin de regarder l'intersection du bas*)


                        ) else if (snd d) && not(List.mem ((fst coord)+1,(snd coord)) (fst g)) && not(List.mem ((fst coord)+1,(snd coord)) (fst d)) then (*Pas besoin de regarder l'intersection du haut*)
                          (
                            let b = (auxCountAreas board ((fst coord)+1,(snd coord)) player list) (*b= case en dessous*)
                              in ((State.simplify (List.concat [[coord];(fst b);(fst d);(fst g)])), (snd b) && (snd d) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement conquises et vérifie si chaque intersection autour est conquise (donc conquiert l'intersection actuelle)*)
                          ) else ((State.simplify (List.concat [[coord];(fst d);(fst g)])), (snd d) && (snd g)) (*Pas besoin de regarder l'intersection du bas*)


                  ) else if (snd g) && not(List.mem ((fst coord)-1,(snd coord)) (fst g)) then (*Pas besoin de regarder l'intersection de droite*)
                    (
                      let h = (auxCountAreas board ((fst coord)-1,(snd coord)) player list) in (*h= case au dessus*)
                        if (snd h) && (not(List.mem ((fst coord)+1,(snd coord)) (fst g)) && not(List.mem ((fst coord)+1,(snd coord)) (fst h))) then
                          (
                            let b = (auxCountAreas board ((fst coord)+1,(snd coord)) player list) (*b= case en dessous*)
                              in ((State.simplify (List.concat [[coord];(fst b);(fst h);(fst g)])), (snd b) && (snd h) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement conquises et vérifie si chaque intersection autour est conquise (donc conquiert l'intersection actuelle)*)
                          ) else ((State.simplify (List.concat [[coord];(fst h);(fst g)])), (snd h) && (snd g)) (*Pas besoin de regarder l'intersection du bas*)

                    ) 
                    else if (snd g) && not(List.mem ((fst coord)+1,(snd coord)) (fst g)) then (*Pas besoin de regarder l'intersection du haut*)
                    (
                      let b = (auxCountAreas board ((fst coord)+1,(snd coord)) player list) (*b= case en dessous*)
                        in ((State.simplify (List.concat [[coord];(fst b);(fst g)])), (snd b) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement conquises et vérifie si chaque intersection autour est conquise (donc conquiert l'intersection actuelle)*)
                    ) else ((State.simplify (List.concat [[coord];(fst g)])), (snd g)) (*Pas besoin de regarder l'intersection du bas*)
          )
        |Some c when c = player.c -> ([],true) (*Si l'intersection contient une pierre du joueur alors elle aide à conquierir la zone*)
        | _ -> ([],false) (*Si l'intersection contient une pierre du joueur adverse alors la zone n'est pas conquise*)
      )
    )

  (*countAreas board player compte les intersections conquises par le joueur 'player' sur le goban 'board' et renvoie un float pour faciliter l'ajout des points*)
  let countAreas (board : State.game_board) (player : Player.t) : float =
    let res = ref [] in (*Liste qui contient les intersections conquises*)
    let n = Array.length board in
      for i=0 to n-1 do
        for j=0 to n-1 do
          if (board.(i)).(j) = (Some player.c) then 
          (
            let g = (auxCountAreas board ((i),((j)-1)) player []) (*g=intersection à sa gauche*)
            and d = (auxCountAreas board ((i),(j)+1) player []) (*d=intersection à sa droite*)
            and h = (auxCountAreas board ((i)-1,(j)) player []) (*h=intersection au dessus*)
            and b = (auxCountAreas board ((i)+1,(j)) player []) (*b=intersection en dessous*)
            in (
              if (snd g) then res:=(List.concat [!res;(fst g)]); (*Si la pierre à gauche a été conquise alors ajoute la zone conquise dans la liste*)
              if (snd d) then res:=(List.concat [!res;(fst d)]);
              if (snd h) then res:=(List.concat [!res;(fst h)]);
              if (snd b) then res:=(List.concat [!res;(fst b)]);
            )
          )
        done;
      done;
      let listeunique = (State.simplify !res) in ( (*Enlève les doublons de la liste des intersection conquises par lle joueur 'player'*)
        float_of_int (List.length listeunique) (* renvoie un float représentant le nombre d'intersections conquises*)
      )

   (* updateScorePlayer board player compte le nombre de pierres associées à player et le nombre d'intersections conquises par le joueur 'player'
  puis renvoie le player avec son score mis a jour (c'est a dire son score additionné au nombre de pierres qu'il a pose et au nombre d'intersections conquises) *)
  let updateScorePlayer (board : State.game_board) (player : Player.t) : Player.t =
    player.score <- 
      player.score +. (*Score actuel du joueur*)
        countAreas board player +. (*Nombre d'intersections conquises pas le joueur*)
          Array.fold_left (fun x y -> x +. Array.fold_left (fun a b ->  (*Nombres de pierres présentes sur le goban du joueur*)
                                            match b with 
                                            |Some Player.B -> if player.c = Player.B then a +. 1. else a +. 0. 
                                            |Some Player.W -> if player.c = Player.W then a +. 1. else a +. 0.
                                            |_ -> a +. 0.) 0. y) 
                          0. board;
    player 

  (* updateScore calcule et modifie le score des joueurs *)
  let updateScore (gamestate : State.game_state) : State.game_state = 
    let (oldBoard,board,p1,p2) = gamestate in (oldBoard, board, updateScorePlayer board p1, updateScorePlayer board p2)
  
  (*winner gamestate renvoie le joueur gagnant selon le score*)
  let winner gamestate : Player.t =
    let (_,_,p1,p2) = updateScore gamestate in
    if p1.score > p2.score then p1
    else p2

  (*auxDeadStones gamestatecopy actualboard (x,y) change le goban actuel 'actualboard' selon les informations entrées par le joueur '(x,y)' 
  et le gamestate initial 'gamestatecopy' tout en vérifiant qu'on sélectionne une pierre existante*)
  let auxDeadStones gamestatecopy actualboard (x,y) =
    let (_,originalboard,_,_) = gamestatecopy in
      if actualboard.(x).(y) <> None then (*Si une pierre est présente sur le goban actuel*)
        actualboard.(x).(y) <- None (*On la considère comme morte*)
      else match originalboard.(x).(y) with
      |None -> raise (Failure "Il n'y a jamais eu de pierre ici \n") (*Si il n'y a pas eu de pierre ici initialement alors renvoie une erreur*)
      |Some _ -> actualboard.(x).(y) <- originalboard.(x).(y) (*Sinon remet la pierre qu'il y avait originellement*)

  (*deadStones gamestate gamestatecopy permet de faire la phase des pierres mortes , donc soit choisir quelles pierres sont mortes 
  , soit finir la partie , soit reprendre la partie là où elle s'est finie si il n'y a pas eu d'accord entre joueurs*)
  let rec deadStones gamestate gamestatecopy : Outcome.t = 
    View.display(View.viewDeadStones gamestatecopy gamestate); (*Affiche le goban à chaque fois pour plus de compréhension*)
    let (_,board,_,_) = gamestate in 
      let coord = (Input_receiver.askDeadStones (Array.length board)) in (*Demande l'action du joueur*)
        match coord with
        |(-1,_) -> Outcome.Endgame(winner gamestate) (*Signifie que les joueurs ont choisi "Ok" et donc que la partie est finie et qu'on choisi le gagnant*)
        |(-2,_) -> Outcome.Next(gamestatecopy) (*Signifie que les joueurs ont choisi "Reprendre" et donc que la partie va reprendre son cours*)
        |_ -> (*Signifique que les joueurs ont choisi des coordonnées*)
          try 
            auxDeadStones gamestatecopy board coord; (*On vérifie si les coordonnées sont correctes et on éxecute l'action en conséquence*)
            deadStones gamestate gamestatecopy (*On redemande au joueur une action*)
          with 
          |Failure a -> 
            print_endline a;
            deadStones gamestate gamestatecopy
end 