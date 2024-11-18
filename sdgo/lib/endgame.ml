open State
open Player
open Outcome
open Input_receiver
open View

module Endgame =
struct

  (** auxCountAreas board coord player liste vérifie si une zone du goban 'board' appartient au joueur 'player' à partir de coordonnées 'coord' et 
  renvoie la liste des élément parcourus 'liste' (Donc la liste de la zone conquise) et un booléen vérifiant si la zone a été conquise
  Vérifie pour une coordonnée si elle est ennemie dans quel cas la zone n'est pas conquise , si l'emplacement est une pierre alliée 
  dans quel cas on ne cherche pas plus loin (on la considère comme une délimitation) ou alors regarde les intersections autour des
  coordonnées et ne rappelle la fonction que si les intersections parcourues précédentes ne renvoient pas false (donc qu'on est encore en trani de chercher une zone valide) et que la prochaine coordonnées n'a pas encore été visitée
  @param board : game_board : état du jeu
  @param coord : int*int : coordonnées de l'intersection à vérifier
  @param player : Player.t : joueur actuel
  @param liste : (int*int) List.t : liste des intersections parcourues
  @return ((int*int) List.t)*bool : liste des intersections parcourues et un booléen vérifiant si la zone a été conquise *)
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

  (**countAreas board player compte les intersections conquises par le joueur 'player' sur le goban 'board' et renvoie un float pour faciliter l'ajout des points
  @param board : game_board : état du jeu
  @param player : Player.t : joueur actuel
  @return float : nombre d'intersections conquises par le joueur *)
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

   (** updateScorePlayer board player compte le nombre de pierres associées à player et le nombre d'intersections conquises par le joueur 'player'
  puis renvoie le player avec son score mis a jour (c'est a dire son score additionné au nombre de pierres qu'il a pose et au nombre d'intersections conquises)
  @param board : game_board : état du jeu
  @param player : Player.t : joueur actuel
  @return Player.t : joueur actuel avec son score mis a jour *)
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

  (**  updateScore calcule et modifie le score des joueurs
  @param gamestate : game_state : état du jeu
  @return game_state : état du jeu après mise à jour des scores *)
  let updateScore (gamestate : State.game_state) : State.game_state = 
    let (oldBoard,board,p1,p2) = gamestate in (oldBoard, board, updateScorePlayer board p1, updateScorePlayer board p2)
  
  (** winner gamestate renvoie le joueur gagnant selon le score
  @param gamestate : game_state : état du jeu
  @return Player.t : joueur gagnant *)
  let winner gamestate : Player.t =
    let (_,_,p1,p2) = updateScore gamestate in
    if p1.score > p2.score then p1
    else p2

  (** auxDeadStones gamestatecopy actualboard (x,y) change le goban actuel 'actualboard' selon les informations entrées par le joueur '(x,y)' 
  et le gamestate initial 'gamestatecopy' tout en vérifiant qu'on sélectionne une pierre existante
  @param gamestatecopy : game_state : état du jeu
  @param actualboard : game_board : état du jeu
  @param (x,y) : int*int : coordonnées de l'intersection à vérifier *)
  let auxDeadStones gamestatecopy actualboard (x,y) =
    let (_,originalboard,_,_) = gamestatecopy in
      if actualboard.(x).(y) <> None then (*Si une pierre est présente sur le goban actuel*)
        actualboard.(x).(y) <- None (*On la considère comme morte*)
      else match originalboard.(x).(y) with
      |None -> raise (Failure "Il n'y a jamais eu de pierre ici \n") (*Si il n'y a pas eu de pierre ici initialement alors renvoie une erreur*)
      |Some _ -> actualboard.(x).(y) <- originalboard.(x).(y) (*Sinon remet la pierre qu'il y avait originellement*)

  (** deadStones gamestate gamestatecopy permet de faire la phase des pierres mortes , donc soit choisir quelles pierres sont mortes 
  , soit finir la partie , soit reprendre la partie là où elle s'est finie si il n'y a pas eu d'accord entre joueurs
  @param gamestate : game_state : état du jeu
  @param gamestatecopy : game_state : état du jeu
  @return Outcome.t : fin de partie ou prochain tour *)
  let rec deadStones gamestate gamestatecopy : Outcome.t = 
    View.clear();View.display(View.viewDeadStones gamestatecopy gamestate); (*Affiche le goban à chaque fois pour plus de compréhension*)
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
            View.clear();print_endline a;View.display(View.view gamestate);
            deadStones gamestate gamestatecopy
end 

(* Tests *)

let board = Array.make_matrix 9 9 None
let gamestate = (board, board, { Player.c = Player.B; score = 0. }, { Player.c = Player.W; score = 7.5 })

(*auxCountAreas*)
let%test "auxCountAreas" =
  let gamestatecopy = State.deepCopyGamestate gamestate in 
  let (_,board,p1,p2) = gamestatecopy in
  board.(2).(0) <- Some p1.c;
  board.(0).(1) <- Some p1.c;
  board.(1).(1) <- Some p1.c;
  (Endgame.auxCountAreas board (0,0) p1 [] = ([(0,0);(1,0)],true)) && (*La zone est au joueur 1*)
  (Endgame.auxCountAreas board (0,0) p2 [] = ([(0,0)],false)) && (*La zone n'appartient pas au joueur 2*)
  (Endgame.auxCountAreas board (2,0) p1 [] = ([],true)) && (*On regarde une pierre*)
  (Endgame.auxCountAreas board (-1,0) p2 [] = ([],true)) (*On regarde hors du goban*)

(*countAreas*)
let%test "countAreas" =
  let gamestatecopy = State.deepCopyGamestate gamestate in 
  let (_,board,p1,p2) = gamestatecopy in
  board.(2).(0) <- Some p1.c;
  board.(0).(1) <- Some p1.c;
  board.(1).(1) <- Some p1.c;
  board.(0).(0) <- Some p2.c;
  (Endgame.countAreas board p1 = 76.) && (*Nombre d'intersections possédées par le joueur 1*)
  (Endgame.countAreas board p2 = 0.) (*Nombre d'intersections possédées par le joueur 2*)

(*updateScorePlayer*)
let%test "updateScorePlayer" =
  let gamestatecopy = State.deepCopyGamestate gamestate in 
  let (_,board,p1,p2) = gamestatecopy in
  board.(2).(0) <- Some p1.c;
  board.(0).(1) <- Some p1.c;
  board.(1).(1) <- Some p1.c;
  board.(0).(0) <- Some p2.c;
  ((Endgame.updateScorePlayer board p1).score = 79.) && (*Score du joueur 1*)
  ((Endgame.updateScorePlayer board p2).score = 8.5) (*Score du joueur 2*)

(*updateScore*)
let%test "updateScore" =
  let gamestatecopy = State.deepCopyGamestate gamestate in 
  let (oldboard,board,p1,p2) = gamestatecopy in
  board.(2).(0) <- Some p1.c;
  board.(0).(1) <- Some p1.c;
  board.(1).(1) <- Some p1.c;
  board.(0).(0) <- Some p2.c;
  (Endgame.updateScore gamestatecopy = (oldboard,board,{Player.c = Player.B;score=79.},{Player.c = Player.W;score=8.5}))

(*winner*)
let%test "winner" =
  let gamestatecopy = State.deepCopyGamestate gamestate in 
  let (oldboard,board,_,_) = gamestatecopy in (*L'égalité n'est pas possible dû au demi point du deuxième joueur*)
  (Endgame.winner (oldboard,board,{Player.c = Player.B;score=79.},{Player.c = Player.W;score=90.5}) = {Player.c = Player.W;score=90.5}) && (*Le joueur 2 a gagné*)
  (Endgame.winner (oldboard,board,{Player.c = Player.B;score=90.5},{Player.c = Player.W;score=79.}) = {Player.c = Player.B;score=90.5}) (*Le joueur 1 a gagné*)

(*auxDeadStones*)
let%test "auxDeadStones" =
  let gamestatecopy = State.deepCopyGamestate gamestate in 
  let (oldboard,board,p1,p2) = gamestatecopy in
  oldboard.(0).(0) <- Some p2.c;
  board.(0).(0) <- Some p2.c;
  oldboard.(1).(1) <- Some p2.c;
  oldboard.(2).(2) <- Some p1.c;
  board.(2).(2) <- Some p1.c;
  oldboard.(3).(3) <- Some p1.c;
  Endgame.auxDeadStones (oldboard,oldboard,p1,p2) board (0,0); (*Considère la pierre blanche en A1 comme morte*)
  Endgame.auxDeadStones (oldboard,oldboard,p1,p2) board (1,1); (*Reconsidère la pierre blanche en B2 comme finalement vivante*)
  Endgame.auxDeadStones (oldboard,oldboard,p1,p2) board (2,2); (*Considère la pierre noire en C3 comme morte*)
  Endgame.auxDeadStones (oldboard,oldboard,p1,p2) board (3,3); (*Reconsidère la pierre noire en D4 comme finalement vivante*)
  (board.(0).(0) = None) && (*Pierre blanche passée de vivante à morte*)
  (board.(1).(1) = Some p2.c) && (*Pierre blanche passée de morte à vivante*)
  (board.(2).(2) = None) && (*Pierre noire passée de vivante à morte*)
  (board.(3).(3) = Some p1.c) && (*Pierre noire passée de morte à vivante*)
  (try (Endgame.auxDeadStones (oldboard,oldboard,p1,p2) board (5,5))=() with |_ -> true) (*Erreur dans le cas où on sélectionne une intersection vide*)