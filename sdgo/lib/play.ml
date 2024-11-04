open State
open Outcome
open Endgame
open Error
open Input_receiver

module Play = struct
  type t = Place of (int*int) | Pass | Resign

    (* act play gamestate permet de jouer un tour et renvoie son dénouement Outcome*)
  let act (play : t) (gamestate : State.game_state) : Outcome.t =
    let (oldBoard,board,p1,p2) = gamestate in 
      match play with 
      (*Le joueur p1 a passé son tour*)
      |Pass -> if oldBoard = board then let newgamestate = (State.matrixDeepCopy board,board,p2,p1) in (*Si on passe deux fois de suite (Donc on passe alors que le goban est le même que celui d'avant)*)
                  Endgame.deadStones newgamestate (State.deepCopyGamestate newgamestate) (*On passe à la phase des pierres mortes*) 
                else Outcome.Next(State.matrixDeepCopy board,board,p2,p1) (*Si c'est la première fois qu'on passe d'affilé alors c'est au tour du prochain joueur*)
      |Resign -> let (_,_,_,p2) = Endgame.updateScore gamestate in Outcome.Endgame(p2) (*Si on abandonne alors l'autre joueur a gagné après avoir calculé son score*)
      |Place (x,y) -> if (State.isAvailable gamestate (x,y)) && (State.koRule gamestate (x,y)) then Outcome.Next (State.nextGameState gamestate (x,y)) (* Renvoie le nouvel etat de game_state suite a l'action du joueur actuel si c'est un placement correct *)
        else Outcome.Error (Error.wrongMove gamestate (x,y)) (* Renvoie la correcte erreur en fonction du placement de la pierre *)

  (*askAction gamestate demande l'action du joueur et déroule un tour avec la fonction act en fonction du choix du joueur*)
  let askAction gamestate =
    let (_,board,_,_) = gamestate in
    print_endline "Que voulez vous faire : Placer (Ex:A1) , Pass (Passer son tour) , Resign (Abandonner) :";
    match read_line() with 
        |"Pass" -> act Pass gamestate
        |"Resign" -> act Resign gamestate
        |s -> try act (Place(Input_receiver.tuple_of_coordinates s (Array.length board))) gamestate with |_ -> Outcome.Error(Error.WrongInput) (*Vérifie si ce sont des coordonnées et sinon renvoie une outcome Error*)

end