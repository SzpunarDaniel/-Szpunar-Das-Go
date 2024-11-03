open Error
open Play
open Player
open State

module Outcome = 
struct
type t = (*Résultat d'une action*)
  |Next of State.game_state
  |Error of Error.t
  |Endgame of Player.t option
end

module Utilities =
struct
  (* act play gamestate permet de jouer un tour *)
  let act (play : Play.t) (gamestate : State.game_state) : Outcome.t =
    let (oldBoard,jeu,p1,p2) = gamestate in 
      match play with 
      |Pass -> if oldBoard = jeu then Endgame(None) (* A modifier None par le vainqueur de la partie (donc passer a la phase de choix des pierres mortes) *) 
                else Next(State.matrixDeepCopy jeu,jeu,p2,p1)
      |Resign -> Endgame(Some(p2))
      |Place (x,y) -> if (Play.isAvailable gamestate (x,y)) && (State.koRule gamestate (x,y)) then Next (State.nextGameState gamestate (x,y)) (* Renvoie le nouvel etat de game_state suite a l'action du joueur actuel *)
        else Error (Error.wrongMove gamestate (x,y)) (* Renvoie la correcte erreur en fonction du placement du pion *)
end