open State
open Error
open Player

module Outcome = 
struct
type t = (*Résultat d'une action*)
  |Next of State.game_state (*Prochain tour*)
  |Error of Error.t (*Erreur*)
  |Endgame of Player.t (*Fin de partie avec victoire d'un joueur (égalité impossible au jeu de go)*)
end