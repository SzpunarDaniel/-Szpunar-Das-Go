open State
open Player
open Error

module Outcome = 
struct
type t = (*Résultat d'une action*)
  |Next of State.game_state
  |Error of Error.t
  |Endgame of Player.t option
end