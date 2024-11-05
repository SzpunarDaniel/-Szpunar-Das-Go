open State
open Error
open Player

module Outcome : 
sig
  type t = |Next of State.game_state|Error of Error.t|Endgame of Player.t
end