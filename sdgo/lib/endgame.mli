open State
open Outcome
open Player

module Endgame : 
sig
  val deadStones : State.game_state -> State.game_state -> Outcome.t
  val auxDeadStones : State.game_state -> State.game_board ->  (int*int) -> unit
  val winner : State.game_state -> Player.t
  val updateScore : State.game_state -> State.game_state
  val updateScorePlayer : State.game_board -> Player.t -> Player.t
  val countAreas : State.game_board -> Player.t -> float
  val auxCountAreas : State.game_board -> (int*int) -> Player.t -> (int*int) List.t -> (((int*int) List.t)*bool)
end