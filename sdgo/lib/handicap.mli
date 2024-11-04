open State

module Handicap : 
sig
  val placeHandicaps : State.game_state -> int -> State.game_state
  val auxHandicap : State.game_state -> int
  val handicap : State.game_state -> State.game_state
end