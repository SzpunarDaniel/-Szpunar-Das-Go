open State
open Outcome

module Play : 
sig
  type t = Place of (int*int) | Pass | Resign
  val act : t -> State.game_state -> Outcome.t
  val askAction : State.game_state -> Outcome.t
end