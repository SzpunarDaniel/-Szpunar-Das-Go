open State
open Player

module View : 
sig
  type game_view = string array array * Player.color
  val view : State.game_state -> game_view
  val viewDeadStones : State.game_state -> State.game_state -> game_view
  val display : game_view -> unit
  val afficheRegle : unit -> unit
  val clear : unit -> unit
end