open Player

module State : 
sig
  type game_state = (Player.color option) Array.t Array.t * Player.t * Player.t
  val init : int -> Player.t -> Player.t -> game_state
  val updateBoard : (Player.color option) Array.t Array.t -> Player.t -> (int*int) -> (Player.color option) Array.t Array.t
  val nextGameState : game_state -> (int*int) -> game_state
  (* val countscore : game_state -> Player.t -> int *)
end