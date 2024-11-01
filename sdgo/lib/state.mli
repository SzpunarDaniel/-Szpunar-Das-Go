open Player

module State : 
sig
  type game_state = (Player.color option) Array.t Array.t * (Player.color option) Array.t Array.t * Player.t * Player.t
  val init : int -> Player.t -> Player.t -> game_state
  val updateBoard : game_state -> (int*int) -> (Player.color option) Array.t Array.t
  val nextGameState : game_state -> (int*int) -> game_state
  val killInBoard : (Player.color option) Array.t Array.t -> (int*int) list -> (Player.color option) Array.t Array.t
  val koRule : game_state -> (int*int) -> bool
  (* val countscore : game_state -> Player.t -> int *)
end