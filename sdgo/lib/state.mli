open Player

module State : 
sig
  type game_board = (Player.color option) Array.t Array.t
  type game_state = game_board * game_board * Player.t * Player.t
  val init : unit -> game_state
  val simplify : 'a List.t -> 'a List.t
  val updateBoard : game_state -> (int*int) -> game_board
  val nextGameState : game_state -> (int*int) -> game_state
  val killInBoard : game_board -> (int*int) list -> game_board
  val matrixDeepCopy : 'a Array.t Array.t -> 'a Array.t Array.t
  val deepCopyGamestate : game_state -> game_state
  val koRule : game_state -> (int*int) -> bool
  val isDead : game_board -> (int*int) -> Player.t -> (int*int) List.t -> ((int*int) List.t)*bool
  val isAvailable : game_state -> (int*int) -> bool
end