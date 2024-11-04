open State

module Error : 
sig
  type t = IllegalMove|OutOfBounds|WrongInput
  val wrongMove : State.game_state -> (int*int) -> t
end