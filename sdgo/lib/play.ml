module Play = struct
  type t = Place of (int*int) | Pass | Resign

  let isDead (board : State.game_state) (coord : int * int) : bool = true (* à implémenter *)
end