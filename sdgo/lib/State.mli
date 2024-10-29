module State : 
sig
  type game_state
  val init : int -> Player.t -> Player.t -> game_state (** [init] Creates the playing board of size n * n such as 4 < n < 27 *)
end