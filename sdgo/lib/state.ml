open Player

module State = 
struct
  type game_state = ((Player.color option) Array.t Array.t) * Player.t * Player.t;;

  let init (n : int) (player1 : Player.t) (player2 : Player.t) : game_state = (Array.make n (Array.make n None), player1, player2);;

  (* let countscore (gamestate : game_state) (player : Player.t) : int = 0 (* A implémenter *) *)
end