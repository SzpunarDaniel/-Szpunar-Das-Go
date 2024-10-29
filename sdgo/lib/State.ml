Open Array

module State = 
struct
  type game_state = char array array * player * player;;

  let init (n : int) (player1 : Player.t) (player2 : Player.t) : game_state = (Array.make n (Array.make n ' '), player1, player2);;
end