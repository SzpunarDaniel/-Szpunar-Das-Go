
module View = 
struct
  type game_view = char array array;;
end

(*
Tour noir :
  A B C D E F
1 * * W * * *
2 * W X W * * 
3 B * W * * *
4 * * * B * *
5 * B * * * *
6 * * * * * * 

Tour blanc :
  A B C D E F
1 * * W * * *
2 * W * W * * 
3 B * W * * *
4 * * * B * *
5 * B * * * *
6 * * * * * * 
*)