open Player

module State = 
struct
  type game_state = ((Player.color option) Array.t Array.t) * Player.t * Player.t

  (* init n p1 p2 initialise un game_state contenant les informations du tableau de jeu (de taille n*n), et des deux joueurs. *)
  let init (n : int) (player1 : Player.t) (player2 : Player.t) : game_state = (Array.make n (Array.make n None), player1, player2)

  (* updateBoard board player (x,y) renvoie le board mis a jour en fonction du placement d'un pion de player.
     Si le pion place ferme une zone, supprime tous les pions morts adverses, et enleve les points du score de p2 *)
  let updateBoard (board : (Player.color option) Array.t Array.t) (player : Player.t) ((x,y) : int*int) : (Player.color option) Array.t Array.t =
    board.(x).(y) <- Some player.c; (* place aux coordonnées x y la couleur du joueur *)
    (* ajouter la partie qui supprime les pions mangés *)
    board (* renvoie board *)


  (* nextGameState game_state (x,y) renvoie le nouvel état de game_state après le placement d'un pion du premier joueur de game_state.
     inverse ensuite les joueurs dans le nouveau game_state puisque c'est au tour du joueur 2 (qui deviendra donc le joueur 1 et ainsi de suite) *)
  let nextGameState (game_state : game_state) (x,y : int*int) : game_state =
    let (board,p1,p2) = game_state in
      (updateBoard board p1 (x,y), p2, p1)

  (* let countscore (gamestate : game_state) (player : Player.t) : int = 0 (* A implémenter *) *)
end