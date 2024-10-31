open State

module Error = 
struct
  type t = IllegalMove|OutOfBounds|IllegalDimension;;

  (** wrongMove game_state (x,y) renvoie une erreur en fonction de la position (x,y) dans le tableau de jeu.
  Les erreurs possibles sont : OutOfBounds (la position est hors du tableau) ou IllegalMove (la position n'est pas disponible) *)
  let wrongMove (game_state : State.game_state) (x,y : int*int) : t = 
    let (jeu,_,_) = game_state in
      let n = Array.length jeu in 
        if x < 0 || x >= n || y < 0 || y >= n then OutOfBounds else IllegalMove

end