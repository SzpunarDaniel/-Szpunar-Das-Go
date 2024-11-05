
module Error = 
struct
  type t = IllegalMove|OutOfBounds|WrongInput

  (** wrongMove game_state (x,y) renvoie une erreur en fonction de la position (x,y) dans le tableau de jeu.
  Les erreurs possibles sont : OutOfBounds (la position est hors du tableau) ou IllegalMove (la position n'est pas disponible) *)
  let wrongMove gamestate (x,y : int*int) : t = 
    let (_,jeu,_,_) = gamestate in
      let n = Array.length jeu in 
        if x < 0 || x >= n || y < 0 || y >= n then OutOfBounds else IllegalMove (*Si les coordonnées sont hors du tableau alors il y a une erreur OutOfBounds sinon IllegalMove*)

end