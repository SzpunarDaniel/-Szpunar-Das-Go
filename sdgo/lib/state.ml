open Input_receiver
open Play
open Player

module State = 
struct
  type game_board = ((Player.color option) Array.t Array.t)
  type game_state = game_board * game_board * Player.t * Player.t

  (* init initialise un game_state contenant les informations du tableau de jeu (de taille n*n, avec n demandé au joueur), et des deux joueurs. *)
  let init : game_state = 
    print_string "Choississez la taille du plateau : 9x9, 13x13 ou 19x19 (entrez seulement 9, 13 ou 19) : ";
    let n = Input_receiver.askBoardSize () in
      (Array.make_matrix n n None, Array.make_matrix n n None, {c=Player.B;score=0.}, {c=Player.W;score=7.5})

  (* matrixDeepCopy matrix renvoie une copie profonde d'une matrice *)
  let matrixDeepCopy (matrix : 'a Array.t Array.t) =
    let n = Array.length matrix in
      Array.init n (fun x -> Array.init n (fun y -> matrix.(x).(y)))

  (* deepCopyGamestate gamestate renvoie une copie profonde de gamestate *)
  let deepCopyGamestate gamestate =
    let (oldBoard,board,p1,p2) = gamestate in (matrixDeepCopy oldBoard, matrixDeepCopy board, Player.deepCopy p1, Player.deepCopy p2)

  let rec killInBoard (board : game_board) (liste : (int*int) list) : game_board =
    match liste with
    |[] -> board
    |h::t -> board.(fst h).(snd h) <- None; (killInBoard board t)

  (* updateBoard gamestate (x,y) renvoie le board mis a jour en fonction du placement d'un pion du joueur qui joue.
     Si le pion place ferme une zone, supprime tous les pions morts adverses, et implémente le nombre de pion mangés au joueur *)
  let updateBoard (gamestate : game_state) ((x,y) : int*int) : game_board =
    let (_,board,p1,p2) = gamestate in (
      board.(x).(y) <- Some p1.c; (* place aux coordonnées x y la couleur du joueur *)
      let g = (Play.isDead board ((x),((y)-1)) p2 []) (*g=case à sa gauche*)
      and d = (Play.isDead board ((x),(y)+1) p2 []) (*d=case à sa droite*)
      and h = (Play.isDead board ((x)-1,(y)) p2 []) (*h= case au dessus*)
      and b = (Play.isDead board ((x)+1,(y)) p2 []) (*b= case en dessous*)
      in (
        let liste = ref [] in (
          if (snd g) then liste:=(List.concat [!liste;(fst g)]); (*Si le pion à gauche a été tué alors ajoute les pions à tuer dans la liste*)
          if (snd d) then liste:=(List.concat [!liste;(fst d)]);
          if (snd h) then liste:=(List.concat [!liste;(fst h)]);
          if (snd b) then liste:=(List.concat [!liste;(fst b)]);
          let listeunique = (Play.simplify !liste) in (
            (killInBoard board listeunique) (* renvoie board destitué des pions morts de listeunique *)
          )
        )
      )
    )


  (* nextGameState game_state (x,y) renvoie le nouvel état de game_state après le placement d'un pion du premier joueur de game_state.
     inverse ensuite les joueurs dans le nouveau game_state puisque c'est au tour du joueur 2 (qui deviendra donc le joueur 1 et ainsi de suite) *)
  let nextGameState (gamestate : game_state) (x,y : int*int) : game_state =
    let (_,board,p1,p2) = gamestate in
      (matrixDeepCopy board, updateBoard gamestate (x,y), p2, p1)


  (* placeHandicaps gamestate n permet de placer n+1 pierres noires sur le tableau en guise de handicap *)
  let rec placeHandicaps gamestate n : game_state = 
    print_int n; print_string " : "; (* prints "n : " to show the nth stone to be placed *)
    try 
      let (_,board,p1,p2) = gamestate in
        let coord = Input_receiver.askCoordinates (Array.length board) in
          let b = updateBoard gamestate coord in if n = 0 then (matrixDeepCopy b, b, p1, p2) else placeHandicaps (matrixDeepCopy b, b, p1, p2) (n-1)
    with
    |Failure a -> print_string a; placeHandicaps gamestate n
    |_ -> print_string "Erreur, veuillez entrer de nouveau vos coordonnées.\n"; placeHandicaps gamestate n
    


  (* koRule gamestate (x,y) renvoie un booleen, vrai si la regle du ko est respectee et faux sinon. 
     La regle du ko ne permet pas au joueur de faire un mouvement qui remet le jeu a son etat precedent. *)
  let koRule (gamestate : game_state) ((x,y) : int*int) : bool =
    let (oldBoard,_,_,_) = gamestate in
      oldBoard <> (updateBoard (deepCopyGamestate gamestate) (x,y))

end