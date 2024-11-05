open Input_receiver
open Player

module State = 
struct
  type game_board = ((Player.color option) Array.t Array.t)
  type game_state = game_board * game_board * Player.t * Player.t

  (* init initialise un game_state contenant les informations du goban (de taille n*n, avec n demandé au joueur), et des deux joueurs. *)
  let init () : game_state = 
    print_string "Choississez la taille du plateau : 9x9, 13x13 ou 19x19 (entrez seulement 9, 13 ou 19) : ";
    let n = Input_receiver.askBoardSize () in
      ([||], Array.make_matrix n n None, {c=Player.B;score=0.}, {c=Player.W;score=7.5}) (*Le komi de base est de 7.5 points pour le deuxième joueur*)

   (*Enlève les doublons d'une liste*)
   let rec simplify liste = 
    match liste with
    |[] -> []
    |h::d -> h::(simplify (List.filter (fun a -> a<>h) d)) (*Appelle simplifie avec la liste destituée des doublons du premier élément*)

  (* matrixDeepCopy matrix renvoie une copie profonde d'une matrice *)
  let matrixDeepCopy (matrix : 'a Array.t Array.t) =
    let n = Array.length matrix in
      Array.init n (fun x -> Array.init n (fun y -> matrix.(x).(y)))

  (* deepCopyGamestate gamestate renvoie une copie profonde de gamestate *)
  let deepCopyGamestate gamestate =
    let (oldBoard,board,p1,p2) = gamestate in (matrixDeepCopy oldBoard, matrixDeepCopy board, Player.deepCopy p1, Player.deepCopy p2)

  (*Verifie si une zone est mangée à partir d'une intersection pour un joueur player et renvoie la liste des pierres 
  du joueur eventuellement mangées et un booleen vérifiant si la zone a été mangée ou non*)
  let rec isDead (board : game_board) (coord : int * int) (player : Player.t) (liste : (int*int) List.t): (((int*int) List.t)*bool) = 
    (
      (*intersection déjà parcourue ou hors zone de jeu alors elle est considérée comme dangereuse*)
      if (List.mem coord liste || (let n=(Array.length board) in ((fst coord)>n-1 || (fst coord)<0 || (snd coord)>n-1 || (snd coord)<0))) then ([],true)
      else 
      (
        match (board.(fst coord)).(snd coord) with
        |None -> ([],false) (*Pas de pierre alors la zone n'est pas fermée et donc rien n'est mangé*)
        |Some c when c = player.c -> (*On tombe sur un pierre du joueur*)
          (
            let list = coord::liste in (*On ajoute l'intersection dans la liste des intersections parcourues *)
              let g = (isDead board ((fst coord),((snd coord)-1)) player list) in (*Vérifie si les intersections autour sont mortelles (g=intersections à sa gauche)*)
                if (snd g) && not(List.mem ((fst coord),(snd coord)+1) (fst g)) then (*Si l'élément à gauche est dangereux mais qu'on a pas encore parcouru l'élément à droite*)
                  (
                    let d = (isDead board ((fst coord),(snd coord)+1) player list) in (*d=intersection à sa droite*)
                      if (snd d) && not(List.mem ((fst coord)-1,(snd coord)) (fst g)) && not(List.mem ((fst coord)-1,(snd coord)) (fst d)) then
                        (
                          let h = (isDead board ((fst coord)-1,(snd coord)) player list) in (*h= intersection au dessus*)
                            if (snd h) && not(List.mem ((fst coord)+1,(snd coord)) (fst g)) && not(List.mem ((fst coord)+1,(snd coord)) (fst d)) && not(List.mem ((fst coord)+1,(snd coord)) (fst h)) then
                              (
                                let b = (isDead board ((fst coord)+1,(snd coord)) player list) (*b= intersection en dessous*)
                                  in ((simplify (List.concat [[coord];(fst b);(fst h);(fst d);(fst g)])), (snd b) && (snd h) && (snd d) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement mangées et vérifie si chaque intersection autour nuit à sa survie (donc si la pierre est morte)*)
                              

                              ) else ((simplify (List.concat [[coord];(fst h);(fst d);(fst g)])), (snd h) && (snd d) && (snd g)) (*Pas besoin de regarder l'intersection du bas*)


                        ) else if (snd d) && not(List.mem ((fst coord)+1,(snd coord)) (fst g)) && not(List.mem ((fst coord)+1,(snd coord)) (fst d)) then (*Pas besoin de regarder l'intersection du haut*)
                          (
                            let b = (isDead board ((fst coord)+1,(snd coord)) player list) (*b= intersection en dessous*)
                              in ((simplify (List.concat [[coord];(fst b);(fst d);(fst g)])), (snd b) && (snd d) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement mangées et vérifie si chaque intersection autour nuit à sa survie*)
                          ) else ((simplify (List.concat [[coord];(fst d);(fst g)])), (snd d) && (snd g)) (*Pas besoin de regarder l'intersection du bas*)


                  ) else if (snd g) && not(List.mem ((fst coord)-1,(snd coord)) (fst g)) then (*Pas besoin de regarder l'intersection de droite*)
                    (
                      let h = (isDead board ((fst coord)-1,(snd coord)) player list) in (*h= intersection au dessus*)
                        if (snd h) && (not(List.mem ((fst coord)+1,(snd coord)) (fst g)) && not(List.mem ((fst coord)+1,(snd coord)) (fst h))) then
                          (
                            let b = (isDead board ((fst coord)+1,(snd coord)) player list) (*b= intersection en dessous*)
                              in ((simplify (List.concat [[coord];(fst b);(fst h);(fst g)])), (snd b) && (snd h) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement mangées et vérifie si chaque intersection autour nuit à sa survie*)
                          ) else ((simplify (List.concat [[coord];(fst h);(fst g)])), (snd h) && (snd g)) (*Pas besoin de regarder l'intersection du bas*)

                    ) 
                    else if (snd g) && not(List.mem ((fst coord)+1,(snd coord)) (fst g)) then (*Pas besoin de regarder l'intersection du haut*)
                    (
                      let b = (isDead board ((fst coord)+1,(snd coord)) player list) (*b= intersection en dessous*)
                        in ((simplify (List.concat [[coord];(fst b);(fst g)])), (snd b) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement mangées et vérifie si chaque intersection autour nuit à sa survie*)
                    ) else ((simplify (List.concat [[coord];(fst g)])), (snd g)) (*Pas besoin de regarder l'intersection du bas*)
          )
        | _ -> ([],true) (*Pierre adverse donc considéré comme dangereux*)
      )
    )


  (*Vérifie si une pierre du joueur qui joue est placable sur la intersection 'coord' sur le tableau de jeu de 'gamestate'*)
  let isAvailable gamestate (coord : int * int) : bool =
    let (_,jeu,p1,p2) = gamestate in
    (
      let n = Array.length jeu in if (fst coord) < 0 || (fst coord) > n-1 || (snd coord) < 0 || (snd coord) > n-1 then false (* si l'intersection actuelle est hors des limites alors elle n'est pas disponible *)
      else
        jeu.(fst coord).(snd coord) = None &&  (*L'intersection est vide*)
        (
          (
            not ( (*Vérifie si placer une pierre ici la tuerait*)
              let liste = [coord] in 
              (
                let g = (isDead jeu ((fst coord),(snd coord)-1) p1 liste) 
                and d = (isDead jeu ((fst coord),(snd coord)+1) p1 liste) 
                and h = (isDead jeu ((fst coord)-1,(snd coord)) p1 liste) 
                and b = (isDead jeu ((fst coord)+1,(snd coord)) p1 liste) 
                in ((snd b) && (snd h) && (snd d) && (snd g))
              )
            )
          ) || ( (*Ou alors si placer la pierre ici la tuerait , on peut la placer si elle tue une autre pierre*)
            let liste = [coord] in (*Vérifie si placer une pierre ici tuerait une pierre adverse*)
            (
              let g = (isDead jeu ((fst coord),(snd coord)-1) p2 liste) 
              and d = (isDead jeu ((fst coord),(snd coord)+1) p2 liste) 
              and h = (isDead jeu ((fst coord)-1,(snd coord)) p2 liste) 
              and b = (isDead jeu ((fst coord)+1,(snd coord)) p2 liste) 
              in ((snd b) || (snd h) || (snd d) || (snd g))
            )
          )
        )
    )

  (*killInBoard board liste remplace chaque intersection de la liste par None dans board et permet donc de tuer une zone puis renvoie le nouveau goban*)
  let rec killInBoard (board : game_board) (liste : (int*int) list) : game_board =
    match liste with
    |[] -> board
    |h::t -> board.(fst h).(snd h) <- None; (killInBoard board t)


  (* updateBoard gamestate (x,y) renvoie le board mis a jour en fonction du placement d'une pierre du joueur qui joue.
     Si la pierre placée ferme une zone, supprime toutes les pierres mortes adverses et renvoie le nouveau goban *)
  let updateBoard (gamestate : game_state) ((x,y) : int*int) : game_board =
    let (_,board,p1,p2) = gamestate in (
      board.(x).(y) <- Some p1.c; (* place aux coordonnées x y la couleur du joueur *)
      let g = (isDead board ((x),((y)-1)) p2 []) (*g=intersection à sa gauche*)
      and d = (isDead board ((x),(y)+1) p2 []) (*d=intersection à sa droite*)
      and h = (isDead board ((x)-1,(y)) p2 []) (*h= intersection au dessus*)
      and b = (isDead board ((x)+1,(y)) p2 []) (*b= intersection en dessous*)
      in (
        let liste = ref [] in (
          if (snd g) then liste:=(List.concat [!liste;(fst g)]); (*Si la pierre à gauche a été tuée alors ajoute les pierres à tuer dans la liste*)
          if (snd d) then liste:=(List.concat [!liste;(fst d)]);
          if (snd h) then liste:=(List.concat [!liste;(fst h)]);
          if (snd b) then liste:=(List.concat [!liste;(fst b)]);
          let listeunique = (simplify !liste) in (
            (killInBoard board listeunique) (* renvoie board destitué des pierres mortes de listeunique *)
          )
        )
      )
    )


  (* nextGameState game_state (x,y) renvoie le nouvel état de game_state après le placement d'une pierre du premier joueur de game_state.
     inverse ensuite les joueurs dans le nouveau game_state puisque c'est au tour du joueur 2 (qui deviendra donc le joueur 1 et ainsi de suite) *)
  let nextGameState (gamestate : game_state) (x,y : int*int) : game_state =
    let (_,board,p1,p2) = gamestate in
    let oldboard = matrixDeepCopy board in
      (oldboard, updateBoard gamestate (x,y), p2, p1)


  (* koRule gamestate (x,y) renvoie un booleen, vrai si la regle du ko est respectée et faux sinon. 
     La regle du ko ne permet pas au joueur de faire un mouvement qui remet le jeu a son etat précédent. *)
  let koRule (gamestate : game_state) ((x,y) : int*int) : bool =
    let (oldBoard,_,_,_) = gamestate in
      oldBoard <> (updateBoard (deepCopyGamestate gamestate) (x,y)) (*Le nouveau board ne vaut pas celui d'avant*)

end