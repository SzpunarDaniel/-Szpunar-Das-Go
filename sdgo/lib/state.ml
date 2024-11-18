open Input_receiver
open Player

module State = 
struct
  type game_board = ((Player.color option) Array.t Array.t)
  type game_state = game_board * game_board * Player.t * Player.t

  (** init initialise un game_state contenant les informations du goban (de taille n*n, avec n demandé au joueur), et des deux joueurs.
  @return un game_state initialisé *)
  let init () : game_state = 
    print_string "Choississez la taille du plateau : 9x9, 13x13 ou 19x19 (entrez seulement 9, 13 ou 19) : ";
    let n = Input_receiver.askBoardSize () in
      ([||], Array.make_matrix n n None, {c=Player.B;score=0.}, {c=Player.W;score=7.5}) (*Le komi de base est de 7.5 points pour le deuxième joueur*)

   (** simplify liste renvoie une liste sans doublons
  @param liste : 'a list : liste à simplifier
  @return 'a list : liste sans doublons *)
   let rec simplify liste = 
    match liste with
    |[] -> []
    |h::d -> h::(simplify (List.filter (fun a -> a<>h) d)) (*Appelle simplifie avec la liste destituée des doublons du premier élément*)

  (** matrixDeepCopy matrix renvoie une copie profonde d'une matrice carrée
  @param matrix : 'a Array.t Array.t : matrice à copier
  @return 'a Array.t Array.t : copie profonde de matrix *)
  let matrixDeepCopy (matrix : 'a Array.t Array.t) =
    let n = Array.length matrix in
      Array.init n (fun x -> Array.init n (fun y -> matrix.(x).(y)))

  (** deepCopyGamestate gamestate renvoie une copie profonde de gamestate
  @param gamestate : game_state : état du jeu
  @return game_state : copie profonde de gamestate *)
  let deepCopyGamestate gamestate =
    let (oldBoard,board,p1,p2) = gamestate in (matrixDeepCopy oldBoard, matrixDeepCopy board, Player.deepCopy p1, Player.deepCopy p2)

  (** Verifie si une zone est mangée à partir d'une intersection pour un joueur player et renvoie la liste des pierres 
  du joueur eventuellement mangées et un booleen vérifiant si la zone a été mangée ou non
  Vérifie si l'intersection de gauche est tueuse (donc si c'est une pierre mangée ou une pierre dangereuse) puis regarde toutes
  les autres selon si toutes les autres pierres autour sont considérées comme dangereuses ou si elles ont déjà été visitées ou non
  afin d'éviter des appels inutiles et donc un alourdissement du programme
  @param board : game_board : tableau de jeu
  @param coord : int*int : coordonnées de l'intersection à vérifier
  @param player : Player.t : joueur qui joue
  @param liste : (int*int) List.t : liste des intersections déjà parcourues
  @return ((int*int) List.t)*bool : liste des coordonnées uniques potentionnellement mangées et un booleen vérifiant si la zone a été mangée ou non *)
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


  (** Vérifie si une pierre du joueur qui joue est placable sur la intersection 'coord' sur le tableau de jeu de 'gamestate'
  @param gamestate : game_state : état du jeu
  @param coord : int*int : coordonnées de l'intersection à vérifier
  @return bool : vrai si la pierre est placable, faux sinon *)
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
              in (*Les intersections hors goban renvoie true dans isDead alors on vérifie les bords*)
              (((snd b) && (List.length (fst b) <>0)) || (*On mange l'intersection du bas et c'est une pierre ennemie*)
              ((snd h) && (List.length (fst h) <>0)) || (*On mange l'intersection du haut et c'est une pierre ennemie*)
              ((snd d) && (List.length (fst d) <>0)) || (*On mange l'intersection de droite et c'est une pierre ennemie*)
              ((snd g) && (List.length (fst g) <>0))) (*On mange l'intersection de gauche set c'est une pierre ennemie*)
            )
          )
        )
    )

  (** killInBoard board liste remplace chaque intersection de la liste par None dans board et permet donc de tuer une zone puis renvoie le nouveau goban
  @param board : game_board : tableau de jeu
  @param liste : (int*int) List.t : liste des intersections
  @return game_board : nouveau tableau de jeu *)
  let rec killInBoard (board : game_board) (liste : (int*int) list) : game_board =
    match liste with
    |[] -> board
    |h::t -> board.(fst h).(snd h) <- None; (killInBoard board t)


  (** updateBoard gamestate (x,y) renvoie le board mis a jour en fonction du placement d'une pierre du joueur qui joue.
     Si la pierre placée ferme une zone, supprime toutes les pierres mortes adverses et renvoie le nouveau goban
  @param gamestate : game_state : état du jeu
  @param (x,y) : int*int : coordonnées de l'intersection où placer la pierre
  @return game_board : nouveau tableau de jeu *)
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


  (** nextGameState game_state (x,y) renvoie le nouvel état de game_state après le placement d'une pierre du premier joueur de game_state.
     inverse ensuite les joueurs dans le nouveau game_state puisque c'est au tour du joueur 2 (qui deviendra donc le joueur 1 et ainsi de suite)
  @param gamestate : game_state : état du jeu
  @param (x,y) : int*int : coordonnées de l'intersection où placer la pierre
  @return game_state : nouvel état du jeu *)
  let nextGameState (gamestate : game_state) (x,y : int*int) : game_state =
    let (_,board,p1,p2) = gamestate in
    let oldboard = matrixDeepCopy board in
      (oldboard, updateBoard gamestate (x,y), p2, p1)


  (** koRule gamestate (x,y) renvoie un booleen, vrai si la regle du ko est respectée et faux sinon. 
     La regle du ko ne permet pas au joueur de faire un mouvement qui remet le jeu a son etat précédent.
  @param gamestate : game_state : état du jeu
  @param (x,y) : int*int : coordonnées de l'intersection où placer la pierre
  @return bool : vrai si la regle du ko est respectée, faux sinon *)
  let koRule (gamestate : game_state) ((x,y) : int*int) : bool =
    let (oldBoard,_,_,_) = gamestate in
      oldBoard <> (updateBoard (deepCopyGamestate gamestate) (x,y)) (*Le nouveau board ne vaut pas celui d'avant*)

end

(* Tests *)

let board = Array.make_matrix 9 9 None
let gamestate = (board, board, { Player.c = Player.B; score = 0. }, { Player.c = Player.W; score = 7.5 })

(*simplify*)
let%test "simplify" =
  let ex = [0;0;1;0;2;4;1;0] in
  State.simplify ex = [0;1;2;4]

(*matrixDeepCopy*)
let%test "matrixDeepCopy" =
  let ex = Array.make_matrix 2 2 None in 
  let copy = State.matrixDeepCopy ex in 
  (ex != copy) && (ex = copy)

(*isDead*)
let%test "isDead" =
  let gamestatecopy = State.deepCopyGamestate gamestate in 
  let (_,board,p1,p2) = gamestatecopy in
  board.(0).(0) <- Some p2.c;
  board.(1).(0) <- Some p2.c;
  board.(2).(0) <- Some p1.c;
  board.(0).(1) <- Some p1.c;
  board.(1).(1) <- Some p1.c;
  (State.isDead board (0,0) p2 [] = ([(0,0);(1,0)],true)) && (*Cas où on mange*)
  (State.isDead board (0,1) p1 [] = ([(0,1)],false)) && (*Cas où on mange pas*)
  (State.isDead board (5,5) p1 [] = ([],false)) && (*Cas où on regarde une intersection vide*)
  (State.isDead board (-1,0) p1 [] = ([],true)) (*Cas où on regarde une intersection hors limite*)

(*isAvailable*)
let%test "isAvailable" =
  let gamestatecopy = State.deepCopyGamestate gamestate in 
  let (_,board,p1,p2) = gamestatecopy in
  board.(0).(7) <- Some p2.c;
  board.(1).(8) <- Some p2.c;
  board.(8).(1) <- Some p2.c;
  board.(7).(0) <- Some p2.c;
  board.(0).(6) <- Some p1.c;
  board.(1).(7) <- Some p1.c;
  board.(1).(0) <- Some p1.c;
  board.(0).(1) <- Some p1.c;
  (State.isAvailable gamestatecopy (1,0) = false) && (*Placer sur une intersection déjà prise*)
  (State.isAvailable gamestatecopy (0,0) = true) && (*Placer dans sa propre zone*)
  (State.isAvailable gamestatecopy (8,0) = false) && (*Placer dans une zone ennemie*)
  (State.isAvailable gamestatecopy (0,8) = true) && (*Placer dans une zone ennemie mais permet de manger*)
  (State.isAvailable gamestatecopy (5,5) = true) && (*Placer dans une intersection libre*)
  (State.isAvailable gamestatecopy (-1,-1) = false) (*Placer hors goban*)
 
(*killInBoard*)
let%test "killInBoard" =
  let gamestatecopy = State.deepCopyGamestate gamestate in 
  let (_,board,p1,p2) = gamestatecopy in
  board.(0).(0) <- Some p2.c;
  board.(1).(0) <- Some p1.c;
  let board2 =State.killInBoard board [(0,0);(1,0)] in
  (board2.(0).(0) = None) &&
  (board2.(1).(0) = None)

(*updateBoard*)
let%test "updateBoard" =
  let gamestatecopy = State.deepCopyGamestate gamestate in 
  let (_,board,p1,p2) = gamestatecopy in
  board.(0).(0) <- Some p2.c;
  board.(1).(0) <- Some p1.c;
  let board2 = State.updateBoard gamestatecopy (0,1) in
  (board2.(0).(0) = None) && (*A mangé la pierre du joueur 2*)
  (board2.(0).(1) = Some p1.c) (*A placé la pierre du joueur 1*)

(*koRule*)
let%test "koRule" =
  let gamestatecopy = State.deepCopyGamestate gamestate in 
  let (oldboard,_,p1,_) = gamestatecopy in
  oldboard.(0).(0) <- Some p1.c;
  (State.koRule gamestatecopy (0,0) = false) && (*Remplacer la pierre par la même donc le goban n'a pas changé*)
  (State.koRule gamestatecopy (0,1) = true) (*Place une pierre dans une intersection libre donc le goban change*)