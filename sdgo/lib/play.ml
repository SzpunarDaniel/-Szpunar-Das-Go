open Player

module Play = struct
  type t = Place of (int*int) | Pass | Resign

  (*Enlève les doublons d'une liste*)
  let rec simplify liste = 
    match liste with
    |[] -> []
    |h::d -> h::(simplify (List.filter (fun a -> a<>h) d)) (*Appelle simplifie avec la liste destituée des doublons du premier élément*)

  (*Verifie si une zone est mangée à partir d'une case et renvoie la liste des éléments mangés et un booleen vérifiant si la zone a été mangée ou non*)
  let rec isDead (board : (Player.color option) Array.t Array.t) (coord : int * int) (player : Player.t) (liste : (int*int) List.t): (((int*int) List.t)*bool) = 
    (
      if (List.mem coord liste || (let n=(Array.length board) in ((fst coord)>n-1 || (fst coord)<0 || (snd coord)>n-1 || (snd coord)<0))) then ([],true) (*case déjà parcourue ou hors zone de jeu*)
      else 
      (
        match (board.(fst coord)).(snd coord) with
        |None -> ([],false) (*Pas de pion alors la zone n'est pas fermée*)
        |Some c when c = player.c -> 
          (
            let list = coord::liste in 
              let g = (isDead board ((fst coord),((snd coord)-1)) player list) in (*Vérifie si les cases autour sont mortelles (g=case à sa gauche)*)
                if (snd g) && not(List.mem ((fst coord),(snd coord)+1) (fst g)) then
                  (
                    let d = (isDead board ((fst coord),(snd coord)+1) player list) in (*d=case à sa droite*)
                      if (snd d) && not(List.mem ((fst coord)-1,(snd coord)) (fst g)) && not(List.mem ((fst coord)-1,(snd coord)) (fst d)) then
                        (
                          let h = (isDead board ((fst coord)-1,(snd coord)) player list) in (*h= case au dessus*)
                            if (snd h) && not(List.mem ((fst coord)+1,(snd coord)) (fst g)) && not(List.mem ((fst coord)+1,(snd coord)) (fst d)) && not(List.mem ((fst coord)+1,(snd coord)) (fst h)) then
                              (
                                let b = (isDead board ((fst coord)+1,(snd coord)) player list) (*b= case en dessous*)
                                  in ((simplify (List.concat [[coord];(fst b);(fst h);(fst d);(fst g)])), (snd b) && (snd h) && (snd d) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement mangées et vérifie si chaque case autour nuit à sa survie*)
                              

                              ) else ((simplify (List.concat [[coord];(fst h);(fst d);(fst g)])), (snd h) && (snd d) && (snd g))


                        ) else if (snd d) && not(List.mem ((fst coord)+1,(snd coord)) (fst g)) && not(List.mem ((fst coord)+1,(snd coord)) (fst d)) then
                          (
                            let b = (isDead board ((fst coord)+1,(snd coord)) player list) (*b= case en dessous*)
                              in ((simplify (List.concat [[coord];(fst b);(fst d);(fst g)])), (snd b) && (snd d) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement mangées et vérifie si chaque case autour nuit à sa survie*)
                          ) else ((simplify (List.concat [[coord];(fst d);(fst g)])), (snd d) && (snd g))


                  ) else if (snd g) && not(List.mem ((fst coord)-1,(snd coord)) (fst g)) then
                    (
                      let h = (isDead board ((fst coord)-1,(snd coord)) player list) in (*h= case au dessus*)
                        if (snd h) && (not(List.mem ((fst coord)+1,(snd coord)) (fst g)) && not(List.mem ((fst coord)+1,(snd coord)) (fst h))) then
                          (
                            let b = (isDead board ((fst coord)+1,(snd coord)) player list) (*b= case en dessous*)
                              in ((simplify (List.concat [[coord];(fst b);(fst h);(fst g)])), (snd b) && (snd h) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement mangées et vérifie si chaque case autour nuit à sa survie*)
                          ) else ((simplify (List.concat [[coord];(fst h);(fst g)])), (snd h) && (snd g))

                    ) 
                    else if (snd g) && not(List.mem ((fst coord)+1,(snd coord)) (fst g)) then
                    (
                      let b = (isDead board ((fst coord)+1,(snd coord)) player list) (*b= case en dessous*)
                        in ((simplify (List.concat [[coord];(fst b);(fst g)])), (snd b) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement mangées et vérifie si chaque case autour nuit à sa survie*)
                    ) else ((simplify (List.concat [[coord];(fst g)])), (snd g))
          )
        | _ -> ([],true) (*Pion adverse*)
      )
    )

  (*Vérifie si un pion du joueur qui joue est placable sur la case 'coord' sur le tableau de jeu de 'gamestate'*)
  let isAvailable gamestate (coord : int * int) : bool =
    let (_,jeu,p1,p2) = gamestate in
    (
      let n = Array.length jeu in if (fst coord) < 0 || (fst coord) > n-1 || (snd coord) < 0 || (snd coord) > n-1 then false (* si la case actuelle est hors des limites alors elle n'est pas disponible *)
      else
        jeu.(fst coord).(snd coord) = None &&  (*La case est vide*)
        (
          (
            not ( (*Vérifie si placer un pion ici le tuerait*)
              let liste = [coord] in 
              (
                let g = (isDead jeu ((fst coord),(snd coord)-1) p1 liste) 
                and d = (isDead jeu ((fst coord),(snd coord)+1) p1 liste) 
                and h = (isDead jeu ((fst coord)-1,(snd coord)) p1 liste) 
                and b = (isDead jeu ((fst coord)+1,(snd coord)) p1 liste) 
                in ((snd b) && (snd h) && (snd d) && (snd g)) (*Et vérifier si on peut manger et cas où c'est hors limite*)
              )
            )
          ) || (
            let liste = [coord] in (*Vérifie si placer un pion ici tuerait un pion adverse*)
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

end