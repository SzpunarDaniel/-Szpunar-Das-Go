open State
open Player

module Play = struct
  type t = Place of (int*int) | Pass | Resign

  (*Enlève les doublons d'une liste*)
  let rec simplify liste =  
    match liste with
    |[] -> []
    |h::_ -> h::(simplify (List.filter (fun a -> a!=h) liste));; (*Appelle simplifie avec la liste destituée des doublons du premier élément*)

  (*Verifie si une zone est mangée à partir d'une case et renvoie la liste des éléments mangés et un booleen vérifiant si la zone a été mangée ou non*)
  let rec isDead (board : State.game_state) (coord : int * int) (player : Player.t) (liste : (int*int) list): (((int*int) list)*bool) = 
    let (jeu,_,_) = board in (*jeu = plateau de jeu*)
    (
      if (List.mem coord liste || (let n=(Array.length jeu) in ((fst coord)>n-1 || (fst coord)<0 || (snd coord)>n-1 || (snd coord)<0))) then ([],true) (*case déjà parcourue ou hors zone de jeu*)
      else 
      (
        match (jeu.(fst coord)).(snd coord) with
        |None -> ([],false) (*Pas de pion alors la zone n'est pas fermée*)
        |Some c when c = player.c -> 
          (
            let liste = coord::liste in 
              let g = (isDead board ((fst coord),((snd coord)-1)) player liste) (*Vérifie si les cases autour sont mortelles (g=case à sa gauche)*)
              and d = (isDead board ((fst coord),(snd coord)+1) player liste) (*d=case à sa droite*)
              and h = (isDead board ((fst coord)-1,(snd coord)) player liste) (*h= case au dessus*)
              and b = (isDead board ((fst coord)+1,(snd coord)) player liste) (*b= case en dessous*)
                in ((simplify (List.concat [[coord];(fst b);(fst h);(fst d);(fst g)])), (snd b) && (snd h) && (snd d) && (snd g)) (*Renvoie une liste des coordonnées uniques potentionnellement mangées et vérifie si chaque case autour nuit à sa survie*)
          )
        | _ -> ([],true) (*Pion adverse*)
      )
    )

  (*Vérifie si un pion du joueur 'player' est placable sur la case 'coord' sur le tableau de jeu 'board'*)
  let isAvailable (player : Player.t) (board : State.game_state) (coord : int * int) : bool =
    let (jeu,_,_) = board in
    (
      let n = Array.length jeu in if (fst coord) < 0 || (fst coord) > n-1 || (snd coord) < 0 || (snd coord) > n-1 then false (* si la case actuelle est hors des limites alors elle n'est pas disponible *)
      else
        jeu.(fst coord).(snd coord) = None &&  (*La case est vide*)
        not (
          let liste = [coord] in 
          (
            let g = (isDead board ((fst coord),(snd coord)-1) player liste) 
            and d = (isDead board ((fst coord),(snd coord)+1) player liste) (*Vérifie si placer un pion ici le tuerait*)
            and h = (isDead board ((fst coord)-1,(snd coord)) player liste) 
            and b = (isDead board ((fst coord)+1,(snd coord)) player liste) 
            in ((snd b) && (snd h) && (snd d) && (snd g)) (*Et vérifier si on peut manger et cas où c'est hors limite*)
          )
        )
    )

end