open Error
open Outcome
open Play
(*open Player*)
open State
open View

module Utilities =
struct
  let act (*(player : Player.t)*) (play : Play.t) (gamestate : State.game_state) : Outcome.t =
    let (oldBoard,jeu,p1,p2) = gamestate in 
    match play with 
    |Pass -> Next(oldBoard,jeu,p2,p1)
    |Resign -> Endgame(Some(p2))
    |Place (x,y) -> if (Play.isAvailable gamestate (x,y)) && (State.koRule gamestate (x,y)) then Next (State.nextGameState gamestate (x,y)) (* Renvoie le nouvel etat de game_state suite a l'action du joueur actuel *)
      else Error (Error.wrongMove gamestate (x,y)) (* Renvoie la correcte erreur en fonction du placement du pion *)

  let view (gamestate : State.game_state) (*(player : Player.t)*) : View.game_view = 
    let (_,jeu,_,_) = gamestate in (*Extrait le tableau de jeu de gamestate*)
    let n = (Array.length jeu) in (*Prend la taille tu tableau de jeu*)
    let res = Array.make n (Array.make n '*') in (*Crée un nouvel array à renvoyer*)
    for i = 0 to n do
      for j = 0 to n do
        match jeu.(i).(j) with
        |None -> 
            if (not (Play.isAvailable gamestate (i,j))) then Array.set res.(i) j 'X'  (*Met des 'X' là où le joueur ne peut pas jouer*)
            else Array.set res.(i) j '*' (*Sinon on fait rien*)

        |Some(W) -> Array.set res.(i) j 'W' (*Met des 'W' là où des pions blancs sont placés*)
        |Some(B) -> Array.set res.(i) j 'B' (*Met des 'B' là où des pions noirs sont placés*)
      done
    done;
    res

  let display (gameview : View.game_view) : unit = 
    print_endline "----------------------------------------------------------------------------------------"; (*Séparation / Nouveau tour*)
    let n = (Array.length gameview) in
    print_string "  "; (*Espace pour la lisibilité*)
    for i = 0 to n do
      print_char (Char.chr (65+i)); (*Affiche les colonnes avec des lettres selon le code ASCII*)
      print_char ' '
    done;
    print_newline ();
    for i = 0 to n do (*Affiche le tableau avec le numéro de la ligne à chaque début de ligne*)
      print_int (i+1);
      for j = 0 to n do 
        print_char ' ';
        print_char (gameview.(i)).(j);
      done;
      print_newline ()
    done

end