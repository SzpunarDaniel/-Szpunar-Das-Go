open Error
open Outcome
open Play
open Player
open State
open View

module Utilities =
struct
  let act (player : Player.t) (play : Play.t) (gamestate : State.game_state) : Outcome.t =
    let (jeu,p1,p2) = gamestate in 
    match play with 
    |Pass -> Next(jeu,p2,p1)
    |Resign -> Endgame(p2)
    |Place (x,y) -> if isAvailable player gamestate (x,y) then Next 
      else Error;; (*Erreur à ajouter*)

  let view (gamestate : State.game_state) (player : Player.t) : game_view = 
    let (jeu,p1,p2) = gamestate in (*Extrait le tableau de jeu de gamestate*)
    let n = (Array.size jeu) in (*Prend la taille tu tableau de jeu*)
    let res = Array.make n '*' in (*Crée un nouvel array à renvoyer*)
    for i = 0 to n do
      for j = 0 to n do
        match (Array.get (Array.get jeu i) j) with
        |None -> if (not (isAvailable player gamestate (i,j))) then Array.set (Array.get res i) j 'X'  (*Met des 'X' là où le joueur ne peut pas jouer*)
          else Array.set (Array.get res i) j '*' (*Sinon on fait rien*)
        |W -> Array.set (Array.get res i) j 'W' (*Met des 'W' là où des pions blancs sont placés*)
        |B -> Array.set (Array.get res i) j 'B' (*Met des 'B' là où des pions noirs sont placés*)
      done
    done;res

  let display (gameview : View.game_view) : unit = 
    print_endline "----------------------------------------------------------------------------------------"; (*Séparation / Nouveau tour*)
    let n = (Array.size gameview) in
    print_string "  "; (*Espace pour la lisibilité*)
    for i=0 to n do
      print_char (chr (65+i)); (*Affiche les colonnes avec des lettres selon le code ASCII*)
      print_char ' '
    done;
    print_newline ();
    for i=0 to n do (*Affiche le tableau avec le numéro de la ligne à chaque début de ligne*)
      print_int (i+1);
      for j=0 to n do 
        print_char ' ';
        print_char (Array.get (Array.get gameview i) j);
      done;
      print_newline ()
    done

end