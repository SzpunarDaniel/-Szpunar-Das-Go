open Error
open Play
open Player
open State
open View

module Outcome = 
struct
type t = (*Résultat d'une action*)
  |Next of State.game_state
  |Error of Error.t
  |Endgame of Player.t option
end

module Utilities =
struct
  let act (play : Play.t) (gamestate : State.game_state) : Outcome.t =
    let (oldBoard,jeu,p1,p2) = gamestate in 
      match play with 
      |Pass -> if oldBoard = jeu then Endgame(None) (* A modifier None par le vainqueur de la partie (donc passer a la phase de choix des pierres mortes) *) 
                else Next(State.matrixDeepCopy jeu,jeu,p2,p1)
      |Resign -> Endgame(Some(p2))
      |Place (x,y) -> if (Play.isAvailable gamestate (x,y)) && (State.koRule gamestate (x,y)) then Next (State.nextGameState gamestate (x,y)) (* Renvoie le nouvel etat de game_state suite a l'action du joueur actuel *)
        else Error (Error.wrongMove gamestate (x,y)) (* Renvoie la correcte erreur en fonction du placement du pion *)

  let view (gamestate : State.game_state) : View.game_view = 
    let (_,jeu,_,_) = gamestate in (*Extrait le tableau de jeu de gamestate*)
    let n = (Array.length jeu) in (*Prend la taille tu tableau de jeu*)
    let res = Array.make_matrix n n '*' in (*Crée un nouvel array à renvoyer*)
    for i = 0 to n-1 do
      for j = 0 to n-1 do
        match jeu.(i).(j) with
        |None -> 
            if not(Play.isAvailable gamestate (i,j)) || not(State.koRule gamestate (i,j)) then Array.set res.(i) j 'X'  (*Met des 'X' là où le joueur ne peut pas jouer*)

        |Some Player.W -> Array.set res.(i) j 'W' (*Met des 'W' là où des pions blancs sont placés*)
        |Some Player.B -> Array.set res.(i) j 'B' (*Met des 'B' là où des pions noirs sont placés*)
      done
    done;
    res

  let display (gameview : View.game_view) : unit = 
    print_endline "----------------------------------------------------------------------------------------"; (*Séparation / Nouveau tour*)
    let n = (Array.length gameview) in
    print_string "   "; (*Espace pour la lisibilité*)
    for i = 0 to n-1 do
      print_char (Char.chr (65+i)); (*Affiche les colonnes avec des lettres selon le code ASCII*)
      print_char ' '
    done;
    print_newline ();
    for i = 0 to n-1 do (*Affiche le tableau avec le numéro de la ligne à chaque début de ligne*)
      if (i<9) then print_char ' ';
      print_int (i+1);
      for j = 0 to n-1 do 
        print_char ' ';
        match (gameview.(i)).(j) with
        |'*' -> print_char '+';
        |'W' -> print_string "◉";
        |'B' -> print_string "◎";
        |_ -> print_char 'X';
      done;
      print_newline ()
    done

end