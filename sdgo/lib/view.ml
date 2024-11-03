open Play
open Player
open State

module View = 
struct
  type game_view = string array array

  (* view gamestate renvoie un game_view (une matrice de string) qui contient l'affichage du tableau de jeu *)
  let view (gamestate : State.game_state) : game_view = 
    let (_,jeu,_,_) = gamestate in (*Extrait le tableau de jeu de gamestate*)
    let n = (Array.length jeu) in (*Prend la taille tu tableau de jeu*)
    let res = Array.make_matrix n n "+" in (*Crée un nouvel array à renvoyer*)
    for i = 0 to n-1 do
      for j = 0 to n-1 do
        match jeu.(i).(j) with
        |None -> 
            if not(Play.isAvailable gamestate (i,j)) || not(State.koRule gamestate (i,j)) then Array.set res.(i) j "X"  (*Met des 'X' là où le joueur ne peut pas jouer*)

        |Some Player.W -> Array.set res.(i) j "◉" (*Met des 'W' là où des pions blancs sont placés*)
        |Some Player.B -> Array.set res.(i) j "◎" (*Met des 'B' là où des pions noirs sont placés*)
      done
    done;
    res

  (* display gameview affiche le contenu de gameview *)
  let display (gameview : game_view) : unit = 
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
        print_string gameview.(i).(j)
      done;
      print_newline ()
    done

end

(*
Tour noir :
  A B C D E F
1 + + ◉ + + +
2 + ◉ ◎ ◉ + + 
3 B + ◉ + + +
4 + + + ◎ + +
5 + ◎ + + + +
6 + + + + + + 

Tour blanc :
  A B C D E F
1 + + ◉ + + +
2 + ◉ + ◉ + + 
3 ◎ + ◉ + + +
4 + + + ◎ + +
5 + ◎ + + + +
6 + + + + + + 
*)