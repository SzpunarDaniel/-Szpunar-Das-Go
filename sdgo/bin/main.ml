open Sdgo.Handicap
open Sdgo.State
open Sdgo.View
open Sdgo.Play

(*Je l'ai mise la mais bon pas sur que ca soit le meilleur endroit...*)
let clear () = 
    match Sys.os_type with
    | "Unix" -> ignore(Sys.command "clear")
    | _ -> ignore(Sys.command "cls")  


let () = 
    View.afficheRegle (); (*Affiche les règles du jeu*)
    let gamestate = State.init () in (*Initie le gamestate contenant le board précédent , le board actuel et les deux joueurs (le joueur qui joue actuellement étant le premier dans l'ordre)*)
    clear();
    View.display(View.view gamestate); (*Affiche le goban*)
    let g = Handicap.handicap gamestate in (*Demande si il y a un handicap et le fait en conséquence*)
    let rec aux gamestate = (*Boucle qui fait tourner le jeu*)
        clear();
        View.display(View.view gamestate); 
        match Play.askAction gamestate with (*Demande au joueur l'action , l'éxecute et renvoie un Outcome*)
        |Next newgamestate -> aux newgamestate (*Prochain tour*)
        |Endgame p -> (match p.c with (*Fin de partie avec le joueur p en tant que gagnant*)
                    |B -> print_string("Le joueur noir a gagné avec "^(string_of_float p.score)^" points !! \n")
                    |W -> print_string("Le joueur blanc a gagné avec "^(string_of_float p.score)^" points !!\n"))
        |Error e -> ( match e with (*Une action résultant en erreur*)
                    |IllegalMove -> print_endline "Action impossible";aux gamestate (*Placement illégal (Par exemple placer sur une autre pierre)*)
                    |OutOfBounds -> print_endline "Action hors des limites du goban";aux gamestate (*Placement hors du goban*)
                    |WrongInput -> print_endline "Mauvaises entrée du joueur";aux gamestate) (*Un choix qui n'est pas proposé*)
    in aux g (*Lance la boucle*)