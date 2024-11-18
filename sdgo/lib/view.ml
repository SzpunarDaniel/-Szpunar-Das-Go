open Player
open State

module View = 
struct
  type game_view = string array array * Player.color (*Un game_view est personnel au joueur car il affiche des choses différentes selon le joueur*)

  (* clear() permet d'effacer l'affichage du terminal pour plus de visibilité *)
  let clear () = 
    match Sys.os_type with
    | "Unix" -> ignore(Sys.command "clear")
    | _ -> ignore(Sys.command "cls")  


  (* view gamestate renvoie un game_view (une matrice de string) qui contient l'affichage du goban *)
  let view (gamestate : State.game_state) : game_view = 
    let (_,jeu,p1,_) = gamestate in (*Extrait le tableau de jeu de gamestate*)
    let n = (Array.length jeu) in (*Prend la taille du goban*)
    let res = Array.make_matrix n n "+" in (*Crée un nouvel array à renvoyer où '+' est une intersection vide*)
    for i = 0 to n-1 do
      for j = 0 to n-1 do
        match jeu.(i).(j) with
        |None -> (*Si l'intersection est vide on affiche si le joueur en train de jouer a le droit de placer ici et affiche X sinon*)
            if not(State.isAvailable gamestate (i,j)) || not(State.koRule gamestate (i,j)) then Array.set res.(i) j "X"  (*Met des 'X' là où le joueur ne peut pas jouer*)

        |Some Player.W -> Array.set res.(i) j "●" (*Met des '●' là où des pions blancs sont placés*)
        |Some Player.B -> Array.set res.(i) j "○" (*Met des '○' là où des pions noirs sont placés*)
      done
    done;
    (res,p1.c) (*Renvoie le game_view*)
  
  (** viewDeadStones gamestatecopy gamestate renvoie un game_view avec les pierres sélectionnées comme mortes selon la couleur
  @param gamestatecopy : game_state : état du jeu avant la sélection des pierres mortes
  @param gamestate : game_state : état du jeu après la sélection des pierres mortes
  @return game_view : l'affichage du goban avec les pierres mortes 
  *)
  let viewDeadStones (gamestatecopy : State.game_state) (gamestate : State.game_state) : game_view = 
    let (_,originalboard,p1,_) = gamestatecopy and (_,actualboard,_,_) = gamestate in (*Extrait le goban de gamestate*)
    let n = (Array.length originalboard) in (*Prend la taille du goban*)
    let res = Array.make_matrix n n "+" in (*Crée un nouvel array à renvoyer*)
    for i = 0 to n-1 do
      for j = 0 to n-1 do
        match originalboard.(i).(j) with
        |None -> () (*On ne peut pas placer lors de l'étape des pierres mortes alors on a pas besoin de changer quoi que ce soit sur l'affiche des intersections vides*)
        |Some Player.W -> if actualboard.(i).(j) = (Some Player.W) then Array.set res.(i) j "●" (*Si la pierre blanche n'a pas été choisie comme morte*)
                          else Array.set res.(i) j "◉" (*Sinon ça veut dire que la pierre a été selectionnées comme morte et l'affichage change*)
        |Some Player.B -> if actualboard.(i).(j) = (Some Player.B) then Array.set res.(i) j "○" (*Si la pierre noire n'a pas été choisie comme morte*)
                          else Array.set res.(i) j "◎" (*Sinon ça veut dire que la pierre a été selectionnées comme morte et l'affichage change*)
      done
    done;
    (res,p1.c)

  (** display gameview affiche le contenu de gameview
  @param gameview : game_view : l'affichage du goban
  *)
  let display (gameview,player : game_view) : unit = 
    print_endline "----------------------------------------------------------------------------------------"; (*Séparation / Nouveau tour*)
    print_string "Tour du joueur ";
    (match player with (*Affiche le tour du joueur qui doit jouer*)
    |Player.B -> print_endline "Noir ○\n"
    |Player.W -> print_endline "Blanc ●\n");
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
        print_string gameview.(i).(j) (*Affiche le contenu de la case du game_view*)
      done;
      print_newline ()
    done

    let afficheRegle () = print_endline
"# Règles du go # :
Le jeu de go est un jeu de plateau se jouant en 1 contre 1, il consiste à placer des 'pierres' sur 
le plateau de jeu (s'appelant le goban). Le but est d'avoir le plus de points à la fin de la partie.

Il existe plusieurs versions de compter les points au go, ce jeu-ci suit les règles chinoises du jeu.

Commencer est considéré comme un avantage, c'est pourquoi le joueur blanc (joueur 2) a 7.5 points par défaut (appelé le komi) pour équilibrer le jeu.
Sinon il est aussi possible de donner un handicap au joueur blanc, et laisser jouer le joueur noir plusieurs fois d'affilée lorsque le niveau a un trop grand écart. 
Dans ce cas-ci, le komi du joueur blanc passe de 7.5 a 0.5 (0.5 uniquement pour ne pas avoir d'égalité).

Le comptage de points se fait à la fin de la partie, on compte d'abord tous les points de territoires, puis on compte le nombre de pierres posées sur le goban.
Les points de territoires sont toutes les intersections dans le territoire d'un joueur.

exemple : 
○ + ● + 
+ + ● + 
+ + ● +
+ + ● +

Ici le joueur blanc a 8 points (sans compter le komi, mais uniquement en décompte de points) (4 pierres et 4 intersections dans son territoire)
et le joueur noir en a 1 (juste la pierre posée, il n'a pas de territoire dans lequel il n'y a aucune pierre blanche)
La zone a gauche de la ligne blanche n'est pas considéré comme un territoire du joueur blanc car il y a une pierre noire.

# Début de partie # :
Le joueur noir commence (toujours).
On propose aux joueurs de donner un handicap au joueur blanc (donc le joueur noir peut poser plusieurs pierres d'affilée en premier tour) (Entrez 'Oui' ou 'Non')
Si oui, alors le joueur noir peut choisir combien de pierres il veut placer.
(Pour un goban de :
9x9 : entre 2 et 4,
13x13 : entre 2 et 5,
19x19 : entre 2 et 9)
Sinon la partie commence.

# Le cours de la partie # :
Les joueurs posent une pierre sur le jeu l'un après l'autre. Le but est de recouvrir le plus de territoire. 
Les actions possibles à chaque tour sont : 
  -poser une pierre en indiquant les coordonnées (ex:'A1') 
  -passer ('Pass') son tour (deux joueurs qui passent de suite mènent à une fin de jeu, mais il est possible de la reprendre, voir section 'Fin de jeu')
  -abandonner ('Resign')
Pour avoir le plus grand territoire il faudra poser ses pierres et faire en sorte de manger les pierres adverses,
pour cela il suffit d'entourer entièrement des ensembles de pierres adverses.

exemple :
+ ○ +      + ○ +
○ ● ○  ->  ○ + ○
+ ○ +      + ○ +
Ici le joueur noir mange la pierre blanche, et s'approprie la zone.
Attention, le joueur noir ne peut poser manger l'intérieur que s'il est rempli, s'il existe une case vide le joueur ne pourra pas manger.

exemple :
+ ○ ○ + Ici la pierre blanche n'est pas mangée
○ ● + ○
+ ○ ○ +

Un joueur peut placer une pierre à une intersection si :
  -la case est libre
  -poser la pierre ne la tue pas (on ne peut pas poser une pierre qui va se suicider)
  -la poser ne remet pas le jeu à l'état précédent (règle du ko)

+ ○ +    Dans ce cas-ci le joueur blanc ne peut pas poser 
○ + ○    au centre car cela tuerait la pierre immédiatement.
+ ○ +

+ ○ ● +    Dans ce cas-ci le joueur blanc peut poser au centre du cercle noir car il mangera une
○ + ○ ●    des pierres noires, et donc cela ne tuerait pas la pierre blanche.
+ ○ ● +

Cela donnerait :
+ ○ ● +    Mais ici, le joueur noir ne peut pas directement jouer au centre du cercle blanc,
○ ● + ●    car cela remettrait le jeu à l'état précédent.
+ ○ ● +    Il faut donc attendre un tour pour pouvoir manger cette pierre blanche.


# Fin de jeu # :
Comme dit précédemment, pour atteindra la fin du jeu il faut soit que les joueurs passent d'affilée, soit que l'un d'eux abandonne.
Lorsque les deux joueurs passent d'affilée, on passe à une nouvelle étape : celle du choix de pierres mortes.
C'est-à-dire que les joueurs peuvent proposer de sélectionner certaines pierres, et les déclarer mortes car elles le seront à coup sûr dans les prochains coups.
C'est pourquoi le jeu propose après la partie de :
  -Retirer/replacer des pierres (donc sélectionner ou desélectionner des pierres à tuer) (rentrer une coordonnée sous forme 'A1')
  -Ok (On valide le choix du jeu actuel et fin de la partie)
  -Reprendre (on reprend la partie là où elle s'était arrêtée en cas de désaccord entre les joueurs sur le choix des pierres mortes)

À chaque modification du tableau, on affichera les éléments supprimés (mais existant à la base dans la partie en cours) :
- ◎ : pierres noires sélectionnées pour être supprimées
- ◉ : pierres blanches sélectionnées pour être supprimées

Lorsque cette phase est terminée (donc on a rentré 'Ok') les points sont calculés, et le joueur ayant le plus de points gagne 
(l'égalité est impossible puisque les joueurs blanc ont toujours minimum 0.5 points grâce au komi, alors que le joueur noir a un score entier)\n
----------------------------------------------------------------------------------------"

end

(* Tests *)
let board = Array.make_matrix 3 3 None
let gamestate = (board, board, { Player.c = Player.B; score = 0. }, { Player.c = Player.W; score = 7.5 })

(*view*)
let%test "view" = 
  let gamestatecopy = State.deepCopyGamestate gamestate in 
  let (_,board,p1,p2) = gamestatecopy in
  board.(1).(0) <- Some p1.c;
  board.(2).(0) <- Some p2.c;
  board.(0).(1) <- Some p2.c;
  board.(1).(1) <- Some p2.c;
  let v = Array.make_matrix 3 3 "+" in
  v.(0) <- Array.of_list ["X";"●";"+"];
  v.(1) <- Array.of_list ["○";"●";"+"];
  v.(2) <- Array.of_list ["●";"+";"+"];
  View.view gamestatecopy = (v,p1.c)

(*viewDeadStones*)
let%test "viewdeadStones" = 
  let gamestatecopy = State.deepCopyGamestate gamestate in 
  let (oldboard,board,p1,p2) = gamestatecopy in
  oldboard.(1).(0) <- Some p1.c;
  oldboard.(0).(1) <- Some p2.c;
  board.(2).(0) <- Some p2.c;
  oldboard.(2).(0) <- Some p2.c;
  board.(1).(1) <- Some p1.c;
  oldboard.(1).(1) <- Some p1.c;
  let v = Array.make_matrix 3 3 "+" in
  v.(0) <- Array.of_list ["+";"◉";"+"];
  v.(1) <- Array.of_list ["◎";"○";"+"];
  v.(2) <- Array.of_list ["●";"+";"+"];
  View.viewDeadStones (oldboard,oldboard,p1,p2) (board,board,p1,p2) = (v,p1.c)