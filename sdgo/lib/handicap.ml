open State
open Input_receiver
open View

module Handicap =
struct

  (** placeHandicaps gamestate n permet de placer n+1 pierres noires sur le goban en guise de handicap
  @param gamestate : game_state : état du jeu
  @param n : int : nombre de pierres noires à placer
  @return game_state : état du jeu après placement des pierres noires *)
  let rec placeHandicaps gamestate n : State.game_state = 
    print_string "Entrez une coordonnée : "; print_int n; print_string " : "; (* prints "n : " pour montrer la n-ième pierre à placer *)
    try 
      let (oldboard,board,p1,p2) = gamestate in (*Prend les valeurs de gamestate*)
        let coord = Input_receiver.askCoordinates (Array.length board) in 
          if board.(fst coord).(snd coord) = None then
            (*Place la pierre sur le goban puis rappelle la fonction si il y a encore de l'handicap*)
            let b = State.updateBoard gamestate coord in 
              View.clear();View.display(View.view gamestate);
              if n = 1 then (State.matrixDeepCopy oldboard, b, p2, p1) 
              else placeHandicaps (State.matrixDeepCopy b, b, p1, p2) (n-1)
          else (View.clear();print_endline "La case est déjà occupée, veuillez choisir une autre case : ";View.display(View.view gamestate); placeHandicaps gamestate n)
    with
    |Failure a -> View.clear();print_endline a; View.display(View.view gamestate);placeHandicaps gamestate n
    |_ -> View.clear();print_string "Erreur, veuillez entrer de nouveau vos coordonnées.\n"; View.display(View.view gamestate);placeHandicaps gamestate n

  (** auxHandicap gamestate sert à demander le nombre d'handicap et vérifier si la valeur est correcte selon la taille du goban
  @param gamestate : game_state : état du jeu
  @return int : nombre de pierres noires à placer *)
  let rec auxHandicap (gamestate : State.game_state) : int =
    print_endline "Vous voulez un handicap de combien de pierres noires d'avance ? (2 à 4 pour un goban de taille 9 , 2 à 5 pour un goban de taille 13 et 2 à 9 pour un goban de taille 19) : ";
    let s = read_line() in
      let (_,board,_,_) = gamestate 
      and n = try ((int_of_char s.[0]) - 48) with (*Convertit la valeur en entier et permet une erreur en cas de problème (de conversion par exemple)*)
      |_ -> (View.clear();print_endline "Valeur incorrecte";View.display(View.view gamestate);
            auxHandicap gamestate) in
        match Array.length board with (*Vérifie si l'handicap est de bonne taille selon la taille du goban*)
        |9 -> if n>1 && n<5 then (n) else (View.clear();print_endline "Valeur incorrecte";View.display(View.view gamestate);auxHandicap gamestate)
        |13 -> if n>1 && n<6 then (n) else (View.clear();print_endline "Valeur incorrecte";View.display(View.view gamestate);auxHandicap gamestate)
        |_ -> if n>1 && n<10 then (n) else (View.clear();print_endline "Valeur incorrecte";View.display(View.view gamestate);auxHandicap gamestate)

  (** handicap gamestate demande au joueur si il y a un handicap , agit en conséquence , met à jour les points et renvoie le nouveau gamestate
  @param gamestate : game_state : état du jeu
  @return game_state : état du jeu après placement des handicaps *)
  let rec handicap (gamestate : State.game_state) =
    print_endline "Souhaitez vous donner un handicap au joueur blanc ? : (Oui ou Non)";
    match read_line() with
    |"Oui" -> let n = auxHandicap gamestate in 
                let (oldboard,board,p1,p2) = placeHandicaps gamestate n in (*Met à jour le gamestate après avoir placé tout les handicaps*)
                  p1.score <- 0.5; (*Le komi est de 0.5 en cas de handicap*)
                  (oldboard,board,p1,p2) (*Renvoie le nouveau gamestate*)
    |"Non" -> View.clear();gamestate (*Si on ne veut pas d'handicap alors rien ne change*)
    |_ -> View.clear();print_endline "Erreur de saisie";View.display(View.view gamestate);handicap gamestate 

end