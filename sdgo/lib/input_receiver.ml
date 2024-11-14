

module Input_receiver =
struct
  (** tuple_of_coordinates s max convertit des coordonnées entrées sous forme de string en une paire (int*int).
  max contient la valeur maximale à ne pas dépasser, c'est à dire la taille du goban (sinon la coordonnées est erronnée)
  @param s : string : coordonnées à convertir
  @param max : int : taille du goban
  @return int*int : coordonnées converties en entiers *)
  let tuple_of_coordinates s max =
    if String.length s = 2 || String.length s = 3 then (*Vérifie que l'entrée a bien la taille d'une coordonnée*)
      let value_of_letter = (Char.code s.[0]) - 65 in (*On convertit la lettre en entier*)
        if value_of_letter < 0 || value_of_letter > max-1 then raise (Failure "Mauvaise entrée de ligne")
        else 
          let x =
            try 
              int_of_string (String.sub s 1 ((String.length s)-1))-1 (*On enlève la lettre et on convertit l'entier qui suit de string en int*)
            with
            |_ -> raise (Failure "Erreur d'entrée, erreur de conversion de l'entier")
              in
                if x < 0 || x > max then raise (Failure "Mauvaises entrée de colonne")
                else (x,value_of_letter)
    else raise (Failure "Mauvaise entrée de coordonnées")

  (** askBoardSize demande à l'utilisateur une taille convenable du goban
  @return int : taille du goban *)
  let rec askBoardSize () = 
    try 
    (
      let n = (int_of_string (read_line ())) in 
        print_char '\n';
        if n <> 9 && n <> 13 && n <> 19 then (print_string "Valeur erronée, entrez une valeur entre 9, 13 et 19 : ";askBoardSize ()) else n (*Il n'y a que 3 tailles de goban possible (9, 13 ou 19)*)
    )
    with
    |_ -> print_string "Erreur d'entrée, entrez une valeur entre 9, 13 et 19 : "; askBoardSize ()
  

  (** askCoordinates demande à l'utilisateur des coordonnées, et renvoie la conversion en tuple des coordonnées, 
  et lève une erreur Failure si la conversion en tuple n'a pas fonctionné (donc si la coordonnée est erronée)
  @param max : int : taille du goban
  @return int*int : coordonnées converties en entiers *)
  let askCoordinates max = 
    try tuple_of_coordinates (read_line ()) max with
    |_ -> failwith "Erreur d'entrée ou Mauvaise coordonnées (hors du jeu), veuillez entrer des coordonnées correctes.\n"

  (** askDeadStones demande le choix à faire lors du choix des pierres mortes , soit retirer/replacer une pierre du terrain , soit finir la partie avec "Ok" soit reprendre la partie avec "Reprendre"
  @param max : int : taille du goban
  @return int*int : coordonnées converties en entiers *)
  let rec askDeadStones max =
    print_string "\n Entrez votre choix : Retirer/Replacer (ex:A1)  , Ok (Pour valider le choix et finir la partie) , Reprendre (Reprendre la partie là où elle s'est terminée) : \n";
    match read_line() with 
    |"Ok" -> (-1,0) (*askDeadStones renvoie int*int alors on code la sortie*)
    |"Reprendre" -> (-2,0)
    |s -> try tuple_of_coordinates s max with 
        |Failure a -> print_endline a;askDeadStones max
        |_ -> print_endline "Erreur d'entrée";askDeadStones max
end

(* Tests *)

let%test "test tuple_of_coordinates" =
  (Input_receiver.tuple_of_coordinates "A1" 1) = (0,0) &&
  (Input_receiver.tuple_of_coordinates "A2" 1) = (1,0) &&
  (Input_receiver.tuple_of_coordinates "D1" 4) = (0,3) &&
  (Input_receiver.tuple_of_coordinates "Z26" 26) = (25,25) &&
  (try (Input_receiver.tuple_of_coordinates "Z50" 10) with |Failure _ -> (8,9))=(8,9) &&
  (try (Input_receiver.tuple_of_coordinates "eorugneirg" 10) with |Failure _ -> (8,9))=(8,9)