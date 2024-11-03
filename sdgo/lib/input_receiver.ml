module Input_receiver =
struct
  (* tuple_of_coordinates s max convertit des coordonnées entrées sous forme de string en une paire (int*int).
  max contient la valeur maximale à ne pas dépasser, c'est à dire la taille du tableau (sinon la coordonnées est erronnée) *)
  let tuple_of_coordinates s max =
    if String.length s <> 2 then raise (Failure "Wrong Entry")
    else if (Char.code s.[0]) - 65 < 0 || (Char.code s.[0]) - 65 > max-1 then raise (Failure "Wrong Coordinates (not in board)")
    else if ((int_of_char s.[1]) - 49) < 0 || ((int_of_char s.[1]) - 49) > max-1 then raise (Failure "Wrong Coordinates (not in board)")
    else ((int_of_char s.[1])-49,(Char.code s.[0] - 65))

  (* askBoardSize demande à l'utilisateur une taille convenable du tableau de jeu *)
  let rec askBoardSize () = 
    try 
    (
      let n = (int_of_string (read_line ())) in 
        print_char '\n';
        if n <> 9 && n <> 13 && n <> 19 then (print_string "Valeur erronée, entrez une valeur entre 9, 13 et 19 : ";askBoardSize ()) else n
    )
    with
    |_ -> print_string "Erreur d'entrée, entrez une valeur entre 9, 13 et 19 : "; askBoardSize ()
  

  (* askCoordinates demande à l'utilisateur des coordonnées, et renvoie la conversion en tuple des coordonnées, 
  et lève une erreur Failure si la conversion en tuple n'a pas fonctionné (donc si la coordonnée est erronée) *)
  let askCoordinates max = 
    try tuple_of_coordinates (read_line ()) max with
    |_ -> failwith "Erreur d'entrée ou Mauvaise coordonnées (hors du jeu), veuillez entrer des coordonnées correctes.\n"

end