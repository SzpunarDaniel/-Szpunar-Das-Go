open State
open Outcome
open Endgame
open Error
open Input_receiver
open Player

module Play = struct
  type t = Place of (int*int) | Pass | Resign

    (** act play gamestate permet de jouer un tour et renvoie son dénouement Outcome
    @param play : le coup à jouer
    @param gamestate : l'état du jeu avant le coup
    @return Outcome : le résultat du coup joué *)
  let act (play : t) (gamestate : State.game_state) : Outcome.t =
    let (oldBoard,board,p1,p2) = gamestate in 
      match play with 
      (*Le joueur p1 a passé son tour*)
      |Pass -> if oldBoard = board then let newgamestate = (State.matrixDeepCopy board,board,p2,p1) in (*Si on passe deux fois de suite (Donc on passe alors que le goban est le même que celui d'avant)*)
                  Endgame.deadStones newgamestate (State.deepCopyGamestate newgamestate) (*On passe à la phase des pierres mortes*) 
                else Outcome.Next(State.matrixDeepCopy board,board,p2,p1) (*Si c'est la première fois qu'on passe d'affilé alors c'est au tour du prochain joueur*)
      |Resign -> let (_,_,_,p2) = Endgame.updateScore gamestate in Outcome.Endgame(p2) (*Si on abandonne alors l'autre joueur a gagné après avoir calculé son score*)
      |Place (x,y) -> if (State.isAvailable gamestate (x,y)) && (State.koRule gamestate (x,y)) then Outcome.Next (State.nextGameState gamestate (x,y)) (* Renvoie le nouvel etat de game_state suite a l'action du joueur actuel si c'est un placement correct *)
        else Outcome.Error (Error.wrongMove gamestate (x,y)) (* Renvoie la correcte erreur en fonction du placement de la pierre *)

  (** askAction gamestate demande l'action du joueur et déroule un tour avec la fonction act en fonction du choix du joueur
  @param gamestate : game_state : état du jeu
  @return Outcome : le résultat du coup joué *)
  let askAction gamestate =
    let (_,board,_,_) = gamestate in
    print_endline "Que voulez vous faire : Placer (Ex:A1) , Pass (Passer son tour) , Resign (Abandonner) :";
    match read_line() with 
        |"Pass" -> act Pass gamestate
        |"Resign" -> act Resign gamestate
        |s -> try act (Place(Input_receiver.tuple_of_coordinates s (Array.length board))) gamestate with |_ -> Outcome.Error(Error.WrongInput) (*Vérifie si ce sont des coordonnées et sinon renvoie une outcome Error*)

end

(* Tests *)

(*act : cas sur un goban vide*)
let%test "act : jouer sur un goban vide" =
  let emptyboard = Array.make_matrix 9 9 None in
  let gamestate = ([||], emptyboard, {Player.c = Player.B; score = 0.}, {Player.c = Player.W; score = 0.}) in
  let nextstate = Play.act (Play.Place(0,0)) gamestate in
  match nextstate with
  |Next (_, board, _, _) -> board.(0).(0) = Some Player.B
  |_ -> false

(*act : cas hors du goban*)
let%test "act : jouer sur une position hors goban" =
  let emptyboard = Array.make_matrix 9 9 None in
  let gamestate = ([||], emptyboard, {Player.c = Player.B; score = 0.}, {Player.c = Player.W; score = 0.}) in
  let nextstate = Play.act (Play.Place(-1,-1)) gamestate in
  match nextstate with
  |Error e -> 
    (match e with 
    |Error.OutOfBounds -> true 
    |_ -> false)
  |_ -> false


(*act : cas sur une position prise*)
let%test "act : jouer sur une position prise" =
  let board = Array.make_matrix 9 9 None in
  board.(0).(0) <- Some Player.W;  (* Une pierre blanche en A1 *)
  let gamestate = ([||], board, {Player.c = Player.B; score = 0.}, {Player.c = Player.W; score = 0.}) in
  let nextstate = Play.act (Play.Place(0,0)) gamestate in
  match nextstate with
  |Error e -> 
    (match e with 
    |Error.IllegalMove -> true 
    |_ -> false)
  |_ -> false

(*act : cas où on passe son tour*)
let%test "act : passer son tour" =
  let emptyboard = Array.make_matrix 9 9 None in
  let gamestate = ([||], emptyboard, {Player.c = Player.B; score = 0.}, {Player.c = Player.W; score = 0.}) in
  let nextstate = Play.act (Play.Pass) gamestate in
  match nextstate with
  |Next (_, _, p, _) -> p.Player.c = Player.W
  |_ -> false


(*act : cas où on abandonne*)
let%test "act : abandonner" =
  let emptyboard = Array.make_matrix 9 9 None in
  let gamestate = ([||], emptyboard, {Player.c = Player.B; score = 0.}, {Player.c = Player.W; score = 0.}) in
  let nextstate = Play.act (Play.Resign) gamestate in
  match nextstate with
  |Endgame p -> p = {Player.c = Player.W; score = 0.}
  |_ -> false