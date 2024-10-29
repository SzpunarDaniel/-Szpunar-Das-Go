type game_state (*Décrit l'état actuel du board*)
type game_view (*Affiche l'état actuel du jeu et les coups possible selon le joueur*)
type player (*Decrit les informations du joueur : couleur , score*)
type play (* = coup du joueur : abandonner , passer , placer une pièce*)
type error (*Erreur bête : Mauvais placement*)
type outcome = (*Résultat d'une action*)
    |Next of game_state
    |Error of error
    |Endgame of player option

val view : game_state -> player -> game_view (*Fonction*)
val display : game_view -> unit (*Affiche le gameview*)
val act : player -> play -> game_state -> outcome (*Fonction action du joueur*)