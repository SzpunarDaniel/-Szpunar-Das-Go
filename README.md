# Jeu de Go en OCaml

## Règles du go :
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

## Début de partie :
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


## Fin de jeu :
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
(l'égalité est impossible puisque les joueurs blanc ont toujours minimum 0.5 points grâce au komi, alors que le joueur noir a un score entier)

## Installation
- **Prérequis** : Pour lancer ce projet, il sera nécessaire que vous ayez sur votre machine d'installer : 
    - OCaml (version 4.12 ou supérieure)
    - OPAM
    - Dune
- **Cloner le dépôt** :  Si vous avez Git installé sur votre machine, vous pouvez cloner le dépôt en utilisant la commande suivante dans votre terminal :
  ```bash
  git clone https://moule.informatique.univ-paris-diderot.fr/dufosse/projet-shogi.git
  cd szpunar-das-go/sdgo
  ```
- **Installer les dépendance nécessaire** : Cette commande vous permettra d'installer sur votre machine les dépendance nécessaire à notre projet :
    ```bash
  opam install . --deps-only
  ```

- **Lancer le projet** :  Une fois que vous avez imorté le projet vous pourrez le lancer sur votre terminal grâce aux commandes :
    ```bash
  dune build
  dune exec bin/main.exe
  ```
