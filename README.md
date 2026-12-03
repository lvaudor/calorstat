# Travailler ensemble sous git

---0---0\\ (branche tuttut)

---0---0---0---0---0---0--- (branche main)

---0---0---0---/ (branche pouet pouet) 

Pour travailler ensemble sur le même repo: vous allez travailler sur votre propre branche (pouetpouet).

Réglièrement, allez sur main pour faire un git pull (actualise main en local)

Retournez ensuite sur votre branche pouetpouet puis faites

`git merge main`

Cela tire les modifications de main (que vous avez déjà récupérées en local) sur votre branche pouetpouet.

Vous pouvez ainsi continuer à travailler dans un environnement ou l'ensemble des modifications de vos camarades (autres branches) sont intégrées régulièrement à votre propre répertoire de travail.

# Développer un package

Si vous développez une fonction, écrivez-la dans un script R

R/nom_de_la_fonction.R 

(le sous-dossier R est réservé aux scripts qui contiennent les fonctions)


# Les packages

## Les dépendances

Vous pouvez soit ajouter les packages (dépendances) nécessaires au fichier DESCRIPTION, soit faire:

`usethis::use_package("nom_du_package")`


Cette commande (executée depuis la console) ira directement écrire le nom du package dans le fichier DESCRIPTION.

Pour pouvoir utiliser les fonctions de votre package, il faut BUILD le package. Pour cela, vous pouvez utiliser le menu `Build` de RStudio, puis cliquer sur `Install and Restart`. Cela va installer votre package et le rendre utilisable dans votre session R.

## La documentation des packages

Vous pouvez également faciliter la génération de la documentation de votre package à l'aide du package Roxygen: pour cela, incluez un en-tête juste avant votre fonction, qui comprend notamment les balises suivantes

@param permet de décrire les paramètres de votre fonction
@export permet de déclarer que la fonction est exportée (et donc utilisable par l'utilisateur du package)
@examples permet de définir des exemples d'utilisation de votre fonction.
