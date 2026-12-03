# Travailler ensemble sous git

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

## Les packages

Vous pouvez soit ajouter les packages (dépendances) nécessaires au fichier DESCRIPTION, soit faire:

`usethis::use_package("nom_du_package")`

Cette commande (executée depuis la console) ira directement écrire le nom du package dans le fichier DESCRIPTION.