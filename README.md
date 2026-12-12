# Tri START / JumpSTART : application de tri des victimes

Prototype d'interface pour le système expert d'ordre 0+ du TP3 d'IA01 (UTC, automne 2026),
réalisé par Emma Chahrour et Gabin Debus.

L'application pose les questions du protocole START (JumpSTART pour l'enfant), donne la couleur
de tri de chaque victime et affiche un compte rendu en fin d'intervention.

## Lancer l'application

Ouvrir `index.html` dans un navigateur (double-clic). Aucune installation ni connexion internet
n'est nécessaire.

## Organisation

- `index.html` : l'application, prête à l'emploi (un seul fichier).
- `src/TP3_tri_START.cl` : notre système expert en Lisp (base de règles, questions, trois moteurs).
- `src/base.json` : règles et questions extraites automatiquement du fichier Lisp.
- `src/moteur.js` : retranscription du chaînage arrière du fichier Lisp
  (`chercher-valeur`, `verifier_ou`, `verifier_et`, `appartient`).
- `src/template.html` : l'interface (HTML, CSS, JavaScript).
- `outils/` : scripts pour régénérer l'application et la tester.

## Modifier la base de règles

1. Modifier `src/TP3_tri_START.cl` (`add-regle`, `add-question`).
2. Régénérer : `python3 outils/extract.py src/TP3_tri_START.cl` puis `python3 outils/build.py`
   (depuis la racine du dossier).
3. Vérifier sur les 16 jeux d'essai : `node outils/test.js` (doit afficher 16/16 et 83 questions).

## Remarque

Le système expert est celui du fichier Lisp. L'interface et la retranscription du moteur en
JavaScript ont été réalisées avec l'aide de l'IA (Claude), puis vérifiées sur nos jeux d'essai.
