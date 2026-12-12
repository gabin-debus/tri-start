;;; SYSTEME EXPERT ORDRE 0+ : TRI DES VICTIMES (START / JumpSTART)

;;; CHAHROUR Emma (GI01) et DEBUS Gabin (GI01)

;; Pour lancer le systeme expert : charger le fichier puis appeler (main)

;; Scenarios d'utilisation :
;; (main) > 1 > non > 35 > oui > 20 > 1 > oui
;;   => JAUNE (regles R1, R8, R17, R23, R31). Si on tape pourquoi a une question, le systeme explique.
;; (main) > 1 > non > 35 > oui > 20 > indetermine > present > oui
;;   => le systeme demande le pouls radial a la place du remplissage : JAUNE (regle R19)
;; (main) > 1 > non > 5 > non > non > present > oui
;;   => enfant de 5 ans (JumpSTART) : ROUGE (regles R2, R11, R28)
;; (main) > 2 : chainage avant, il faut repondre aux 12 questions de la fiche
;; (main) > 3 > non > 35 > oui > 20 > 1 > oui
;;   => chainage mixte, memes questions que le chainage arriere : JAUNE
;; (main) > 4 ou (jeux-essai) : lance les jeux d'essai avec les trois moteurs


;; Variables globales
(setq *baseDeRegles* NIL)
(setq *QUESTIONS* NIL)
(setq *baseDefaits* NIL)
(setq *REGLES_DECLENCHEES* NIL)
(setq *REGLES_EN_COURS* NIL)
(setq *QUESTIONS_POSEES* NIL)
(setq *REPONSES_TEST* NIL)      ; reponses des jeux d'essai (NIL = on pose les questions au clavier)
(setq *JEUX_ESSAI* NIL)
(setq *TRACE* NIL)              ; mettre a T pour afficher le deroulement comme dans le TD5


;; Fonctions relatives aux règles
;; Une règle est de la forme (R1 (condition1 condition2 ...) (attribut valeur))
;; Une condition est de la forme (operateur attribut valeur)

(defun numRegle (regle)
	(car regle)
)

(defun premisseRegle (regle)
	(cadr regle)
)

(defun cclRegle (regle)
	(caddr regle)
)

;; Fonction qui ajoute une règle à la fin de la base de règles (pour garder l'ordre d'écriture)
(defun add-regle (nom conditions conclusion)
	(setq *baseDeRegles* (append *baseDeRegles* (list (list nom conditions conclusion))))
)

;; Fonction qui affiche une règle
(defun afficher-regle (regle)
	(format t "~a : SI" (numRegle regle))
	(dolist (condition (premisseRegle regle))
		;; On met ET entre les conditions
		(if (NOT (eq condition (car (premisseRegle regle))))
			(format t " ET")
		)
		(format t " (~a ~a ~a)" (car condition) (cadr condition) (caddr condition))
	)
	(format t " ALORS ~a = ~a~%" (car (cclRegle regle)) (cadr (cclRegle regle)))
)


;; Fonctions relatives à la base de faits
;; Un fait est de la forme (attribut valeur)

;; Fonction qui ajoute un fait à la base de faits
(defun ajouter-fait (attribut valeur)
	(push (list attribut valeur) *baseDefaits*)
)

;; Fonction qui regarde si un attribut est dans la base de faits
(defun fait-connu (attribut)
	(if (assoc attribut *baseDefaits*) T NIL)
)

;; Fonction qui retourne la valeur d'un attribut
(defun valeur-fait (attribut)
	(cadr (assoc attribut *baseDefaits*))
)

;; Fonction qui regarde si une condition est vérifiée dans la base de faits
;; Pour l'ordre 0+ (derniere question du TD5), on évalue la condition avec funcall
(defun appartient (condition)
	;; Définition des variables
	(let ((operateur (car condition)) (val1 (valeur-fait (cadr condition))) (val2 (caddr condition)))
		(cond
			;; Si l'attribut est inconnu, on renvoie NIL
			((NULL val1) NIL)
			;; Si l'opérateur est numérique, la valeur doit être un nombre (sinon erreur avec indetermine)
			((AND (member operateur '(< > <= >=)) (NOT (numberp val1))) NIL)
			;; On évalue si la condition entre les valeurs et l'opérateur est correcte
			((funcall operateur val1 val2) T)
			(t NIL)
		)
	)
)

;; Fonction qui vide la base de faits avant chaque victime
(defun initialiser ()
	(setq *baseDefaits* NIL)
	(setq *REGLES_DECLENCHEES* NIL)
	(setq *REGLES_EN_COURS* NIL)
	(setq *QUESTIONS_POSEES* NIL)
)


;; Fonctions relatives aux questions
;; Une question est de la forme (attribut "Enonce ?" reponses_possibles "Explication")
;; La réponse indetermine est toujours acceptée (je ne sais pas ou mesure impossible)

(defun add-question (attribut enonce reponses explication)
	(setq *QUESTIONS* (append *QUESTIONS* (list (list attribut enonce reponses explication))))
)

(defun get-question (attribut)
	(assoc attribut *QUESTIONS*)
)

(defun get-enonce (question)
	(cadr question)
)

(defun get-reponses (question)
	(caddr question)
)

(defun get-explication (question)
	(cadddr question)
)

;; Fonction qui vérifie si la réponse est correcte
(defun reponse-valide (reponse question)
	(cond
		((eq reponse 'indetermine) T)
		((eq (get-reponses question) 'nombre) (numberp reponse))
		((member reponse (get-reponses question)) T)
		(t NIL)
	)
)

;; Fonction qui pose une question et ajoute la réponse à la base de faits
(defun ask-question (attribut)
	(let ((question (get-question attribut)) (reponse NIL) (ok NIL))
		(push attribut *QUESTIONS_POSEES*)
		(if *REPONSES_TEST*
			;; Jeux d'essai : la réponse est dans *REPONSES_TEST*
			(progn
				(setq reponse (cadr (assoc attribut *REPONSES_TEST*)))
				(if (NULL reponse)
					(setq reponse 'indetermine)
				)
				(if *TRACE*
					(format t "~a~%>>> ~a~%" (get-enonce question) reponse)
				)
			)
			;; Sinon on pose la question jusqu'a avoir une réponse correcte
			(while (NOT ok)
				(format t "~%~a~%>>> " (get-enonce question))
				(setq reponse (read))
				(cond
					;; Si l'utilisateur demande pourquoi
					((eq reponse 'pourquoi) (pourquoi attribut))
					((reponse-valide reponse question) (setq ok T))
					(t (format t "Reponse non comprise, recommencez.~%"))
				)
			)
		)
		;; Ajout a la base de faits
		(ajouter-fait attribut reponse)
	)
)


;; Fonctions relatives au module d'explication

;; Fonction qui explique pourquoi une question est posée
;; (en chaînage arrière, on affiche aussi la règle en cours de vérification)
(defun pourquoi (attribut)
	(format t "Pourquoi : ~a~%" (get-explication (get-question attribut)))
	(if *REGLES_EN_COURS*
		(format t "(regle en cours de verification : ~a)~%" (numRegle (car *REGLES_EN_COURS*)))
	)
)

;; Fonction qui affiche les règles déclenchées (comment)
(defun comment ()
	(format t "~%Comment : regles declenchees, dans l'ordre :~%")
	(dolist (nom (reverse *REGLES_DECLENCHEES*))
		(format t "  ")
		(afficher-regle (assoc nom *baseDeRegles*))
	)
)

;; Fonction qui affiche la couleur trouvée
(defun afficher-couleur (couleur)
	(cond
		((eq couleur 'vert) (format t "~%==> VERT : blesse leger, la victime peut attendre~%"))
		((eq couleur 'jaune) (format t "~%==> JAUNE : urgence differee~%"))
		((eq couleur 'rouge) (format t "~%==> ROUGE : urgence immediate, a traiter en premier~%"))
		((eq couleur 'noir) (format t "~%==> NOIR : victime decedee~%"))
		(t (format t "~%==> INDETERMINE : tri impossible, il faut reevaluer la victime~%"))
	)
)


;; Fonctions relatives au moteur d'inférences

;; Fonction qui déclenche une règle : ajout de sa conclusion à la base de faits
(defun declencher-regle (regle)
	(ajouter-fait (car (cclRegle regle)) (cadr (cclRegle regle)))
	(push (numRegle regle) *REGLES_DECLENCHEES*)
	(if *TRACE*
		(format t "=> ~a declenchee : ~a = ~a~%" (numRegle regle)
			(car (cclRegle regle)) (cadr (cclRegle regle)))
	)
)


;; Chainage arrière en profondeur d'abord (repris du TD5 et passé à l'ordre 0+)

;; Fonction qui détermine les règles candidates aboutissant à un but (comme dans le TD5)
(defun regles_candidates (but bdR)
	(let ((candidates NIL))
		;; Pour chaque règle dans la base de règles
		(dolist (regle bdR candidates)
			;; Si elle conclut sur le but, ajout à la liste des règles candidates
			(if (eq (car (cclRegle regle)) but)
				(push regle candidates)
			)
		)
	)
)

;; Fonction qui cherche la valeur d'un attribut (noeud OU)
(defun chercher-valeur (attribut i)
	;; On fait un reverse pour essayer les règles dans l'ordre d'écriture (comme dans le TD5)
	(let ((regles (reverse (regles_candidates attribut *baseDeRegles*))))
		(if regles
			;; Tant que l'attribut n'est pas trouvé et qu'il reste des règles
			(while (AND regles (NOT (fait-connu attribut)))
				(if *TRACE*
					(format t "~V@tVERIFIER_OU ~a : regle ~a~%" i attribut (numRegle (car regles)))
				)
				(if (verifier_et (car regles) i)
					(declencher-regle (car regles))
				)
				(pop regles)
			)
			;; Sinon c'est une question, on la pose
			(if (get-question attribut)
				(ask-question attribut)
			)
		)
		;; Si on n'a rien trouvé, le fait est indéterminé
		(if (NOT (fait-connu attribut))
			(ajouter-fait attribut 'indetermine)
		)
	)
)

;; Fonction qui vérifie une condition (comme verifier_ou dans le TD5)
(defun verifier_ou (condition i)
	(if (NOT (fait-connu (cadr condition)))
		(chercher-valeur (cadr condition) (+ i 3))
	)
	(appartient condition)
)

;; Fonction qui vérifie toutes les conditions d'une règle (comme verifier_et dans le TD5)
(defun verifier_et (regle i)
	(let ((ok T) (conditions (premisseRegle regle)))
		;; On garde la régle en cours pour le pourquoi
		(push regle *REGLES_EN_COURS*)
		(while (AND conditions ok)
			(if *TRACE*
				(format t "~V@t  VERIFIER_ET ~a condition ~a~%" i (numRegle regle) (car conditions))
			)
			(setq ok (verifier_ou (pop conditions) i))
		)
		(pop *REGLES_EN_COURS*)
		ok
	)
)

;; Chainage arrière : on cherche la couleur de la victime
(defun chainage-arriere ()
	(chercher-valeur 'couleur 0)
	(valeur-fait 'couleur)
)


;; Chainage avant en largeur d'abord (inspiré du TD5 et passé à l'ordre 0+)

;; Fonction qui regarde si une règle peut être déclenchée (comme dans le TD5)
(defun conditions-satisfaites? (regle)
	(let ((ok T))
		;; Si sa conclusion est déjà connue, on ne la déclenche pas
		(if (fait-connu (car (cclRegle regle)))
			(setq ok NIL)
		)
		;; On vérifie que toutes les conditions sont vérifiées
		(dolist (condition (premisseRegle regle))
			(if (NOT (appartient condition))
				(setq ok NIL)
			)
		)
		ok
	)
)

;; Fonction qui pose toutes les questions de la fiche avant de raisonner
(defun remplir-fiche ()
	(dolist (question *QUESTIONS*)
		(ask-question (car question))
	)
)

;; Chainage avant : on part de la fiche complète et on déclenche les règles jusqu'à saturation
(defun chainage-avant ()
	(let ((regle-active T))
		;; Tant qu'une règle a été déclenchée au tour précédent (comme dans le TD5)
		(while regle-active
			(setq regle-active NIL)
			;; On cherche toutes les règles déclenchables
			(dolist (regle *baseDeRegles*)
				(if (conditions-satisfaites? regle)
					(push regle regle-active)
				)
			)
			;; On les déclenche toutes en même temps (largeur d'abord)
			(dolist (regle (reverse regle-active))
				(declencher-regle regle)
			)
		)
		;; On retourne la couleur
		(if (fait-connu 'couleur)
			(valeur-fait 'couleur)
			'indetermine
		)
	)
)


;; Chainage mixte

;; Fonction qui cherche en arrière la prochaine question utile pour un but
(defun question-utile (but)
	(let ((regle_possible NIL) (attribut NIL) (q NIL))
		;; Pour chaque règle candidate (regles_candidates du TD5, dans l'ordre d'écriture)
		(dolist (regle (reverse (regles_candidates but *baseDeRegles*)))
			(setq regle_possible T)
			;; Pour chaque condtion de la règle, si la règle est encore possible
			(dolist (condition (premisseRegle regle))
				(if regle_possible
					(progn
						(setq attribut (cadr condition))
						(cond
							;; 1er cas : l'attribut est inconnu
							((NOT (fait-connu attribut))
								(if (regles_candidates attribut *baseDeRegles*)
									;; Si des règles concluent sur l'attribut, on remonte
									(progn
										(setq q (question-utile attribut))
										(if q
											(return-from question-utile q)
											;; Sinon l'attribut est indéterminé et on abandonne la règle
											(progn
												(ajouter-fait attribut 'indetermine)
												(setq regle_possible NIL)
											)
										)
									)
									;; Sinon c'est la question à poser
									(return-from question-utile attribut)
								)
							)
							;; 2e cas : la condition est vraie, on passe à la suivante
							((appartient condition) NIL)
							;; 3e cas : la condition est fausse, la règle ne peut plus être déclenchée
							(t (setq regle_possible NIL))
						)
					)
				)
			)
		)
		NIL
	)
)

;; Chainage mixte : on cherche la couleur de la victime
(defun chainage-mixte ()
	(let ((arret NIL) (question NIL) (nb_faits 0))
		(while (AND (NOT (fait-connu 'couleur)) (NOT arret))
			;; Saturation en avant
			(chainage-avant)
			;; Si on n'a pas la couleur, on cherche une question en arrière
			(if (NOT (fait-connu 'couleur))
				(progn
					(setq nb_faits (length *baseDefaits*))
					(setq question (question-utile 'couleur))
					(cond
						;; On pose la question
						(question (ask-question question))
						;; Plus de question et rien de nouveau : on arrête
						((= nb_faits (length *baseDefaits*)) (setq arret T))
					)
				)
			)
		)
		;; On retourne la couleur
		(if (fait-connu 'couleur)
			(valeur-fait 'couleur)
			'indetermine
		)
	)
)


;; Ajout des règles à la base de règles
;; Les règles sont écrites dans l'ordre du protocole START

;;REGLES SUR L'AGE (Wikipedia START et JumpSTART)
;; JumpSTART en dessous de 8 ans
(add-regle 'R1 '((>= age 8)) '(categorie_age adulte))
(add-regle 'R2 '((< age 8)) '(categorie_age enfant))
;; Age inconnu : on regarde si la victime parait etre un enfant
(add-regle 'R3 '((equal age indetermine) (equal apparence adulte)) '(categorie_age adulte))
(add-regle 'R4 '((equal age indetermine) (equal apparence enfant)) '(categorie_age enfant))

;;REGLES SUR LA RESPIRATION ADULTE (CHEMM START, Wikipedia START)
(add-regle 'R5 '((equal categorie_age adulte) (equal respire non) (equal respire_apres_liberation non))
	'(respiration absente))
(add-regle 'R6 '((equal categorie_age adulte) (equal respire non) (equal respire_apres_liberation oui))
	'(respiration detresse))
;; Plus de 30 respirations par minute : détresse
(add-regle 'R7 '((equal categorie_age adulte) (equal respire oui) (> frequence_respiratoire 30))
	'(respiration detresse))
(add-regle 'R8 '((equal categorie_age adulte) (equal respire oui) (<= frequence_respiratoire 30))
	'(respiration normale))

;;REGLES SUR LA RESPIRATION ENFANT (CHEMM JumpSTART, Wikipedia JumpSTART)
(add-regle 'R9 '((equal categorie_age enfant) (equal respire non) (equal respire_apres_liberation oui))
	'(respiration detresse))
;; Toujours pas de respiration : on regarde le pouls
(add-regle 'R10 '((equal categorie_age enfant) (equal respire non) (equal respire_apres_liberation non)
	(equal pouls_peripherique absent))
	'(respiration absente))
;; Pouls présent : 5 insufflations
(add-regle 'R11 '((equal categorie_age enfant) (equal respire non) (equal respire_apres_liberation non)
	(equal pouls_peripherique present) (equal respire_apres_insufflations oui))
	'(respiration detresse))
(add-regle 'R12 '((equal categorie_age enfant) (equal respire non) (equal respire_apres_liberation non)
	(equal pouls_peripherique present) (equal respire_apres_insufflations non))
	'(respiration absente))
;; Fréquence normale entre 15 et 45 par minute
(add-regle 'R13 '((equal categorie_age enfant) (equal respire oui) (< frequence_respiratoire 15))
	'(respiration detresse))
(add-regle 'R14 '((equal categorie_age enfant) (equal respire oui) (> frequence_respiratoire 45))
	'(respiration detresse))
(add-regle 'R15 '((equal categorie_age enfant) (equal respire oui) (>= frequence_respiratoire 15)
	(<= frequence_respiratoire 45))
	'(respiration normale))

;;REGLES SUR LA PERFUSION ADULTE (CHEMM START, Wikipedia START)
(add-regle 'R16 '((equal categorie_age adulte) (> remplissage_capillaire 2)) '(perfusion insuffisante))
(add-regle 'R17 '((equal categorie_age adulte) (<= remplissage_capillaire 2)) '(perfusion correcte))
;; Substitution : si le remplissage ne peut pas etre mesuré, on regarde le pouls radial (Benson et al., 1996)
(add-regle 'R18 '((equal categorie_age adulte) (equal remplissage_capillaire indetermine)
	(equal pouls_radial absent))
	'(perfusion insuffisante))
(add-regle 'R19 '((equal categorie_age adulte) (equal remplissage_capillaire indetermine)
	(equal pouls_radial present))
	'(perfusion correcte))

;;REGLES SUR LA PERFUSION ENFANT (CHEMM JumpSTART)
(add-regle 'R20 '((equal categorie_age enfant) (equal pouls_peripherique absent)) '(perfusion insuffisante))
(add-regle 'R21 '((equal categorie_age enfant) (equal pouls_peripherique present)) '(perfusion correcte))

;;REGLES SUR L'ETAT MENTAL ADULTE (CHEMM START)
(add-regle 'R22 '((equal categorie_age adulte) (equal obeit_ordres non)) '(etat_mental altere))
(add-regle 'R23 '((equal categorie_age adulte) (equal obeit_ordres oui)) '(etat_mental correct))

;;REGLES SUR L'ETAT MENTAL ENFANT, ECHELLE AVPU (CHEMM JumpSTART)
(add-regle 'R24 '((equal categorie_age enfant) (member avpu (p-inapproprie u))) '(etat_mental altere))
(add-regle 'R25 '((equal categorie_age enfant) (member avpu (a v p-approprie))) '(etat_mental correct))

;;REGLES SUR LA COULEUR (adulte et enfant)
;; Chaque règle reprend les étapes d'avant pour qu'une seule règle puisse etre vraie
(add-regle 'R26 '((equal marche oui)) '(couleur vert))
(add-regle 'R27 '((equal marche non) (equal respiration absente)) '(couleur noir))
(add-regle 'R28 '((equal marche non) (equal respiration detresse)) '(couleur rouge))
(add-regle 'R29 '((equal marche non) (equal respiration normale) (equal perfusion insuffisante))
	'(couleur rouge))
(add-regle 'R30 '((equal marche non) (equal respiration normale) (equal perfusion correcte)
	(equal etat_mental altere))
	'(couleur rouge))
(add-regle 'R31 '((equal marche non) (equal respiration normale) (equal perfusion correcte)
	(equal etat_mental correct))
	'(couleur jaune))


;; Ajout des questions à la base de questions (dans l'ordre du protocole)

(add-question 'marche "La victime peut-elle marcher seule ? (oui/non)" '(oui non)
	"Une victime qui marche seule n'a pas de detresse vitale : elle est classee verte et peut attendre.")
(add-question 'age "Quel age a la victime (en annees) ?" 'nombre
	"Les seuils ne sont pas les memes chez l'enfant : en dessous de 8 ans, on utilise JumpSTART.")
(add-question 'apparence "La victime parait-elle etre un enfant ou un adulte ? (enfant/adulte)"
	'(enfant adulte)
	"Sans age connu, on utilise JumpSTART si la victime parait etre un enfant.")
(add-question 'respire "La victime respire-t-elle ? (oui/non)" '(oui non)
	"Une victime qui ne respire pas doit d'abord avoir les voies aeriennes liberees.")
(add-question 'respire_apres_liberation "Apres liberation des voies aeriennes, la victime respire-t-elle ? (oui/non)"
	'(oui non)
	"Si la victime se remet a respirer apres liberation des voies aeriennes, c'est une urgence immediate (rouge).")
(add-question 'frequence_respiratoire "Combien de respirations par minute ?" 'nombre
	"Plus de 30 respirations par minute chez l'adulte, ou moins de 15 ou plus de 45 chez l'enfant, est une detresse respiratoire (rouge).")
(add-question 'pouls_peripherique "Le pouls peripherique est-il present ? (present/absent)"
	'(present absent)
	"Chez l'enfant, l'absence de pouls signale une mauvaise circulation (rouge), ou un deces s'il ne respire pas (noir).")
(add-question 'respire_apres_insufflations "Apres 5 insufflations, l'enfant respire-t-il ? (oui/non)"
	'(oui non)
	"Un enfant en apnee qui a un pouls peut encore etre sauve : s'il respire apres 5 insufflations il est rouge, sinon noir.")
(add-question 'remplissage_capillaire "Temps de recoloration capillaire (en secondes) ?"
	'nombre
	"Une recoloration de plus de 2 secondes signale une mauvaise circulation (rouge).")
(add-question 'pouls_radial "Le pouls radial est-il present ? (present/absent)"
	'(present absent)
	"Le remplissage ne peut pas etre mesure : l'absence de pouls radial signale aussi une mauvaise circulation (rouge).")
(add-question 'obeit_ordres "La victime obeit-elle a un ordre simple, comme serrer la main ? (oui/non)"
	'(oui non)
	"Une victime qui n'obeit pas a un ordre simple a un etat de conscience altere (rouge).")
(add-question 'avpu "Etat de conscience de l'enfant ? (a / v / p-approprie / p-inapproprie / u)"
	'(a v p-approprie p-inapproprie u)
	"Un enfant qui ne reagit pas, ou qui reagit mal a la douleur, a un etat de conscience altere (rouge).")


;; Jeux d'essai
;; Une victime est de la forme (numero "description" couleur_attendue reponses)

(setq *JEUX_ESSAI* '(
	;; Adultes (START)
	(1 "Adulte qui marche" vert
		((marche oui)))
	(2 "Adulte qui ne respire pas, meme apres liberation des voies aeriennes" noir
		((marche non) (age 35) (respire non) (respire_apres_liberation non)))
	(3 "Adulte qui respire apres liberation des voies aeriennes" rouge
		((marche non) (age 35) (respire non) (respire_apres_liberation oui)))
	(4 "Adulte, 34 respirations par minute" rouge
		((marche non) (age 35) (respire oui) (frequence_respiratoire 34)))
	(5 "Adulte, recoloration en 3 secondes" rouge
		((marche non) (age 35) (respire oui) (frequence_respiratoire 20) (remplissage_capillaire 3)))
	(6 "Adulte qui n'obeit pas aux ordres simples" rouge
		((marche non) (age 35) (respire oui) (frequence_respiratoire 20) (remplissage_capillaire 1)
		 (obeit_ordres non)))
	(7 "Adulte sans signe de gravite" jaune
		((marche non) (age 35) (respire oui) (frequence_respiratoire 20) (remplissage_capillaire 1)
		 (obeit_ordres oui)))
	(8 "Adulte, remplissage impossible a mesurer, pouls radial present" jaune
		((marche non) (age 35) (respire oui) (frequence_respiratoire 20) (remplissage_capillaire indetermine)
		 (pouls_radial present) (obeit_ordres oui)))
	(9 "Adulte, valeurs limites : 30 par minute et 2 secondes" jaune
		((marche non) (age 35) (respire oui) (frequence_respiratoire 30) (remplissage_capillaire 2)
		 (obeit_ordres oui)))
	;; Enfants (JumpSTART)
	(10 "Enfant de 5 ans en apnee, pouls present, respire apres 5 insufflations" rouge
		((marche non) (age 5) (respire non) (respire_apres_liberation non) (pouls_peripherique present)
		 (respire_apres_insufflations oui)))
	(11 "Enfant de 5 ans, 50 respirations par minute" rouge
		((marche non) (age 5) (respire oui) (frequence_respiratoire 50)))
	(12 "Enfant de 5 ans qui reagit mal a la douleur (P inapproprie)" rouge
		((marche non) (age 5) (respire oui) (frequence_respiratoire 30) (pouls_peripherique present)
		 (avpu p-inapproprie)))
	(13 "Enfant de 5 ans qui repond a la voix (V)" jaune
		((marche non) (age 5) (respire oui) (frequence_respiratoire 30) (pouls_peripherique present)
		 (avpu v)))
	;; Age inconnu
	(14 "Age inconnu, parait adulte, 40 respirations par minute" rouge
		((marche non) (age indetermine) (apparence adulte) (respire oui) (frequence_respiratoire 40)))
	(15 "Age inconnu, parait enfant, 40 respirations par minute" jaune
		((marche non) (age indetermine) (apparence enfant) (respire oui) (frequence_respiratoire 40)
		 (pouls_peripherique present) (avpu a)))
	;; Cas limite : perfusion impossible a mesurer
	(16 "Adulte, perfusion impossible a evaluer" indetermine
		((marche non) (age 35) (respire oui) (frequence_respiratoire 20) (remplissage_capillaire indetermine)
		 (pouls_radial indetermine) (obeit_ordres oui)))
))

;; Fonction qui lance les jeux d'essai avec les trois moteurs
(defun jeux-essai ()
	(let ((couleur1 NIL) (couleur2 NIL) (couleur3 NIL) (questions1 NIL) (questions2 NIL) (questions3 NIL)
		  (ok 0) (total1 0) (total2 0) (total3 0))
		(format t "~%=== JEUX D'ESSAI ===~%")
		;; Pour chaque victime
		(dolist (victime *JEUX_ESSAI*)
			(setq *REPONSES_TEST* (cadddr victime))
			;; Chainage arrière
			(initialiser)
			(setq couleur1 (chainage-arriere))
			(setq questions1 (reverse *QUESTIONS_POSEES*))
			(format t "~%~a. ~a (attendu : ~a)~%" (car victime) (cadr victime) (caddr victime))
			(format t "   Chainage arriere : ~a~%" couleur1)
			(format t "      questions : ~a~%" questions1)
			(format t "      regles declenchees : ~a~%" (reverse *REGLES_DECLENCHEES*))
			;; Chainage avant
			(initialiser)
			(remplir-fiche)
			(setq couleur2 (chainage-avant))
			(setq questions2 (reverse *QUESTIONS_POSEES*))
			(format t "   Chainage avant : ~a~%" couleur2)
			(format t "      questions : les ~a questions de la fiche~%" (length questions2))
			(format t "      regles declenchees : ~a~%" (reverse *REGLES_DECLENCHEES*))
			;; Chainage mixte
			(initialiser)
			(setq couleur3 (chainage-mixte))
			(setq questions3 (reverse *QUESTIONS_POSEES*))
			(format t "   Chainage mixte : ~a~%" couleur3)
			(format t "      questions : ~a~%" questions3)
			(format t "      regles declenchees : ~a~%" (reverse *REGLES_DECLENCHEES*))
			;; Si les trois moteurs trouvent la bonne couleur
			(if (AND (eq couleur1 (caddr victime)) (eq couleur2 (caddr victime)) (eq couleur3 (caddr victime)))
				(setq ok (+ ok 1))
				(format t "   ERREUR : couleur differente de celle attendue~%")
			)
			(setq total1 (+ total1 (length questions1)))
			(setq total2 (+ total2 (length questions2)))
			(setq total3 (+ total3 (length questions3)))
		)
		(setq *REPONSES_TEST* NIL)
		(format t "~%Resultat : ~a jeux corrects sur ~a~%" ok (length *JEUX_ESSAI*))
		(format t "Questions posees au total : ~a en chainage arriere, ~a en chainage avant, ~a en chainage mixte~%"
			total1 total2 total3)
	)
)


;; Fonction main
(defun main ()
	(let ((choix NIL) (couleur NIL))
		(initialiser)
		(setq *REPONSES_TEST* NIL)
		;; Affichage du menu
		(format t "~%=== SYSTEME EXPERT : TRI DES VICTIMES (START / JumpSTART) ===")
		(format t "~%~%Que voulez-vous faire ?")
		(format t "~%  1) Trier une victime (chainage arriere)")
		(format t "~%  2) Trier une victime a partir de sa fiche complete (chainage avant)")
		(format t "~%  3) Trier une victime (chainage mixte)")
		(format t "~%  4) Lancer les jeux d'essai")
		(format t "~%Votre choix : ")
		(setq choix (read))
		(cond
			;; Si trier une victime
			((OR (eq choix 1) (eq choix 2) (eq choix 3))
				(format t "~%Repondre indetermine si on ne sait pas ou si la mesure est impossible.")
				(format t "~%Repondre pourquoi pour savoir pourquoi une question est posee.~%")
				(cond
					((eq choix 1) (setq couleur (chainage-arriere)))
					((eq choix 2)
						(remplir-fiche)
						(setq couleur (chainage-avant))
					)
					(t (setq couleur (chainage-mixte)))
				)
				(afficher-couleur couleur)
				(comment)
			)
			;; Si lancer les jeux d'essai
			((eq choix 4) (jeux-essai))
			(t (format t "~%Choix non compris.~%"))
		)
	)
)
