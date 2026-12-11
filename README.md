# BEC, financiarisation et investissement : panel et statistiques descriptives (v2)

Projet de groupe du cours *Basic Econometrics* (Ewan Lepinsec, Marcel Bourg, Ugo Lopez).
Question : *Are financial payments slowing investment of European firms?*

Ce dossier reprend le projet à zéro, le 11/12/2026. Il s'arrête à la construction du panel
et aux statistiques descriptives : aucun modèle du papier n'y est estimé. L'ancien dossier
`BEC_Financialisation-Investment/` n'est pas modifié.

## Ce que font les scripts

À lancer dans l'ordre, depuis la racine du dossier (ouvrir le fichier `.Rproj` dans RStudio).
Chaque script se lit de haut en bas, sans fonctions maison ; chaque variable créée est commentée.

| Script | Rôle | Sorties |
| --- | --- | --- |
| `R/01_telechargement.R` | Télécharge Eurostat, AMECO et la BCE, note le millésime | `data/brut/` |
| `R/02_extraction.R` | Extrait les séries utiles, dont celles de la BCE | `data/extraits/` |
| `R/03_panel.R` | Construit le panel selon l'hypothèse de travail | `data/panel.csv` |
| `R/04_statistiques_descriptives.R` | Tableaux de résultat (statistiques, corrélations, valeurs atypiques), couverture, moyennes | `resultats/tables/` |
| `R/05_investissement_dividendes.R` | Série investissement et dividendes, nuages de points, régressions | `resultats/tables/`, `resultats/figures/` |

Paquets : `dplyr` (scripts 02 à 05), `stargazer` (script 04), `ggplot2`, `lmtest`, `sandwich`
(script 05). Le script 01 n'emploie que R de base. Les commentaires sont en français ; les titres des graphiques et les
libellés des tableaux sont en anglais, puisqu'ils sont destinés au prof.

## Dépôt git

Dépôt : https://github.com/phdugolopez/Basic-econometrics-eu-financialization-on-investment

Les données brutes (`data/brut/`, environ 100 Mo) ne sont pas versionnées : le script 01 les
retélécharge. Seuls le journal du téléchargement et le millésime y sont gardés, pour savoir
d'où viennent `data/extraits/`, `data/panel.csv` et `resultats/`, qui sont versionnés.
Après un clone, les scripts 03 à 05 tournent donc sans rien télécharger ; relancer le
script 01 change de millésime.

## Hypothèse de travail

Elle est écrite en tête de `R/03_panel.R` et réunie dans sa section 1. **Elle n'a pas été
validée par le groupe** : la définition de la dette et le choix entre séries consolidées et
non consolidées restent à décider.

| | Choix de travail |
| --- | --- |
| H1 Pays | UE-27 et Turquie |
| H2 Période | 1995-2025 |
| H3 Secteur | Sociétés non financières (S11) ; ratios rapportés à leur valeur ajoutée brute (B1G) |
| H4 Dette | Titres de créance (F3) et crédits (F4) au passif, série consolidée, sans les actions |
| H5 Flux | Intérêts (D41) et revenus distribués (D42) non consolidés, seuls publiés par Eurostat |
| H6 Coût du capital | Taux réel long d'AMECO ; taux réel court là où le long manque |
| H7 Croissance | Croissance du PIB en volume d'AMECO |
| H8 Échantillon | Pays-années où I, P, D, CC, CS, OG, FR et FP existent tous |

Changer d'hypothèse : modifier les lignes de la section 1 du script 03 (par exemple
`instruments_dette <- c("F")` ou `consolidation_dette <- "NCO"`), puis relancer 03, 04 et 05.
Le script 01 a déjà téléchargé les passifs F, F3, F4 et F5, consolidés et non consolidés.

## Millésime

Toutes les séries viennent du téléchargement du 11/12/2026, 11:52 UTC
(`data/brut/journal_telechargement.csv`, `data/brut/millesime.csv`).

| Source | Table | Dernière mise à jour de la source |
| --- | --- | --- |
| Eurostat | `nasa_10_nf_tr` (flux) | 16/11/2026 |
| Eurostat | `nasa_10_f_bs` (passifs) | 27/11/2026 |
| Eurostat | `ert_bil_eur_a` (taux de change) | non relevée |
| AMECO | `ameco0.zip`, fichiers 6 et 13 | édition d'automne 2026 (fichiers datés du 27/11/2026) |
| BCE | jeu CSEC, actions cotées émises par les S11 | pas de date dans le fichier |

Relancer le script 01 plus tard donne des données révisées : il faut alors relancer les
scripts 02 à 05 et mettre ce tableau à jour.

## Variables de `data/panel.csv`

Une ligne par pays et par année. Les ratios sont en fraction de la valeur ajoutée brute
(0,25 = 25 %).

| Colonne | Définition |
| --- | --- |
| `geo`, `pays`, `annee` | Code Eurostat, nom anglais, année |
| `I` | Investissement : FBCF (P51G) / VAB |
| `P` | Rentabilité : excédent brut d'exploitation (B2A3G) / VAB |
| `D` | Dette (H4) / VAB |
| `CC` | Coût du capital : taux d'intérêt réel, en fraction |
| `CS` | Épargne brute (B8G) / VAB |
| `OG` | Croissance du PIB en volume, en fraction |
| `FR`, `IR`, `DR` | Revenus financiers reçus / VAB, dont intérêts et dividendes |
| `FP`, `IP`, `DP` | Paiements financiers versés / VAB, dont intérêts et dividendes |
| `EB`, `RB`, `EN` | BCE, actions cotées : émissions brutes, remboursements, émissions nettes / VAB |
| `emploie_taux_court` | TRUE si le taux court remplace le taux long manquant |
| `valeur_ajoutee` | VAB en millions de monnaie nationale |

## Résultats du lancement du 11/12/2026

Scripts lancés sur le Mac d'Ugo avec R 4.6.1 (dplyr 1.2.1, ggplot2 4.0.3, lmtest 0.9.40,
sandwich 3.1.3), sans erreur ni avertissement.

- **Panel** : 823 pays-années, 28 pays, 1995-2025. 20 pays ont les 31 années ; la Turquie
  couvre 2010-2024, la Croatie 2006-2025, la Bulgarie 1998-2022. Le taux court est employé
  pour 60 pays-années.
- **Moyennes** : investissement 24,8 % de la VAB, dividendes versés 14,8 %, paiements
  financiers 20,8 %, dette 1,57 année de VAB.
- **Série** (moyenne simple des 20 pays complets) : l'investissement passe de 24,6 % de la
  VAB en 1995 à 23,2 % en 2025 ; les dividendes versés de 9,5 % à 18,5 %.
- **Régression de I sur DP**, erreurs types robustes (HC1), 823 observations :
  MCO simple, pente −0,189 (erreur type 0,027), R² 0,06 ; avec une variable muette par pays,
  pente −0,119 (0,033). Un point de VAB de dividendes en plus va avec 0,19 point
  d'investissement en moins entre pays-années, 0,12 point au sein d'un même pays. Ce sont
  des corrélations : rien n'est contrôlé, et le sens de la causalité n'est pas établi.
- **Valeurs atypiques** : 89 pays-années ont au moins une des huit variables à plus de trois
  écarts types de la moyenne (voir plus bas).

## Tableaux de résultat

Le script 04 produit trois tableaux mis en forme, chacun en `.txt` (à lire), en `.html`
(à ouvrir dans un navigateur, puis à coller dans Word ou PowerPoint) et en `.csv`.

- `tableau_statistiques` : une ligne par variable, avec les colonnes de la Table A1 de
  Barradas (2017) : observations, moyenne, médiane, maximum, minimum, écart type,
  asymétrie (skewness), aplatissement (kurtosis).
- `tableau_correlations` : corrélations entre les huit variables du modèle, triangle
  inférieur seulement, comme la Table 2 de Barradas.
- `tableau_atypiques` : nombre de valeurs atypiques par pays et par variable.

## Valeurs atypiques : commentaire

Une valeur est dite atypique si elle s'écarte de plus de trois écarts types de la moyenne
du panel, pour l'une des huit variables du modèle. C'est un repérage : aucun pays-année
n'est retiré. 89 pays-années sur 823 sont concernés (136 valeurs), et trois pays en
réunissent la moitié.

| Pays | Pays-années | Ce qui sort de l'ordinaire |
| --- | --- | --- |
| Luxembourg | 21 | Dette de 4,7 à 6,4 années de VAB (2007-2025), revenus financiers jusqu'à 62 % de la VAB (2008), paiements financiers jusqu'à 75 % (2012) |
| Chypre | 14 | Dette de 4,6 à 5,4 années de VAB (1997-1998, 2011-2017), épargne proche de zéro ou négative |
| Irlande | 11 | Part des profits de 70 à 78 % de la VAB depuis 2015, investissement de 67 % de la VAB en 2019, croissance du PIB de 24,6 % en 2015 |
| Roumanie | 9 | Taux réels de −23 % à +20 % (1997-1999), épargne de 47 à 55 % de la VAB (2009-2014), investissement de 5 % en 1996 |
| Turquie | 8 | Taux réel de −39 % en 2022 et −30 % en 2023, part des profits de 71 à 73 %, paiements financiers de 52 à 54 % (2011-2013) |
| Bulgarie | 7 | Investissement de 44 à 59 % de la VAB (2005-2008), taux réel de −21 % en 1998 |
| Slovaquie | 5 | Investissement de 44 à 56 % de la VAB (1995-1999) |

Lecture proposée, à vérifier avant de l'écrire dans le papier : le Luxembourg et Chypre
portent la marque de places financières, où des sociétés de portefeuille classées parmi les
sociétés non financières font transiter des dividendes et des prêts ; l'Irlande, celle des
multinationales et de leurs actifs de propriété intellectuelle ; la Turquie, celle de la
forte inflation de 2022-2023. Le reste tient à des épisodes datés : rattrapage de
l'investissement en Europe centrale et orientale, taux réels extrêmes des années de crise
ou de désinflation, récessions de 2009 et de 2020.

Ces valeurs pèsent surtout sur la dette et les flux financiers. Sans les 89 pays-années
(`atypiques_avec_sans.csv`), la dette moyenne passe de 1,57 à 1,42 année de VAB, les revenus
financiers de 8,4 % à 7,7 % de la VAB et les paiements financiers de 20,8 % à 19,5 %. Les
moyennes de l'investissement, de la rentabilité et de l'épargne bougent de moins de 2 %.

## Séries de la BCE : ce qu'elles mesurent

`EB`, `RB` et `EN` viennent du jeu CSEC de la BCE (actions cotées émises par les sociétés non
financières, valeur de marché, sommes annuelles des flux mensuels). Elles sont disponibles
pour 548 des 823 pays-années : pas de Turquie, et les pays hors zone euro seulement depuis 2021.
`RB` compte les actions annulées et les retraits de la cote. Il ne mesure pas les rachats
d'actions : les actions rachetées puis gardées en autocontrôle n'y figurent pas. Le
Luxembourg domine les valeurs extrêmes (remboursements de 75 % de la VAB en 1999, émissions
de 157 % en 2000). Ces séries n'entrent dans aucune des huit variables du modèle.

## Limites à connaître

- Les flux D41 et D42 ne sont pas consolidés, alors que la dette de l'hypothèse de travail
  l'est : les deux côtés ne sont pas sur le même périmètre.
- D42 comprend les dividendes (D421) et les prélèvements sur les revenus des quasi-sociétés
  (D422).
- Les données de 2025 sont provisoires pour une partie des pays.
- Le Royaume-Uni et la Norvège sont absents de la table des flux d'Eurostat.
- Le lev bulgare n'est pas dans la table des taux de change : le script 02 emploie son taux
  fixe de 1,95583 pour un euro.
- Les erreurs types de la régression avec variables muettes par pays sont robustes à
  l'hétéroscédasticité, pas à la corrélation des erreurs dans le temps au sein d'un pays.
