# =====================================================================================
# 04_statistiques_descriptives.R
# Statistiques descriptives du panel.
#
# Entrée  : data/panel.csv (script 03)
# Sorties : resultats/tables/
#   Tableaux de résultat, mis en forme pour le papier (.txt à lire, .html à coller dans
#   Word ou PowerPoint, .csv pour les valeurs non arrondies) :
#     tableau_statistiques     statistiques descriptives, colonnes de la Table A1 de
#                              Barradas (2017)
#     tableau_correlations     matrice des corrélations, triangle inférieur seulement
#     tableau_atypiques        valeurs atypiques, par pays et par variable
#   Tableaux de travail (.csv) :
#     statistiques_descriptives.csv  toutes les variables, avec les quartiles
#     couverture_pays.csv            années disponibles par pays
#     moyennes_pays.csv              moyenne de chaque variable par pays
#     moyennes_annees.csv            moyenne de chaque variable par année
#     correlations.csv               matrice complète des corrélations
#     valeurs_atypiques.csv          liste des valeurs à plus de trois écarts types
#     atypiques_avec_sans.csv        moyennes avec et sans les pays-années atypiques
#
# À lancer depuis la racine du projet. Paquets : dplyr, stargazer.
# =====================================================================================

library(dplyr)
library(stargazer)   # mise en forme des tableaux de résultat, comme en cours

# Panel : une ligne par pays et par année (voir le script 03 pour chaque variable)
panel <- read.csv("data/panel.csv", stringsAsFactors = FALSE)

# Dossier des tableaux de résultats
dossier_tables <- file.path("resultats", "tables")
dir.create(dossier_tables, recursive = TRUE, showWarnings = FALSE)

# Les huit variables du modèle, leurs quatre composantes, puis les séries de la BCE
variables_modele      <- c("I", "P", "D", "CC", "CS", "OG", "FR", "FP")
variables_composantes <- c("IR", "DR", "IP", "DP")
variables_toutes      <- c(variables_modele, variables_composantes, "EB", "RB", "EN")

# Libellé de chaque variable, en anglais (les tableaux sont destinés au papier)
libelles <- data.frame(
  variable = variables_toutes,
  libelle = c("Investment (gross fixed capital formation / GVA)",
              "Profitability (gross operating surplus / GVA)",
              "Debt (loans and debt securities, consolidated / GVA)",
              "Cost of capital (real interest rate)",
              "Corporate savings (gross saving / GVA)",
              "Output growth (real GDP growth)",
              "Financial receipts (interest and dividends received / GVA)",
              "Financial payments (interest and dividends paid / GVA)",
              "Interest received / GVA",
              "Dividends received / GVA",
              "Interest paid / GVA",
              "Dividends paid / GVA",
              "Gross issues of listed shares / GVA (ECB)",
              "Redemptions of listed shares / GVA (ECB)",
              "Net issues of listed shares / GVA (ECB)"),
  stringsAsFactors = FALSE)

# Libellé court de chaque variable, pour la première colonne des tableaux de résultat
libelles_courts <- c(I = "I: investment", P = "P: profitability", D = "D: debt",
                     CC = "CC: cost of capital", CS = "CS: corporate savings",
                     OG = "OG: output growth", FR = "FR: financial receipts",
                     FP = "FP: financial payments", IR = "IR: interest received",
                     DR = "DR: dividends received", IP = "IP: interest paid",
                     DP = "DP: dividends paid")

# Note placée sous les tableaux de résultat : champ, unités et sources
note_tableaux <- paste("Non-financial corporations, 27 EU countries and Türkiye, 1995-2025.",
                       "Ratios to gross value added, except CC and OG (fractions).",
                       "Sources: Eurostat, AMECO, authors' calculations.")

# -------------------------------------------------------------------------------------
# 1. Statistiques sur tout le panel
# -------------------------------------------------------------------------------------

# Panel au format long : une ligne par pays-année et par variable (colonnes valeur, variable).
# Les cases vides (séries de la BCE absentes) sont retirées.
panel_long <- stack(panel[, variables_toutes]) %>%
  transmute(variable = as.character(ind), valeur = values) %>%
  filter(!is.na(valeur))

# Une ligne par variable : nombre d'observations, moyenne, écart type, minimum, quartiles
# et maximum. Les ratios sont en fraction de la valeur ajoutée (0,25 = 25 %).
statistiques <- panel_long %>%
  group_by(variable) %>%
  summarise(n          = n(),                    # nombre de pays-années renseignés
            moyenne    = mean(valeur),
            ecart_type = sd(valeur),
            minimum    = min(valeur),
            quartile_1 = quantile(valeur, 0.25),
            mediane    = median(valeur),
            quartile_3 = quantile(valeur, 0.75),
            maximum    = max(valeur),
            .groups = "drop") %>%
  # on ajoute le libellé et on remet les variables dans l'ordre du modèle
  inner_join(libelles, by = "variable") %>%
  arrange(match(variable, variables_toutes)) %>%
  select(variable, libelle, everything())
write.csv(statistiques, file.path(dossier_tables, "statistiques_descriptives.csv"), row.names = FALSE)

# -------------------------------------------------------------------------------------
# 2. Tableau de résultat : statistiques descriptives
# Mêmes colonnes que la Table A1 de Barradas (2017) : observations, moyenne, médiane,
# maximum, minimum, écart type, asymétrie (skewness), aplatissement (kurtosis).
# Une ligne par variable : les huit du modèle, puis les quatre composantes de FR et FP.
# -------------------------------------------------------------------------------------

# Variables du tableau, dans l'ordre des lignes
variables_tableau <- c(variables_modele, variables_composantes)

# Valeurs non arrondies du tableau, une ligne par variable
statistiques_barradas <- panel_long %>%
  filter(variable %in% variables_tableau) %>%
  group_by(variable) %>%
  summarise(
    observations  = n(),              # nombre de pays-années
    moyenne       = mean(valeur),
    mediane       = median(valeur),
    maximum       = max(valeur),
    minimum       = min(valeur),
    ecart_type    = sd(valeur),
    # asymétrie : 0 pour une distribution symétrique, positive si la queue est à droite
    asymetrie     = mean((valeur - mean(valeur))^3) / mean((valeur - mean(valeur))^2)^1.5,
    # aplatissement : 3 pour une loi normale, plus si les valeurs extrêmes sont fréquentes
    aplatissement = mean((valeur - mean(valeur))^4) / mean((valeur - mean(valeur))^2)^2,
    .groups = "drop") %>%
  arrange(match(variable, variables_tableau))
write.csv(statistiques_barradas, file.path(dossier_tables, "tableau_statistiques.csv"), row.names = FALSE)

# Tableau mis en forme : mêmes valeurs en texte, arrondies à trois décimales, avec des
# titres de colonnes en anglais
tableau_statistiques <- data.frame(
  "Variable"  = unname(libelles_courts[statistiques_barradas$variable]),
  "Obs."      = as.character(statistiques_barradas$observations),
  "Mean"      = formatC(statistiques_barradas$moyenne,       format = "f", digits = 3),
  "Median"    = formatC(statistiques_barradas$mediane,       format = "f", digits = 3),
  "Maximum"   = formatC(statistiques_barradas$maximum,       format = "f", digits = 3),
  "Minimum"   = formatC(statistiques_barradas$minimum,       format = "f", digits = 3),
  "Std. dev." = formatC(statistiques_barradas$ecart_type,    format = "f", digits = 3),
  "Skewness"  = formatC(statistiques_barradas$asymetrie,     format = "f", digits = 3),
  "Kurtosis"  = formatC(statistiques_barradas$aplatissement, format = "f", digits = 3),
  check.names = FALSE, stringsAsFactors = FALSE)

# Version texte du tableau : affichée à l'écran et enregistrée
stargazer(tableau_statistiques, type = "text", summary = FALSE, rownames = FALSE,
          title = "Descriptive statistics", notes = note_tableaux,
          out = file.path(dossier_tables, "tableau_statistiques.txt"))

# Version HTML du tableau, à ouvrir dans un navigateur puis à coller dans Word ou
# PowerPoint. La sortie écran est capturée pour ne pas afficher le code HTML.
code_html_statistiques <- capture.output(
  stargazer(tableau_statistiques, type = "html", summary = FALSE, rownames = FALSE,
            title = "Descriptive statistics", notes = note_tableaux,
            out = file.path(dossier_tables, "tableau_statistiques.html")))
# On réécrit le fichier HTML avec, en tête, l'indication du codage UTF-8 : sans elle, un
# navigateur affiche mal les lettres accentuées (« Türkiye »)
writeLines(c("<meta charset=\"utf-8\">", code_html_statistiques),
           file.path(dossier_tables, "tableau_statistiques.html"), useBytes = TRUE)

# -------------------------------------------------------------------------------------
# 3. Couverture par pays
# -------------------------------------------------------------------------------------

# Une ligne par pays : première et dernière année, nombre d'années, nombre d'années où le
# taux court remplace le taux long, nombre d'années avec les remboursements de la BCE
couverture_pays <- panel %>%
  group_by(geo, pays) %>%
  summarise(premiere_annee    = min(annee),
            derniere_annee    = max(annee),
            nombre_annees     = n(),
            annees_taux_court = sum(emploie_taux_court),
            annees_bce        = sum(!is.na(RB)),
            .groups = "drop")
write.csv(couverture_pays, file.path(dossier_tables, "couverture_pays.csv"), row.names = FALSE)

# -------------------------------------------------------------------------------------
# 4. Moyennes par pays et par année
# -------------------------------------------------------------------------------------

# Moyenne de chaque variable par pays, sur les années disponibles du pays
moyennes_pays <- panel %>%
  group_by(geo, pays) %>%
  summarise(nombre_annees = n(),
            across(all_of(variables_toutes), ~ mean(.x, na.rm = TRUE)),
            .groups = "drop")
write.csv(moyennes_pays, file.path(dossier_tables, "moyennes_pays.csv"), row.names = FALSE)

# Moyenne simple de chaque variable par année, sur les pays présents cette année-là.
# Attention : le nombre de pays change d'une année à l'autre (colonne nombre_pays).
moyennes_annees <- panel %>%
  group_by(annee) %>%
  summarise(nombre_pays = n(),
            across(all_of(variables_toutes), ~ mean(.x, na.rm = TRUE)),
            .groups = "drop")
write.csv(moyennes_annees, file.path(dossier_tables, "moyennes_annees.csv"), row.names = FALSE)

# -------------------------------------------------------------------------------------
# 5. Tableau de résultat : matrice des corrélations
# Corrélations de Pearson entre les huit variables du modèle, sur tous les pays-années.
# La matrice est symétrique : seul le triangle inférieur est montré, comme dans la
# Table 2 de Barradas (2017). Rien n'est écrit au-dessus de la diagonale.
# -------------------------------------------------------------------------------------

# Matrice complète des corrélations, non arrondie (8 lignes, 8 colonnes)
correlations <- cor(panel[, variables_modele])
write.csv(round(correlations, 3), file.path(dossier_tables, "correlations.csv"))

# Matrice mise en forme : corrélations en texte, arrondies à trois décimales
correlations_texte <- formatC(correlations, format = "f", digits = 3)

# On vide les cases au-dessus de la diagonale
correlations_texte[upper.tri(correlations_texte)] <- ""

# Tableau mis en forme : une première colonne avec le nom de la variable, puis une
# colonne par variable
tableau_correlations <- data.frame(Variable = rownames(correlations_texte), correlations_texte,
                                   check.names = FALSE, stringsAsFactors = FALSE)
write.csv(tableau_correlations, file.path(dossier_tables, "tableau_correlations.csv"), row.names = FALSE)

# Version texte du tableau : affichée à l'écran et enregistrée
stargazer(tableau_correlations, type = "text", summary = FALSE, rownames = FALSE,
          title = "Correlation matrix", notes = note_tableaux,
          out = file.path(dossier_tables, "tableau_correlations.txt"))

# Version HTML du tableau (sortie écran capturée, comme plus haut)
code_html_correlations <- capture.output(
  stargazer(tableau_correlations, type = "html", summary = FALSE, rownames = FALSE,
            title = "Correlation matrix", notes = note_tableaux,
            out = file.path(dossier_tables, "tableau_correlations.html")))
# On réécrit le fichier HTML avec, en tête, l'indication du codage UTF-8 : sans elle, un
# navigateur affiche mal les lettres accentuées (« Türkiye »)
writeLines(c("<meta charset=\"utf-8\">", code_html_correlations),
           file.path(dossier_tables, "tableau_correlations.html"), useBytes = TRUE)

# -------------------------------------------------------------------------------------
# 6. Valeurs atypiques
# Définition retenue ici : une valeur est atypique si elle s'écarte de plus de trois
# écarts types de la moyenne du panel, pour l'une des huit variables du modèle.
# C'est un repérage, pas une règle d'exclusion : aucun pays-année n'est retiré du panel.
#
# Ce que montre le lancement du 11/12/2026 (à revoir si les données changent) :
#   - 89 pays-années sur 823 ont au moins une valeur atypique, et trois pays en
#     réunissent la moitié : Luxembourg (21), Chypre (14), Irlande (11).
#   - Luxembourg : dette, revenus et paiements financiers très élevés. Ce sont les
#     marques d'une place financière, où des sociétés de portefeuille classées parmi
#     les sociétés non financières font transiter des dividendes et des prêts.
#   - Chypre : dette élevée (jusqu'à 5,4 années de valeur ajoutée) et épargne proche de
#     zéro, sur la même logique de sociétés à vocation financière.
#   - Irlande : part des profits au-dessus de 70 % depuis 2015 et investissement de
#     67 % de la valeur ajoutée en 2019, années où les comptes irlandais sont marqués
#     par les multinationales et leurs actifs de propriété intellectuelle.
#   - Turquie : taux d'intérêt réel de -39 % en 2022 et -30 % en 2023 (forte
#     inflation), part des profits au-dessus de 70 %.
#   - Le reste tient à des épisodes datés : rattrapage de l'investissement en Slovaquie
#     (1995-1999), en Bulgarie (2005-2008) et en Roumanie (2008), taux réels extrêmes
#     des années de crise ou de désinflation (Roumanie et Bulgarie 1997-1999, pays
#     baltes 2009, Grèce 2011-2012), récessions de 2009 et de 2020, épargne élevée
#     en Roumanie (2009-2014).
# Les causes avancées ci-dessus sont des lectures plausibles, pas des faits vérifiés
# dans ce projet.
# -------------------------------------------------------------------------------------

# Panel au format long pour les huit variables du modèle, avec le pays et l'année
modele_long <- data.frame(
  geo      = rep(panel$geo, times = length(variables_modele)),
  pays     = rep(panel$pays, times = length(variables_modele)),
  annee    = rep(panel$annee, times = length(variables_modele)),
  variable = rep(variables_modele, each = nrow(panel)),
  valeur   = unlist(panel[, variables_modele], use.names = FALSE),
  stringsAsFactors = FALSE)

# Liste des valeurs atypiques : une ligne par pays-année et par variable concernée
valeurs_atypiques <- modele_long %>%
  group_by(variable) %>%
  mutate(ecart_reduit = (valeur - mean(valeur)) / sd(valeur)) %>%   # écart en écarts types
  ungroup() %>%
  filter(abs(ecart_reduit) > 3) %>%
  arrange(variable, desc(abs(ecart_reduit)))
write.csv(valeurs_atypiques, file.path(dossier_tables, "valeurs_atypiques.csv"), row.names = FALSE)

# Nombre de pays-années atypiques par pays (un pays-année compte une fois, même si
# plusieurs variables y sont atypiques)
pays_annees_par_pays <- valeurs_atypiques %>%
  distinct(pays, annee) %>%
  count(pays, name = "pays_annees")

# Nombre de valeurs atypiques par pays (lignes) et par variable (colonnes)
comptage_atypiques <- as.data.frame.matrix(
  table(valeurs_atypiques$pays, factor(valeurs_atypiques$variable, levels = variables_modele)))

# Tableau par pays : nombre de pays-années atypiques, puis détail par variable, des pays
# les plus concernés aux moins concernés
atypiques_pays <- data.frame(pays = rownames(comptage_atypiques), comptage_atypiques,
                             stringsAsFactors = FALSE) %>%
  inner_join(pays_annees_par_pays, by = "pays") %>%
  arrange(desc(pays_annees), pays) %>%
  select(pays, pays_annees, all_of(variables_modele))

# Tableau mis en forme : les nombres en texte, les zéros remplacés par des cases vides
tableau_atypiques <- data.frame(
  "Country"       = atypiques_pays$pays,
  "Country-years" = as.character(atypiques_pays$pays_annees),
  "I"  = ifelse(atypiques_pays$I  == 0, "", atypiques_pays$I),
  "P"  = ifelse(atypiques_pays$P  == 0, "", atypiques_pays$P),
  "D"  = ifelse(atypiques_pays$D  == 0, "", atypiques_pays$D),
  "CC" = ifelse(atypiques_pays$CC == 0, "", atypiques_pays$CC),
  "CS" = ifelse(atypiques_pays$CS == 0, "", atypiques_pays$CS),
  "OG" = ifelse(atypiques_pays$OG == 0, "", atypiques_pays$OG),
  "FR" = ifelse(atypiques_pays$FR == 0, "", atypiques_pays$FR),
  "FP" = ifelse(atypiques_pays$FP == 0, "", atypiques_pays$FP),
  check.names = FALSE, stringsAsFactors = FALSE)
write.csv(tableau_atypiques, file.path(dossier_tables, "tableau_atypiques.csv"), row.names = FALSE)

# Note placée sous le tableau des valeurs atypiques
note_atypiques <- paste("Number of country-years with a value more than three standard deviations",
                        "from the panel mean, by variable. Second column: country-years with at least one.")

# Version texte du tableau : affichée à l'écran et enregistrée
stargazer(tableau_atypiques, type = "text", summary = FALSE, rownames = FALSE,
          title = "Atypical values by country", notes = note_atypiques,
          out = file.path(dossier_tables, "tableau_atypiques.txt"))

# Version HTML du tableau (sortie écran capturée, comme plus haut)
code_html_atypiques <- capture.output(
  stargazer(tableau_atypiques, type = "html", summary = FALSE, rownames = FALSE,
            title = "Atypical values by country", notes = note_atypiques,
            out = file.path(dossier_tables, "tableau_atypiques.html")))
# On réécrit le fichier HTML avec, en tête, l'indication du codage UTF-8 : sans elle, un
# navigateur affiche mal les lettres accentuées (« Türkiye »)
writeLines(c("<meta charset=\"utf-8\">", code_html_atypiques),
           file.path(dossier_tables, "tableau_atypiques.html"), useBytes = TRUE)

# Repère des pays-années atypiques (au moins une variable à plus de trois écarts types)
pays_annees_atypiques <- valeurs_atypiques %>%
  distinct(geo, annee) %>%
  mutate(atypique = TRUE)

# Poids des valeurs atypiques : moyenne et écart type de chaque variable sur tout le
# panel, puis sans les pays-années atypiques
atypiques_avec_sans <- modele_long %>%
  left_join(pays_annees_atypiques, by = c("geo", "annee")) %>%
  group_by(variable) %>%
  summarise(n_tous          = n(),                              # pays-années du panel
            n_sans          = sum(is.na(atypique)),             # pays-années non atypiques
            moyenne_tous    = mean(valeur),
            moyenne_sans    = mean(valeur[is.na(atypique)]),
            ecart_type_tous = sd(valeur),
            ecart_type_sans = sd(valeur[is.na(atypique)]),
            .groups = "drop") %>%
  arrange(match(variable, variables_modele))
write.csv(atypiques_avec_sans, file.path(dossier_tables, "atypiques_avec_sans.csv"), row.names = FALSE)

# -------------------------------------------------------------------------------------
# Contrôle à l'écran
# -------------------------------------------------------------------------------------
message("Pays avec toutes les années : ",
        sum(couverture_pays$nombre_annees == max(panel$annee) - min(panel$annee) + 1))
message("Pays-années avec une variable atypique : ", nrow(pays_annees_atypiques),
        " ; valeurs atypiques : ", nrow(valeurs_atypiques))
print(as.data.frame(atypiques_avec_sans), digits = 3)
