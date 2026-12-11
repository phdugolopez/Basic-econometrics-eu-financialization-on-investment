# =====================================================================================
# 04_statistiques_descriptives.R
# Statistiques descriptives du panel.
#
# Entrée  : data/panel.csv (script 03)
# Sorties : resultats/tables/
#   statistiques_descriptives.csv  une ligne par variable, sur tout le panel
#   couverture_pays.csv            années disponibles par pays
#   moyennes_pays.csv              moyenne de chaque variable par pays
#   moyennes_annees.csv            moyenne de chaque variable par année
#   correlations.csv               corrélations entre les huit variables du modèle
#   valeurs_atypiques.csv          pays-années à plus de trois écarts types de la moyenne
#
# À lancer depuis la racine du projet. Paquet : dplyr.
# =====================================================================================

library(dplyr)

# Panel : une ligne par pays et par année (voir le script 03 pour chaque variable)
panel <- read.csv("data/panel.csv", stringsAsFactors = FALSE)

# Dossier des tableaux de résultats
dossier_tables <- file.path("resultats", "tables")
dir.create(dossier_tables, recursive = TRUE, showWarnings = FALSE)

# Les huit variables du modèle, puis les composantes et les séries de la BCE
variables_modele <- c("I", "P", "D", "CC", "CS", "OG", "FR", "FP")
variables_toutes <- c(variables_modele, "IR", "DR", "IP", "DP", "EB", "RB", "EN")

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
# 2. Couverture par pays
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
# 3. Moyennes par pays et par année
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
# 4. Corrélations entre les huit variables du modèle
# -------------------------------------------------------------------------------------

# Matrice des corrélations de Pearson, calculée sur tous les pays-années du panel
correlations <- cor(panel[, variables_modele])
write.csv(round(correlations, 3), file.path(dossier_tables, "correlations.csv"))

# -------------------------------------------------------------------------------------
# 5. Valeurs atypiques
# -------------------------------------------------------------------------------------

# Panel au format long pour les huit variables du modèle, avec le pays et l'année
modele_long <- data.frame(
  geo      = rep(panel$geo, times = length(variables_modele)),
  pays     = rep(panel$pays, times = length(variables_modele)),
  annee    = rep(panel$annee, times = length(variables_modele)),
  variable = rep(variables_modele, each = nrow(panel)),
  valeur   = unlist(panel[, variables_modele], use.names = FALSE),
  stringsAsFactors = FALSE)

# Pays-années où une variable s'écarte de plus de trois écarts types de la moyenne du panel
valeurs_atypiques <- modele_long %>%
  group_by(variable) %>%
  mutate(ecart_reduit = (valeur - mean(valeur)) / sd(valeur)) %>%   # écart en écarts types
  ungroup() %>%
  filter(abs(ecart_reduit) > 3) %>%
  arrange(variable, desc(abs(ecart_reduit)))
write.csv(valeurs_atypiques, file.path(dossier_tables, "valeurs_atypiques.csv"), row.names = FALSE)

# -------------------------------------------------------------------------------------
# Contrôle à l'écran
# -------------------------------------------------------------------------------------
print(as.data.frame(statistiques[, c("variable", "n", "moyenne", "ecart_type", "minimum", "maximum")]),
      digits = 3)
message("Pays avec toutes les années : ",
        sum(couverture_pays$nombre_annees == max(panel$annee) - min(panel$annee) + 1))
message("Pays-années avec une variable atypique : ",
        nrow(distinct(valeurs_atypiques, geo, annee)))
