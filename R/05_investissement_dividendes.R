# =====================================================================================
# 05_investissement_dividendes.R
# Investissement et dividendes versés des sociétés non financières :
#   1. série temporelle des deux ratios, avec un graphique ;
#   2. nuage de points (scatter plot) des pays-années ;
#   3. régression de l'investissement sur les dividendes versés.
#
# Entrée  : data/panel.csv (script 03)
# Sorties : resultats/tables/serie_investissement_dividendes.csv
#           resultats/tables/regression_investissement_dividendes.csv
#           resultats/figures/fig1_serie_investissement_dividendes.png
#           resultats/figures/fig2_serie_par_pays.png
#           resultats/figures/fig3_nuage_investissement_dividendes.png
#           resultats/figures/fig4_nuage_ecarts_pays.png
#
# Les deux variables sont des ratios à la valeur ajoutée brute des sociétés non
# financières : I = FBCF / VAB, DP = revenus distribués versés (D42) / VAB.
# Rien ici ne se lit comme un effet causal : ce sont des descriptions.
#
# À lancer depuis la racine du projet. Paquets : dplyr, ggplot2, lmtest, sandwich.
# Les titres et légendes des graphiques sont en anglais (destinés au prof).
# =====================================================================================

library(dplyr)
library(ggplot2)
library(lmtest)     # coeftest : tests sur les coefficients
library(sandwich)   # vcovHC : erreurs types robustes à l'hétéroscédasticité

# Panel : une ligne par pays et par année (voir le script 03 pour chaque variable)
panel <- read.csv("data/panel.csv", stringsAsFactors = FALSE)

# Dossiers des résultats
dossier_tables  <- file.path("resultats", "tables")
dossier_figures <- file.path("resultats", "figures")
dir.create(dossier_tables,  recursive = TRUE, showWarnings = FALSE)
dir.create(dossier_figures, recursive = TRUE, showWarnings = FALSE)

# Couleurs des deux séries (bleu : investissement ; orange : dividendes), lisibles par les
# personnes daltoniennes ; les textes restent en gris foncé
couleur_investissement <- "#257de0"
couleur_dividendes     <- "#f47230"
couleur_texte          <- "#191919"

# Source affichée sous chaque graphique
texte_source <- "Sources: Eurostat (nasa_10_nf_tr), authors' calculations. Non-financial corporations (S11)."

# -------------------------------------------------------------------------------------
# 1. Série temporelle
# La moyenne par année dépend des pays présents. Pour qu'une variation ne vienne pas de
# l'entrée ou de la sortie d'un pays, la série principale ne garde que les pays qui ont
# toutes les années (« pays complets »).
# -------------------------------------------------------------------------------------

# Nombre d'années de la période du panel
nombre_annees_periode <- max(panel$annee) - min(panel$annee) + 1

# Pays complets : ceux qui ont une ligne pour chaque année de la période
pays_complets <- panel %>%
  group_by(geo) %>%
  summarise(nombre_annees = n(), .groups = "drop") %>%
  filter(nombre_annees == nombre_annees_periode) %>%
  pull(geo)

# Série sur les pays complets : moyenne simple (chaque pays compte autant) des deux ratios
serie_complets <- panel %>%
  filter(geo %in% pays_complets) %>%
  group_by(annee) %>%
  summarise(pays_complets = n(),        # nombre de pays complets (le même chaque année)
            I_complets    = mean(I),    # taux d'investissement moyen des pays complets
            DP_complets   = mean(DP),   # dividendes versés moyens des pays complets
            .groups = "drop")

# Série sur tous les pays présents chaque année (composition variable), pour comparaison
serie_tous <- panel %>%
  group_by(annee) %>%
  summarise(pays_presents = n(),        # nombre de pays présents cette année-là
            I_tous        = mean(I),    # taux d'investissement moyen des pays présents
            DP_tous       = mean(DP),   # dividendes versés moyens des pays présents
            .groups = "drop")

# Tableau de la série : une ligne par année
serie <- inner_join(serie_complets, serie_tous, by = "annee")
write.csv(serie, file.path(dossier_tables, "serie_investissement_dividendes.csv"), row.names = FALSE)

# Série au format long pour le graphique : une ligne par année et par ratio, en % de la VAB
serie_long <- bind_rows(
  serie %>% transmute(annee, ratio = "Investment", pourcentage = 100 * I_complets),
  serie %>% transmute(annee, ratio = "Dividends paid", pourcentage = 100 * DP_complets))

# Position des noms des deux courbes : à droite du dernier point de chaque série
etiquettes_serie <- serie_long %>% filter(annee == max(annee))

# Figure 1 : les deux ratios, moyenne des pays complets
figure_serie <- ggplot(serie_long, aes(x = annee, y = pourcentage, colour = ratio)) +
  geom_line(linewidth = 1) +
  geom_text(data = etiquettes_serie, aes(label = ratio), colour = couleur_texte,
            hjust = 0, nudge_x = 0.5, size = 3.8) +
  scale_colour_manual(values = c("Investment" = couleur_investissement,
                                 "Dividends paid" = couleur_dividendes), guide = "none") +
  scale_x_continuous(breaks = seq(1995, 2025, 5), limits = c(1995, 2031)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(title = "Investment and dividends paid by non-financial corporations",
       subtitle = paste0("% of gross value added, unweighted mean of the ", length(pays_complets),
                         " countries with data for every year, ", min(panel$annee), "-", max(panel$annee)),
       x = NULL, y = "% of gross value added", caption = texte_source) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.caption = element_text(hjust = 0),
        text = element_text(colour = couleur_texte))
ggsave(file.path(dossier_figures, "fig1_serie_investissement_dividendes.png"), figure_serie,
       width = 8, height = 5, dpi = 200, bg = "white")

# Série par pays au format long : une ligne par pays, année et ratio, en % de la VAB
serie_pays_long <- bind_rows(
  panel %>% transmute(pays, annee, ratio = "Investment", pourcentage = 100 * I),
  panel %>% transmute(pays, annee, ratio = "Dividends paid", pourcentage = 100 * DP))

# Figure 2 : les deux ratios pour chaque pays du panel (même échelle partout)
figure_pays <- ggplot(serie_pays_long, aes(x = annee, y = pourcentage, colour = ratio)) +
  geom_line(linewidth = 0.7) +
  facet_wrap(~ pays, ncol = 7) +
  scale_colour_manual(values = c("Investment" = couleur_investissement,
                                 "Dividends paid" = couleur_dividendes),
                      breaks = c("Investment", "Dividends paid"), name = NULL) +
  scale_x_continuous(breaks = c(2000, 2020)) +
  labs(title = "Investment and dividends paid by non-financial corporations, by country",
       subtitle = "% of gross value added",
       x = NULL, y = "% of gross value added", caption = texte_source) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), legend.position = "top",
        plot.caption = element_text(hjust = 0), text = element_text(colour = couleur_texte))
ggsave(file.path(dossier_figures, "fig2_serie_par_pays.png"), figure_pays,
       width = 12, height = 7.5, dpi = 200, bg = "white")

# -------------------------------------------------------------------------------------
# 2. Régressions de l'investissement sur les dividendes versés (MCO, OLS)
# -------------------------------------------------------------------------------------

# Régression simple sur tous les pays-années : I = a + b DP + erreur.
# b mesure de combien de points de VAB l'investissement diffère, en moyenne, entre deux
# pays-années dont les dividendes versés diffèrent d'un point de VAB.
regression_simple <- lm(I ~ DP, data = panel)

# Test des coefficients avec des erreurs types robustes à l'hétéroscédasticité (HC1)
test_simple <- coeftest(regression_simple, vcov = vcovHC(regression_simple, type = "HC1"))

# Même régression avec une variable muette par pays : b compare alors les années d'un même
# pays entre elles, et non plus les pays entre eux
regression_pays <- lm(I ~ DP + factor(geo), data = panel)

# Test des coefficients de cette seconde régression, erreurs types robustes (HC1)
test_pays <- coeftest(regression_pays, vcov = vcovHC(regression_pays, type = "HC1"))

# Tableau des résultats : la constante et la pente de la régression simple, puis la pente
# de la régression avec variables muettes par pays
tableau_regressions <- rbind(
  data.frame(modele = "MCO simple (pooled OLS)",
             terme = rownames(test_simple),
             coefficient = test_simple[, "Estimate"],
             erreur_type_robuste = test_simple[, "Std. Error"],
             t = test_simple[, "t value"],
             p = test_simple[, "Pr(>|t|)"],
             n = nobs(regression_simple),
             r2 = summary(regression_simple)$r.squared),
  data.frame(modele = "MCO avec variables muettes par pays (country dummies)",
             terme = "DP",
             coefficient = test_pays["DP", "Estimate"],
             erreur_type_robuste = test_pays["DP", "Std. Error"],
             t = test_pays["DP", "t value"],
             p = test_pays["DP", "Pr(>|t|)"],
             n = nobs(regression_pays),
             r2 = summary(regression_pays)$r.squared))
write.csv(tableau_regressions, file.path(dossier_tables, "regression_investissement_dividendes.csv"),
          row.names = FALSE)

# -------------------------------------------------------------------------------------
# 3. Nuages de points
# -------------------------------------------------------------------------------------

# Pente et constante de la régression simple, pour le sous-titre du graphique
constante_simple <- coef(regression_simple)["(Intercept)"]
pente_simple     <- coef(regression_simple)["DP"]

# Figure 3 : un point par pays-année, avec la droite de la régression simple
figure_nuage <- ggplot(panel, aes(x = 100 * DP, y = 100 * I)) +
  geom_point(colour = couleur_investissement, alpha = 0.45, size = 1.8) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = couleur_texte, linewidth = 0.9) +
  labs(title = "Investment and dividends paid, country-years",
       subtitle = paste0(nrow(panel), " country-years, ", length(unique(panel$geo)), " countries, ",
                         min(panel$annee), "-", max(panel$annee),
                         ". Pooled OLS line: I = ", round(100 * constante_simple, 1), " ",
                         ifelse(pente_simple < 0, "- ", "+ "), round(abs(pente_simple), 3), " DP"),
       x = "Dividends paid, % of gross value added",
       y = "Investment, % of gross value added", caption = texte_source) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.caption = element_text(hjust = 0),
        text = element_text(colour = couleur_texte))
ggsave(file.path(dossier_figures, "fig3_nuage_investissement_dividendes.png"), figure_nuage,
       width = 8, height = 5.5, dpi = 200, bg = "white")

# Écarts à la moyenne du pays : ce que la régression avec variables muettes compare
panel_ecarts <- panel %>%
  group_by(geo) %>%
  mutate(I_ecart  = I - mean(I),      # investissement, écart à la moyenne du pays
         DP_ecart = DP - mean(DP)) %>% # dividendes versés, écart à la moyenne du pays
  ungroup()

# Figure 4 : un point par pays-année, en écart à la moyenne du pays, avec la droite de MCO
# (sa pente est celle de la régression avec variables muettes par pays)
figure_ecarts <- ggplot(panel_ecarts, aes(x = 100 * DP_ecart, y = 100 * I_ecart)) +
  geom_point(colour = couleur_investissement, alpha = 0.45, size = 1.8) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = couleur_texte, linewidth = 0.9) +
  labs(title = "Investment and dividends paid, deviations from country means",
       subtitle = paste0("Slope of the OLS line with country dummies: ",
                         round(coef(regression_pays)["DP"], 3)),
       x = "Dividends paid, deviation from country mean (points of gross value added)",
       y = "Investment, deviation from country mean", caption = texte_source) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.caption = element_text(hjust = 0),
        text = element_text(colour = couleur_texte))
ggsave(file.path(dossier_figures, "fig4_nuage_ecarts_pays.png"), figure_ecarts,
       width = 8, height = 5.5, dpi = 200, bg = "white")

# -------------------------------------------------------------------------------------
# Contrôle à l'écran
# -------------------------------------------------------------------------------------
message("Pays complets (", length(pays_complets), ") : ", paste(pays_complets, collapse = " "))
print(tableau_regressions, digits = 3, row.names = FALSE)
