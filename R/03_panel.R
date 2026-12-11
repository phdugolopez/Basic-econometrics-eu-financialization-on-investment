# =====================================================================================
# 03_panel.R
# Construction du panel : une ligne par pays et par année.
#
# Entrées : data/extraits/*.csv (script 02)
# Sortie  : data/panel.csv
#
# HYPOTHÈSE DE TRAVAIL (11/12/2026). Elle n'a pas été validée par le groupe : la
# définition de la dette et le choix entre séries consolidées et non consolidées restent
# à décider. Tout est réuni dans la section 1 : changer d'hypothèse, c'est changer ces
# lignes et relancer les scripts 03 à 05.
#   H1 Pays      : les 27 pays de l'Union européenne et la Turquie.
#   H2 Période   : 1995-2025.
#   H3 Secteur   : sociétés non financières (S11). Tous les ratios sont rapportés à leur
#                  valeur ajoutée brute (B1G).
#   H4 Dette     : titres de créance (F3) et crédits (F4) au passif, série consolidée.
#                  Les actions (F5) n'en font pas partie.
#   H5 Flux      : intérêts (D41) et revenus distribués (D42) tels que publiés, c'est-à-dire
#                  non consolidés (Eurostat ne publie pas ces flux consolidés).
#   H6 Coût du capital : taux d'intérêt réel de long terme d'AMECO ; taux réel de court
#                  terme les années où le taux long manque.
#   H7 Croissance : taux de croissance du PIB en volume d'AMECO.
#   H8 Échantillon : un pays-année est gardé si les huit variables I, P, D, CC, CS, OG,
#                  FR et FP existent. Avec les données téléchargées le 11/12/2026, cela
#                  donne 823 pays-années.
# Les séries de la BCE sur les actions cotées sont ajoutées au panel sans conditionner
# l'échantillon : elles manquent pour une partie des pays-années.
#
# À lancer depuis la racine du projet. Paquet : dplyr.
# =====================================================================================

library(dplyr)

# -------------------------------------------------------------------------------------
# 1. Les choix de l'hypothèse de travail
# -------------------------------------------------------------------------------------

# H1 : pays du panel, en codes Eurostat (EL = Grèce, TR = Turquie)
pays_panel <- c("AT", "BE", "BG", "HR", "CY", "CZ", "DK", "EE", "FI", "FR", "DE", "EL", "HU", "IE",
                "IT", "LV", "LT", "LU", "MT", "NL", "PL", "PT", "RO", "SK", "SI", "ES", "SE", "TR")

# H2 : première et dernière année du panel
annee_debut <- 1995
annee_fin   <- 2025

# H4 : instruments financiers qui composent la dette (F3 titres de créance, F4 crédits)
instruments_dette <- c("F3", "F4")

# H4 : mode de consolidation de la dette ("CO" consolidé, "NCO" non consolidé)
consolidation_dette <- "CO"

# H6 : faut-il prendre le taux court quand le taux long manque ? (TRUE = oui)
taux_court_si_long_manque <- TRUE

# H8 : les huit variables qu'un pays-année doit avoir pour entrer dans le panel
variables_requises <- c("I", "P", "D", "CC", "CS", "OG", "FR", "FP")

# Pays du panel hors zone euro jusqu'en 2025 : leurs comptes sont en monnaie nationale,
# alors que les séries de la BCE sont en euros
pays_hors_euro <- c("BG", "CZ", "DK", "HU", "PL", "RO", "SE", "TR")

# Noms des pays en anglais, pour les tableaux et les graphiques destinés au prof
noms_pays <- data.frame(
  geo = pays_panel,
  pays = c("Austria", "Belgium", "Bulgaria", "Croatia", "Cyprus", "Czechia", "Denmark", "Estonia",
           "Finland", "France", "Germany", "Greece", "Hungary", "Ireland", "Italy", "Latvia",
           "Lithuania", "Luxembourg", "Malta", "Netherlands", "Poland", "Portugal", "Romania",
           "Slovakia", "Slovenia", "Spain", "Sweden", "Türkiye"),
  stringsAsFactors = FALSE)

# -------------------------------------------------------------------------------------
# 2. Lecture des extraits
# -------------------------------------------------------------------------------------

# Flux des sociétés non financières : geo, annee, na_item, direct, valeur, indicateur
flux <- read.csv("data/extraits/flux.csv", stringsAsFactors = FALSE)

# Passifs financiers : geo, annee, consolidation, instrument, valeur
passifs <- read.csv("data/extraits/passifs.csv", stringsAsFactors = FALSE)

# Taux de change annuels moyens : geo, annee, taux_change (monnaie nationale pour un euro)
change <- read.csv("data/extraits/change.csv", stringsAsFactors = FALSE)

# AMECO : geo, annee, variable (ILRV, ISRV ou OVGD), valeur
ameco <- read.csv("data/extraits/ameco.csv", stringsAsFactors = FALSE)

# BCE, actions cotées : geo, annee, serie, valeur (millions d'euros)
bce <- read.csv("data/extraits/bce_actions_cotees.csv", stringsAsFactors = FALSE)

# -------------------------------------------------------------------------------------
# 3. Les séries des comptes, une table par série (millions de monnaie nationale)
# Les soldes (B1G, B2A3G, B8G) figurent à l'identique en emploi et en ressource :
# on les lit côté emploi (PAID).
# -------------------------------------------------------------------------------------

# Valeur ajoutée brute des sociétés non financières (B1G) : le dénominateur des ratios
valeur_ajoutee <- flux %>% filter(na_item == "B1G", direct == "PAID") %>%
  select(geo, annee, valeur_ajoutee = valeur)

# Formation brute de capital fixe (P51G) : l'investissement
fbcf <- flux %>% filter(na_item == "P51G", direct == "PAID") %>%
  select(geo, annee, fbcf = valeur)

# Excédent brut d'exploitation et revenu mixte (B2A3G) : les profits bruts
excedent_exploitation <- flux %>% filter(na_item == "B2A3G", direct == "PAID") %>%
  select(geo, annee, excedent_exploitation = valeur)

# Épargne brute (B8G) : ce qui reste après intérêts, dividendes et impôts
epargne <- flux %>% filter(na_item == "B8G", direct == "PAID") %>%
  select(geo, annee, epargne = valeur)

# Intérêts reçus (D41 en ressource)
interets_recus <- flux %>% filter(na_item == "D41", direct == "RECV") %>%
  select(geo, annee, interets_recus = valeur)

# Revenus distribués des sociétés reçus (D42 en ressource) : surtout des dividendes
dividendes_recus <- flux %>% filter(na_item == "D42", direct == "RECV") %>%
  select(geo, annee, dividendes_recus = valeur)

# Intérêts versés (D41 en emploi)
interets_verses <- flux %>% filter(na_item == "D41", direct == "PAID") %>%
  select(geo, annee, interets_verses = valeur)

# Revenus distribués des sociétés versés (D42 en emploi) : surtout des dividendes
dividendes_verses <- flux %>% filter(na_item == "D42", direct == "PAID") %>%
  select(geo, annee, dividendes_verses = valeur)

# Dette (H4) : somme des instruments retenus, dans le mode de consolidation retenu,
# stock de fin d'année. Un pays-année où l'un des instruments manque est écarté.
dette <- passifs %>%
  filter(consolidation == consolidation_dette, instrument %in% instruments_dette) %>%
  group_by(geo, annee) %>%
  summarise(nombre_instruments = n(),   # nombre d'instruments renseignés ce pays-année
            dette = sum(valeur),        # dette, en millions de monnaie nationale
            .groups = "drop") %>%
  filter(nombre_instruments == length(instruments_dette)) %>%
  select(geo, annee, dette)

# Table des comptes : un pays-année n'est gardé que si les huit flux existent
comptes <- valeur_ajoutee %>%
  inner_join(fbcf,                  by = c("geo", "annee")) %>%
  inner_join(excedent_exploitation, by = c("geo", "annee")) %>%
  inner_join(epargne,               by = c("geo", "annee")) %>%
  inner_join(interets_recus,        by = c("geo", "annee")) %>%
  inner_join(dividendes_recus,      by = c("geo", "annee")) %>%
  inner_join(interets_verses,       by = c("geo", "annee")) %>%
  inner_join(dividendes_verses,     by = c("geo", "annee")) %>%
  left_join(dette,                  by = c("geo", "annee"))

# -------------------------------------------------------------------------------------
# 4. Coût du capital (CC) : taux d'intérêt réel d'AMECO (H6)
# -------------------------------------------------------------------------------------

# Taux d'intérêt réel de long terme (ILRV), en %
taux_long <- ameco %>% filter(variable == "ILRV") %>% select(geo, annee, taux_long = valeur)

# Taux d'intérêt réel de court terme (ISRV), en %
taux_court <- ameco %>% filter(variable == "ISRV") %>% select(geo, annee, taux_court = valeur)

cout_capital <- full_join(taux_long, taux_court, by = c("geo", "annee")) %>%
  mutate(
    # repère des pays-années où le taux court remplace le taux long manquant
    emploie_taux_court = taux_court_si_long_manque & is.na(taux_long) & !is.na(taux_court),
    # coût du capital : taux long, sinon taux court ; divisé par 100 pour passer de
    # pourcentage à fraction (0,02 = 2 %)
    CC = ifelse(emploie_taux_court, taux_court, taux_long) / 100) %>%
  select(geo, annee, CC, emploie_taux_court)

# -------------------------------------------------------------------------------------
# 5. Croissance (OG) : taux de croissance du PIB en volume d'AMECO (H7)
# -------------------------------------------------------------------------------------

# PIB en volume de l'année (OVGD)
pib <- ameco %>% filter(variable == "OVGD") %>% select(geo, annee, pib = valeur)

# PIB en volume de l'année précédente : la même série, décalée d'un an
pib_precedent <- pib %>% transmute(geo, annee = annee + 1, pib_precedent = pib)

# Taux de croissance annuel du PIB réel, en fraction (0,02 = 2 %)
croissance <- inner_join(pib, pib_precedent, by = c("geo", "annee")) %>%
  mutate(OG = pib / pib_precedent - 1) %>%
  select(geo, annee, OG)

# -------------------------------------------------------------------------------------
# 6. Séries de la BCE sur les actions cotées, une table par série (millions d'euros)
# -------------------------------------------------------------------------------------

# Émissions brutes d'actions cotées dans l'année
emissions_brutes <- bce %>% filter(serie == "emissions_brutes") %>%
  select(geo, annee, emissions_brutes = valeur)

# Remboursements d'actions cotées dans l'année (actions annulées, retraits de la cote)
remboursements <- bce %>% filter(serie == "remboursements") %>%
  select(geo, annee, remboursements = valeur)

# Émissions nettes d'actions cotées dans l'année
emissions_nettes <- bce %>% filter(serie == "emissions_nettes") %>%
  select(geo, annee, emissions_nettes = valeur)

# -------------------------------------------------------------------------------------
# 7. Les variables du panel
# -------------------------------------------------------------------------------------

panel <- comptes %>%
  left_join(cout_capital,     by = c("geo", "annee")) %>%
  left_join(croissance,       by = c("geo", "annee")) %>%
  left_join(change,           by = c("geo", "annee")) %>%
  left_join(emissions_brutes, by = c("geo", "annee")) %>%
  left_join(remboursements,   by = c("geo", "annee")) %>%
  left_join(emissions_nettes, by = c("geo", "annee")) %>%
  mutate(
    I  = fbcf / valeur_ajoutee,                   # taux d'investissement
    P  = excedent_exploitation / valeur_ajoutee,  # rentabilité : part des profits (profit share)
    D  = dette / valeur_ajoutee,                  # dette, en années de valeur ajoutée
    CS = epargne / valeur_ajoutee,                # épargne des entreprises (corporate savings)
    IR = interets_recus / valeur_ajoutee,         # intérêts reçus
    DR = dividendes_recus / valeur_ajoutee,       # dividendes reçus
    IP = interets_verses / valeur_ajoutee,        # intérêts versés
    DP = dividendes_verses / valeur_ajoutee,      # dividendes versés
    FR = IR + DR,                                 # revenus financiers (financial receipts)
    FP = IP + DP,                                 # paiements financiers (financial payments)
    # valeur ajoutée en millions d'euros : dans la zone euro les comptes sont déjà en
    # euros ; ailleurs on divise par le taux de change moyen de l'année
    valeur_ajoutee_euros = ifelse(geo %in% pays_hors_euro, valeur_ajoutee / taux_change,
                                  valeur_ajoutee),
    EB = emissions_brutes / valeur_ajoutee_euros, # émissions brutes d'actions cotées (BCE)
    RB = remboursements / valeur_ajoutee_euros,   # remboursements d'actions cotées (BCE)
    EN = emissions_nettes / valeur_ajoutee_euros) # émissions nettes d'actions cotées (BCE)

# -------------------------------------------------------------------------------------
# 8. Échantillon (H1, H2, H8), puis mise en ordre
# -------------------------------------------------------------------------------------

panel <- panel %>%
  # on garde les pays et les années de l'hypothèse de travail
  filter(geo %in% pays_panel, annee >= annee_debut, annee <= annee_fin) %>%
  # on retire les pays-années où l'une des huit variables requises manque
  filter(if_all(all_of(variables_requises), ~ !is.na(.x))) %>%
  # on ajoute le nom du pays
  inner_join(noms_pays, by = "geo") %>%
  # colonnes finales
  select(geo, pays, annee, I, P, D, CC, CS, OG, FR, FP, IR, DR, IP, DP, EB, RB, EN,
         emploie_taux_court, valeur_ajoutee) %>%
  arrange(geo, annee)

write.csv(panel, "data/panel.csv", row.names = FALSE)

# -------------------------------------------------------------------------------------
# Contrôle à l'écran
# -------------------------------------------------------------------------------------
message("Panel : ", nrow(panel), " pays-années, ", length(unique(panel$geo)), " pays, ",
        min(panel$annee), "-", max(panel$annee))
message("Pays-années avec le taux court : ", sum(panel$emploie_taux_court))
message("Pays-années avec les remboursements de la BCE : ", sum(!is.na(panel$RB)))
