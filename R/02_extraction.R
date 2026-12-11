# =====================================================================================
# 02_extraction.R
# Extraction des séries utiles dans les fichiers bruts du script 01.
#
# Entrées : data/brut/ (fichiers téléchargés, jamais modifiés)
# Sorties : data/extraits/, cinq fichiers au format « long » (une ligne par pays, année
#           et série), lus par le script 03 :
#   flux.csv, passifs.csv, change.csv, ameco.csv, bce_actions_cotees.csv
#
# Ce script ne fait aucun choix de définition : il met en forme. Les choix (pays, dette,
# taux d'intérêt) sont faits dans le script 03.
#
# À lancer depuis la racine du projet. Paquet : dplyr.
# =====================================================================================

library(dplyr)

# Dossier des fichiers téléchargés par le script 01
dossier_brut <- file.path("data", "brut")

# Dossier des extraits mis en forme, lus par le script 03
dossier_extraits <- file.path("data", "extraits")
dir.create(dossier_extraits, recursive = TRUE, showWarnings = FALSE)


# -------------------------------------------------------------------------------------
# 1. Eurostat : flux des sociétés non financières (nasa_10_nf_tr)
# -------------------------------------------------------------------------------------

# Fichier d'Eurostat tel que téléchargé : une ligne par pays, année, série et sens
flux_brut <- read.csv(file.path(dossier_brut, "eurostat_flux.csv"), stringsAsFactors = FALSE)

# Extrait : pays, année, série (na_item), sens (direct : PAID = emploi, RECV = ressource),
# valeur en millions de monnaie nationale, indicateur d'Eurostat (p = provisoire,
# b = rupture de série, e = estimé). Les cases sans valeur sont retirées.
flux <- flux_brut %>%
  transmute(geo, annee = TIME_PERIOD, na_item, direct, valeur = OBS_VALUE, indicateur = OBS_FLAG) %>%
  filter(!is.na(valeur))
write.csv(flux, file.path(dossier_extraits, "flux.csv"), row.names = FALSE)


# -------------------------------------------------------------------------------------
# 2. Eurostat : passifs financiers des sociétés non financières (nasa_10_f_bs)
# -------------------------------------------------------------------------------------

# Fichier d'Eurostat tel que téléchargé : une ligne par pays, année, instrument et
# mode de consolidation
passifs_brut <- read.csv(file.path(dossier_brut, "eurostat_passifs.csv"), stringsAsFactors = FALSE)

# Extrait : pays, année, mode (CO = consolidé, les dettes entre sociétés non financières
# d'un même pays sont retirées ; NCO = non consolidé), instrument (F, F3, F4 ou F5),
# stock de fin d'année en millions de monnaie nationale
passifs <- passifs_brut %>%
  transmute(geo, annee = TIME_PERIOD, consolidation = co_nco, instrument = na_item, valeur = OBS_VALUE) %>%
  filter(!is.na(valeur))
write.csv(passifs, file.path(dossier_extraits, "passifs.csv"), row.names = FALSE)


# -------------------------------------------------------------------------------------
# 3. Eurostat : taux de change annuels moyens de l'euro (ert_bil_eur_a)
# -------------------------------------------------------------------------------------

# Fichier d'Eurostat tel que téléchargé : une ligne par monnaie et par année
change_brut <- read.csv(file.path(dossier_brut, "eurostat_change.csv"), stringsAsFactors = FALSE)

# Correspondance entre les monnaies et les pays du panel hors zone euro jusqu'en 2025.
# Le lev bulgare (BGN) est traité à part, juste après : il ne figure pas dans la table.
pays_des_monnaies <- c(CZK = "CZ", DKK = "DK", HUF = "HU", PLN = "PL", RON = "RO",
                       SEK = "SE", TRY = "TR")

# Taux de change de la Bulgarie : le lev est lié à l'euro par un taux fixe de 1,95583 lev
# pour un euro depuis 1999 (la Bulgarie adopte l'euro en 2026, après la fin de la période)
change_bulgarie <- data.frame(geo = "BG", annee = 1999:2025, taux_change = 1.95583,
                              stringsAsFactors = FALSE)

# Extrait : pays, année, nombre d'unités de monnaie nationale pour un euro (moyenne de l'année)
change <- change_brut %>%
  filter(currency %in% names(pays_des_monnaies), !is.na(OBS_VALUE)) %>%
  transmute(geo = unname(pays_des_monnaies[currency]), annee = TIME_PERIOD, taux_change = OBS_VALUE) %>%
  bind_rows(change_bulgarie) %>%
  arrange(geo, annee)
write.csv(change, file.path(dossier_extraits, "change.csv"), row.names = FALSE)


# -------------------------------------------------------------------------------------
# 4. AMECO : taux d'intérêt réels et PIB en volume
# L'archive contient des fichiers texte AMECO1.TXT à AMECO18.TXT, séparés par des « ; » :
# CODE ; COUNTRY ; SUB-CHAPTER ; TITLE ; UNIT ; 1960 ; 1961 ; ...
# Le code d'une série vaut par exemple « FRA.1.1.0.0.ILRV » (pays, puis variable).
# -------------------------------------------------------------------------------------

# Dossier où l'archive est décompressée
dossier_ameco <- file.path(dossier_brut, "ameco")
unzip(file.path(dossier_brut, "ameco.zip"), exdir = dossier_ameco)

# Fichier des taux d'intérêt (AMECO13.TXT), lu en texte : une ligne par série
ameco_taux_large <- read.table(
  list.files(dossier_ameco, pattern = "^AMECO13\\.TXT$", ignore.case = TRUE, recursive = TRUE,
             full.names = TRUE)[1],
  sep = ";", header = TRUE, quote = "", comment.char = "", check.names = FALSE,
  colClasses = "character", fill = TRUE, strip.white = TRUE, fileEncoding = "latin1")

# Fichier du PIB (AMECO6.TXT), lu de la même façon
ameco_pib_large <- read.table(
  list.files(dossier_ameco, pattern = "^AMECO6\\.TXT$", ignore.case = TRUE, recursive = TRUE,
             full.names = TRUE)[1],
  sep = ";", header = TRUE, quote = "", comment.char = "", check.names = FALSE,
  colClasses = "character", fill = TRUE, strip.white = TRUE, fileEncoding = "latin1")

# Colonnes d'années communes aux deux fichiers (noms à quatre chiffres)
annees_ameco <- intersect(grep("^[0-9]{4}$", names(ameco_taux_large), value = TRUE),
                          grep("^[0-9]{4}$", names(ameco_pib_large), value = TRUE))

# Les deux fichiers empilés, avec le code de la série et les colonnes d'années
ameco_large <- rbind(ameco_taux_large[, c("CODE", annees_ameco)],
                     ameco_pib_large[, c("CODE", annees_ameco)])

# Les trois variables utiles, dans leur définition standard (« 1.1.0.0 ») :
#   ILRV taux d'intérêt réel de long terme, déflateur du PIB (en %)
#   ISRV taux d'intérêt réel de court terme, déflateur du PIB (en %)
#   OVGD PIB en volume (prix constants)
ameco_large <- ameco_large[grepl("\\.1\\.1\\.0\\.0\\.(ILRV|ISRV|OVGD)$", ameco_large$CODE), ]

# Passage au format long : chaque série est répétée une fois par année
ameco_long <- data.frame(
  code   = rep(ameco_large$CODE, times = length(annees_ameco)),
  annee  = rep(as.integer(annees_ameco), each = nrow(ameco_large)),
  valeur = suppressWarnings(as.numeric(unlist(ameco_large[, annees_ameco], use.names = FALSE))),
  stringsAsFactors = FALSE)

# Correspondance entre les codes pays d'AMECO et ceux d'Eurostat, pour l'UE-27 et la Turquie
# (la Roumanie est codée ROM dans AMECO, ROU dans la norme ISO : les deux sont prévus)
codes_pays_ameco <- c(AUT = "AT", BEL = "BE", BGR = "BG", HRV = "HR", CYP = "CY", CZE = "CZ",
                      DNK = "DK", EST = "EE", FIN = "FI", FRA = "FR", DEU = "DE", GRC = "EL",
                      HUN = "HU", IRL = "IE", ITA = "IT", LVA = "LV", LTU = "LT", LUX = "LU",
                      MLT = "MT", NLD = "NL", POL = "PL", PRT = "PT", ROM = "RO", ROU = "RO",
                      SVK = "SK", SVN = "SI", ESP = "ES", SWE = "SE", TUR = "TR")

# Extrait : pays (code Eurostat), année, variable (la fin du code AMECO), valeur.
# On garde 1994 à 2025 : 1994 sert à calculer la croissance de 1995.
ameco <- ameco_long %>%
  mutate(variable = sub("^.*\\.", "", code),                           # ILRV, ISRV ou OVGD
         geo = unname(codes_pays_ameco[sub("\\..*$", "", code)])) %>%  # code pays Eurostat
  filter(!is.na(geo), !is.na(valeur), annee >= 1994, annee <= 2025) %>%
  select(geo, annee, variable, valeur)
write.csv(ameco, file.path(dossier_extraits, "ameco.csv"), row.names = FALSE)


# -------------------------------------------------------------------------------------
# 5. BCE : actions cotées émises par les sociétés non financières (jeu CSEC)
# Le fichier brut contient des séries mensuelles en plusieurs unités et transformations.
# Séries utiles : celles en millions d'euros (UNIT_MEASURE = EUR), toutes monnaies
# d'émission confondues (CURRENCY_DENOM = _T), non transformées (TRANSFORMATION = N).
# Quatre séries par pays, repérées par ACCOUNTING_ENTRY et STO :
#   LI et F   émissions brutes du mois
#   LD et F   remboursements du mois (actions annulées, retraits de la cote : c'est la
#             trace la plus proche des rachats d'actions, mais elle ne les mesure pas)
#   L  et F   émissions nettes du mois (émissions brutes moins remboursements)
#   L  et LE  encours en fin de mois, à la valeur de marché
# -------------------------------------------------------------------------------------

# Fichier de la BCE tel que téléchargé : une ligne par série et par mois
bce_brut <- read.csv(file.path(dossier_brut, "bce_actions_cotees.csv"), stringsAsFactors = FALSE)

# Noms donnés aux quatre séries utiles, selon le couple ACCOUNTING_ENTRY et STO
noms_series_bce <- c(LI_F = "emissions_brutes", LD_F = "remboursements",
                     L_F = "emissions_nettes", L_LE = "encours")

# Séries utiles, par mois : pays (code Eurostat : la Grèce est codée GR à la BCE, EL chez
# Eurostat), année, mois, nom de la série, valeur en millions d'euros. Les codes de zone
# qui ne sont pas des pays à deux lettres du panel (U2 = zone euro, I8, I9...) sont
# retirés au script 03.
bce_mensuel <- bce_brut %>%
  filter(UNIT_MEASURE == "EUR", CURRENCY_DENOM == "_T", TRANSFORMATION == "N",
         paste(ACCOUNTING_ENTRY, STO, sep = "_") %in% names(noms_series_bce),
         !is.na(OBS_VALUE)) %>%
  transmute(geo    = ifelse(REF_AREA == "GR", "EL", REF_AREA),
            annee  = as.integer(substr(TIME_PERIOD, 1, 4)),
            mois   = as.integer(substr(TIME_PERIOD, 6, 7)),
            serie  = unname(noms_series_bce[paste(ACCOUNTING_ENTRY, STO, sep = "_")]),
            valeur = OBS_VALUE)

# Contrôle : une seule valeur par pays, série et mois (sinon le filtre laisse des doublons)
stopifnot(!any(duplicated(bce_mensuel[, c("geo", "serie", "annee", "mois")])))

# Flux annuels : somme des douze mois. Une année incomplète (moins de douze mois) est écartée.
bce_flux_annuels <- bce_mensuel %>%
  filter(serie != "encours") %>%
  group_by(geo, annee, serie) %>%
  summarise(nombre_mois = n(),          # nombre de mois renseignés dans l'année
            valeur = sum(valeur),       # total de l'année, en millions d'euros
            .groups = "drop") %>%
  filter(nombre_mois == 12) %>%
  select(geo, annee, serie, valeur)

# Encours annuel : celui de fin décembre
bce_encours_annuel <- bce_mensuel %>%
  filter(serie == "encours", mois == 12) %>%
  select(geo, annee, serie, valeur)

# Extrait : pays, année, série, valeur en millions d'euros
bce <- bind_rows(bce_flux_annuels, bce_encours_annuel) %>%
  filter(annee >= 1995, annee <= 2025) %>%
  arrange(geo, serie, annee)
write.csv(bce, file.path(dossier_extraits, "bce_actions_cotees.csv"), row.names = FALSE)


# -------------------------------------------------------------------------------------
# Contrôle à l'écran : nombre de lignes et de pays de chaque extrait
# -------------------------------------------------------------------------------------
message("flux    : ", nrow(flux), " lignes, ", length(unique(flux$geo)), " pays ou zones")
message("passifs : ", nrow(passifs), " lignes, ", length(unique(passifs$geo)), " pays ou zones")
message("change  : ", nrow(change), " lignes, pays : ", paste(sort(unique(change$geo)), collapse = " "))
message("ameco   : ", nrow(ameco), " lignes, ", length(unique(ameco$geo)), " pays")
message("bce     : ", nrow(bce), " lignes, ", length(unique(bce$geo)), " pays ou zones")
