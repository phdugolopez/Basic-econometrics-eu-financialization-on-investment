# =====================================================================================
# 01_telechargement.R
# Projet Basic Econometrics : « Are financial payments slowing investment of European
# firms? »
#
# Ce script télécharge les données brutes dans data/brut/ et ne les modifie pas.
#   1. Eurostat, nasa_10_nf_tr : flux des sociétés non financières
#   2. Eurostat, nasa_10_f_bs  : passifs financiers des sociétés non financières
#   3. Eurostat, ert_bil_eur_a : taux de change annuels de l'euro
#   4. AMECO (Commission européenne) : taux d'intérêt réels et PIB en volume
#   5. BCE, jeu CSEC : actions cotées émises par les sociétés non financières
# Il note aussi la date de mise à jour de chaque source (le « millésime »).
#
# À lancer depuis la racine du projet (ouvrir le fichier .Rproj dans RStudio) :
#   source("R/01_telechargement.R")      ou      Rscript R/01_telechargement.R
# Paquets : aucun (R de base seulement). Il faut une connexion internet.
#
# Règle du projet : un seul millésime. Toutes les séries du panel viennent d'un même
# lancement de ce script. Le relancer plus tard donne des données révisées : il faut
# alors relancer aussi les scripts 02 à 05.
# =====================================================================================

# Délai maximal accordé à un téléchargement, en secondes (le fichier de la BCE pèse 55 Mo)
options(timeout = 1200)

# Dossier des fichiers téléchargés tels quels
dossier_brut <- file.path("data", "brut")
dir.create(dossier_brut, recursive = TRUE, showWarnings = FALSE)


# -------------------------------------------------------------------------------------
# 1. Adresses des fichiers
# -------------------------------------------------------------------------------------

# Adresse de l'interface de données d'Eurostat (norme SDMX 2.1)
adresse_eurostat <- "https://ec.europa.eu/eurostat/api/dissemination/sdmx/2.1/"

# Séries de flux demandées (codes du SEC 2010) :
#   B1G   valeur ajoutée brute              P51G  formation brute de capital fixe (FBCF)
#   B2A3G excédent brut d'exploitation      B8G   épargne brute
#   D41   intérêts                          D42   revenus distribués des sociétés
series_flux <- "B1G+P51G+B2A3G+B8G+D41+D42"

# Filtre de la table nasa_10_nf_tr. Une position par dimension, dans l'ordre de la table :
# fréquence annuelle (A), millions de monnaie nationale à prix courants (CP_MNAC), emplois
# et ressources (PAID+RECV), séries, sociétés non financières (S11), pays (vide = tous)
cle_flux <- paste("A", "CP_MNAC", "PAID+RECV", series_flux, "S11", "", sep = ".")

# Instruments financiers demandés au passif :
#   F  total des passifs        F3 titres de créance
#   F4 crédits                  F5 actions et parts de fonds d'investissement
# Le script 03 n'emploie que ceux de l'hypothèse de travail ; les autres sont téléchargés
# pour que le groupe puisse changer d'hypothèse sans retélécharger.
series_passifs <- "F+F3+F4+F5"

# Filtre de la table nasa_10_f_bs. Dans l'ordre : annuel (A), millions de monnaie nationale
# (MIO_NAC), séries consolidées et non consolidées (CO+NCO), sociétés non financières (S11),
# passif (LIAB), instruments, pays (vide = tous)
cle_passifs <- paste("A", "MIO_NAC", "CO+NCO", "S11", "LIAB", series_passifs, "", sep = ".")

# Filtre de la table ert_bil_eur_a : annuel (A), moyenne de l'année (AVG), unités de monnaie
# nationale pour un euro (NAC), monnaie (vide = toutes)
cle_change <- paste("A", "AVG", "NAC", "", sep = ".")

# Options communes aux demandes de données Eurostat : format CSV, années 1995 à 2025
options_eurostat <- "?format=SDMX-CSV&startPeriod=1995&endPeriod=2025"

# Tableau des téléchargements : un nom court, l'adresse, le fichier de destination
telechargements <- data.frame(
  nom = c("eurostat_flux", "eurostat_passifs", "eurostat_change",
          "eurostat_flux_fiche", "eurostat_passifs_fiche", "ameco", "bce_actions_cotees"),
  url = c(
    # 1. flux des sociétés non financières
    paste0(adresse_eurostat, "data/nasa_10_nf_tr/", cle_flux, options_eurostat),
    # 2. passifs financiers des sociétés non financières
    paste0(adresse_eurostat, "data/nasa_10_f_bs/", cle_passifs, options_eurostat),
    # 3. taux de change annuels moyens de l'euro
    paste0(adresse_eurostat, "data/ert_bil_eur_a/", cle_change, options_eurostat),
    # 4. fiche de la table des flux : elle contient la date de dernière mise à jour
    paste0(adresse_eurostat, "dataflow/ESTAT/nasa_10_nf_tr?format=json"),
    # 5. fiche de la table des passifs
    paste0(adresse_eurostat, "dataflow/ESTAT/nasa_10_f_bs?format=json"),
    # 6. base AMECO, version en ligne (archive zip complète)
    "https://ec.europa.eu/economy_finance/db_indicators/ameco/documents/ameco0.zip",
    # 7. BCE, jeu CSEC : toutes les séries d'actions cotées (F511) émises par les sociétés
    #    non financières (S11) ; les autres dimensions de la clé sont laissées libres
    "https://data-api.ecb.europa.eu/service/data/CSEC/....S11.....F511........?format=csvdata"),
  fichier = file.path(dossier_brut, c("eurostat_flux.csv", "eurostat_passifs.csv",
                                      "eurostat_change.csv", "eurostat_flux_fiche.json",
                                      "eurostat_passifs_fiche.json", "ameco.zip",
                                      "bce_actions_cotees.csv")),
  stringsAsFactors = FALSE)


# -------------------------------------------------------------------------------------
# 2. Téléchargement et journal
# -------------------------------------------------------------------------------------

# Journal du téléchargement : une ligne par fichier (date, taille, adresse)
journal <- NULL

for (i in seq_len(nrow(telechargements))) {
  message("Téléchargement : ", telechargements$nom[i])
  # mode « wb » : copie binaire, indispensable pour l'archive zip
  download.file(telechargements$url[i], telechargements$fichier[i], mode = "wb", quiet = TRUE)
  # ligne du journal pour ce fichier
  ligne_journal <- data.frame(
    nom      = telechargements$nom[i],
    date_utc = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"),   # heure du téléchargement
    octets   = file.size(telechargements$fichier[i]),                 # taille du fichier reçu
    fichier  = telechargements$fichier[i],
    url      = telechargements$url[i])
  journal <- rbind(journal, ligne_journal)
}
write.csv(journal, file.path(dossier_brut, "journal_telechargement.csv"), row.names = FALSE)


# -------------------------------------------------------------------------------------
# 3. Millésime de chaque source
# -------------------------------------------------------------------------------------

# Texte de la fiche de la table des flux (format JSON, lu comme une seule chaîne)
fiche_flux <- paste(readLines(telechargements$fichier[4], warn = FALSE, encoding = "UTF-8"),
                    collapse = "")

# Texte de la fiche de la table des passifs
fiche_passifs <- paste(readLines(telechargements$fichier[5], warn = FALSE, encoding = "UTF-8"),
                       collapse = "")

# Motif qui repère la date de dernière mise à jour des données dans une fiche Eurostat :
# {"type":"UPDATE_DATA","date":"2026-11-16T23:00:00+0100"}
motif_mise_a_jour <- "\"type\"\\s*:\\s*\"UPDATE_DATA\"\\s*,\\s*\"date\"\\s*:\\s*\"([^\"]+)\""

# Date de dernière mise à jour de la table des flux (NA si le motif n'est pas trouvé)
mise_a_jour_flux <- regmatches(fiche_flux, regexec(motif_mise_a_jour, fiche_flux))[[1]][2]

# Date de dernière mise à jour de la table des passifs
mise_a_jour_passifs <- regmatches(fiche_passifs, regexec(motif_mise_a_jour, fiche_passifs))[[1]][2]

# Liste des fichiers de l'archive AMECO, avec leur date : elle indique l'édition
# (printemps ou automne) de la base
contenu_ameco <- unzip(telechargements$fichier[6], list = TRUE)

# Date la plus récente parmi les fichiers de l'archive AMECO
date_ameco <- format(max(contenu_ameco$Date), "%Y-%m-%d")

# Tableau du millésime : une ligne par source
millesime <- data.frame(
  source = c("Eurostat nasa_10_nf_tr", "Eurostat nasa_10_f_bs", "AMECO", "BCE CSEC"),
  mise_a_jour = c(mise_a_jour_flux, mise_a_jour_passifs, date_ameco, NA),
  remarque = c("date de dernière mise à jour des données, lue dans la fiche de la table",
               "date de dernière mise à jour des données, lue dans la fiche de la table",
               "date la plus récente des fichiers de l'archive ameco0.zip",
               "pas de date de mise à jour dans le fichier ; voir la date du téléchargement"),
  telecharge_le_utc = journal$date_utc[c(1, 2, 6, 7)],
  stringsAsFactors = FALSE)
write.csv(millesime, file.path(dossier_brut, "millesime.csv"), row.names = FALSE)

# -------------------------------------------------------------------------------------
# Contrôle à l'écran
# -------------------------------------------------------------------------------------
print(journal[, c("nom", "date_utc", "octets")])
print(millesime[, c("source", "mise_a_jour")])
