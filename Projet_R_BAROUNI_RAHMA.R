# ============================================================================
# PROJET R : Tunisie vs monde — CO2, énergie et développement
# Auteur : BAROUNI RAHMA (DS1) | Source : Our World in Data
# ============================================================================


# 1. PACKAGES ---------------------------------------------------------------

# Liste des packages autorisés par le cahier des charges.
packages_requis <- c("tidyverse", "scales", "ggrepel")

# On installe seulement ce qui manque (installation silencieuse).
packages_absents <- setdiff(packages_requis, rownames(installed.packages()))
if (length(packages_absents) > 0) {
  install.packages(packages_absents, repos = "https://cloud.r-project.org")
}

# Chargement silencieux des packages
invisible(lapply(packages_requis, function(p) {
  suppressWarnings(
    suppressPackageStartupMessages(library(p, character.only = TRUE))
  )
}))

# Options utiles : pas de message sur les regroupements, délai réseau large.
options(dplyr.summarise.inform = FALSE)
options(timeout = 600)

# Dossiers de sortie créés automatiquement s'ils n'existent pas.
dossier_figures <- "figures"
dossier_tables  <- "tables"
dossier_donnees <- "donnees"
for (d in c(dossier_figures, dossier_tables, dossier_donnees)) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}

# Palette adaptée aux daltoniens (Tunisie en rouge, autres en gris)
couleur_tunisie <- "#D55E00"
couleur_bleu    <- "#0072B2"
couleur_vert    <- "#009E73"
couleur_gris    <- "#7F8C8D"

# Période d'étude
annee_debut <- 1960
annee_fin   <- 2022   # dernière année avec le PIB renseigné


# 2. IMPORT -----------------------------------------------------------------

# Adresse officielle des données (lues directement en ligne).
url_donnees <- "https://raw.githubusercontent.com/owid/co2-data/master/owid-co2-data.csv"

# Une copie locale est gardée pour pouvoir relancer le script hors connexion.
fichier_cache <- file.path(dossier_donnees, "owid-co2-data.csv")

# Lecture du fichier local s'il existe, sinon téléchargement depuis OWID
if (file.exists(fichier_cache)) {
  co2_brut <- readr::read_csv(fichier_cache, show_col_types = FALSE, progress = FALSE)
} else {
  co2_brut <- readr::read_csv(url_donnees, show_col_types = FALSE, progress = FALSE)
  readr::write_csv(co2_brut, fichier_cache)
}

# Date figée du téléchargement de la copie locale dans donnees/.
date_donnees <- "10/12/2026"
cat("Date des données locales :", date_donnees, "\n")


# 3. EXPLORATION ------------------------------------------------------------

# Taille du jeu de données.
cat("Dimensions du fichier brut :", nrow(co2_brut), "lignes x", ncol(co2_brut), "colonnes\n")

# Période couverte.
cat("Années disponibles :", min(co2_brut$year), "à", max(co2_brut$year), "\n")

# Vérifier les noms de colonnes AVANT de les utiliser (exigence du sujet).
cat("\nNoms des variables :\n")
print(names(co2_brut))

# Colonnes réellement utiles au projet.
colonnes_utiles <- c("country", "year", "iso_code", "population", "gdp", "co2",
                     "co2_per_capita", "coal_co2", "oil_co2", "gas_co2",
                     "cement_co2", "flaring_co2", "co2_growth_prct")
stopifnot(all(colonnes_utiles %in% names(co2_brut)))

# Structure des principales variables.
glimpse(co2_brut[, c("country", "year", "iso_code", "population", "gdp",
                     "co2", "co2_per_capita")])

# Résumé statistique des variables numériques clés.
print(summary(co2_brut[, c("co2", "co2_per_capita", "gdp", "population")]))

# Les agrégats (World, Africa, Europe, ...) n'ont pas de code ISO : on les repère.
cat("\nLignes sans code ISO (= agrégats) :", sum(is.na(co2_brut$iso_code)), "\n")
print(sort(unique(co2_brut$country[is.na(co2_brut$iso_code)])))


# 4. NETTOYAGE --------------------------------------------------------------

# 4.a) Référence mondiale gardée à part
monde_ref <- co2_brut %>%
  filter(country == "World",
         year >= annee_debut, year <= annee_fin) %>%
  select(country, year, co2, co2_per_capita, gdp, population) %>%
  arrange(year)

# 4.b) Pays uniquement (sans code ISO = agrégats ou territoires à part) et période 1960-2022
pays_sans_agregats <- co2_brut %>%
  filter(!is.na(iso_code))

pays <- pays_sans_agregats %>%
  filter(year >= annee_debut, year <= annee_fin) %>%
  mutate(year = as.integer(year)) %>%
  arrange(country, year)

# Contrôle : plus aucun agrégat dans la table des pays.
stopifnot(!any(pays$country == "World"))
cat("\nAprès nettoyage :", nrow(pays), "lignes et", n_distinct(pays$country), "pays\n")

# 4.c) Valeurs manquantes : on compte, on affiche, on explique.
na_par_colonne <- pays %>%
  summarise(across(everything(), ~ sum(is.na(.x)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "nb_na") %>%
  mutate(part_na_pct = round(100 * nb_na / nrow(pays), 1)) %>%
  filter(nb_na > 0) %>%
  arrange(desc(nb_na))

cat("\nColonnes contenant des valeurs manquantes (20 premières) :\n")
print(as.data.frame(head(na_par_colonne, 20)), row.names = FALSE)

# Gestion des NA :
# - co2, co2_per_capita, population, gdp : NA conservés (ignorés via na.rm = TRUE)
# - sources (charbon, pétrole, gaz, ciment) : NA remplacés par 0 en section 6.b
# - co2_growth_prct : non utilisé (variation recalculée en section 6)

# Tableau de contrôle des variables réellement utilisées.
variables_analyse <- c("co2", "co2_per_capita", "gdp", "population",
                       "coal_co2", "oil_co2", "gas_co2", "cement_co2", "flaring_co2")
traitement_na <- tibble(
  variable = variables_analyse,
  nb_na = as.integer(colSums(is.na(pays[, variables_analyse]))),
  part_na_pct = round(100 * nb_na / nrow(pays), 1),
  traitement = c(
    "NA conservé (ignoré dans les calculs)",
    "NA conservé (ignoré dans les calculs)",
    "NA conservé (lignes exclues des analyses PIB)",
    "NA conservé (ignoré dans les calculs)",
    "NA = 0 pour la répartition par source (justifié)",
    "NA = 0 pour la répartition par source (justifié)",
    "NA = 0 pour la répartition par source (justifié)",
    "NA = 0 pour la répartition par source (justifié)",
    "NA = 0 pour la répartition par source (justifié)"
  )
)
cat("\nTraitement des valeurs manquantes :\n")
print(as.data.frame(traitement_na), row.names = FALSE)

# 4.d) Vérification du nettoyage (contrôles affichés en console).
cat("\nÉtapes du nettoyage (nombre de lignes) :\n")
cat("  Brut :", nrow(co2_brut),
    "-> Sans agrégats :", nrow(pays_sans_agregats),
    "-> Fenêtre 1960-2022 :", nrow(pays), "\n")

nb_doublons <- pays %>%
  count(country, year) %>%
  filter(n > 1) %>%
  nrow()

tn_annees <- sort(pays$year[pays$country == "Tunisia"])

coherence_hab <- pays %>%
  filter(!is.na(co2), !is.na(population), !is.na(co2_per_capita),
         population > 0, co2_per_capita > 0) %>%
  mutate(
    co2_hab_calc = co2 * 1e6 / population,
    ecart_rel    = abs(co2_per_capita - co2_hab_calc) / co2_per_capita
  )
ecart_rel_median <- median(coherence_hab$ecart_rel)
part_ecart_sup_5 <- 100 * mean(coherence_hab$ecart_rel > 0.05)

controles_nettoyage <- tibble(
  controle = c(
    "1. Aucun doublon pays-année",
    "2. Aucune ligne sans iso_code dans pays",
    "3. Années comprises entre 1960 et 2022",
    "4. Aucune valeur négative (co2, population, gdp)",
    "5. Tunisie : 63 années continues (1960-2022)",
    "6. Cohérence co2_per_capita vs co2*1e6/pop (médiane < 1 %)"
  ),
  resultat = c(
    if (nb_doublons == 0) "OK" else "ÉCHEC",
    if (!any(is.na(pays$iso_code))) "OK" else "ÉCHEC",
    if (min(pays$year) >= annee_debut && max(pays$year) <= annee_fin) "OK" else "ÉCHEC",
    if (!any(pays$co2 < 0, na.rm = TRUE) &&
        !any(pays$population < 0, na.rm = TRUE) &&
        !any(pays$gdp < 0, na.rm = TRUE)) "OK" else "ÉCHEC",
    if (length(tn_annees) == 63 && identical(tn_annees, seq.int(annee_debut, annee_fin))) "OK" else "ÉCHEC",
    if (ecart_rel_median < 0.01) "OK" else "ÉCHEC"
  )
)

cat("\nVérification du nettoyage :\n")
print(as.data.frame(controles_nettoyage), row.names = FALSE)
cat(sprintf("Cohérence co2_per_capita : écart relatif médian = %.4f %% ; lignes avec écart > 5 %% = %.2f %%\n",
            100 * ecart_rel_median, part_ecart_sup_5))


# 5. RECODAGE ET FILTRAGE ---------------------------------------------------

# 5.a) Définition des groupes de pays (noms exacts du fichier OWID)
pays_maghreb <- c("Algeria", "Morocco", "Libya", "Mauritania")

# Maghreb sans la Mauritanie (côte atlantique) pour le pourtour méditerranéen
pays_maghreb_med <- setdiff(pays_maghreb, "Mauritania")

# Pays riverains de la Méditerranée
pays_mediterranee <- c("Egypt", "Spain", "France", "Italy", "Greece", "Turkey",
                       "Lebanon", "Israel", "Syria", "Albania", "Montenegro",
                       "Croatia", "Bosnia and Herzegovina", "Slovenia", "Malta",
                       "Cyprus")

# Vérification : tous ces noms existent bien dans les données.
stopifnot(all(c("Tunisia", pays_maghreb, pays_mediterranee) %in% unique(pays$country)))

# 5.b) Traduction des noms de pays pour les graphiques en français.
noms_fr <- c(
  "Tunisia" = "Tunisie", "Algeria" = "Algérie", "Morocco" = "Maroc",
  "Libya" = "Libye", "Mauritania" = "Mauritanie", "Egypt" = "Égypte",
  "Spain" = "Espagne", "France" = "France", "Italy" = "Italie",
  "Greece" = "Grèce", "Turkey" = "Turquie", "Lebanon" = "Liban",
  "Israel" = "Palestine", "Syria" = "Syrie", "Albania" = "Albanie",
  "Montenegro" = "Monténégro", "Croatia" = "Croatie",
  "Bosnia and Herzegovina" = "Bosnie-Herzégovine", "Slovenia" = "Slovénie",
  "Malta" = "Malte", "Cyprus" = "Chypre",
  "United States" = "États-Unis", "China" = "Chine", "Qatar" = "Qatar",
  "World" = "Monde"
)

# 5.c) Création de la variable groupe
pays <- pays %>%
  mutate(
    nom_fr = if_else(country %in% names(noms_fr), unname(noms_fr[country]), country),
    groupe = case_when(
      country == "Tunisia"            ~ "Tunisie",
      country %in% pays_maghreb       ~ "Maghreb",
      country %in% pays_mediterranee  ~ "Méditerranée",
      TRUE                            ~ "Reste du monde"
    ),
    groupe = factor(groupe, levels = c("Tunisie", "Maghreb", "Méditerranée", "Reste du monde"))
  )

# 5.d) Sous-ensemble du pourtour méditerranéen (Mauritanie exclue)
pays_med <- pays %>%
  filter(country == "Tunisia" | country %in% pays_maghreb_med |
           country %in% pays_mediterranee)

# Contrôle du recodage.
cat("\nEffectifs par groupe (toutes années) :\n")
print(pays %>% count(groupe))
cat("Pays du pourtour méditerranéen retenus :", n_distinct(pays_med$country), "\n")


# 6. VARIABLES DÉRIVÉES -----------------------------------------------------

# 6.a) PIB par habitant : PIB total (USD internationaux 2011 PPA) / population.
pays <- pays %>%
  mutate(pib_hab = gdp / population)

# 6.b) Émissions par source (NA = 0 uniquement pour les sources)
pays <- pays %>%
  mutate(
    co2_charbon = coalesce(coal_co2, 0),
    co2_petrole = coalesce(oil_co2, 0),
    co2_gaz     = coalesce(gas_co2, 0),
    co2_ciment  = coalesce(cement_co2, 0)
  )

# Dernières années positives de charbon en Tunisie (pour le graphique 3)
charbon_tn <- pays %>%
  filter(country == "Tunisia", !is.na(coal_co2)) %>%
  arrange(year)
charbon_positif <- charbon_tn %>% filter(coal_co2 > 0)
annee_dernier_charbon <- max(charbon_positif$year)
dernier_charbon_mt <- charbon_positif$coal_co2[
  charbon_positif$year == annee_dernier_charbon][1]
charbon_residuel <- charbon_positif %>% filter(year > 2004)

charbon_residuel_txt <- paste0(
  format(round(charbon_residuel$coal_co2, 2), decimal.mark = ",", nsmall = 2,
         trim = TRUE),
  " Mt en ", charbon_residuel$year, collapse = ", ")

texte_charbon <- if (nrow(charbon_residuel) > 0) {
  paste0("Charbon : valeurs résiduelles après 2004 (", charbon_residuel_txt,
         ") ; dernière émission positive en ", annee_dernier_charbon, ".")
} else {
  paste0("Charbon : aucune émission positive enregistrée depuis 2004 ",
         "(dernière valeur positive : ",
         format(round(dernier_charbon_mt, 2), decimal.mark = ",", nsmall = 2,
                trim = TRUE),
         " Mt en ", annee_dernier_charbon, ").")
}
cat(texte_charbon, "\n")

# Vérification : somme des sources vs total CO2
ecart_sources <- pays %>%
  mutate(somme = co2_charbon + co2_petrole + co2_gaz + co2_ciment +
                  coalesce(flaring_co2, 0) + coalesce(other_industry_co2, 0),
         ecart = somme - co2) %>%
  filter(!is.na(ecart)) %>%
  summarise(ecart_median = median(ecart),
            part_ecart_faible = mean(abs(ecart) < 0.5))
cat("\nContrôle des sources : écart médian =", round(ecart_sources$ecart_median, 4),
    "Mt ; part des lignes avec écart < 0,5 Mt =",
    round(100 * ecart_sources$part_ecart_faible, 1), "%\n")

# 6.c) Seuil de classification = moyenne mondiale par habitant en 2022.
seuil_monde <- monde_ref$co2_per_capita[monde_ref$year == annee_fin]
cat("Moyenne mondiale 2022 :", round(seuil_monde, 2), "t CO2/habitant\n")

# 6.d) Les autres variables dérivées demandées.
pays <- pays %>%
  left_join(
    monde_ref %>% select(year, co2_hab_monde = co2_per_capita),
    by = "year"
  ) %>%
  group_by(country) %>%
  arrange(year, .by_group = TRUE) %>%
  mutate(
    # Variation annuelle du CO2 en % (NA si année précédente = 0)
    var_co2_pct = if_else(
      !is.na(lag(co2)) & lag(co2) > 0 & co2 > 0,
      (co2 / lag(co2) - 1) * 100,
      NA_real_
    )
  ) %>%
  ungroup() %>%
  mutate(
    # Décennie, en facteur ordonné (1960s -> 2020s).
    decennie = factor(paste0(floor(year / 10) * 10, "s"),
                      levels = paste0(seq(1960, 2020, 10), "s")),

    # Classe d'émission par habitant (< 1 t : faible, <= moy. mondiale : moyen, > : élevé)
    classe_co2 = case_when(
      is.na(co2_per_capita)            ~ NA_character_,
      co2_per_capita < 1               ~ "Faible",
      co2_per_capita <= seuil_monde    ~ "Moyenne",
      TRUE                             ~ "Élevée"
    ),
    classe_co2 = factor(classe_co2, levels = c("Faible", "Moyenne", "Élevée")),

    # Indicateur booléen : au-dessus de la moyenne mondiale de l'année.
    au_dessus_monde = co2_per_capita > co2_hab_monde,

    # Part des énergies fossiles dans les émissions totales.
    part_fossiles = if_else(co2 > 0,
                            (co2_charbon + co2_petrole + co2_gaz) / co2,
                            NA_real_),

    # Ratio Tunisie / monde (renseigné pour la Tunisie seulement).
    ratio_tunisie_monde = if_else(country == "Tunisia",
                                  co2_per_capita / co2_hab_monde,
                                  NA_real_)
  )

cat("Variables créées :", paste(setdiff(names(pays), names(co2_brut)), collapse = ", "), "\n")

# 6.e) Mise à jour du sous-ensemble méditerranéen avec les nouvelles variables
pays_med <- pays %>%
  filter(country == "Tunisia" | country %in% pays_maghreb_med |
           country %in% pays_mediterranee)


# 7. FONCTIONS PERSONNALISÉES -----------------------------------------------

# 7.1 Classe le CO2 par habitant en faible / moyen / élevé
classify_emissions <- function(x, seuil_faible = 1, seuil_eleve = 4.7) {
  case_when(
    is.na(x)                ~ NA_character_,
    x < seuil_faible        ~ "Faible",
    x <= seuil_eleve        ~ "Moyenne",
    TRUE                    ~ "Élevée"
  )
}

# 7.2 Calcule la variation annuelle en % d'une série
growth_rate <- function(x) {
  precedent <- dplyr::lag(x)
  ifelse(!is.na(precedent) & precedent > 0 & !is.na(x) & x > 0,
         (x / precedent - 1) * 100,
         NA_real_)
}

# 7.3 Résume les indicateurs clés d'un pays (niveau final, pic, croissance)
compare_country <- function(df, nom_pays, debut = annee_debut, fin = annee_fin) {
  d <- df %>%
    filter(country == nom_pays, between(year, debut, fin)) %>%
    arrange(year)

  if (nrow(d) == 0) {
    warning("Pays absent du jeu de données : ", nom_pays)
    return(NULL)
  }

  serie <- d %>% filter(!is.na(co2_per_capita))
  premier <- serie$co2_per_capita[1]
  dernier <- serie$co2_per_capita[nrow(serie)]
  n_ans <- nrow(serie)

  # Taux de croissance annuel moyen composé, en %.
  croissance <- if (n_ans > 1 && !is.na(premier) && premier > 0) {
    ((dernier / premier)^(1 / (n_ans - 1)) - 1) * 100
  } else {
    NA_real_
  }

  derniere_annee <- max(d$year)
  tibble(
    pays = nom_pays,
    n_annees = nrow(d),
    annee_debut = min(d$year),
    annee_fin = derniere_annee,
    co2_total_final = d$co2[d$year == derniere_annee][1],
    co2_hab_debut = premier,
    co2_hab_final = dernier,
    pib_hab_final = d$gdp[d$year == derniere_annee][1] /
                    d$population[d$year == derniere_annee][1],
    annee_pic = d$year[which.max(d$co2_per_capita)],
    pic_co2_hab = max(d$co2_per_capita, na.rm = TRUE),
    croissance_annuelle_pct = croissance
  )
}

# 7.4 Petite fonction utilitaire : moyenne qui renvoie NA au lieu de NaN.
moy <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)

# Vérification : la fonction retrouve exactement la variable classe_co2.
verif_classes <- pays %>%
  filter(!is.na(co2_per_capita)) %>%
  mutate(classe_fonction = classify_emissions(co2_per_capita, seuil_eleve = seuil_monde))
cat("classify_emissions() reproduit classe_co2 :",
    all(verif_classes$classe_fonction == as.character(verif_classes$classe_co2)), "\n")

# Vérification : growth_rate() reproduit la variation calculée en 6.d.
verif_croissance <- pays %>%
  group_by(country) %>%
  mutate(var_fonction = growth_rate(co2)) %>%
  ungroup() %>%
  filter(year > annee_debut, !is.na(var_co2_pct), !is.na(var_fonction))
cat("growth_rate() reproduit var_co2_pct : écart max =",
    signif(max(abs(verif_croissance$var_fonction - verif_croissance$var_co2_pct)), 3), "\n")


# 8. BOUCLES ET APPLICATION AUX SOUS-ENSEMBLES ------------------------------

# 8.a) Boucle for : on applique compare_country() à une liste de pays.
pays_cibles <- c("Tunisia", "Algeria", "Morocco", "Libya", "Mauritania",
                 "Egypt", "Spain", "France", "Italy", "Greece", "Turkey")

resultats_boucle <- vector("list", length(pays_cibles))
for (i in seq_along(pays_cibles)) {
  resultats_boucle[[i]] <- compare_country(pays, pays_cibles[i])
}

tableau_pays <- bind_rows(resultats_boucle) %>%
  mutate(nom_fr = unname(noms_fr[pays]),
         groupe = case_when(
           pays == "Tunisia" ~ "Tunisie",
           pays %in% pays_maghreb ~ "Maghreb",
           TRUE ~ "Méditerranée"
         )) %>%
  arrange(desc(co2_hab_final))

# On ajoute le monde comme ligne de référence.
tableau_pays <- bind_rows(
  tableau_pays,
  compare_country(monde_ref, "World") %>%
    mutate(nom_fr = "Monde", groupe = "Monde (référence)")
)

cat("\nRésumé par pays (boucle for) :\n")
print(as.data.frame(tableau_pays %>%
        select(nom_fr, co2_hab_debut, co2_hab_final, annee_pic, pic_co2_hab,
               croissance_annuelle_pct, pib_hab_final) %>%
        mutate(across(where(is.numeric), ~ round(.x, 2)))), row.names = FALSE)

# 8.b) split() + lapply() : la Tunisie découpée par décennie.
tunisie <- pays %>% filter(country == "Tunisia")

par_decennie <- split(tunisie, tunisie$decennie)

tableau_decennies <- lapply(par_decennie, function(d) {
  tibble(
    decennie = as.character(d$decennie[1]),
    n_annees = nrow(d),
    co2_moyen_mt = moy(d$co2),
    co2_hab_moyen = moy(d$co2_per_capita),
    pib_hab_moyen = moy(d$pib_hab),
    croissance_moyenne_pct = moy(d$var_co2_pct),
    part_fossiles_moyenne = moy(d$part_fossiles)
  )
}) %>% bind_rows()

cat("\nTunisie par décennie (split + lapply) :\n")
print(as.data.frame(tableau_decennies %>%
        mutate(across(where(is.numeric), ~ round(.x, 2)))), row.names = FALSE)


# 9. STATISTIQUES DESCRIPTIVES ----------------------------------------------

# 9.a) Deux dates repères pour la Tunisie.
valeur_annee <- function(d, variable, annee) {
  x <- d[[variable]][d$year == annee]
  if (length(x) == 0) NA_real_ else x[1]
}

stats_tunisie <- tibble(
  indicateur = c("CO2 total 1960 (Mt)", "CO2 total 2022 (Mt)",
                 "CO2/habitant 1960 (t)", "CO2/habitant 2022 (t)",
                 "PIB/habitant 1960 (USD 2011 PPA)", "PIB/habitant 2022 (USD 2011 PPA)",
                 "Pic de CO2/habitant (t)", "Année du pic",
                 "Part des fossiles 2022 (%)", "Ratio Tunisie/monde 2022"),
  valeur = c(
    valeur_annee(tunisie, "co2", annee_debut),
    valeur_annee(tunisie, "co2", annee_fin),
    valeur_annee(tunisie, "co2_per_capita", annee_debut),
    valeur_annee(tunisie, "co2_per_capita", annee_fin),
    valeur_annee(tunisie, "pib_hab", annee_debut),
    valeur_annee(tunisie, "pib_hab", annee_fin),
    max(tunisie$co2_per_capita, na.rm = TRUE),
    tunisie$year[which.max(tunisie$co2_per_capita)],
    100 * valeur_annee(tunisie, "part_fossiles", annee_fin),
    valeur_annee(tunisie, "ratio_tunisie_monde", annee_fin)
  )
)
cat("\nIndicateurs clés de la Tunisie :\n")
print(as.data.frame(stats_tunisie %>% mutate(valeur = round(valeur, 2))), row.names = FALSE)

# 9.b) Comparaison des groupes de pays en 2022.
stats_groupes_2022 <- pays %>%
  filter(year == annee_fin) %>%
  group_by(groupe) %>%
  summarise(
    n_pays = sum(!is.na(co2_per_capita)),
    moyenne = moy(co2_per_capita),
    mediane = median(co2_per_capita, na.rm = TRUE),
    minimum = min(co2_per_capita, na.rm = TRUE),
    maximum = max(co2_per_capita, na.rm = TRUE),
    # Exploitation de l'indicateur booléen créé en 6.d.
    n_au_dessus_monde = sum(au_dessus_monde, na.rm = TRUE),
    part_au_dessus_pct = 100 * mean(au_dessus_monde, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

cat("\nCO2 par habitant en 2022, par groupe de pays :\n")
print(as.data.frame(stats_groupes_2022), row.names = FALSE)

# 9.c) Relation PIB/habitant - CO2/habitant en 2022.
echantillon_2022 <- pays %>%
  filter(year == annee_fin, !is.na(pib_hab), !is.na(co2_per_capita), pib_hab > 0)

correlation_2022 <- tibble(
  methode = c("Pearson (niveaux)", "Spearman (rangs)", "Pearson (log10)"),
  coefficient = c(
    cor(echantillon_2022$pib_hab, echantillon_2022$co2_per_capita),
    cor(echantillon_2022$pib_hab, echantillon_2022$co2_per_capita, method = "spearman"),
    cor(log10(echantillon_2022$pib_hab), log10(echantillon_2022$co2_per_capita))
  ),
  n_pays = nrow(echantillon_2022)
)
cat("\nCorrélation PIB/habitant - CO2/habitant (2022) :\n")
print(as.data.frame(correlation_2022 %>% mutate(coefficient = round(coefficient, 3))),
      row.names = FALSE)

# 9.d) Trajectoire du ratio Tunisie / monde.
ratio_tunisie <- tunisie %>%
  filter(year %in% c(1960, 1990, 2000, 2010, annee_fin)) %>%
  select(year, co2_per_capita, co2_hab_monde, ratio_tunisie_monde)
cat("\nRatio Tunisie / monde :\n")
print(as.data.frame(ratio_tunisie %>% mutate(across(where(is.numeric), ~ round(.x, 3)))),
      row.names = FALSE)

# 9.e) Aperçu de la série tunisienne sur quelques années repères.
cat("\nSérie tunisienne (années repères) :\n")
print(as.data.frame(
  tunisie %>%
    filter(year %in% c(1960, 1970, 1980, 1990, 2000, 2010, 2015, annee_fin)) %>%
    select(year, co2, co2_per_capita, pib_hab, classe_co2, part_fossiles, ratio_tunisie_monde) %>%
    mutate(
      co2 = round(co2, 2),
      co2_per_capita = round(co2_per_capita, 2),
      pib_hab = round(pib_hab, 0),
      part_fossiles = round(100 * part_fossiles, 1),
      ratio_tunisie_monde = round(ratio_tunisie_monde, 2)
    )
), row.names = FALSE)

# 9.f) Répartition des émissions tunisiennes par source (1990, 2000, 2010, 2022).
annees_mix <- c(1990L, 2000L, 2010L, annee_fin)
sources_annees <- tunisie %>%
  filter(year %in% annees_mix) %>%
  arrange(year) %>%
  transmute(
    annee   = factor(year),
    Charbon = co2_charbon,
    Pétrole = co2_petrole,
    Gaz     = co2_gaz,
    Ciment  = co2_ciment,
    total   = co2,
    Autres  = pmax(total - (Charbon + Pétrole + Gaz + Ciment), 0)
  ) %>%
  mutate(across(c(Charbon, Pétrole, Gaz, Ciment, Autres),
                ~ 100 * .x / total, .names = "{.col}_pct"))

cat("\nMix énergétique de la Tunisie en 1990, 2000, 2010 et 2022 (Mt et %) :\n")
print(as.data.frame(
  sources_annees %>%
    mutate(across(c(Charbon, Pétrole, Gaz, Ciment, total, Autres), ~ round(.x, 2)),
           across(ends_with("_pct"), ~ round(.x, 1)))
), row.names = FALSE)

# 9.g) Classement du pourtour méditerranéen en 2022 (en partant du bas).
med_rang_df <- pays_med %>%
  filter(year == annee_fin, !is.na(co2_per_capita)) %>%
  arrange(co2_per_capita) %>%
  mutate(rang = row_number())
rang_tn_med <- med_rang_df$rang[med_rang_df$country == "Tunisia"]
n_med_2022  <- nrow(med_rang_df)

cat("\nClassement CO2/habitant du pourtour méditerranéen en", annee_fin, "(du plus faible au plus élevé) :\n")
print(as.data.frame(
  med_rang_df %>%
    select(rang, nom_fr, groupe, co2_per_capita, pib_hab) %>%
    mutate(co2_per_capita = round(co2_per_capita, 2),
           pib_hab = round(pib_hab, 0))
), row.names = FALSE)
cat("Rang de la Tunisie :", rang_tn_med, "e plus faible sur", n_med_2022, "pays\n")


# 10. GRAPHIQUES ------------------------------------------------------------

# Les graphiques s'affichent dans l'onglet Plots et sont aussi exportés dans figures/

# Style commun à tous les graphiques : sobre, lisible, sans grille superflue.
theme_projet <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = rel(1.12)),
      plot.subtitle = element_text(colour = "grey30", margin = margin(b = 8)),
      plot.caption = element_text(colour = "grey45", size = rel(0.75), hjust = 0),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      legend.position = "bottom",
      legend.title = element_blank(),
      plot.background = element_rect(fill = "white", colour = NA)
    )
}

source_owid <- paste0("Source : Our World in Data (données du ", date_donnees, ")")

# Petite fonction de formatage : séparateur décimal français et arrondi.
fr <- function(x, decimales = 1) {
  format(round(x, decimales), decimal.mark = ",", nsmall = decimales,
         big.mark = " ", trim = TRUE)
}

# --- Figure 1 : courbes CO2/hab 1960-2022 -----------------------------------
pays_fig1 <- c("Tunisia", "Algeria", "Morocco", "Egypt", "Libya")

donnees_fig1 <- pays %>% filter(country %in% pays_fig1)
voisins_fig1 <- donnees_fig1 %>% filter(country != "Tunisia")
tunisie_fig1 <- donnees_fig1 %>% filter(country == "Tunisia")

gris_voisins <- c("Algérie" = "#6E7B85", "Maroc" = "#8C979F",
                  "Égypte" = "#A9B2B8", "Libye" = "#C3C9CD")

etiquettes_fig1 <- bind_rows(
  donnees_fig1 %>% filter(year == annee_fin) %>% select(nom_fr, year, co2_per_capita),
  monde_ref %>% filter(year == annee_fin) %>%
    transmute(nom_fr = "Monde", year, co2_per_capita)
)

ratio_2022  <- valeur_annee(tunisie, "ratio_tunisie_monde", annee_fin)
co2_tn_2022 <- valeur_annee(tunisie, "co2_per_capita", annee_fin)

g1 <- ggplot() +
  geom_line(data = voisins_fig1,
            aes(x = year, y = co2_per_capita, group = nom_fr, colour = unname(gris_voisins[nom_fr])),
            linewidth = 0.6) +
  geom_line(data = tunisie_fig1,
            aes(x = year, y = co2_per_capita),
            colour = couleur_tunisie, linewidth = 1.25) +
  geom_line(data = monde_ref,
            aes(x = year, y = co2_per_capita),
            colour = "black", linetype = "dashed", linewidth = 0.55) +
  geom_text_repel(data = etiquettes_fig1,
                  aes(x = year, y = co2_per_capita, label = nom_fr,
                      colour = if_else(nom_fr == "Tunisie", couleur_tunisie, "grey35"),
                      fontface = if_else(nom_fr == "Tunisie", "bold", "plain"),
                      size = if_else(nom_fr == "Tunisie", 3.8, 3.3)),
                  direction = "y", nudge_x = 4, hjust = 0, segment.size = 0.28,
                  segment.colour = "grey70", min.segment.length = 0,
                  max.overlaps = 20, inherit.aes = FALSE) +
  scale_colour_identity() +
  scale_size_identity() +
  scale_x_continuous(limits = c(annee_debut, annee_fin + 16),
                     breaks = seq(annee_debut, annee_fin, 10),
                     expand = expansion(mult = c(0.01, 0))) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.10))) +
  labs(
    title = "CO2 par habitant : la Tunisie reste sous la moyenne mondiale",
    subtitle = "Évolution de 1960 à 2022 comparée au Maghreb, à l'Égypte et au niveau mondial.",
    x = "Année", y = "CO2 par habitant (tonnes)",
    caption = source_owid
  ) +
  theme_projet()

ggsave(file.path(dossier_figures, "01_co2_hab_tunisie_vs_voisins.png"),
       g1, width = 9.5, height = 6, dpi = 300, bg = "white")
print(g1)

# --- Figure 2 : nuage de points PIB/hab vs CO2/hab en 2022 -----------------
donnees_fig2 <- pays %>%
  filter(year == annee_fin,
         !is.na(pib_hab), !is.na(co2_per_capita),
         pib_hab > 0, co2_per_capita > 0)

pays_reperes_fig2 <- c("Tunisia", "United States", "China", "France", "Qatar", "Morocco")
etiquettes_fig2 <- donnees_fig2 %>% filter(country %in% pays_reperes_fig2)

g2 <- ggplot(donnees_fig2, aes(x = pib_hab, y = co2_per_capita)) +
  geom_point(colour = "grey70", size = 2.1, alpha = 0.65) +
  geom_point(data = filter(donnees_fig2, country == "Tunisia"),
             colour = couleur_tunisie, size = 3.6) +
  geom_text_repel(data = filter(etiquettes_fig2, country != "Tunisia"),
                  aes(label = nom_fr), size = 3.2, colour = "grey30",
                  box.padding = 0.4, point.padding = 0.25,
                  min.segment.length = 0, segment.size = 0.25,
                  segment.colour = "grey75", max.overlaps = 20) +
  geom_text_repel(data = filter(etiquettes_fig2, country == "Tunisia"),
                  aes(label = nom_fr), size = 3.7, fontface = "bold",
                  colour = couleur_tunisie, box.padding = 0.45,
                  point.padding = 0.3, min.segment.length = 0,
                  segment.size = 0.3, segment.colour = couleur_tunisie) +
  scale_x_log10(labels = label_number(big.mark = " "),
                expand = expansion(mult = c(0.06, 0.10))) +
  scale_y_continuous(expand = expansion(mult = c(0.02, 0.10))) +
  labs(
    title = "Plus le PIB par habitant est élevé, plus les émissions augmentent",
    subtitle = "Relation entre PIB et CO2 par habitant en 2022 (échelle logarithmique en abscisse).",
    x = "PIB par habitant (USD internationaux 2011, PPA, échelle log)",
    y = "CO2 par habitant (tonnes)",
    caption = source_owid
  ) +
  theme_projet()

ggsave(file.path(dossier_figures, "02_pib_vs_co2_2022.png"),
       g2, width = 9.5, height = 6, dpi = 300, bg = "white")
print(g2)

# --- Figure 3 : barres empilées à 100 % (1990, 2000, 2010, 2022) -----------
sources_longues <- sources_annees %>%
  select(annee, ends_with("_pct")) %>%
  pivot_longer(-annee, names_to = "source", values_to = "pct") %>%
  mutate(source = factor(sub("_pct$", "", source),
                         levels = c("Charbon", "Pétrole", "Gaz", "Ciment", "Autres")))

palette_sources <- c("Charbon" = "#5D6D7E", "Pétrole" = "#E69F00",
                     "Gaz" = "#56B4E9", "Ciment" = "#A6A6A6",
                     "Autres" = "#CC79A7")

g3 <- ggplot(sources_longues, aes(x = annee, y = pct, fill = source, group = source)) +
  geom_col(width = 0.62, colour = "white", linewidth = 0.3, position = "fill") +
  geom_text(aes(label = if_else(pct >= 6, paste0(round(pct), " %"), "")),
            position = position_fill(vjust = 0.5), size = 3.2,
            colour = "grey15") +
  scale_fill_manual(values = palette_sources) +
  scale_y_continuous(labels = label_percent(accuracy = 1),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(
    title = "Le gaz naturel gagne du terrain dans le mix tunisien",
    subtitle = "Part des sources dans les émissions tunisiennes en 1990, 2000, 2010 et 2022.",
    x = NULL, y = "Part des émissions (%)",
    caption = source_owid
  ) +
  theme_projet() +
  theme(legend.position = "right")

ggsave(file.path(dossier_figures, "03_mix_sources_tunisie.png"),
       g3, width = 9, height = 6, dpi = 300, bg = "white")
print(g3)

# --- Figure 4 : barres horizontales Méditerranée 2022 ----------------------
donnees_fig4 <- pays_med %>%
  filter(year == annee_fin, !is.na(co2_per_capita))

g4 <- ggplot(donnees_fig4,
             aes(x = co2_per_capita, y = fct_reorder(nom_fr, co2_per_capita),
                 fill = country == "Tunisia")) +
  geom_col(width = 0.72) +
  geom_vline(xintercept = seuil_monde, linetype = "dashed", colour = "grey25",
             linewidth = 0.55) +
  annotate("text", x = seuil_monde, y = 1.3, label = "moyenne mondiale",
           hjust = -0.06, vjust = 0, size = 3.2, colour = "grey25") +
  scale_fill_manual(values = c("FALSE" = "#9AA5AE", "TRUE" = couleur_tunisie),
                    guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.08))) +
  labs(
    title = "Émissions par habitant sur le pourtour méditerranéen en 2022",
    subtitle = paste0("La Tunisie se situe sous la moyenne mondiale (",
                      rang_tn_med, "e plus faible sur ", n_med_2022, ")."),
    x = "CO2 par habitant (tonnes)", y = NULL,
    caption = source_owid
  ) +
  theme_projet() +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = "grey90"))

ggsave(file.path(dossier_figures, "04_co2_hab_mediterranee_2022.png"),
       g4, width = 9, height = 7, dpi = 300, bg = "white")
print(g4)

# --- Figure 5 : haltères 1990 -> 2022 sur le pourtour méditerranéen --------
donnees_fig5 <- pays_med %>%
  filter(year %in% c(1990, annee_fin), !is.na(co2_per_capita)) %>%
  select(nom_fr, year, co2_per_capita) %>%
  pivot_wider(names_from = year, values_from = co2_per_capita) %>%
  rename(co2_1990 = `1990`, co2_2022 = `2022`) %>%
  filter(!is.na(co2_1990), !is.na(co2_2022)) %>%
  mutate(sens = if_else(co2_2022 >= co2_1990, "Hausse", "Baisse"))

g5 <- ggplot(donnees_fig5, aes(y = fct_reorder(nom_fr, co2_2022))) +
  geom_segment(aes(x = co2_1990, xend = co2_2022, yend = fct_reorder(nom_fr, co2_2022)),
               colour = "grey78", linewidth = 0.9) +
  geom_point(aes(x = co2_1990), colour = "grey65", size = 2.6) +
  geom_point(aes(x = co2_2022), colour = "grey30", size = 3) +
  geom_segment(data = filter(donnees_fig5, nom_fr == "Tunisie"),
               aes(x = co2_1990, xend = co2_2022, y = nom_fr, yend = nom_fr),
               colour = couleur_tunisie, linewidth = 1.2, inherit.aes = FALSE) +
  geom_point(data = filter(donnees_fig5, nom_fr == "Tunisie"),
             aes(x = co2_2022, y = nom_fr),
             colour = couleur_tunisie, size = 3.6, inherit.aes = FALSE) +
  geom_vline(xintercept = seuil_monde, linetype = "dashed", colour = "grey35",
             linewidth = 0.5) +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.08))) +
  labs(
    title = "Évolution du CO2 par habitant en Méditerranée entre 1990 et 2022",
    subtitle = "Points clairs en 1990, foncés en 2022, avec la Tunisie en rouge.",
    x = "CO2 par habitant (tonnes)", y = NULL,
    caption = source_owid
  ) +
  theme_projet()

ggsave(file.path(dossier_figures, "05_halteres_1990_2022.png"),
       g5, width = 9, height = 7, dpi = 300, bg = "white")
print(g5)

cat("\nFigures exportées :", length(list.files(dossier_figures, pattern = "\\.png$")), "\n")


# 11. EXPORT DES RÉSULTATS --------------------------------------------------

# Export CSV sécurisé (évite un plantage si le fichier est ouvert sous Windows)
ecrire_csv_sur <- function(df, nom_fichier) {
  chemin <- file.path(dossier_tables, nom_fichier)
  tryCatch(
    {
      readr::write_excel_csv(df, chemin)
      TRUE
    },
    error = function(e) {
      message("Export ignoré pour ", nom_fichier,
              " : fichier verrouillé par un autre programme (fermez-le puis relancez).")
      FALSE
    }
  )
}

# Tableaux CSV : noms courts, UTF-8 avec BOM (ouverture directe dans Excel).
ecrire_csv_sur(na_par_colonne, "01_valeurs_manquantes.csv")
ecrire_csv_sur(traitement_na,   "02_traitement_na.csv")
ecrire_csv_sur(tunisie,         "03_serie_tunisie.csv")
ecrire_csv_sur(tableau_pays,    "04_comparaison_pays.csv")
ecrire_csv_sur(tableau_decennies, "05_tunisie_decennies.csv")
ecrire_csv_sur(stats_tunisie,   "06_indicateurs_tunisie.csv")
ecrire_csv_sur(stats_groupes_2022, "07_stats_groupes_2022.csv")
ecrire_csv_sur(correlation_2022, "08_correlation_2022.csv")
ecrire_csv_sur(
  sources_annees %>%
    mutate(across(c(Charbon, Pétrole, Gaz, Ciment, total, Autres), ~ round(.x, 2)),
           across(ends_with("_pct"), ~ round(.x, 1))),
  "09_sources_annees.csv"
)

# Récapitulatif final en console.
cat("\n", strrep("=", 66), "\n", sep = "")
cat("RÉCAPITULATIF DU PROJET\n")
cat(strrep("=", 66), "\n", sep = "")
cat("Lignes analysées        :", format(nrow(pays), big.mark = " "), "\n")
cat("Pays                    :", n_distinct(pays$country), "\n")
cat("Période                 :", min(pays$year), "-", max(pays$year), "\n")
cat("Variables dérivées      :", length(setdiff(names(pays), names(co2_brut))), "\n")
cat("Graphiques exportés     :", length(list.files(dossier_figures, pattern = "\\.png$")), "\n")
cat("Tableaux exportés       :", length(list.files(dossier_tables, pattern = "\\.csv$")), "\n")
cat("Tunisie 2022            :", fr(co2_tn_2022), "t/habitant, soit",
    round(100 * ratio_2022), "% de la moyenne mondiale\n")
cat(strrep("=", 66), "\n", sep = "")
cat("Fin du script : toutes les étapes ont été exécutées.\n")
