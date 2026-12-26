# =============================================================================
#  Dancing with the Stars : les notes des juges prédisent-elles
#  qui reste dans la compétition ?
#
#  Script 01 : collecte des données (web scraping de Wikipédia) et nettoyage
#  Saisons étudiées : 26 à 35
#  Résultat : 3 fichiers CSV dans le dossier data/clean/
# =============================================================================

# install.packages(c("tidyverse", "rvest"))   # à faire une seule fois
library(tidyverse)   # manipulation des tableaux (dplyr, tidyr, stringr...)
library(rvest)       # lecture des pages web et de leurs tableaux

saisons <- 26:35
adresse <- "https://en.wikipedia.org/wiki/Dancing_with_the_Stars_(American_TV_series)_season_"
dir.create("data/raw",   recursive = TRUE, showWarnings = FALSE)
dir.create("data/clean", recursive = TRUE, showWarnings = FALSE)


# -----------------------------------------------------------------------------
# 1. WEB SCRAPING
# -----------------------------------------------------------------------------
# Télécharge la page d'une saison (une seule fois : elle est ensuite gardée
# dans data/raw/), puis renvoie le premier tableau situé après le titre demandé.
lire_tableau <- function(saison, titre) {
  fichier <- paste0("data/raw/season_", saison, ".html")
  if (!file.exists(fichier)) {
    download.file(paste0(adresse, saison), fichier, mode = "wb",
                  headers = c("User-Agent" = "Projet etudiant ESSAI"))
  }
  page <- read_html(fichier, encoding = "UTF-8")

  # Le titre de section porte un identifiant ("Couples" ou "Scoring_chart") :
  # on prend le premier tableau "wikitable" qui le suit.
  tableau <- page |>
    html_element(xpath = paste0("//*[@id='", titre, "']/following::table[contains(@class, 'wikitable')][1]")) |>
    html_table(header = FALSE)

  # On enlève les renvois de notes de bas de page, comme "[a]" ou "[14]"
  tableau |> mutate(across(everything(), ~ str_remove_all(.x, "\\[.*?\\]")))
}


# -----------------------------------------------------------------------------
# 2. NETTOYAGE DU TABLEAU "COUPLES" (qui est qui)
# -----------------------------------------------------------------------------
# Classe chaque célébrité dans une grande famille selon sa description
categoriser <- function(notoriete) {
  case_when(
    str_detect(notoriete, regex("olympic|paralympic|nba|nfl|mlb|nhl|wwe|wrestler|basketball|gymnast|skater|athlete|player|bodybuilder|baseman|pitcher|snowboarder|luger|cornerback|linebacker", ignore_case = TRUE)) ~ "Sportif",
    str_detect(notoriete, regex("bachelor|cast member|reality|star$|contestant|runner-up|housewives|jersey shore", ignore_case = TRUE)) ~ "Téléréalité",
    str_detect(notoriete, regex("singer|rapper|frontman|pentatonix|spice girls|harmony|supremes|backstreet", ignore_case = TRUE)) ~ "Musique",
    str_detect(notoriete, regex("actor|actress", ignore_case = TRUE)) ~ "Acteur/actrice",
    TRUE ~ "Médias & autres"
  )
}

nettoyer_couples <- function(saison) {
  lire_tableau(saison, "Couples") |>
    select(celebrite = X1, notoriete = X2, pro = X3, statut = X4) |>
    filter(celebrite != "Celebrity") |>                    # retire la ligne d'en-tête
    mutate(saison     = saison,
           pro_prenom = word(pro, 1),                     # prénom du danseur pro
           abandon    = str_detect(statut, "Withdrew"),   # couples ayant abandonné
           categorie  = categoriser(notoriete))
}

couples <- map(saisons, nettoyer_couples) |> list_rbind()


# -----------------------------------------------------------------------------
# 3. NETTOYAGE DU TABLEAU DES NOTES ("Scoring chart")
# -----------------------------------------------------------------------------
# Une cellule de note peut valoir "27", "24†", "32+39=71" (deux danses) ou "" :
# on garde le nombre, et le total après le "=" quand il y en a un.
convertir_note <- function(x) {
  x <- str_remove_all(x, "[^0-9+=]")                       # garde chiffres, + et =
  x <- if_else(str_detect(x, "="), str_extract(x, "(?<==)[0-9]+"), x)
  suppressWarnings(as.numeric(x))                          # "" devient NA
}

nettoyer_notes <- function(saison) {
  tab <- lire_tableau(saison, "Scoring_chart")

  # Les 2 ou 3 premières lignes sont l'en-tête (elles commencent par "Couple")
  n_entete <- sum(cumall(tab$X1 == "Couple"))

  # Description de chaque colonne de note : numéro de semaine, sous-colonne
  # ("Night 1", "Night 2" ou cumul "1+2") et numéro de soirée (épisode)
  colonnes <- tibble(col      = names(tab)[-(1:2)],
                     semaine  = unlist(tab[2, -(1:2)]),
                     sous_col = unlist(tab[n_entete, -(1:2)])) |>
    mutate(cumul   = str_detect(semaine, "\\+") | str_detect(sous_col, "\\+"),
           episode = if_else(cumul, NA, cumsum(!cumul))) |>
    fill(episode)              # une colonne cumul est rattachée à la soirée d'avant

  tab |>
    slice(-(1:n_entete)) |>                                # retire l'en-tête
    filter(str_detect(X1, " & ")) |>                       # garde les lignes de couples
    rename(couple = X1, place = X2) |>
    pivot_longer(-c(couple, place), names_to = "col", values_to = "brut") |>
    left_join(colonnes, by = "col") |>
    mutate(note = convertir_note(brut)) |>
    # une ligne par couple et par soirée : note du soir et note cumulée éventuelle
    summarise(note_cumul = first(note[cumul]),
              note       = first(note[!cumul]),
              .by = c(couple, place, episode)) |>
    mutate(saison = saison, place = parse_number(place))
}

notes <- map(saisons, nettoyer_notes) |> list_rbind()


# -----------------------------------------------------------------------------
# 4. JOINTURE : on relie chaque couple des notes à sa fiche "Couples"
# -----------------------------------------------------------------------------
# Dans les notes, un couple s'écrit "Bobby & Sharna" : le prénom du danseur pro
# (unique dans une saison) permet de retrouver la célébrité correspondante.
jointure <- notes |>
  distinct(saison, couple) |>
  mutate(pro_court = str_extract(couple, "(?<= & ).*")) |>
  inner_join(couples, by = "saison", relationship = "many-to-many") |>
  filter(str_starts(pro_prenom, pro_court)) |>             # "Val" reconnaît "Valentin"
  select(saison, couple, celebrite, categorie, abandon)

stopifnot(nrow(jointure) == nrow(distinct(notes, saison, couple)))   # contrôle


# -----------------------------------------------------------------------------
# 5. CRÉATION DES VARIABLES D'ANALYSE
# -----------------------------------------------------------------------------
scores <- notes |>
  left_join(jointure, by = c("saison", "couple")) |>
  filter(!is.na(note)) |>                                  # couples en lice ce soir-là
  mutate(note_decision = coalesce(note_cumul, note),       # note qui décide de l'élimination
         dernier_ep    = max(episode),                     # dernière soirée du couple
         .by = c(saison, couple)) |>
  mutate(finale = max(episode), .by = saison) |>
  mutate(finaliste = dernier_ep == finale,
         elimine   = episode == dernier_ep & !finaliste & !abandon) |>
  # Normalisation à l'intérieur de chaque soirée (le barème change d'un soir à l'autre)
  mutate(n_en_lice    = n(),                                              # couples en lice
         note_z       = (note_decision - mean(note_decision)) / sd(note_decision),
         rang_juges   = min_rank(desc(note_decision)),                    # 1 = meilleur
         rang_relatif = (rang_juges - 1) / (n_en_lice - 1),               # 0 = meilleur, 1 = dernier
         soiree_elim  = any(elimine) & episode < finale,                  # soirée éliminatoire
         .by = c(saison, episode))


# -----------------------------------------------------------------------------
# 6. TABLES FINALES ET EXPORT
# -----------------------------------------------------------------------------
# Une ligne par couple : place finale et note moyenne sur la saison
couples_final <- scores |>
  summarise(place = first(place), finaliste = first(finaliste),
            note_z_moy = mean(note_z), .by = c(saison, couple)) |>
  left_join(jointure, by = c("saison", "couple"))

# Base de modélisation : couples en lice lors des soirées éliminatoires,
# sans la soirée où un couple abandonne (sortie non liée au vote)
modele <- scores |>
  filter(soiree_elim, !(abandon & episode == dernier_ep))

write_csv(couples_final, "data/clean/dwts_couples.csv")
write_csv(scores,        "data/clean/dwts_scores_long.csv")
write_csv(modele,        "data/clean/dwts_model.csv")


# -----------------------------------------------------------------------------
# 7. CONTRÔLES (chiffres repris sur le poster)
# -----------------------------------------------------------------------------
cat("Couples                :", nrow(couples_final), "\n")
cat("Notes (couple x soirée):", nrow(scores), "\n")
cat("Base de modélisation   :", nrow(modele), "lignes,",
    sum(modele$elimine), "éliminations\n")
cat("Abandons               :", sum(couples_final$abandon), "\n")
cat("Notes manquantes       :", sum(is.na(scores$note_decision)), "\n")
cat("Note z min / max       :", round(range(scores$note_z), 2), "\n")
