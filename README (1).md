# Dancing with the Stars — Les notes des juges prédisent-elles qui reste dans la compétition ?

Projet d'Analyse Exploratoire de Données & Data Storytelling (1ère année, Statistique & Analyse de l'Information).

**Question :** le vote du public n'est jamais publié. En comparant les notes des juges aux éliminations
des saisons 26 à 35 de *Dancing with the Stars* (US), on mesure indirectement le poids du public.

## Reproduire l'analyse

1. Installer R et RStudio, puis les packages (une seule fois) :
   ```r
   install.packages(c("tidyverse", "rvest", "ggrepel"))
   ```
2. Ouvrir `dwts-eda.Rproj` dans RStudio.
3. Exécuter dans l'ordre :
   - `01_scraping_nettoyage.R` : web scraping des pages Wikipédia des saisons 26 à 35 (`rvest`), nettoyage → `data/clean/`
   - `02_analyse.R` : statistiques descriptives, test de Wilcoxon, régressions logistiques, figures → `figures/` (résultats affichés dans la console)

## Données

Source : pages Wikipédia *Dancing with the Stars (American TV series) season N* (tableaux « Couples » et « Scoring chart »),
récupérées par le script 01. Les pages brutes sont conservées dans `data/raw/` pour la reproductibilité.

| Fichier | Contenu |
|---|---|
| `data/clean/dwts_couples.csv` | 1 ligne par couple (138) : célébrité, catégorie, place finale |
| `data/clean/dwts_scores_long.csv` | 1 ligne par couple et par soirée (975) : notes nettoyées et normalisées |
| `data/clean/dwts_model.csv` | soirées éliminatoires (742 lignes, 92 éliminations) : base de la régression |

## Principaux résultats

- Le couple éliminé n'est le dernier des juges que dans 34 % des cas.
- Régression logistique : odds ratio de 42 (IC95 % [17 ; 103]) entre le dernier et le meilleur du soir.
- L'influence des juges diminue au fil de la saison (OR ≈ 214 au début, ≈ 10 en fin de compétition).
- La catégorie de célébrité n'a pas d'effet significatif (p = 0,68).

Le poster A0 (LaTeX) présente l'ensemble de l'analyse.

## Outils

R (tidyverse, rvest, ggplot2, ggrepel) · LaTeX (poster A0).
Utilisation de l'IA : partielle (aide à l'écriture et au débogage du code), démarche maîtrisée et expliquée.
