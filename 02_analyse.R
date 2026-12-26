# =============================================================================
#  Dancing with the Stars : les notes des juges prédisent-elles
#  qui reste dans la compétition ?
#
#  Script 02 : statistiques, test, régression logistique et figures du poster
#  À lancer après 01_scraping_nettoyage.R
#  Résultat : les 4 figures (PDF) dans le dossier figures/
# =============================================================================

# install.packages("ggrepel")   # à faire une seule fois
library(tidyverse)   # manipulation des tableaux et graphiques (ggplot2)
library(ggrepel)     # étiquettes de noms qui ne se chevauchent pas (figure 5)

dir.create("figures", showWarnings = FALSE)
modele  <- read_csv("data/clean/dwts_model.csv")     # 742 couples en lice, soirées éliminatoires
couples <- read_csv("data/clean/dwts_couples.csv")   # 138 couples (une ligne par couple)

# Nouvelles variables
modele <- modele |>
  mutate(statut    = factor(if_else(elimine, "Éliminé", "Qualifié"),
                            levels = c("Qualifié", "Éliminé")),
         phase     = cut(n_en_lice, breaks = c(0, 7, 10, Inf),
                         labels = c("Fin (≤ 7 couples)", "Milieu (8-10)", "Début (11+)")),
         phase     = fct_rev(phase),                          # ordre : Début, Milieu, Fin
         categorie = fct_relevel(categorie, "Acteur/actrice")) |>   # catégorie de référence
  mutate(rang_bas = min_rank(note_decision), .by = c(saison, episode))  # 1 = plus basse note du soir

# Couleurs et apparence communes à toutes les figures
bleu   <- "#257de0"
orange <- "#f47230"
gris   <- "#b8bcc2"
theme_poster <- theme_minimal(base_size = 28) +
  theme(panel.grid.minor = element_blank(),
        legend.position  = "top",
        legend.title     = element_blank())


# -----------------------------------------------------------------------------
# 1. TABLEAU 1 : statistiques descriptives de la note z
# -----------------------------------------------------------------------------
modele |>
  summarise(n          = n(),
            moyenne    = mean(note_z),
            mediane    = median(note_z),
            ecart_type = sd(note_z),
            q1         = quantile(note_z, 0.25),
            q3         = quantile(note_z, 0.75),
            .by = statut) |>
  print()


# -----------------------------------------------------------------------------
# 2. TEST DE WILCOXON + FIGURE 2 (boîtes à moustaches)
# -----------------------------------------------------------------------------
test <- wilcox.test(note_z ~ elimine, data = modele)
print(test)

fig2 <- ggplot(modele, aes(statut, note_z, colour = statut)) +
  geom_hline(yintercept = 0, colour = "grey70") +                        # moyenne du soir
  geom_jitter(width = 0.18, alpha = 0.35, size = 2.5) +                  # un point par observation
  geom_boxplot(fill = NA, colour = "grey15", outlier.shape = NA, width = 0.45) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 6,         # losange = moyenne
               fill = "white", colour = "grey15") +
  scale_colour_manual(values = c("Qualifié" = bleu, "Éliminé" = orange), guide = "none") +
  labs(subtitle = paste("Test de Wilcoxon : p =", signif(test$p.value, 2)),
       x = NULL, y = "Note centrée-réduite dans la soirée (z)") +
  theme_poster
ggsave("figures/fig2_notes_elimines.pdf", fig2, width = 8, height = 6.6, device = cairo_pdf)


# -----------------------------------------------------------------------------
# 3. FIGURE 3 : classement de l'éliminé chez les juges (barres)
# -----------------------------------------------------------------------------
positions <- modele |>
  filter(elimine) |>
  mutate(position = case_when(rang_bas == 1 ~ "Dernier",
                              rang_bas == 2 ~ "Avant-\ndernier",
                              rang_bas == 3 ~ "3e",
                              rang_bas <= 5 ~ "4e-5e",
                              TRUE          ~ "6e ou\nmieux"),
         position = factor(position, levels = c("Dernier", "Avant-\ndernier", "3e",
                                                "4e-5e", "6e ou\nmieux"))) |>
  count(position) |>
  mutate(pct = 100 * n / sum(n))
print(positions)                       # « Dernier » : 34 % des éliminations

fig3 <- ggplot(positions, aes(position, pct, fill = position == "Dernier")) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(pct), " %")), vjust = -0.4, size = 9) +
  scale_fill_manual(values = c("TRUE" = orange, "FALSE" = gris), guide = "none") +
  expand_limits(y = 38) +                                    # place pour le texte « 34 % »
  labs(subtitle = "92 éliminations, saisons 26 à 35",
       x = "Classement de l'éliminé chez les juges", y = "Part des éliminations (%)") +
  theme_poster
ggsave("figures/fig1_rang_elimine.pdf", fig3, width = 9, height = 6.3, device = cairo_pdf)


# -----------------------------------------------------------------------------
# 4. RÉGRESSION LOGISTIQUE (tableau 2)
# -----------------------------------------------------------------------------
# elimine (oui/non) expliqué par le rang chez les juges et le nombre de couples
m1 <- glm(elimine ~ rang_relatif + log(n_en_lice), data = modele, family = binomial)
print(summary(m1))                     # coefficients beta, erreurs-types, p-values
print(exp(coef(m1)))                   # odds ratios (42 pour le rang)
print(exp(confint.default(m1)))        # intervalles de confiance à 95 % : [17 ; 103]

# La catégorie de célébrité améliore-t-elle le modèle ?
m2 <- glm(elimine ~ rang_relatif + log(n_en_lice) + categorie, data = modele, family = binomial)
print(anova(m1, m2, test = "LRT"))     # p = 0,68 : non significatif


# -----------------------------------------------------------------------------
# 5. FIGURE 4 : probabilité d'élimination selon la phase de la saison
# -----------------------------------------------------------------------------
# Modèle avec interaction : l'effet du rang peut changer selon la phase
m3 <- glm(elimine ~ rang_relatif * phase, data = modele, family = binomial)
print(summary(m3))                     # interaction Fin : p = 0,011

# Odds ratio du rang dans chaque phase (dernier comparé au meilleur)
or_phase <- sapply(levels(modele$phase), function(p) {
  g <- glm(elimine ~ rang_relatif, data = filter(modele, phase == p), family = binomial)
  exp(coef(g)[["rang_relatif"]])
})
print(round(or_phase))                 # 214, 35, 10

# Courbes : probabilité prédite pour des rangs de 0 à 1, dans chaque phase
grille <- expand_grid(rang_relatif = seq(0, 1, by = 0.01),
                      phase = factor(levels(modele$phase), levels = levels(modele$phase)))
grille$proba <- predict(m3, newdata = grille, type = "response")

# Points : taux d'élimination observés par tranche de rang
observes <- modele |>
  mutate(rang_relatif = cut(rang_relatif, breaks = c(-0.01, 0.2, 0.4, 0.6, 0.8, 0.99, 1),
                            labels = c(0.1, 0.3, 0.5, 0.7, 0.9, 1))) |>
  summarise(taux = mean(elimine), n = n(), .by = c(phase, rang_relatif)) |>
  mutate(rang_relatif = as.numeric(as.character(rang_relatif)))

fig4 <- ggplot(grille, aes(rang_relatif, proba, colour = phase)) +
  geom_point(data = observes, aes(y = taux, size = n), alpha = 0.55) +
  geom_line(linewidth = 1.6) +
  scale_colour_manual(values = c("#0b3f80", bleu, "#8fbdf0"),
                      labels = paste0(names(or_phase), " : OR = ", round(or_phase))) +
  scale_size_area(max_size = 9, guide = "none") +
  scale_x_continuous(breaks = c(0, 0.5, 1),
                     labels = c("Meilleur\ndu soir", "Milieu", "Dernier\ndu soir")) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.6)) +
  guides(colour = guide_legend(nrow = 3)) +
  labs(subtitle = "Régression logistique par phase",
       x = "Classement chez les juges", y = "Probabilité d'être éliminé") +
  theme_poster +
  theme(legend.text = element_text(size = 21))
ggsave("figures/fig3_proba_phase.pdf", fig4, width = 9, height = 7.2, device = cairo_pdf)


# -----------------------------------------------------------------------------
# 6. FIGURE 5 : note moyenne des juges et place finale (chouchous du public)
# -----------------------------------------------------------------------------
# Place « attendue » d'après la note moyenne, comparée à la place réelle
couples5 <- couples |>
  filter(!abandon) |>
  mutate(place_attendue = rank(-note_z_moy), .by = saison) |>
  mutate(ecart = place - place_attendue,
         type  = case_when(ecart <= -8 ~ "Sauvé par le public",       # bien mieux que prévu
                           ecart >= 6  ~ "Sacrifié par le public",    # bien moins bien que prévu
                           TRUE        ~ "Autres couples"),
         etiquette = if_else(type == "Autres couples", NA,
                             paste0(celebrite, " (S", saison, ")")))

fig5 <- ggplot(couples5, aes(note_z_moy, place)) +
  geom_point(data = filter(couples5, type == "Autres couples"), colour = gris, size = 3.5) +
  geom_point(data = filter(couples5, type != "Autres couples"), aes(colour = type), size = 5.5) +
  geom_text_repel(aes(label = etiquette, colour = type), size = 5.8, na.rm = TRUE,
                  box.padding = 0.6, min.segment.length = 0, seed = 42, show.legend = FALSE) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,           # tendance générale
              colour = "grey40", linetype = "dashed") +
  scale_y_reverse(breaks = c(1, 5, 10, 15)) +                       # place 1 en haut
  scale_colour_manual(values = c("Sauvé par le public" = bleu, "Sacrifié par le public" = orange)) +
  labs(subtitle = paste(nrow(couples5), "couples, saisons 26 à 35"),
       x = "Note moyenne des juges sur la saison (z)", y = "Place finale (1 = vainqueur)") +
  theme_poster
ggsave("figures/fig4_chouchous.pdf", fig5, width = 9, height = 7.4, device = cairo_pdf)

# Vainqueurs notés sous la moyenne (z < 0)
couples5 |> filter(place == 1, note_z_moy < 0) |> select(saison, celebrite, note_z_moy) |> print()
