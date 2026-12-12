# =============================================================================
# Les pays qui votent le plus pour l'extrême droite sont-ils plus attachés
# à leur pays ?
#
# On compare 2 groupes de 5 pays :
#   - les 5 pays où l'extrême droite a fait ses meilleurs scores
#   - 5 pays où l'extrême droite a fait un score proche de la moyenne
#
# Fichiers nécessaires (dans le même dossier que ce script) :
#   - ESS11e04_2.csv        : European Social Survey, Round 11
#   - The_PopuList_4.0.csv  : liste des partis d'extrême droite
#   - view_election.csv     : résultats électoraux (ParlGov)
# =============================================================================

library(tidyverse)
setwd("c:/Users/huard/OneDrive/Bureau/felixhuard.github.io/projet_session/data")

# -----------------------------------------------------------------------------
# ÉTAPE 1 : la liste des pays étudiés
# -----------------------------------------------------------------------------
# Les pays présents à la fois dans l'ESS11 et dans PopuList.
# Chaque source utilise son propre code pays : ParlGov utilise 3 lettres
# (ex. "FRA"), l'ESS en utilise 2 (ex. "FR"). Ce tableau fait le lien.

pays <- tribble(
  ~code_parlgov, ~code_ess, ~nom,
  "AUT", "AT", "Autriche",
  "BEL", "BE", "Belgique",
  "BGR", "BG", "Bulgarie",
  "CHE", "CH", "Suisse",
  "CYP", "CY", "Chypre",
  "DEU", "DE", "Allemagne",
  "EST", "EE", "Estonie",
  "ESP", "ES", "Espagne",
  "FIN", "FI", "Finlande",
  "FRA", "FR", "France",
  "GBR", "GB", "Royaume-Uni",
  "GRC", "GR", "Grèce",
  "HRV", "HR", "Croatie",
  "HUN", "HU", "Hongrie",
  "IRL", "IE", "Irlande",
  "ISL", "IS", "Islande",
  "ITA", "IT", "Italie",
  "LTU", "LT", "Lituanie",
  "LVA", "LV", "Lettonie",
  "NLD", "NL", "Pays-Bas",
  "NOR", "NO", "Norvège",
  "POL", "PL", "Pologne",
  "PRT", "PT", "Portugal",
  "SWE", "SE", "Suède",
  "SVN", "SI", "Slovénie",
  "SVK", "SK", "Slovaquie"
)


# -----------------------------------------------------------------------------
# ÉTAPE 2 : quels partis sont d'extrême droite ? (PopuList)
# -----------------------------------------------------------------------------
# na = "" : sans cette option, R lirait le sigle letton « NA » (Alliance
# nationale) comme une valeur manquante.

populist <- read_delim("The_PopuList_4.0.csv", delim = ";", na = "")

extreme_droite <- populist |>
  filter(farright == 1) |>                        # partis classés extrême droite
  filter(farright_startnobl <= 2023,              # ... sans ambiguïté
         farright_endnobl >= 2023) |>             #     (hors « cas limites ») en 2023
  select(party_name_short, parlgov_id)

# Quatre partis n'ont pas d'identifiant ParlGov dans PopuList.
# On les ajoute à la main (identifiants trouvés dans view_election.csv) :
#   - Fidesz s'est présenté en alliance avec le KDNP : ParlGov donne le score
#     à l'alliance « Fi+KDNP » (identifiant 437), pas à Fidesz seul.
extreme_droite <- extreme_droite |>
  add_row(party_name_short = "Fidesz-KDNP", parlgov_id = 437) |>
  add_row(party_name_short = "Reconquête",  parlgov_id = 2860) |>
  add_row(party_name_short = "Spartiates",  parlgov_id = 2902) |>
  add_row(party_name_short = "Niki",        parlgov_id = 2901)


# -----------------------------------------------------------------------------
# ÉTAPE 3 : le score de l'extrême droite dans chaque pays (ParlGov)
# -----------------------------------------------------------------------------
elections <- read_csv("view_election.csv")

# On garde les élections législatives de nos pays, jusqu'à la mi-2023
# (l'ESS11 a été réalisée en 2023-2024).
date_limite <- as.Date("2023-06-30")

legislatives <- elections |>
  filter(election_type == "parliament") |>
  filter(election_date <= date_limite) |>
  filter(country_name_short %in% pays$code_parlgov)

# Pour chaque pays, on garde seulement la dernière élection
derniere_election <- legislatives |>
  group_by(country_name_short) |>
  filter(election_date == max(election_date)) |>
  ungroup()

# On additionne les scores des partis d'extrême droite, pays par pays
score_par_pays <- derniere_election |>
  filter(party_id %in% extreme_droite$parlgov_id) |>
  group_by(country_name_short) |>
  summarise(vote_extreme_droite = sum(vote_share, na.rm = TRUE))

# On ajoute ce score au tableau des pays.
# Les pays sans parti d'extrême droite (Irlande, Islande, Norvège) reçoivent 0 %.
pays <- pays |>
  left_join(score_par_pays, by = c("code_parlgov" = "country_name_short")) |>
  mutate(vote_extreme_droite = replace_na(vote_extreme_droite, 0))

print(pays |> arrange(desc(vote_extreme_droite)), n = 30)


# -----------------------------------------------------------------------------
# ÉTAPE 4 : choisir les 10 pays
# -----------------------------------------------------------------------------
moyenne <- mean(pays$vote_extreme_droite)
print(moyenne)

# Les 5 pays au score le plus élevé
top5 <- pays |>
  slice_max(vote_extreme_droite, n = 5) |>
  mutate(groupe = "Vote d'extrême droite le plus élevé")

# Les 5 pays les plus proches de la moyenne (en dehors du top 5)
moyens5 <- pays |>
  filter(!code_ess %in% top5$code_ess) |>
  mutate(distance = abs(vote_extreme_droite - moyenne)) |>
  slice_min(distance, n = 5) |>
  select(-distance) |>
  mutate(groupe = "Vote d'extrême droite dans la moyenne")

selection <- bind_rows(top5, moyens5)
print(selection)


# -----------------------------------------------------------------------------
# ÉTAPE 5 : l'attachement au pays (ESS)
# -----------------------------------------------------------------------------
# Ton fichier ESS a été ré-enregistré par un tableur : chaque ligne est
# entourée de guillemets. On lit d'abord le fichier comme du texte,
# on retire ces guillemets en trop, puis on le lit comme un tableau.
lignes <- read_lines("ESS11e04_2.csv")
lignes <- str_remove_all(lignes, '^"|"$')     # guillemet au début et à la fin de la ligne
lignes <- str_replace_all(lignes, '""', '"')  # guillemets doublés -> simples
ess <- read_csv(I(lignes), guess_max = 60000)

# atchctr : « À quel point vous sentez-vous émotionnellement attaché·e à [pays] ? »
#           de 0 (pas du tout) à 10 (très attaché·e)
#           77, 88 et 99 = refus, ne sait pas, sans réponse -> on les retire
# ctzcntr : 1 = citoyen du pays
# anweight : poids de l'ESS, à utiliser pour que la moyenne représente
#            bien la population du pays
attachement <- ess |>
  filter(cntry %in% selection$code_ess) |>
  filter(atchctr <= 10) |>
  filter(ctzcntr == 1) |>
  group_by(cntry) |>
  summarise(attachement_moyen = weighted.mean(atchctr, w = anweight),
            nb_repondants = n())

# On réunit tout dans un seul tableau
resultats <- selection |>
  left_join(attachement, by = c("code_ess" = "cntry"))

print(resultats)

# Moyenne de chaque groupe (simple moyenne des 5 pays)
moyennes_groupes <- resultats |>
  group_by(groupe) |>
  summarise(attachement_groupe = mean(attachement_moyen))

print(moyennes_groupes)

# On prépare une phrase avec ces deux moyennes, pour le sous-titre du graphique
moyenne_haute   <- moyennes_groupes |> filter(groupe == "Vote d'extrême droite le plus élevé")
moyenne_moyenne <- moyennes_groupes |> filter(groupe == "Vote d'extrême droite dans la moyenne")

#sous_titre <- paste0(
 # "Attachement émotionnel moyen au pays (de 0 à 10).\nMoyenne des groupes : ",
  #format(round(moyenne_haute$attachement_groupe, 1), decimal.mark = ","),
  #" (vote d'extrême droite le plus élevé) contre ",
  #format(round(moyenne_moyenne$attachement_groupe, 1), decimal.mark = ","),
  #" (dans la moyenne)."
#)


# -----------------------------------------------------------------------------
# ÉTAPE 6 : le graphique
# -----------------------------------------------------------------------------
couleurs <- c("Vote d'extrême droite le plus élevé"   = "#1b0976",
              "Vote d'extrême droite dans la moyenne" = "#ce6916")

graphique <- ggplot(resultats,
                    aes(x = attachement_moyen,
                        y = reorder(nom, attachement_moyen),  # pays triés
                        fill = groupe)) +
  # une barre par pays
  geom_col(width = 0.7) +
  # la valeur écrite au bout de chaque barre
  geom_text(aes(label = format(round(attachement_moyen, 1), decimal.mark = ",")),
            hjust = -0.2, size = 3.5) +
  scale_fill_manual(values = couleurs) +
  scale_x_continuous(limits = c(0, 10), breaks = 0:10) +
  labs(
    title = "Attachement émotionnel au pays et vote pour l'extrême droite à l'échelle nationale",
    subtitle ="",
    x = "Attachement émotionnel moyen au pays (0 = pas du tout, 10 = très attaché·e)",
    y = NULL,
    fill = NULL,
    caption = "Sources : ESS Round 11 ; PopuList 4.0 ; ParlGov."
  ) +
  theme_minimal() +
  theme(legend.position = "top",
        legend.justification = "left",
        plot.title.position = "plot",
        plot.title = element_text(face = "bold"),
        plot.caption = element_text(colour = "grey40", hjust = 0),
        panel.grid.major.y = element_blank())


graphique
ggsave("graphique2.png", graphique, width = 9, height = 6, dpi = 300, bg = "white")
