library(tidyverse)
library(ggplot2)

getwd()

# read_delim() car indicateur utilise le point-virgule (;) plutôt que décimale (.)
adisq_2024 <- read_delim("/Users/antoinedesrosiers/Documents/GitHub/AntoineDesrosiers.github.io/projet_session/data/adisq_2024_complet_R.csv", delim = ";")

# 1.1 Diagramme à barres classé par le score des paroles avec la chanson gagnante à l'ADISQ en vert
graphique_paroles <- ggplot(adisq_2024, aes(x = reorder(Titre, Paroles_Total_10), y = Paroles_Total_10, fill = Statut)) + # titres triés selon leur score et Couleur de remplissage selon le statut (Gagnante vs en Nomination)
  geom_col(width = 0.65) + # width que Gemini recommande pour le graphique
  geom_text(
    aes(label = sprintf("%.2f", Paroles_Total_10)), # Formate la variable Paroles_Total_10 avec 2 décimales après la virgule
    hjust = -0.15, size = 3.5, fontface = "bold", color = "#1E293B" # Format du texte
  ) +
  coord_flip() + # Plus facile de lire les titres des chansons à l'horizontale qu'à la verticale
  scale_fill_manual(
    values = c("G" = "#1B5E20", "N" = "#2C3E50"),
    labels = c("G" = "Gagnante", "N" = "Nommée")
  ) +
  scale_y_continuous(limits = c(0, 8.2), breaks = 0:8) + # Échelle proposée par Gemini
  labs(
    title = "Score de la qualité textuelle des chansons en nomination (ADISQ 2024)",
    x = NULL,
    y = "Score des paroles (sur 10)",
    fill = "Statut",
    caption = "Source : Paroles des chansons (Bandcamp, Musixmatch, Lyrics On Demand, CajunLyrics) et Grille de codage (Rimes /5 + Complexité des mots /5)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top", # Place la légende en haut du graphique
  )

# 1.2 Exporter le graphique en image PNG haute résolution
ggsave(
  filename = "graphique_paroles_adisq2024.png",
  plot = graphique_paroles,                     # Le graphique à sauvegarder
  path = "/Users/antoinedesrosiers/Documents/GitHub/AntoineDesrosiers.github.io/projet_session/images",
  width = 9,                                    # Largeur (en pouces par défaut)
  height = 5.5,                                 # Hauteur (en pouces)
  dpi = 300,                                    # Résolution haute qualité
  bg = "white"                                  # IMPORTANT : force un fond blanc (sinon transparent avec theme_minimal)
)

# 2.1 Création du graphique à barres (classement des streams)
graphique_streams <- ggplot(adisq_2024, aes(
  x = reorder(Titre, Popularite_Streams),
  y = Popularite_Streams / 1e6, # Streams exprimé en millions
  fill = Statut
)) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = sprintf("%.2f M", Popularite_Streams / 1e6)), # Formate la valeur (ex. "5.59 M")
    hjust = -0.15, # Proposition par Gemini
    size = 3.5,
    fontface = "bold",
    color = "#1E293B"
  ) +
  coord_flip() +
  scale_fill_manual(
    values = c("G" = "#1B5E20", "N" = "#2C3E50"),
    labels = c("G" = "Gagnante", "N" = "Nommée")
  ) +
  scale_y_continuous(limits = c(0, 6.5), breaks = 0:6) +
  labs(
    title = "Classement des streams Spotify des chansons en nomination (ADISQ 2024)",
    subtitle = "Données simulées par randomisation avec Gemini",
    x = NULL,
    y = "Streams simulés (en millions)",
    fill = "Statut",
    caption = "Note : Variable X1 (Popularité) randomisée (loi log-normale, seed = 2024) à des fins méthodologiques."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
  )

# 2.2 Exporter le graphique en image PNG haute résolution
ggsave(
  filename = "graphique_streams_adisq2024.png",
  plot = graphique_streams,
  path = "/Users/antoinedesrosiers/Documents/GitHub/AntoineDesrosiers.github.io/projet_session/images",
  width = 9,
  height = 5.5,
  dpi = 300,
  bg = "white"
)

# 3.1 Comparaison entre chansons en nomination et chansons populaires dans la playlist l'ADISQ
library(ggplot2)
library(dplyr)

# Création du tableau propre du classement 1 à 10 playlist populaire
## Le graphique est un peu plus complexe que les autres. Utilisation Gemini - c'est un graphique bonus !
top10_spotify <- tibble(
  Rang = 1:10,
  Artiste = c(
    "Les Cowboys Fringants", "Charlotte Cardin", "Aliocha Schneider",
    "Alexandra Streliski", "Koriass", "Mike Demero, Zagata",
    "Salebarbes", "Marie-Mai", "Elliot Maginot", "Klô Pelgag"
  ),
  Titre = c(
    "La fin du show", "Confetti (v.f.)", "Ensemble",
    "The Hills", "Printemps", "Take me away",
    "Tite gomme", "NOIR SUR NOIR", "Float on Now", "Libre"
  ),
  Statut_ADISQ = c(
    "Gagnante ADISQ", "Nommée ADISQ", "Nommée ADISQ",
    "Non nommée", "Non nommée", "Non nommée",
    "Nommée ADISQ", "Non nommée", "Non nommée", "Non nommée"
  )
) %>%
  mutate(
    Label = paste0("#", Rang, "  ", Titre, " — ", Artiste),
    Score_visuel = 11 - Rang # Inverse le rang pour que #1 soit visuellement le plus long (10 -> 1)
  )

# Graphique en sucettes (lollipop chart)
graphique_top10 <- ggplot(top10_spotify, aes(
  x = reorder(Label, -Rang),
  y = Score_visuel,
  color = Statut_ADISQ
)) +
  geom_segment(
      aes(xend = reorder(Label, -Rang), y = 0, yend = Score_visuel),
      linewidth = 3.5,     # Lignes plus larges (au lieu de 1.2)
      lineend = "round"    # Extrémité arrondie plus propre
  ) +
  geom_point(size = 7) + # Cercle agrandi pour rester proportionnel
  geom_text(aes(label = paste0("#", Rang)), color = "white", size = 2.6, fontface = "bold") +
  coord_flip() +
  scale_color_manual(values = c(
    "Gagnante ADISQ" = "#1B5E20",
    "Nommée ADISQ"   = "#2A7B88",
    "Non nommée"     = "#94A3B8"
  )) +
  scale_y_continuous(limits = c(0, 10.8), breaks = NULL) +
  labs(
    title = "Top 10 Spotify Québec (2024) et présence aux nominations de l'ADISQ",
    subtitle = "4 chansons sur 10 du palmarès Spotify sont en nomination à l'ADISQ",
    x = NULL,
    y = "Position au classement (du #10 au #1)",
    color = "Statut à l'ADISQ 2024",
    caption = "Source : Top 10 Spotify créé par l'ADISQ / Nominations ADISQ 2024"
  ) +
  theme_minimal(base_size = 11.5) +
  theme(
    legend.position = "top",
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(hjust = 0, color = "#1E293B")
  )

ggsave(
  filename = "graphique_top10_spotify_adisq2024.png",
  plot = graphique_top10,
  path = "/Users/antoinedesrosiers/Documents/GitHub/AntoineDesrosiers.github.io/projet_session/images",
  width = 10,
  height = 5.5,
  dpi = 300,
  bg = "white"
)