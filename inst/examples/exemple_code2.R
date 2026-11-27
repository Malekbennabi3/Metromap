library(metromap)
library(ggplot2)

# ==============================================================================
# CAS 1 : Ligne horizontale simple (format liste + mots composés)
# ==============================================================================
p1 <- plot_metromap(
  data = list(
    Glycolyse = c(
      "Glucose", "Glucose-6-P", "Fructose-6-P", "Fructose-1,6-bisP",
      "Glycéraldéhyde-3-P", "Pyruvate", "Lactate"
    )
  ),
  layout = "horizontal",
  title = "Cas 1 : Ligne horizontale simple"
)
print(p1)

# ==============================================================================
# CAS 2 : Ligne verticale (progression haut -> bas, étiquettes horizontales)
# ==============================================================================
p2 <- plot_metromap(
  data = list(
    Cascade_Signal = c(
      "Récepteur membranaire", "Protéine G", "Adénylate cyclase",
      "AMPc", "Protéine kinase A", "Facteur CREB"
    )
  ),
  layout = "vertical",
  colour = c(Cascade_Signal = "#3d95fd"),
  title = "Cas 2 : Ligne verticale"
)
print(p2)

# ==============================================================================
# CAS 3 : Ligne diagonale avec angle personnalisé (30° au lieu de 45°)
# ==============================================================================
p3 <- plot_metromap(
  data = list(
    Progression = paste0("Étape_", 1:6)
  ),
  layout = "diagonal",
  angle = 30,
  colour = c(Progression = "#24B064"),
  linewidth = 5,
  size = 4,
  title = "Cas 3 : Ligne diagonale à 30°"
)
print(p3)

# ==============================================================================
# CAS 4 : Tronçons partagés (3 lignes parallèles + rond de station unique)
# ==============================================================================
p4 <- plot_metromap(
  data = list(
    Voie_A = c("Départ", "Tronc_1", "Tronc_2", "Tronc_3", "Terminus_A"),
    Voie_B = c("Départ", "Tronc_1", "Tronc_2", "Tronc_3", "Terminus_B"),
    Voie_C = c("Départ", "Tronc_1", "Tronc_2", "Tronc_3", "Terminus_C")
  ),
  layout = "horizontal",
  nudge_label = 0.35,
  title = "Cas 4 : 3 lignes parallèles avec marqueurs uniques centrés"
)
print(p4)

# ==============================================================================
# CAS 5 : Cycle circulaire fermé + shunt linéaire (format data.frame)
# ==============================================================================
df_krebs <- data.frame(
  line = c(
    rep("Cycle_Krebs", 8),
    rep("Shunt_Glyoxylate", 3)
  ),
  station = c(
    "Citrate", "Isocitrate", "alpha-Cétoglutarate", "Succinyl-CoA",
    "Succinate", "Fumarate", "Malate", "Oxaloacétate",
    "Isocitrate", "Glyoxylate", "Malate"
  ),
  order = c(1:8, 1:3)
)

p5 <- plot_metromap(
  data = df_krebs,
  layout = c(Cycle_Krebs = "circular", Shunt_Glyoxylate = "linear"),
  colour = c(Cycle_Krebs = "#F18046", Shunt_Glyoxylate = "#3F2B29"),
  title = "Cas 5 : Entrée data.frame (cycle + traversée linéaire)"
)
print(p5)

# ==============================================================================
# CAS 6 : Réseau hybride combinant vertical, diagonal et circulaire
# ==============================================================================
p6 <- plot_metromap(
  data = list(
    Entree_Nord = c("Substrat_A", "Intermédiaire_1", "Carrefour_Central"),
    Branche_Est = c("Carrefour_Central", "Étape_E1", "Étape_E2", "Sortie_Est"),
    Boucle_Sud  = c("Carrefour_Central", "Cycle_1", "Cycle_2", "Cycle_3", "Cycle_4")
  ),
  layout = c(
    Entree_Nord = "vertical",
    Branche_Est = "diagonal",
    Boucle_Sud  = "circular"
  ),
  angle = 45,
  colour = c(
    Entree_Nord = "#3d95fd",
    Branche_Est = "#24B064",
    Boucle_Sud  = "#FA6863"
  ),
  subtitle = "Combinaison d'orientations verticale, diagonale et circulaire",
  title = "Cas 6 : Réseau hybride complet"
)
print(p6)

# ==============================================================================
# CAS 7 : Surcharge et personnalisation avancée avec la syntaxe ggplot2
# ==============================================================================
p7 <- p6 +
  theme(
    plot.background = element_rect(fill = "#F8F9FA", color = NA),
    legend.position = "bottom",
    legend.title = element_blank()
  ) +
  labs(caption = "Généré avec le package R metromap")

print(p7)



library(metromap)

donnees <- list(
  Ligne_1 = c("a", "b", "c", "d", "e", "f"),
  Ligne_2 = c("r", "d", "x", "y", "z")
)

plot_metromap(
  data = donnees,
  layout = c(Ligne_1 = "horizontal", Ligne_2 = "vertical"),
  angle = 45,
  colour = c(Ligne_1 = "#24B064", Ligne_2 = "#3d95fd"),
  title = "Correspondance sur la station d"
)