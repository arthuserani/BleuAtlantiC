#Suite à Leaves_decomposition

##Exponential model to extract k decompostion rate values


data_summary<-data_summary[1:92,][-88, ] #J'exclue la valeur aberrante en T3 de Pterocarpus
data_summary <- data_summary %>%
  mutate (prop_restante = (100-moyenne)/100)

data_summary <- data_summary %>% 
  mutate (ln_prop_restante = log(prop_restante))

data_summary$ln_prop_restante[data_summary$Time.days==0]<-0

k_values <- data_summary %>%
  group_by(Site, Station_simpl, Species) %>%
  do({
    mod <- lm(
      ln_prop_restante ~ Time.days, data=.)
    data.frame(
      k = -coef(mod)[2],
      r2 = summary(mod)$r.squared
    )
  }) %>%
  ungroup()

#traduire k en an-1 et en temps de demi-vie
k_values<- k_values %>% mutate (k_year=k*365) %>%
  mutate (t_demi_vie = log(2)/k_year)

## Graphes 
library(grid)

# 3. Fonction pour un graphe par station

plot_station_log <- function(station_code) {
  data_plot <- data_summary %>% filter(Station_simpl == station_code)
  k_plot <- k_values %>% filter(Station_simpl == station_code)

  # Créer un data frame pour les annotations (une ligne par espèce)
  k_annotations <- k_plot %>%
    group_by(Species) %>%
    slice(1) %>%
    ungroup() %>%
    mutate(
      k_rounded = round(k, 4),
      color = case_when(
        Species == "Laguncularia" ~ "grey50",
        Species == "Avicennia"    ~ "black",
        Species == "Rhizophora"   ~ "red",
        Species == "Pterocarpus"  ~ "green",
        TRUE ~ "black"  # Par défaut
      )
    )
  # Créer un objet textGrob pour chaque label
  k_grobs <- lapply(1:nrow(k_annotations), function(i) {
    grid::textGrob(
      label = paste0(k_annotations$k_rounded[i]),
      x = 0.05,
      y = 0.5 - (i-1)*0.09,  # Décalage vertical pour chaque k
      hjust = 0, vjust = 0,
      gp = grid::gpar(col = k_annotations$color[i], fontsize = 10)
    )
  })
  
  p <- ggplot(data = data_plot, aes(x = Time.days, y = ln_prop_restante, color = Species ,group = interaction(Species, Site))) +
    geom_point(size = 1) +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE
                )+ 
    labs(
      title = station_code,
      x = "Days since deployment",
      y =  "Log(percentage remaining mass)",
      color = "Species"
    ) +
    scale_y_continuous(limits = c(-1.4,0.1)) + #, expand = expansion(mult = c(0, 0.05))
    guides(linetype = "none") + 
    theme_minimal(base_size = 14) +
    theme(
      legend.position = "bottom",
      plot.title = element_text(face = "bold", hjust = 0.5)
    ) +
    scale_color_manual(
      values = c(
        "Laguncularia" = "grey50",
        "Avicennia" = "black",
        "Rhizophora" = "red",
        "Pterocarpus" = "green"
      ),
      guide = guide_legend(override.aes = list(linetype = 1))
    )
  for (grob in k_grobs) {
    p <- p + annotation_custom(grob)
  }
  return(p)
}


# 4. Générer les 7 graphiques (4 pour Babin ; 3 pour RS) : FIT MODELE EXPO
#Percentage of Mass Loss / Time.Point, Per Station and per Species
stations_babin <- c("B1", "B2", "B3", "B4")
stations_rs <- c("RS1", "RS2", "RS3")

plots_babin_log <- lapply(stations_babin, plot_station_log)
plots_rs_log <- lapply(stations_rs, plot_station_log)

# Supprimer les axes Y sauf pour B1 et RS1
plots_babin_log[[2]] <- plots_babin_log[[2]] + theme(axis.title.y = element_blank(), axis.text.y = element_blank(), axis.ticks.y = element_blank())
plots_babin_log[[3]] <- plots_babin_log[[3]] + theme(axis.title.y = element_blank(), axis.text.y = element_blank(), axis.ticks.y = element_blank())
plots_babin_log[[4]] <- plots_babin_log[[4]] + theme(axis.title.y = element_blank(), axis.text.y = element_blank(), axis.ticks.y = element_blank())

plots_rs_log[[2]] <- plots_rs_log[[2]] + theme(axis.title.y = element_blank(), axis.text.y = element_blank(), axis.ticks.y = element_blank())
plots_rs_log[[3]] <- plots_rs_log[[3]] + theme(axis.title.y = element_blank(), axis.text.y = element_blank(), axis.ticks.y = element_blank())

# Retirer les légendes de tous les sous-plots visibles
plots_babin_log <- lapply(plots_babin_log, function(p) p + theme(legend.position = "none"))
plots_rs_log <- lapply(plots_rs_log, function(p) p + theme(legend.position = "none"))
# extraire la légende
legend_plot <- plot_station_log("RS3") + 
  guides(color = guide_legend(nrow = 4)) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12),
    legend.key.size = unit(0.4, "cm"),
    legend.spacing.y = unit(0.05, "cm")
  )
legend <- get_legend(legend_plot)

# Combiner avec patchwork
row1_log <- plots_babin_log[[1]] | plots_babin_log[[2]] | plots_babin_log[[3]] | plots_babin_log[[4]]
# 2e ligne (RS1 à RS3 + légende)
row2_log <- plots_rs_log[[1]] | plots_rs_log[[2]] | plots_rs_log[[3]] | wrap_elements(full = legend)

combined_plot_log <- row1_log / row2_log +
  plot_layout(heights = c(1, 1))  # équilibre vertical (on peut ajuster)

# Affichage
windows()  
print(combined_plot_log)


#6. exporter en .tex

# tikz("Chapitre_Bio/plot_exp_decay_k/plot_exp_model.tex", standAlone = TRUE, width = 10, height = 7)
# #change directory if necessary
# 
# print(combined_plot_log)
# 
# dev.off()

#7. ANOVA + Post hoc Tukey : k (continue) ~ Species (catégorielle) 
boxplot (k_values$k~k_values$Species)
anov_k_species<-aov(k_values$k~k_values$Species)
summary(anov_k_species) # => signficatif (p<0.001)
tukey_k_species <- TukeyHSD(anov_k_species, conf.level=.95) # toutes les diffs sont significatives sauf Rhizo-Lagun

#Boxplot k ~ Species avec couleurs personnalisées et lettres des groupes
library(ggplot2)
#résultats Tukey saisis manuellement
k_values$group <- case_when(
  k_values$Species == "Avicennia" ~ "a",
  k_values$Species == "Laguncularia" ~ "b",
  k_values$Species == "Rhizophora" ~ "b",
  k_values$Species == "Pterocarpus" ~ "c",
  TRUE ~ NA_character_
)

p <- ggplot(k_values, aes(x = Species, y = k, fill = Species)) +
  geom_boxplot() +
  scale_fill_manual(
    values = c(
      "Laguncularia" = "grey50",
      "Avicennia" = "black",
      "Rhizophora" = "red",
      "Pterocarpus" = "green"
    )
  ) +
  # Ajouter les lettres des groupes au-dessus des boxplots
  geom_text(
    aes(label = group, y = max(k) * 1.05),
    position = position_dodge(width = 0.9),
    vjust = -0.5,
    size = 4
  ) +
  labs(x = "Species", y = "k") +
  theme_minimal() +
  theme(legend.position = "none")

ggsave("Chapitre_Bio/boxplot_k.pdf", p, width = 6, height = 4)

#8. ANOVA : k (continue) ~ Station_simppl (catégorielle)
boxplot (k_values$k~k_values$Station_simpl)
anov_k_station<-aov(k_values$k~k_values$Station_simpl)
summary(anov_k_station) # => pas significatif 
TukeyHSD(anov_k_station, conf.level=.95)

p <- ggplot(k_values, aes(x = Station_simpl, y = k, fill = Station_simpl)) +
  geom_boxplot(alpha = 0.8, outlier.shape = 21, outlier.size = 2) +
  labs(x = "Station", y = "k") +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    axis.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 0, hjust = 0.5)
  )

ggsave("Chapitre_Bio/boxplot_k_station.pdf", p, width = 6, height = 4)


# Heat map des k values en fonction de station X species

# reordonner les espèces
k_values <- k_values %>%
  mutate(Species = factor(Species,
                                levels = c("Rhizophora","Laguncularia","Avicennia","Pterocarpus")))

p_heat <- ggplot(k_values, aes(x = Station_simpl, y = Species, fill = k)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = sprintf("%.3f", k)),
            size = 3.5,
            color = "black") +
  scale_fill_gradient(low = "lightyellow", high = "darkred", name = "k") +
  labs(x = "Station", y = "Species") +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(face = "bold"),
    axis.text.y = element_text(face = "italic"),  # noms d'espèces en italique
    legend.position = "right"
  ) +
  facet_grid(~ Site, scales = "free_x", space = "free_x") +
  theme(strip.text = element_text(face = "bold"))

p_heat

ggsave("Chapitre_Bio/heatmap_k_station.pdf", p_heat, width = 6, height = 4)
