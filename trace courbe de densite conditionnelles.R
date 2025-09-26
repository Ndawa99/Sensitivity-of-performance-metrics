library(ggplot2)
library(cowplot)
liste_csv <- list.files(path = ".", pattern = "\\.csv$", full.names = TRUE)
for (file_path in liste_csv) {
  #récupération du nom de chaque fichier et ajout 
  file_name <- tools::file_path_sans_ext(basename(file_path))
  assign(file_name, readr::read_csv(file_path))
}
# Exemple avec g1 et g2 — à adapter pour g3, g4...

g1 <- ggplot(base_test1, aes(x = prob_dev, fill = as.factor(y))) +
  geom_density(alpha = 0.5) +
  xlim(0, 1) +
  labs(x = "U", 
       y = "") +
  scale_fill_manual(values = c("blue", "red"), 
                    name = "Vraie classe", 
                    labels = c("y = 0", "y = 1")) +
  theme_minimal() +
  theme(legend.position = "bottom")

g2 <- ggplot(base_test4, aes(x = prob_dev, fill = as.factor(y))) +
  geom_density(alpha = 0.5) +
  xlim(0, 1) +
  labs(x = "Asymétrique", y = "") +
  scale_fill_manual(values = c("blue", "red"), 
                    name = "Vraie classe", 
                    labels = c("y = 0", "y = 1")) +
  theme_minimal() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    legend.position = "none"
  )

g3 <- ggplot(base_test3, aes(x = prob_dev, fill = as.factor(y))) +
  geom_density(alpha = 0.5) +
  xlim(0, 1) +
  labs(x = "Uniforme", y = "") +
  scale_fill_manual(values = c("blue", "red"), 
                    name = "Vraie classe", 
                    labels = c("y = 0", "y = 1")) +
  theme_minimal() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    legend.position = "none"
  )
g4 <- ggplot(base_test2, aes(x = prob_dev, fill = as.factor(y))) +
  geom_density(alpha = 0.5) +
  xlim(0, 1) +
  labs(x = "Cloche", y = "") +
  scale_fill_manual(values = c("blue", "red"), 
                    name = "Vraie classe", 
                    labels = c("y = 0", "y = 1")) +
  theme_minimal() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    legend.position = "none"
  )
# Combine the plots
legend <- get_legend(
  g1 + theme(
    legend.position = "bottom",
    legend.justification = "center",     
    legend.box.just = "center"
  )
)

# 2. Créer la rangée de 4 graphiques sans légende
plots_row <- plot_grid(
  g1 + theme(legend.position = "none"),
  g2 + theme(legend.position = "none"),
  g3 + theme(legend.position = "none"),
  g4 + theme(legend.position = "none"),
  nrow=2,
  ncol = 2,
  align = "hv"
)

# 4. Ajouter l'ordonnée à gauche avec ggdraw() et draw_label()
plots_with_ylabel <- ggdraw() +
  draw_label(expression(paste("Courbes de densités de"," ",pi, " | y")), x = 0.02, y = 0.5, angle = 90, size = 12) +  # 👈 ordonnée centrée
  draw_plot(plots_row, x = 0.05, width = 0.95, height = 1)  # décaler les plots pour laisser la place au label

# 5. Combiner avec la légende
final_plot <- plot_grid(
  plots_with_ylabel,
  legend,
  nrow=2,
  ncol = 1,
  rel_heights = c(1, 0.1)
)

# 6. Afficher
print(final_plot)

##For brier score
curve(x*(1 - x), from = 0, to = 1, 
      xlab = expression(pi), 
      ylab = expression(Var(y~"|"~pi)), 
      main = "" ,
      lwd = 2, col = "darkblue")
abline(v = 0.5, lty = 2, col = "gray")
