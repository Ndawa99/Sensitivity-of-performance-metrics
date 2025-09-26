#Chargement des fichiers
library(ggplot2)
library(gridExtra)
library(dplyr)

liste_csv <- list.files(path = ".", pattern = "\\.csv$", full.names = TRUE)
for (file_path in liste_csv) {
  #récupération du nom de chaque fichier et ajout 
  file_name <- tools::file_path_sans_ext(basename(file_path))
  assign(file_name, readr::read_csv(file_path))
}

# Ajoutez une variable pour identifier le type de distribution de probabilité simulée
results_methode2_asymetrie$type <-"asymétrique"
results_methode1_asymetrie$type <-"asymétrique"
results_methode3_asymetrie$type <-"asymétrique"
results_methode2_cloche$type <-"cloche"    
results_methode1_cloche$type <-"cloche"     
results_methode3_cloche$type <-"cloche"      
results_methode2_u$type <-"u"       
results_methode1_u$type <-"u"      
results_methode3_u$type <-"u"       
results_methode2_uniforme$type <-"uniforme"    
results_methode1_uniforme$type <-"uniforme"  
results_methode3_uniforme$type <-"uniforme"  

# On combine les résultats en 3 jeux de données
results_methode3 <-rbind(results_methode3_asymetrie, results_methode3_cloche, results_methode3_u,results_methode3_uniforme)
results_methode2 <- rbind(results_methode2_asymetrie, results_methode2_cloche, results_methode2_u,results_methode2_uniforme)
results_methode1 <- rbind(results_methode1_asymetrie, results_methode1_cloche, results_methode1_u,results_methode1_uniforme)
# results_methode1$dev_prob [which(results_methode1$dev_prob=="1")] <- "1/1"
# plot(true_rmse~ECE,data=full_data[full_data$type=="bell",],col=c(colorRampPalette(c("grey90", "grey5"))(4), colorRampPalette(c("cyan", "darkblue"))(5), colorRampPalette(c("green", "darkgreen"))(6))
#      + [dev_prob])
results_methode3$dev_prob <- factor(results_methode3$dev_prob, levels = c("0%","5%", "10%","20%","26.6%","33%"))
results_methode1$dev_prob <- factor(results_methode1$dev_prob, levels = c("1","3/4", "2/4","1/4"))
results_methode2$sd_value <- factor(results_methode2$sd_value, levels = c("0", "0.2", "0.5", "1", "2"))
results_methode3$type <- factor(results_methode3$type, levels = c("u","asymétrique", "uniforme","cloche"))
results_methode2$type <- factor(results_methode2$type, levels = c("u","asymétrique", "uniforme","cloche"))
results_methode1$type <- factor(results_methode1$type, levels = c("u","asymétrique", "uniforme","cloche"))
##Regarder true loss et true mse de chaque modèle
results_methode1 <- results_methode1 %>%
  group_by(dev_prob, type) %>%
  mutate(mean_true_ll = mean(true_ll),
         mean_true_rmse=mean(true_rmse)) %>%
  ungroup()
# results_methode1 <- results_methode1 %>%
#   mutate(mean_true_ll = factor(round(mean_true_ll, 2), levels = sort(unique(round(mean_true_ll, 2)))),
#          mean_true_rmse = factor(round(mean_true_rmse, 2), levels = sort(unique(round(mean_true_rmse, 2)))))
results_methode2<- results_methode2 %>%
  group_by(sd_value, type) %>%
  mutate(mean_true_ll = mean(true_ll),
         mean_true_rmse=mean(true_rmse)) %>%
  ungroup()
# results_methode2<- results_methode2 %>%
#   mutate(mean_true_ll = factor(round(mean_true_ll, 2), levels = sort(unique(round(mean_true_ll, 2)))),
#          mean_true_rmse = factor(round(mean_true_rmse, 2), levels = sort(unique(round(mean_true_rmse, 2)))))
results_methode3 <- results_methode3 %>%
  group_by(dev_prob, type) %>%
  mutate(mean_true_ll = mean(true_ll),
         mean_true_rmse=mean(true_rmse)) %>%
  ungroup()
# results_methode3 <- results_methode3 %>%
#   mutate(mean_true_ll = factor(round(mean_true_ll, 2), levels = sort(unique(round(mean_true_ll, 2)))),
#          mean_true_rmse = factor(round(mean_true_rmse, 2), levels = sort(unique(round(mean_true_rmse, 2)))))
# 
# # Fusionner toutes les valeurs uniques de mean_true_rmse pour harmoniser les axes
# all_rmse_values <- unique(c(levels(results_methode1$mean_true_rmse),
#                             levels(results_methode2$mean_true_rmse),
#                             levels(results_methode3$mean_true_rmse)))

# Convertir les valeurs en numérique, trier les modalités, puis les reconvertir en facteur
#all_rmse_values <- sort(as.numeric(all_rmse_values))

# Appliquer ces valeurs aux 3 datasets pour harmoniser l'axe des x
# results_methode1$mean_true_rmse <- factor(results_methode1$mean_true_rmse, levels = all_rmse_values)
# results_methode2$mean_true_rmse <- factor(results_methode2$mean_true_rmse, levels = all_rmse_values)
# results_methode3$mean_true_rmse <- factor(results_methode3$mean_true_rmse, levels = all_rmse_values)

# Ajouter une colonne pour identifier chaque méthode
results_methode1$method <- "Type de déviation 1"
results_methode2$method <- "Type de déviation 2"
results_methode3$method <- "Type de déviation 3"
results_methode2=rename(results_methode2,"dev_prob"=sd_value)
results_methode2$dev_prob <- factor(results_methode2$dev_prob)
# Fusionner les trois jeux de données
full_data <- bind_rows(results_methode1, results_methode2, results_methode3)
# Tracer les boxplots avec facettes des types en haut et des méthodes à gauche
ggplot(full_data, aes(x = mean_true_rmse, y = MCE, fill = type, group=dev_prob)) +
  geom_boxplot(width = 0.03) +  # Augmente la largeur des boxplots
  scale_y_continuous(limits = c(0, 0.65)) +
  scale_x_continuous(limits = c(-0.02, 0.33)) +
  labs(x = "Moyenne vraie RMSE", y = "MCE") +
  facet_grid(method ~ type,switch = "y", scales = "free_x")  +  # Facettes : type en haut, méthode à gauche
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 14),  # Rotation et taille ajustée des labels X
    strip.background = element_rect(fill = "grey80", color = "black"),  # Fond des titres pour séparer les facettes
    strip.text = element_text(face = "bold"),
    strip.placement = "outside", # Titres en gras
    panel.spacing = unit(2, "lines"),
    legend.position = "none",
    panel.border = element_rect(size = 2, color = "black", fill = NA)  # Bordure autour des facettes
  )
