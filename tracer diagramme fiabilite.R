#Chargement des fichiers
library(ggplot2)
library(dplyr)
library(patchwork)
liste_csv <- list.files(path = "./", pattern = "\\.csv$", full.names = TRUE)
for (file_path in liste_csv) {
  #récupération du nom de chaque fichier et ajout 
  file_name <- tools::file_path_sans_ext(basename(file_path))
  assign(file_name, readr::read_csv(file_path))
}

# Ajoutez une variable pour identifier le type de distribution de probabilité simulée
results_prop_estimee_methode2_asymetrie$type <-"asymétrique"
results_prop_estimee_methode1_asymetrie$type <-"asymétrique"
results_prop_estimee_methode3_asymetrie$type <-"asymétrique"
results_prop_estimee_methode2_cloche$type <-"cloche"    
results_prop_estimee_methode1_cloche$type <-"cloche"     
results_prop_estimee_methode3_cloche$type <-"cloche"      
results_prop_estimee_methode2_u$type <-"u"       
results_prop_estimee_methode1_u$type <-"u"      
results_prop_estimee_methode3_u$type <-"u"       
results_prop_estimee_methode2_uniforme$type <-"uniforme"    
results_prop_estimee_methode1_uniforme$type <-"uniforme"  
results_prop_estimee_methode3_uniforme$type <-"uniforme"  

# On combine les résultats en 3 jeux de données
results_prop_estimee_methode3 <-rbind(results_prop_estimee_methode3_asymetrie, results_prop_estimee_methode3_cloche, results_prop_estimee_methode3_u,results_prop_estimee_methode3_uniforme)
results_prop_estimee_methode2 <- rbind(results_prop_estimee_methode2_asymetrie, results_prop_estimee_methode2_cloche, results_prop_estimee_methode2_u,results_prop_estimee_methode2_uniforme)
results_prop_estimee_methode1 <- rbind(results_prop_estimee_methode1_asymetrie, results_prop_estimee_methode1_cloche, results_prop_estimee_methode1_u,results_prop_estimee_methode1_uniforme)
results_prop_estimee_methode3$dev_prob <- factor(results_prop_estimee_methode3$dev_prob, levels = c("0%","5%", "10%","20%","26.6%","33%"))
results_prop_estimee_methode2$sd_value <- factor(results_prop_estimee_methode2$sd_value, levels = c("0", "0.2", "0.5", "1", "2"), labels=c("0", "0,2", "0,5", "1", "2"))
results_prop_estimee_methode1$dev_prob <- factor(results_prop_estimee_methode1$dev_prob, levels = c("1","3/4", "2/4","1/4"))
results_prop_estimee_methode3$type <- factor(results_prop_estimee_methode3$type, levels = c("u","asymétrique", "uniforme","cloche"))
results_prop_estimee_methode2$type <- factor(results_prop_estimee_methode2$type, levels = c("u","asymétrique", "uniforme","cloche"))
results_prop_estimee_methode1$type <- factor(results_prop_estimee_methode1$type, levels = c("u","asymétrique", "uniforme","cloche"))

results_prop_estimee_methode1 <- results_prop_estimee_methode1 %>%
  group_by(dev_prob, type) %>%
  mutate(mean_true_rmse=mean(moy_true_rmse)) %>%
  ungroup()
results_prop_estimee_methode1 <- results_prop_estimee_methode1 %>%
  mutate(mean_true_rmse = factor(round(mean_true_rmse, 2), levels = sort(unique(round(mean_true_rmse, 2)))))
results_prop_estimee_methode2<- results_prop_estimee_methode2 %>%
  group_by(sd_value, type) %>%
  mutate(mean_true_rmse=mean(moy_true_rmse)) %>%
  ungroup()
results_prop_estimee_methode2<- results_prop_estimee_methode2 %>%
  mutate(mean_true_rmse = factor(round(mean_true_rmse, 2), levels = sort(unique(round(mean_true_rmse, 2)))))
results_prop_estimee_methode3 <- results_prop_estimee_methode3 %>%
  group_by(dev_prob, type) %>%
  mutate(mean_true_rmse=mean(moy_true_rmse)) %>%
  ungroup()
results_prop_estimee_methode3 <- results_prop_estimee_methode3 %>%
  mutate(mean_true_rmse = factor(round(mean_true_rmse, 2), levels = sort(unique(round(mean_true_rmse, 2)))))

# Fusionner toutes les valeurs uniques de mean_true_rmse pour harmoniser les axes
all_rmse_values <- unique(c(levels(results_prop_estimee_methode1$mean_true_rmse),
                            levels(results_prop_estimee_methode2$mean_true_rmse),
                            levels(results_prop_estimee_methode3$mean_true_rmse)))

# Convertir les valeurs en numérique, trier les modalités, puis les reconvertir en facteur
all_rmse_values <- sort(as.numeric(all_rmse_values))

# Appliquer ces valeurs aux 3 datasets pour harmoniser l'axe des x
results_prop_estimee_methode1$mean_true_rmse <- factor(results_prop_estimee_methode1$mean_true_rmse, levels = all_rmse_values)
results_prop_estimee_methode2$mean_true_rmse <- factor(results_prop_estimee_methode2$mean_true_rmse, levels = all_rmse_values)
results_prop_estimee_methode3$mean_true_rmse <- factor(results_prop_estimee_methode3$mean_true_rmse, levels = all_rmse_values)


#-------------------------------------------------------Tracé sans les RMSE--------------------------------------------#
#je veux mettre les facteurs dans le titre du graphique 
results_prop_estimee_methode1 <- results_prop_estimee_methode1 %>%
  mutate(facet_label = paste0("theta == ", dev_prob))
results_prop_estimee_methode2 <- results_prop_estimee_methode2 %>%
  mutate(
    sd_label = dplyr::recode_factor(
      as.character(sd_value),
      "0"   = "0",
      "0.2" = "0,2",
      "0.5" = "0,5",
      "1"   = "1",
      "2"   = "2"
    ),
    facet_label = paste0("sigma == '", sd_label, "'"))
    
results_prop_estimee_methode3 <- results_prop_estimee_methode3 %>%
  mutate(
    facet_label = dplyr::case_when(
      dev_prob == "0%"    ~ "delta[1] == '1' ~ '  &  ' ~ delta[2] == '1'",
      dev_prob == "5%"    ~ "delta[1] == '1,075' ~ '  &  ' ~ delta[2] == '0,925'",
      dev_prob == "10%"   ~ "delta[1] == '1,15'  ~ '  &  ' ~ delta[2] == '0,85'",
      dev_prob == "20%"   ~ "delta[1] == '1,3'   ~ '  &  ' ~ delta[2] == '0,7'",
      dev_prob == "26.6%" ~ "delta[1] == '1,4'   ~ '  &  ' ~ delta[2] == '0,6'",
      dev_prob == "33%"   ~ "delta[1] == '1,5'   ~ '  &  ' ~ delta[2] == '0,5'"
    )
  )


#Je veux rajouter les RMSE dans les graphiques
rmse_labels <- results_prop_estimee_methode1%>%
  group_by(type, facet_label) %>%
  slice(1) %>%
  ungroup() %>%
  mutate(
    label = paste0("Vraie","~RMSE==", round(moy_true_rmse, 3))
  )


ggplot(results_prop_estimee_methode1, aes(x = moy_group_estimee, y = taux_observe,color = factor(type))) +
  geom_line() +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "black")+
  facet_grid(type ~ facet_label, labeller=label_parsed) +
  geom_text(data = rmse_labels, aes(x = 0.3, y = 0.05, label = label), inherit.aes = FALSE, parse = TRUE, size = 4,hjust = 0) +
  labs(title = "",
       x = "Probabilités prédites",
       y = "Proportions observées") +
  theme_minimal()+
  guides(color = guide_legend(title = NULL))

results_prop_estimee_methode1$facet_label<- factor(results_prop_estimee_methode1$facet_label,levels = c("theta == 1","theta == 3/4","theta == 2/4","theta == 1/4"))
ggplot(results_prop_estimee_methode1, aes(x = moy_group_estimee, y = taux_observe, color = factor(type))) +
  geom_line() +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "black")+
  facet_grid(type ~ facet_label, labeller=label_parsed) +
  geom_text(data = rmse_labels, aes(x = 0.4, y = 0.05, label = label), inherit.aes = FALSE, parse = TRUE, size = 4,hjust = 0) +
  labs(title = "",
       x = "Probabilités prédites",
       y = "Proportions observées") +
  theme_minimal()+
  guides(color = guide_legend(title = NULL))
results_prop_estimee_methode1$facet_label<- factor(results_prop_estimee_methode2$facet_label,levels = c("sigma == 0","sigma == 0.1","sigma == 0.5","sigma == 1","sigma == 2"))

ggplot(results_prop_estimee_methode2, aes(x = moy_group_estimee, y = taux_observe, color = factor(type))) +
  geom_line() +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "black")+
  facet_grid(type ~ facet_label, labeller=label_parsed) +
  geom_text(data = rmse_labels, aes(x = 0.3, y = 0.05, label = label), inherit.aes = FALSE, parse = TRUE, size = 4,hjust = 0) +
  labs(
    x = "Probabilités prédites",
    y = "Proportions observées") +
  theme_minimal()+
  guides(color = guide_legend(title = NULL))


#-----------------------------------------------tracé avec les RMSE en ordonnée------------------------------------#
rmse_labels <- results_prop_estimee_methode1 %>%
  distinct(dev_prob, moy_true_rmse) %>% 
  mutate(label = paste0("RMSE = ", round(moy_true_rmse, 3))) %>%
  pull(label, name = dev_prob) 


# Génération du diagramme avec les facettes mises à jour
ggplot(results_prop_estimee_methode1, aes(x = moy_group_estimee, y = taux_observe, color = factor(type))) +
  geom_line() +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "black") +
  facet_grid(type ~ dev_prob, labeller = labeller(dev_prob = rmse_labels)) +
  labs(title = "",
       x = "Probabilités prédites",
       y = "Proportions observées") +
  theme_minimal()+
  theme(legend.position = "none")

