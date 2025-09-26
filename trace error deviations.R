library(dplyr)

# Sélectionner les 2000 premières lignes pour chaque valeur de dev_prob
# results_methode1_uniforme <- results_methode1_uniforme %>%
#   group_by(dev_prob) %>%
#   slice_head(n = 2000) %>%
#   ungroup()
# results_methode3_uniforme <- results_methode3_uniforme %>%
#   group_by(dev_prob) %>%
#   slice_head(n = 2000) %>%
#   ungroup()
results_methode1_uniforme_test$error=abs(results_methode1_uniforme_test$error)
library(ggplot2)
library(RColorBrewer)

# Créer une palette de 9 couleurs dans la gamme "YlGnBu"
colors <- brewer.pal(n = 9, name = "YlGnBu")

# Convertir dev_prob en facteur pour l’esthétique de couleur
results_methode1_uniforme_test$dev_prob <- as.factor(results_methode1_uniforme_test$dev_prob)
#results_prop_estimee_methode1_u$dev_prob <- as.factor(results_prop_estimee_methode1_u$dev_prob)
par(mfrow=c(1,3))

g1 <- ggplot(results_methode1_uniforme_test, aes(x=prob, y = error, color=dev_prob)) +
  geom_point(alpha = 0.5) +
  geom_abline(slope = 0, intercept = 0, color = "red", linetype = "dashed") + 
  scale_y_continuous(limits = c(0,0.5)) +
  scale_color_manual(name=bquote("Intensités"~theta),values = c("black",colors[5:7])) +
  labs(
    title ="",
    x = expression(pi),
    y = bquote("|"~ pi~"-"~p~"|")
  ) +
  theme_minimal()+
  theme(
    legend.position = c(0.9, 0.85)
  )
results_methode2_uniforme_test$dev_prob <- as.factor(results_methode2_uniforme_test$dev_prob)
results_methode2_uniforme_test$error=abs(results_methode2_uniforme_test$error)

g2 <- ggplot(results_methode2_uniforme_test[results_methode2_uniforme_test$dev_prob=="0.5",], aes(x = prob, y = error, color=dev_prob)) +
  geom_point(alpha = 0.5) +
  geom_abline(slope = 0, intercept = 0, color = "red", linetype = "dashed") + 
  scale_y_continuous(limits = c(0,0.5)) +
  scale_color_manual(name=bquote("Intensité"~sigma),values = colors[7]) +
  labs(
    title ="",
    x = expression(pi),
    y = bquote("|"~ pi~"-"~p~"|")
  ) +
  theme_minimal() +
  theme(
    legend.position = c(0.9, 0.96)
  )
results_methode3_uniforme_test$dev_prob <- as.factor(results_methode3_uniforme_test$dev_prob)
results_methode3_uniforme_test$error=abs(results_methode3_uniforme_test$error)

# Table de correspondance dev_prob → delta1 & delta2
delta_map <- data.frame(
  dev_prob = c("0%", "5%", "10%", "20%", "26.6%", "33%"),
  delta1 = c(1, 1.075, 1.15, 1.3, 1.4, 1.5),
  delta2 = c(1, 0.92, 0.85, 0.7, 0.6, 0.5)
)


# results_methode3_uniforme_test <- results_methode3_uniforme_test %>%
#   left_join(delta_map, by = "dev_prob") %>%
#   mutate(dev = paste0("δ₁ = ", delta1, " & δ₂ = ", delta2))

g3 <- ggplot(results_methode3_uniforme_test, aes(x = prob, y = error, color=dev)) +
  geom_point(alpha = 0.5) +
  geom_abline(slope = 0, intercept = 0, color = "red", linetype = "dashed") + 
  scale_y_continuous(limits = c(0,0.5)) +
  scale_color_manual(name=bquote("Intensités"~delta),values = c("black",colors[3:7]),labels=c(
    expression(delta[1] == 1 ~ "&" ~ delta[2] == 1),
    expression(delta[1] == 1.075 ~ "&" ~ delta[2] == 0.92),
    expression(delta[1] == 1.15 ~ "&" ~ delta[2] == 0.85),
    expression(delta[1] == 1.3 ~ "&" ~ delta[2] == 0.7),
    expression(delta[1] == 1.4 ~ "&" ~ delta[2] == 0.6),
    expression(delta[1] == 1.5 ~ "&" ~ delta[2] == 0.5)
  )) +
  labs(
    title ="",
    x = expression(pi),
    y = bquote("|"~ pi~"-"~p~"|")
  ) +
  theme_minimal() +
  theme(
    legend.position = c(0.3, 0.80)
  )
library(patchwork)
 (g1 | g2 | g3)  
#& theme(legend.position = "bottom")
