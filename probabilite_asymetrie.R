#----------------chargement des fichiers nécessaire---------------------------------------------------
setwd(dirname(rstudioapi::getSourceEditorContext()$path))
library(SpecsVerification)
library(dplyr)
library(VGAM)
source('./mce_ece.R')
source('./brier_score.R')
source('./auc.R')
source('./cox.R')
source('./ici.R')
#------------------Initialisation des variables d'itération-------------------------------------------
N <- 1000
para_method_1 <- c("1","3/4","2/4","1/4")
para_method_2 <- c(0, 0.2, 0.5, 1, 2) 
para_method_3 <-c("0%","20%","26.6%","5%", "10%", "33%")
log_loss <- function(actual, predicted) {
  loss <- - mean(actual * log(predicted) + (1 - actual) * log(1 - predicted))
  
  return(loss)
}
n <- 2000
alpha_asym = 0.8 #SD 0.2113 odds 1/3
beta_asym = 2.4
prop_train <- 0.5
#------------------Initialisation des bases de données---------------------------------------

#****M1
results_methode1_asymetrie <- data.frame(
  dev_prob = character(),
  true_ll=numeric(),
  AUC= numeric(),
  Cab_large = numeric(),
  Brier=numeric(),
  ECE=numeric(),
  stringsAsFactors = FALSE
)
#****M2
results_methode2_asymetrie<- data.frame(
  sd_value = numeric(),
  true_ll=numeric(),
  AUC= numeric(),
  Cab_large = numeric(),
  Brier=numeric(),
  ECE=numeric(),
  stringsAsFactors = FALSE
)
results_methode3_asymetrie <- data.frame(
  dev_prob = character(),
  true_ll=numeric(),
  AUC= numeric(),
  Cab_large = numeric(),
  Brier=numeric(),
  ECE=numeric(),
  stringsAsFactors = FALSE
)

results_prop_estim_methode1 <- data.frame(
  iteration=numeric(),
  sd_value=numeric(),
  taux_observe=numeric(),
  moy_group_estimee=numeric(),
  stringsAsFactors = FALSE
)
results_prop_estim_methode2 <- data.frame(
  iteration=numeric(),
  sd_value=numeric(),
  taux_observe=numeric(),
  moy_group_estimee=numeric(),
  stringsAsFactors = FALSE
)
results_prop_estim_methode3 <- data.frame(
  iteration=numeric(),
  sd_value=numeric(),
  taux_observe=numeric(),
  moy_group_estimee=numeric(),
  stringsAsFactors = FALSE
)
#------------------------#Fonctions de déviation--------------------------------------------------
#Déviation methode 1
deviation_methode1<- function (X) {
  prob_devie1=plogis(X*3/4)
  prob_devie2=plogis(X*2/4)
  prob_devie3=plogis(X*1/4)
  
  list(prob_devie1=prob_devie1, prob_devie2=prob_devie2,prob_devie3=prob_devie3)
}
#Déviation methode 2
add_noise_to_prob <- function(p, mean = 0, sd = 30){
  logit_p <- log(p/(1-p))
  noisy_logit_p <- logit_p + rnorm(length(p), mean, sd)
  noisy_p <- exp(noisy_logit_p) / (1 + exp(noisy_logit_p))
  return(noisy_p)
}
#Deviation methode3
deviation_methode3 <- function(prob, q_vals) {
  dev_prob_1 <- prob
  dev_prob_1[prob < q_vals[1]] <- dev_prob_1[prob < q_vals[1]] * 1.3
  dev_prob_1[prob >= q_vals[2]] <- dev_prob_1[prob >= q_vals[2]] * 0.7
  
  dev_prob_2 <- prob
  dev_prob_2[prob < q_vals[1]] <- dev_prob_2[prob < q_vals[1]] * 1.4
  dev_prob_2[prob >= q_vals[2]] <- dev_prob_2[prob >= q_vals[2]] * 0.6
  
  dev_prob_3 <- prob
  dev_prob_3[prob < q_vals[1]] <- dev_prob_3[prob < q_vals[1]] * 1.075
  dev_prob_3[prob >= q_vals[2]] <- dev_prob_3[prob >= q_vals[2]] * 0.925
  
  dev_prob_4 <- prob
  dev_prob_4[prob < q_vals[1]] <- dev_prob_4[prob < q_vals[1]] * 1.15
  dev_prob_4[prob >= q_vals[2]] <- dev_prob_4[prob >= q_vals[2]] * 0.85
  
  dev_prob_5 <- prob
  dev_prob_5[prob < q_vals[1]] <- dev_prob_5[prob < q_vals[1]] * 1.5
  dev_prob_5[prob >= q_vals[2]] <- dev_prob_5[prob >= q_vals[2]] * 0.5
  
  list(dev_prob_1 = dev_prob_1, dev_prob_2 = dev_prob_2,dev_prob_3 = dev_prob_3,dev_prob_4 = dev_prob_4, dev_prob_5=dev_prob_5)
}
#--------------------------Création des vraies probabilités et label-----------------------------------------------------
#Initialisation : 
set.seed(123)
prob_dist_asymetrie <- rbeta(n=2000, shape1 = alpha_asym, shape2 = beta_asym)
X <- qlogis(prob_dist_asymetrie)



#-----------------Programme des déviations---------------------------------------------------------

#Fontion pour deviation methode 1
for (i in 1:N) {
  
  #1ère étape : les labels sont générées aléatoirement. On met l'aléa à partir de cette étape
  set.seed(i)
  y <- rbinom(n, 1, prob_dist_asymetrie)
  
  #2e étape : Maintenant que nous avons nos coefficients et probabilités estimées,il nous faut dévier les probabilités 
  for (dev in para_method_1) {
    dev_probs <- deviation_methode1(X)
    
    #3e étape : Gérer la déviation
    if (dev == "1") {
      prob_dev <- prob_dist_asymetrie
    }
    else if (dev == "3/4")  {
      prob_dev <- dev_probs$prob_devie1
    } else if (dev == "2/4") {
      prob_dev <- dev_probs$prob_devie2
    } else
    {
      prob_dev <- dev_probs$prob_devie3
    }
    
    #4e étape : Après avoir dévié nos probas, on rajoute dans la base de données nos probas déviées
    base_finale = data.frame(X, y,prob_dev = prob_dev, prob_dist_asymetrie=prob_dist_asymetrie)
    nb_train <- floor(prop_train * n)
    train_ind <- sort(sample(1:n, size = nb_train))
    base_train <- base_finale[train_ind, ]
    base_test <- base_finale
    base_test4 <- base_finale
    
    #5e étape : On calcule les indices associées
    true_rmse <- sqrt(mean((base_test$prob_dist_asymetrie-base_test$prob_dev)^2))
    True_ll <- log_loss(base_test$prob_dist_asymetrie,base_test$prob_dev)-log_loss(base_test$prob_dist_asymetrie, base_test$prob_dist_asymetrie)
    AUC <- auc(base_test$prob_dev,base_test$y)
    Cab_large <- mean(base_test$y)/mean(base_test$prob_dev)
    Brier<- brier_score(base_test$y, base_test$prob_dev)
    Reliability=brier_reliability(predictions=base_test$prob_dev,actual=base_test$y)
    Resolution = brier_resolution(predictions=base_test$prob_dev,actual=base_test$y)
    Uncertainty= brier_uncertainty(predictions=base_test$prob_dev,actual=base_test$y)
    ECE <- print(ece_mce(base_test$y, base_test$prob_dev, 10, 'C'))$ece
    MCE <- print(ece_mce(base_test$y, base_test$prob_dev, 10, 'C'))$mce
    Cox_slope <- print(cox_first_degree(base_test$y, base_test$prob_dev))$slope
    Cox_intercept <- print(cox_first_degree(base_test$y, base_test$prob_dev))$intercept
    ICI <- ici(base_test$y, base_test$prob_dev)
    taux <- ece_mce(base_test$y, base_test$prob_dev, 10, 'C')$taux[,1]
    estimee <- ece_mce(base_test$y, base_test$prob_dev, 10, 'C')$estimee
    # 6e étape : Maintenant nous stockons les résultats dans un data frame pour les indices
    temp_results <- data.frame(
      dev_prob = dev,
      true_ll=True_ll,
      true_rmse=true_rmse,
      AUC= AUC,
      Cab_large = Cab_large,
      Brier = Brier,
      Reliability=Reliability,
      Resolution = Resolution,
      Uncertainty= Uncertainty,
      ECE=ECE,
      MCE=MCE,
      Cox_slope=Cox_slope,
      Cox_intercept=Cox_intercept,
      ICI=ICI
    )
    temp_prop_estim <- data.frame(
      iteration=i,
      dev_prob=dev,
      taux_observe=taux,
      true_rmse=true_rmse,
      moy_group_estimee=estimee,
      stringsAsFactors = FALSE
    )
    results_methode1_asymetrie <- rbind(results_methode1_asymetrie, temp_results,row.names = NULL)
    results_prop_estim_methode1 <- rbind(results_prop_estim_methode1,temp_prop_estim, row.names=NULL)
  }
}
g3 <- ggplot(base_test4, aes(x = prob_dev, fill =as.factor(y) )) +
  geom_density(alpha = 0.5) +
  xlim(0, 1) +
  labs(x = "Asymmetric-shaped", 
       y = "") +
  scale_fill_manual(values = c("blue", "red"), name = "Labels") +
  theme_minimal()
results_rmse1_asymetrie <- results_methode1_asymetrie %>%
  group_by(dev_prob) %>%
  summarise(moy_true_rmse= mean(true_rmse),
            moy_true_ll = mean(true_ll))
# Enregistrement de la base pour tracer les diagrammes de fiabilité
results_prop_estim_methode1$group <- rep(1:10, each = 1)
result <- results_prop_estim_methode1 %>%
  group_by(dev_prob, group) %>%
  summarise(taux_observe = mean(taux_observe),
            moy_group_estimee = mean(moy_group_estimee),
            moy_true_rmse=mean(true_rmse),.groups="keep")
file_name <- "results_prop_estimee_methode1_asymetrie.csv"
write.csv(result, file = file_name, row.names = FALSE)

#Enregistrements de la base pour tracer les boxplots des indices

file_name <- "results_methode1_asymetrie.csv"
write.csv(results_methode1_asymetrie, file = file_name, row.names = FALSE)
#*************************************************************************************************************************#

#fonction pour Méthode 2
for (i in 1:N) {
  
  #1ère étape : les labels sont générées aléatoirement. On met l'aléa à partir de cette étape
  set.seed(i)
  y <- rbinom(n, 1, prob_dist_asymetrie)
  
  #2e étape : Maintenant que nous avons nos coefficients et probabilités estimées,il nous faut dévier les probabilités 
  for(sd_value in para_method_2) {
    #3e étape : Gérer la déviation
    prob_dev = add_noise_to_prob(prob_dist_asymetrie, sd=sd_value)
    #4e étape : Après avoir dévié nos probas, on rajoute dans la base de données nos probas déviées
    base_finale = data.frame(X, y,prob_dev = prob_dev,prob_dist_asymetrie=prob_dist_asymetrie)
    nb_train <- floor(prop_train * n)
    train_ind <- sort(sample(1:n, size = nb_train))
    base_train <- base_finale[train_ind, ]
    base_test <- base_finale
    
    #5e étape : On calcule les indices associées
    true_rmse <- sqrt(mean((base_test$prob_dist_asymetrie-base_test$prob_dev)^2))
    True_ll <- log_loss(base_test$prob_dist_asymetrie,base_test$prob_dev)-log_loss(base_test$prob_dist_asymetrie, base_test$prob_dist_asymetrie)
    AUC <- auc(base_test$prob_dev,base_test$y)
    Cab_large <- mean(base_test$y)/mean(base_test$prob_dev)
    Brier<- brier_score(base_test$y, base_test$prob_dev)
    Reliability=brier_reliability(predictions=base_test$prob_dev,actual=base_test$y)
    Resolution = brier_resolution(predictions=base_test$prob_dev,actual=base_test$y)
    Uncertainty= brier_uncertainty(predictions=base_test$prob_dev,actual=base_test$y)
    ECE <- print(ece_mce(base_test$y, base_test$prob_dev, 10, 'C'))$ece
    MCE <- print(ece_mce(base_test$y, base_test$prob_dev, 10, 'C'))$mce
    Cox_slope <- print(cox_first_degree(base_test$y, base_test$prob_dev))$slope
    Cox_intercept <- print(cox_first_degree(base_test$y, base_test$prob_dev))$intercept
    ICI <- ici(base_test$y, base_test$prob_dev)
    taux <- ece_mce(base_test$y, base_test$prob_dev, 10, 'C')$taux[,1]
    estimee <- ece_mce(base_test$y, base_test$prob_dev, 10, 'C')$estimee
    
    # 6e étape : Maintenant nous stockons les résultats dans un data frame pour les indices
    temp_results <- data.frame(
      sd_value = sd_value,
      true_ll=True_ll,
      true_rmse=true_rmse,
      AUC= AUC,
      Cab_large = Cab_large,
      Brier = Brier,
      Reliability=Reliability,
      Resolution = Resolution,
      Uncertainty= Uncertainty,
      ECE=ECE,
      MCE=MCE,
      Cox_slope=Cox_slope,
      Cox_intercept=Cox_intercept,
      ICI=ICI
    )
    temp_prop_estim <- data.frame(
      iteration=i,
      sd_value = sd_value,
      taux_observe=taux,
      true_rmse=true_rmse,
      moy_group_estimee=estimee,
      stringsAsFactors = FALSE
    )
    results_methode2_asymetrie <- rbind(results_methode2_asymetrie, temp_results,row.names = NULL)
    results_prop_estim_methode2 <- rbind(results_prop_estim_methode2,temp_prop_estim, row.names=NULL)
  }
}
results_rmse2_asymetrie <- results_methode2_asymetrie %>%
  group_by(sd_value) %>%
  summarise(moy_true_rmse= mean(true_rmse),
            moy_true_ll = mean(true_ll))

# Enregistrement de la base pour tracer les diagrammes de fiabilité
results_prop_estim_methode2$group <- rep(1:10, each = 1)
result <- results_prop_estim_methode2 %>%
  group_by(sd_value, group) %>%
  summarise(taux_observe = mean(taux_observe),
            moy_group_estimee = mean(moy_group_estimee),
            moy_true_rmse=mean(true_rmse),.groups="keep")
file_name <- "results_prop_estimee_methode2_asymetrie.csv"
write.csv(result, file = file_name, row.names = FALSE)
#Enregistrements de la base pour tracer les boxplots des indices
file_name <- "results_methode2_asymetrie.csv"
write.csv(results_methode2_asymetrie, file = file_name, row.names = FALSE)
#*************************************************************************************************************************#
#Fonction pour deviation methode3
for (i in 1:N) {
  
  #1ère étape : les labels sont générées aléatoirement. On met l'aléa à partir de cette étape
  set.seed(i)
  y <- rbinom(n, 1, prob_dist_asymetrie)
  
  #2e étape : Maintenant que nous avons nos coefficients et probabilités estimées,il nous faut dévier les probabilités 
  for (dev in para_method_3) {
    q_vals <- quantile(prob_dist_asymetrie, c(0.3333, 0.6667))
    dev_probs <- deviation_methode3(prob_dist_asymetrie, q_vals)
    
    #3e étape : Gérer la déviation
    if (dev == "0%") {
      prob_dev <- prob_dist_asymetrie
    }
    else if (dev == "20%")  {
      prob_dev <- dev_probs$dev_prob_1
    } else if (dev == "26.6%") {
      prob_dev <- dev_probs$dev_prob_2
    } else if (dev == "5%") {
      prob_dev <- dev_probs$dev_prob_3
    } else if(dev=="10%") { 
      prob_dev <- dev_probs$dev_prob_4
    } else { #dev=33%
      prob_dev <- dev_probs$dev_prob_5
    }
    
    #4e étape : Après avoir dévié nos probas, on rajoute dans la base de données nos probas déviées
    base_finale = data.frame(X, y,prob_dev = prob_dev,prob_dist_asymetrie=prob_dist_asymetrie)
    nb_train <- floor(prop_train * n)
    train_ind <- sort(sample(1:n, size = nb_train))
    base_train <- base_finale[train_ind, ]
    base_test <- base_finale
    
    #5e étape : On calcule les indices associées
    true_rmse <- sqrt(mean((base_test$prob_dist_asymetrie-base_test$prob_dev)^2))
    True_ll <- log_loss(base_test$prob_dist_asymetrie,base_test$prob_dev)-log_loss(base_test$prob_dist_asymetrie, base_test$prob_dist_asymetrie)
    AUC <- auc(base_test$prob_dev,base_test$y)
    Cab_large <- mean(base_test$y)/mean(base_test$prob_dev)
    Brier<- brier_score(base_test$y, base_test$prob_dev)
    Reliability=brier_reliability(predictions=base_test$prob_dev,actual=base_test$y)
    Resolution = brier_resolution(predictions=base_test$prob_dev,actual=base_test$y)
    Uncertainty= brier_uncertainty(predictions=base_test$prob_dev,actual=base_test$y)
    ECE <- print(ece_mce(base_test$y, base_test$prob_dev, 10, 'C'))$ece
    MCE <- print(ece_mce(base_test$y, base_test$prob_dev, 10, 'C'))$mce
    Cox_slope <- print(cox_first_degree(base_test$y, base_test$prob_dev))$slope
    Cox_intercept <- print(cox_first_degree(base_test$y, base_test$prob_dev))$intercept
    ICI <- ici(base_test$y, base_test$prob_dev)
    taux <- ece_mce(base_test$y, base_test$prob_dev, 10, 'C')$taux[,1]
    estimee <- ece_mce(base_test$y, base_test$prob_dev, 10, 'C')$estimee
    
    # 6e étape : Maintenant nous stockons les résultats dans un data frame pour les indices
    temp_results <- data.frame(
      dev_prob = dev,
      true_ll=True_ll,
      true_rmse=true_rmse,
      AUC= AUC,
      Cab_large = Cab_large,
      Brier = Brier,
      Reliability=Reliability,
      Resolution = Resolution,
      Uncertainty= Uncertainty,
      ECE=ECE,
      MCE=MCE,
      Cox_slope=Cox_slope,
      Cox_intercept=Cox_intercept,
      ICI=ICI
    )
    temp_prop_estim <- data.frame(
      iteration=i,
      dev_prob=dev,
      taux_observe=taux,
      true_rmse=true_rmse,
      moy_group_estimee=estimee,
      stringsAsFactors = FALSE
    )
    results_methode3_asymetrie <- rbind(results_methode3_asymetrie, temp_results,row.names = NULL)
    results_prop_estim_methode3 <- rbind(results_prop_estim_methode3,temp_prop_estim, row.names=NULL)
  }
}

# Enregistrement de la base pour tracer les diagrammes de fiabilité
results_prop_estim_methode3$group <- rep(1:10, each = 1)
result <- results_prop_estim_methode3 %>%
  group_by(dev_prob, group) %>%
  summarise(taux_observe = mean(taux_observe),
            moy_group_estimee = mean(moy_group_estimee),
            moy_true_rmse=mean(true_rmse),.groups="keep")
file_name <- "results_prop_estimee_methode3_asymetrie.csv"
result$dev_prob <- factor(result$dev_prob, levels = c("0%","5%", "10%","20%","26.6%","33%"))
write.csv(result, file = file_name, row.names = FALSE)

#Enregistrements de la base pour tracer les boxplots des indices
results_methode3_asymetrie$dev_prob <- factor(results_methode3_asymetrie$dev_prob, levels = c("0%","5%", "10%","20%","26.6%","33%"))
file_name <- "results_methode3_asymetrie.csv"
write.csv(results_methode3_asymetrie, file = file_name, row.names = FALSE)


