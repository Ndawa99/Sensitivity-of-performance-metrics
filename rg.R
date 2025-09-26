rg <- function(Y, estimated_probs, num_groups = 10) {
  # Utiliser le test de Hosmer-Lemeshow pour obtenir les effectifs attendus et observés
  test_result <- hoslem.test(Y, estimated_probs, g = num_groups)
  
  exp_counts <- test_result$expected[,"yhat1"]
  obs_counts <- test_result$observed[,"y1"]
  group_size <- test_result$observed[,"y1"] + test_result$observed[,"y0"]
  
  # Tracer le diagramme de fiabilité
  plot(exp_counts/group_size, obs_counts/group_size, 
       type = "b", lwd = 1.5, col = "blue", 
       xlab = "Estimated probabilities", ylab = "Observed proportions", 
       xlim = c(0,1), ylim = c(0,1), main = "Reliability diagram (Calibration curve)")
  abline(a = 0, b = 1, lty = "dashed")
  points(mean(estimated_probs), mean(Y), pch = 19, col = "red")
}

# Pour utiliser la fonction :
# plot_reliability_data(Y, estimated_probs_vector)
