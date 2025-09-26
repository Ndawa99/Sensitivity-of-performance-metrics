Decomposition_brier <- function(y, prob, g=10, group){
  base = cbind(y, prob)
  base = as.data.frame(base)
  base = base[order(base$prob),]
  moyenne_generale=mean(base$y)
  N <- nrow(base)
  n <- length(prob)/g 
  uncertainty <- moyenne_generale*(1-moyenne_generale)
  
  if (group == 'Uniform'){
    split_base = split(base, rep(1:ceiling(N/n), each=n, length.out=N))
  }else{ # fixed-width binning, equal intervals
    split_base = split(base, cut(base$prob, seq(0,1,1/g), include.lowest=TRUE))
    split_base = split_base[sapply(split_base, nrow)>0]

  }
  resolution <- 0
  reliability <- 0
    for (i in 1:length(split_base)){
    q_var_inter=nrow(split_base[[i]])*(mean(split_base[[i]]$y)-moyenne_generale)^2
    q_reliability=nrow(split_base[[i]])*(mean(split_base[[i]]$prob)-mean(split_base[[i]]$y))^2
    resolution <- resolution + q_var_inter
    reliability <- reliability + q_reliability
    }
  resolution <- resolution / N
  reliability <- reliability / N
  uncertainty <- uncertainty 
  result <- list(resolution = resolution, reliability = reliability, uncertainty = uncertainty)
  return(result)
}

y <- c(0, 1, 1, 0, 1, 0, 1, 1, 0, 0)
prob <- c(0.2, 0.8, 0.6, 0.3, 0.7, 0.1, 0.9, 0.5, 0.4, 0.3)
Decomposition_brier(y, prob, g = 3, group="")
library(SpecsVerification)
BrierDecomp(prob, y, bins = 3, bias.corrected = FALSE)
print(result)
  
result$resolution
