#Profiling

library(profvis)
library(bench)
library(microbenchmark)

set.seed(702)
oyster_heights <- rnorm(500, mean = 78, sd = 14)

# 1. Slow implementation (data.frame subsetting + growing vector)
boot_mean_slow <- function(x, n_boot = 2000) {
  boot_means <- numeric(0)
  df <- data.frame(val = x)
  
  for (i in seq_len(n_boot)) {
    resampled_df <- df[sample(nrow(df), size = nrow(df), replace = TRUE), , drop = FALSE]
    boot_means <- c(boot_means, mean(resampled_df$val))
  }
  return(boot_means)
}

system.time( {x = rnorm(10^9)})##compare fxn runtimes

profvis::profvis(boot_mean_slow(oyster_heights, 3000), interval =  0.005)

##Dataframe step is longest. Try to optimize by removing data frame function

boot_mean_mod1 <- function(x, n_boot = 2000) {
  boot_means <- numeric(0)
  # df <- data.frame(val = x)
  
  for (i in seq_len(n_boot)) {
    #resampled_df <- df[sample(length(x), size = length(x), replace = TRUE), , drop = FALSE]
    
    resampled_val = sample(x, replace = TRUE) |> mean()
    boot_means <- c(boot_means, resampled_val)
  }
  return(boot_means)
}


boot_mean_mod2 <- function(x, n_boot = 2000) {
  boot_means <- numeric(0)
  # df <- data.frame(val = x)
  
  for (i in seq_len(n_boot)) {
    #resampled_df <- df[sample(length(x), size = length(x), replace = TRUE), , drop = FALSE]
   for (i in seq_len(n_boot)){ 
    resampled_val = sample(x, replace = TRUE) |> mean()
    boot_means <- c(boot_means, resampled_val)}
  }
  return(boot_means)
}

profvis(boot_mean_mod1(oyster_heights))
profvis(boot_mean_mod2(oyster_heights))

microbenchmark::microbenchmark(
  
  v1 = boot_mean_slow(oyster_heights, nboot = 3000),
  v2 = boot_mean_mod1(oyster_heights, nboot = 3000),
  v3 = boot_mean_mod2(oyster_heights, nboot = 3000),
  times = 5
)

bench::mark( v1 = boot_mean_slow(oyster_heights, nboot = 3000),
             v2 = boot_mean_mod1(oyster_heights, nboot = 3000),
             v3 = boot_mean_mod2(oyster_heights, nboot = 3000),
             check = FALSE, iterations = 5)