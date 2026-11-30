
#Simulations, bootstrap, parallel computing

install.packages(c("foreach", "doParallel", "doRNG", "future", "furrr"))



#Monte Carlo runs are independent

#Useful when there is a lack of theory to forecast a situation

# One simulated sample, using known population parameters
one_mean <- function(n = 30) {
  mean(rnorm(n, mean = 78, sd = 14))
}

##Each run is a simulated sample of n values

set.seed(702)
means <- replicate(1000, one_mean())
head(means)
length(means)
##This code (from set.seed on) makes sampling reproducible and replicates one mean 1000 times. This makes results defensible, keeps figures the same

mean(means) #77.9141
sd(means) #2.618604

#Theoretical SE
14 / sqrt(30) #2.556039
sd(means) / sqrt(length(means)) #0.08280751 ##Error for AVERAGE of means, not individual means


set.seed(702)
means_again <- replicate(1000, one_mean())

identical(means, means_again) #T

bad_means <- replicate(10, {
  set.seed(702)
  one_mean()
})

identical(bad_means, means) #FALSE, because set.seed was replicated, so each sample has the seed reset and all values are equal. 

#MC t-test

one_ttest <- function(x){x = rnorm(n = 15)
t.test(x)$p.value}

set.seed(702)
t_res <- replicate(1000, {
  one_ttest()
})

mean(t_res<0.05)##Proportion insignificant (false rejections in this case)

one_ttest <- function(x){x = rt(n = 15, df = 5)
t.test(x)$p.value}

set.seed(702)
t_res <- replicate(1000, {
  one_ttest()
})

mean(t_res<0.05) #Also works well with t-distribution. Empirical level of the test is proportion of rejection given null is true. 

#Empirical power 
one_ttest <- function(x){x = rt(n = 15, df = 5)+1 ##This time, adjust to create conditions where null should be rejected
t.test(x)$p.value}

set.seed(702)
t_res <- replicate(1000, {
  one_ttest()
})

mean(t_res<0.05) ##Null rightly rejected 82.3 percent of the time


##Exercise 2----

MC = 1000

for(i in MC){
  x = rt(n = 15, df = 5)+2
  t.res(i) = t.test(x)$p.value
}##Equivalent to replicate()

t_res = sapply(1:MC, function (i) {
  x = rt(n = 15, df = 5)+2
  t.test(x)$p.value
})##Another option. Remember to set.seed before each!
  
  
##This time, sample given to us. We do not know the underlying data generation process, or cannot recreate it b/c we do not know how the statistic will behave. SO, we resample from the data we have with replacement

set.seed(100)
oysters <- rnorm(100, mean = 78, sd = 14)
# Treat oysters as the observed sample from this point onward.


n <- length(oysters)
indices <- sample.int(n, size = n, replace = TRUE)
head(indices)
resampled_oysters <- oysters[indices] # could use sample() also but this is better to ensure function works as intended
mean(resampled_oysters)



boot_mean_loop <- function(x, n_boot = 1000) {
  n <- length(x)
  boot_means <- numeric(n_boot)
  for (i in seq_len(n_boot)) {
    indices <- sample.int(n, size = n, replace = TRUE)
    boot_means[i] <- mean(x[indices])
  }
  return(boot_means)
}

set.seed(702)

boot_means = boot_mean_loop(oysters)
hist(boot_means)
head(boot_means)
length(boot_means)

set.seed(702)
boot_means2=boot_mean_loop(oysters)
identical(boot_means,boot_means2) 


quantile(boot_means, c(0.025, 0.975)) ##Finds points on histogram where the observations below represent 2.5% and 97.5% respectively. Report as "95% bootstrap confidence interval for the mean"

#Sample mean: 
mean(oysters)

##Exercise 3: Parallel computation----

library(parallel)

set.seed(100)
oysters <- rnorm(100, mean = 78, sd = 14)

# Detect logical CPU cores on the machine
parallel::detectCores()

# Set the number of workers
workers <- 2L


boot_mean_psock <- function(x, n_boot = 1000, workers = 2L, seed = 702) {
  cl <- parallel::makeCluster(workers, type = "PSOCK")
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterExport(cl, "x", envir = environment())
  parallel::clusterSetRNGStream(cl, iseed = seed)
  
  results <- parallel::parLapply(cl, seq_len(n_boot), function(i) {
    n <- length(x)
    # Draw indices and calculate one bootstrap mean, as in Exercise 2.
    
    indices <- sample.int(n, size = n, replace =T)
    mean(x[indices])
    
  })
  
  # parLapply() returns a list; turn it into a numeric vector
  unlist(results, use.names = FALSE)
}



Psock_means1 = boot_mean_psock(oysters, workers=workers, seed = 702)



Psock_means2 = boot_mean_psock(oysters, workers=workers, seed = 702)

identical(Psock_means1,Psock_means2)

quantile(Psock_means1, c(0.025, 0.975))





set.seed(702)
system.time(boot_mean_loop(oysters, n_boot = 10000))

system.time(boot_mean_psock(oysters, workers = workers, n_boot = 10000))##Takes longer in this case because computations are simple

alpha = 0.05

quantile(boot_means, probs = c(alpha/2,1-alpha/2))
quantile(boot_means2, probs = c(alpha/2,1-alpha/2))

boot_means3 <- boot_mean_psock(oysters, workers = 4)

identical(boot_means3, boot_means2)##Worker number can create nonreproducible results between fxns with different numbers of workers



