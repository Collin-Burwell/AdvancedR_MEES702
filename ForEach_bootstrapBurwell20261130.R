##Exercise 4----

set.seed(100)
oysters <- rnorm(100, mean = 78, sd = 14)
workers <- 2L


boot_mean_foreach <- function(x, n_boot = 1000, workers = 2L, seed = 702) {
  # Bind the function to the local environment, as
  # foreach(...) doRNG::%dorng% { ... } throws a syntax error
  `%dorng%` <- doRNG::`%dorng%`
  
  cl <- parallel::makeCluster(workers, type = "PSOCK")
  on.exit({
    tryCatch(parallel::stopCluster(cl), finally = foreach::registerDoSEQ())
  }, add = TRUE)
  doParallel::registerDoParallel(cl)
  
  foreach::foreach(i = seq_len(n_boot), .combine = c, .export = "x",
                   .noexport = "x", .options.RNG = seed) %dorng% {
                     n <- length(x)
                     mean(x[sample.int(n, n, replace = TRUE)])
                   }
}


mean4 = boot_mean_foreach(oysters, workers = workers)

mean5 = boot_mean_foreach(oysters, workers = workers)

identical(mean4, mean5)

means6 <- boot_mean_foreach(oysters, workers = 4)

identical(mean4, means6)

quantile(mean4, c(0.025, 0.975))

quantile(mean5, c(0.025, 0.975))

quantile(means6, c(0.025, 0.975))



#Exercise 5: furrr, useful for map function----
set.seed(100)
oysters <- rnorm(100, mean = 78, sd = 14)
workers <- 2L

library(future)

library(furrr)

boot_mean_future <- function(x, n_boot = 1000, workers = 2L, seed = 702) {
  old_plan <- future::plan("list")
  on.exit(future::plan(old_plan), add = TRUE)
  future::plan(future::multisession, workers = workers)
  
  furrr::future_map_dbl(
    seq_len(n_boot),
    function(i) {
      n <- length(x)
      mean(x[sample.int(n, n, replace = TRUE)])
    },
    .options = furrr::furrr_options(seed = seed)
  )
}

mean7 <- boot_mean_future(oysters)

mean8<- boot_mean_future(oysters)

identical(mean7, mean8)


identical(mean7, means6)


mean9 = boot_mean_future(oysters, workers = 10)
identical(mean9,mean8)

quantile(mean9, c(0.025, 0.975))
