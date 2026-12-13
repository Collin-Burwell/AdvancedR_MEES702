# Collin Burwell
# MEES 702 Fast Function Homework
# 2026-12-07

##Function to optimize: ccf_boot()

##Input: two datasets of equal length in vector form. They must be at least 20 numbers long. Other inputs are optional. lag.max controls how long the output graph will be, plot controls the type of plot, level controls the confidence interval depicted by blue shading on graph, B controls number of bootstrap iterations, smooth controls if the graph interval lines should be smoothed, cl controls the number of cores used (by default it will run in parallel with 8 cores. It will run sequentially if changed to 1. Seed controls what the set.seed commands within the function are set to. There are other optional inputs represented by ... that modify ARest input)

#Output: By default, the output is a Pearson correlation graph of the x variable accounting for lag and the y variable over time with a blue region representing the 95% confidence interval. It is a test for autocorrelation. Graph types can be changed to Spearman or no graph. 

fast_functionv2 = function (x, y, lag.max = NULL, plot = c("Pearson", "Spearman", "none"), level = 0.95, B = 1000, smooth = FALSE, cl = 8L, seed = 702, ...) ##Set cl default to higher than 1L. 
  
  ##QA inputs, setup objects
{
  namex <- deparse(substitute(x))[1L]
  namey <- deparse(substitute(y))[1L]
  if (is.matrix(x) || is.matrix(y)) {
    stop("x and y should be univariate time series only.")
  }
  if (any(is.na(x)) || any(is.na(y))) {
    stop("data should not contain missing values.") 
  }
  
  if (!is.numeric(seed)) { #Added if statements to check that arguments are formatted correctly
    stop("Argument seed should be a numeric value")
  }
  if (!is.numeric(B) | B<=1) {
    stop("Argument B should be a numeric value greater than 1.")
  }
  if (!is.numeric(cl)) {
    stop("Argument cl should be a numeric value.")
  }
  if (!is.logical(smooth)) {
    stop("Argument smooth should be TRUE or FALSE")
  }
  if (!is.numeric(level)) {
    stop("Argument level should be a numeric value.")
  }
  if (length(x)!=length(y)) {
    stop("Ensure x and y inputs are equal length")
  }
  if (!is.null(lag.max)){
    if(!is.numeric(lag.max) | lag.max<=0 ) {
      stop("Argument lag.max should be a numeric value greater than zero or NULL.")
    }
  }
  nx <- length(x)
  ny <- length(y)
  B <- as.integer(B)
  if (B <= 0) {
    stop("number of bootstrap resamples B must be positive.")
  }
  if (length(x) < 20 | length(y) <20) {
    stop("Please input a longer time series. Inputs must be at least 20 values long. Small datasets cause unstable ar errors in arima.sim") #I found this error was common on data inputs smaller than 20 so added this check. 
  }
  if (length(x) < 50 | length(y) < 50) {
    warning("Small datasets can cause unstable ar errors in arima.sim.") #Added warning message in case the error can still happen with inputs larger than 20 values long
  }
  plt <- match.arg(plot)
  
  if(plt != "Pearson" & plt!="Spearman" & plt != "none"){
    stop("Argument plot must either be empty or be Spearman, Pearson, or none.") #Added check to ensure plot input is valid
  }
  bootparallel <- FALSE
  if (is.list(cl)) {
    bootparallel <- TRUE
    clStop <- FALSE
  }
  else {
    if (is.null(cl)) {
      cores <- parallel::detectCores()
    }
    else {
      cores <- cl
    }
    if (cores > 1) {
      bootparallel <- TRUE
      #cl <- parallel::makeCluster(cores, type = "PSOCK")
      #clStop <- TRUE
    }
  }
  if (parallel::detectCores() < cl) {
    stop("Decrease value of cl argument to accomodate number of free cores on your computer. The current value is:", cl) ##Add message to stop if number of requested cores is higher than available cores.
  }
  
 
  
  #Modify .cbind.ts to cbind 2
  
  cbind2 = function (sers, nmsers, ts.eps = getOption("ts.eps")) 
    ##Removed options to change Union, dataframe arguments b/c the 
    #parent function only uses union = T and dataframe = F
  {
    nulls <- vapply(sers, is.null, NA)
    sers <- sers[!nulls]
    sers <- lapply(sers, as.ts)
    nser <- length(sers)
    tsser <- vapply(sers, function(x) length(tsp(x)) > 0L, NA)
    tsps <- sapply(sers[tsser], tsp)
    freq <- mean(tsps[3, ])
    
    
    ##Removed checks already done by parent fxn for missing values and 
    #that input is time series (esp. b/c as.ts used later to ensure time 
    #series input)
    
    if (max(abs(tsps[3, ] - freq)) > ts.eps) 
      stop("not all series have the same frequency")
    
    eph <- exp((0+2i) * (pi * apply(tsps, 2L, function(tsp) (tsp[1L] * 
                                                               tsp[3L])%%1)))
    if (max(Mod(eph - mean(eph))) > ts.eps) 
      stop("not all series have the same phase")
    
    
    st <- max(tsps[1, ])
    en <- min(tsps[2, ])
    if (st > en) {
      warning("non-intersecting series")
      return(NULL)
    }
    
    p <- c(st, en, freq)
    n <- round(freq * (en - st) + 1)
    if (any(!tsser)) {
      
      for (i in (1L:nser)[!tsser]) {
        sers[[i]] <- ts(sers[[i]], start = st, end = en, 
                        frequency = freq)
      }
      
      tsps <- sapply(sers, tsp)
    }
    nsers <- vapply(sers, NCOL, 1)
    ##Removed if else for dataframe argument b/c it will be false
    ns <- sum(nsers)
    x <- matrix(, n, ns)
    cs <- c(0, cumsum(nsers))
    nm <- character(ns)
    for (i in 1L:nser) {
      
      
      if (nsers[i] > 1) {
        cn <- colnames(sers[[i]]) %||% 1L:nsers[i]
        nm[(1 + cs[i]):cs[i + 1]] <- paste(nmsers[i], cn, 
                                           sep = ".")
        
        xx <- rbind(matrix(NA, round(freq * (tsps[1, i] - st)), 
                           nsers[i]), sers[[i]], matrix(NA, round(freq * 
                                                                    (en - tsps[2, i])), nsers[i]))
      }
      else {nm[cs[i + 1]] <- nmsers[i]
      dimnames(x) <- list(NULL, nm)
      
      xx <-  c(rep.int(NA, round(freq * (tsps[1, i] - st))), 
               sers[[i]], rep.int(NA, round(freq * (en - tsps[2, i])))) }
      
      ##Consolidated if/else loops that had same conditions
      ##Removed else option b/c union is set to true in parent function
      
      x[, (1 + cs[i]):cs[i + 1]] <- xx 
      ## Had accidentally removed this with the else option from earlier. Used AI 
      #to find why my new function was returning all NAs while the original worked
    }
    
    
    
    ts(x, start = st, frequency = freq) 
    #removed as.df calls because parent function has dataframe set to false
  }
  
  #End cbind2 definition
  
  #Fast ccf mod
  
  Fastccf = function (x, y, lag.max = NULL, 
                      type = c("correlation", "covariance"), 
                      plot = TRUE, na.action = na.fail, ...) 
    
  {
    type <- match.arg(type)
    ## Removed redundant if statement screening for time series input issues that 
    #parent function already addresses
    
    INPUTx = as.ts(x) 
    #Created objects for input to avoid calling as.ts(x) and as.ts(y) multiple times. 
    INPUTy = as.ts(y)
    X <- cbind2(sers = list(INPUTx,INPUTy), 
                nmsers = stats:::.makeNamesTs(INPUTx,INPUTy)) 
    #modified function cbind2 called
    #used AI to figure out why I could not call .makeNameTs. Needed triple colon
    
    
    colnames(X) <- c(namex, namey) 
    ##Deparse fxn replaced with namex and namey b/c deparse 
    #already used to create these objects 
    acf.out <- acf(X, lag.max = lag.max, plot = FALSE, type = type, na.action = na.action)
    lag <- c(rev(acf.out$lag[-1, 2, 1]), acf.out$lag[, 1, 2])
    y <- c(rev(acf.out$acf[-1, 2, 1]), acf.out$acf[, 1, 2])
    acf.out$acf <- array(y, dim = c(length(y), 1L, 1L))
    acf.out$lag <- array(lag, dim = c(length(y), 1L, 1L))
    
    acf.out$snames <- paste(acf.out$snames, collapse = " & ")
    if (plot) {
      plot(acf.out, ...)
      return(invisible(acf.out))
    }
    else return(acf.out)
  }
  
  #End Fastccf definition
  
  
  #Start modified HVK
  HVK2 = function (X, m1 = NULL, m2 = NULL, ar.order = 1) 
  {
    
    n <- length(X)
    if (is.null(m1) | is.null(m2)) {
      m1 <- round(n^(0.1))
      m2 <- round(n^(0.5))
    }
    m <- c(m1:m2)
    tmp <- sapply(m, function(x) diff(X, lag = x))
    tmp <- sapply(1:length(tmp), function(x) sum(tmp[[x]]^2)) ##Decided to add parallelization in parent ARest function instead of here
    autocovar0 <- sum(tmp/(2 * (n - m)))/(m2 - m1 + 1)
    tmp <- sapply(c(1:ar.order), function(x) diff(X, lag = x))
    if (ar.order == 1) {
      tmp <- sum(tmp^2)
    }
    else {
      tmp <- sapply(1:length(tmp), function(x) sum(tmp[[x]]^2))
    }
    autocovarj <- autocovar0 - tmp/(2 * (n - c(1:ar.order)))
    autocovar <- c(autocovar0, autocovarj)
    G <- matrix(NA, ar.order, ar.order)
    for (i in 1:(ar.order)) {
      for (j in 1:(ar.order)) {
        G[i, j] <- autocovar[abs(i - j) + 1]
      }
    }
    coeffs <- solve(G) %*% autocovar[2:(ar.order + 1)]
    return(as.vector(coeffs))
  }
  
  
  
  
  #End modified HVk definition
  
  
  
  
  
  ##Modified ARest
  
  ARest2 = function (x, ar.order = NULL, ar.method = "HVK", ic = c("BIC", "AIC", "none"), NumCores = cores, parallelTF = bootparallel, seedVal = seed) ##Added arguments for parallelization
  {
    x <- as.vector(x)
    n <- length(x)
    if (is.null(ar.order)) {
      ar.order <- round(10 * log10(n))
    }
    ic <- match.arg(ic)
    if (ic == "BIC") {
      useIC <- TRUE
      k <- log(n)
    }
    else if (ic == "AIC") {
      useIC <- TRUE
      k <- 2
    }
    else {
      useIC <- FALSE
    }
    ics <- rep(NA, ar.order + 1)
    ics[1] <- n * log(var(x))
    pheta <- numeric(0)
    if (ar.order > 0) {
      if (!useIC) {
        if (ar.method == "HVK") {
          pheta <- HVK2(x, ar.order = ar.order)
        }
        else {
          a <- ar(x, aic = FALSE, order.max = ar.order, 
                  demean = TRUE, method = ar.method)
          pheta <- a$ar
        }
      }
      else {
        PHETAS <- list()}
      
      if(parallelTF == TRUE){
        
        PHETAS = vector("list", length(ics))
        
        future::plan(future::multisession, workers = NumCores) 
        set.seed(seedVal)
        
        
        results = future.apply::future_lapply(2:length(ics), function(i) {
          if (ar.method == "HVK") {
            
            PHETA_i <- HVK2(x, ar.order = i - 1)#Add parallelization if bootparallel, and therefore parallel, is TRUE
          }
          
          else {
            a <- ar(x, aic = FALSE, order.max = i - 1, 
                    demean = TRUE, method = ar.method)
            PHETA_i <- a$ar
          }
          
          tmp <- filter(x, PHETA_i, sides = 1)
          et <- x[i:n] - tmp[(i - 1):(n - 1)]
          
          list(pheta = PHETA_i, ic = n * log(var(et)) + i * k)
          
        }, future.seed = TRUE)
        
        for(j in seq_along(results)) {
          PHETAS[[j+1]] = results[[j]]$pheta
          ics[j+1] = results[[j]]$ic
        }}
      
      
      else{   
        for (i in 2:length(ics)) {
          if (ar.method == "HVK") {
            
            PHETAS[[i]] <- HVK2(x, ar.order = i - 1)
          }
          
          else {
            a <- ar(x, aic = FALSE, order.max = i - 1, 
                    demean = TRUE, method = ar.method)
            PHETAS[[i]] <- a$ar
          }
          tmp <- filter(x, PHETAS[[i]], sides = 1)
          et <- x[i:n] - tmp[(i - 1):(n - 1)]
          ics[i] <- n * log(var(et)) + i * k
        }
        
        
      }
      
      min_ic_index <- which.min(ics)
      if (min_ic_index > 1) {
        pheta <- PHETAS[[min_ic_index]]
        
      }
    }
    return(pheta)
  }
  
  #End modified ARest. 
  
  xrank <- rank(x)
  yrank <- rank(y)
  attributes(xrank) <- attributes(x)
  attributes(yrank) <- attributes(y)
  
  tmp <- Fastccf(x, y, lag.max = lag.max, plot = FALSE) #Use Fastccf
  lags <- tmp$lag[, 1, 1]
  rP <- tmp$acf[, 1, 1]
  rS <- Fastccf(xrank, yrank, lag.max = lag.max, plot = FALSE)$acf[, 1, 1] #Use Fastccf again
  
  
  phetax <- ARest2(x, ..., seedVal = seed)
  phetay <- ARest2(y, ..., seedVal = seed)
  lptx = length(phetax)
  lpty = length(phetay) ##Created objects for length of phetax and phetay 
  #that subsequent code can call rather than calculating length each time
  
  if (lptx > 0) {
    names(phetax) <- paste0(rep("phi_", lptx), 
                            c(1:lptx))
    tmp <- stats::filter(x, phetax, sides = 1)
    Zx <- x[(lptx + 1):nx] - tmp[lptx:(nx - 
                                         1)]
  }
  else {
    Zx <- x
  }
  Zx <- Zx - mean(Zx)
  if (lpty > 0) {
    names(phetay) <- paste0(rep("phi_", lpty), 
                            c(1:lpty))
    tmp <- stats::filter(y, phetay, sides = 1)
    Zy <- y[(lpty + 1):ny] - tmp[lpty:(ny - 
                                         1)]
  }
  else {
    Zy <- y
  }
  Zy <- Zy - mean(Zy)
  

  
  if (bootparallel) {
    
    future::plan(future::multisession, workers = cores)
    set.seed(seed) ##Did online research to ask about whether future package has equivalent to parallel::parSapply. There is an equivalent in the future.apply package not the future package. 
    
    #Online forums seemed to suggest that future package can make reproducible results between sequential and parallel functions.Otherwise, my plan to show that the functions perform the same function is to show the deviations between numbers are comparable to the differences resulting from running the original version multiple times without a set seed.  
    CCFs = future.apply::future_sapply(1:B, function(b) {
      xboot <- arima.sim(list(order = c(lptx, 0, 0), ar = phetax), n = nx, innov = sample(Zx, size = nx, replace = TRUE))
      yboot <- arima.sim(list(order = c(lpty, 0, 0), ar = phetay), n = ny, innov = sample(Zy, size = ny, replace = TRUE))
      xrankboot <- rank(xboot)
      yrankboot <- rank(yboot)
      attributes(xboot) <- attributes(x) 
      ##Simplified version assigning directly to attributes(x) or attributes(y)
      attributes(yboot) <- attributes(y)
      rPboot <- Fastccf(xboot, yboot, lag.max = lag.max, 
                        plot = FALSE)$acf[, 1, 1]
      rSboot <- Fastccf(xrankboot, yrankboot, lag.max = lag.max, 
                        plot = FALSE)$acf[, 1, 1]
      
      
      cbind(rPboot, rSboot)
      
      
    }, simplify = "array", future.seed = TRUE #Tested removal of array function. caused error
    
    )
    
    
    
  }
  
  
  else {
    CCFs <- sapply(1:B, function(b) {
      xboot <- arima.sim(list(order = c(lptx, 
                                        0, 0), ar = phetax), n = nx, innov = sample(Zx, 
                                                                                    size = nx, replace = TRUE))
      yboot <- arima.sim(list(order = c(lpty, 
                                        0, 0), ar = phetay), n = ny, innov = sample(Zy, 
                                                                                    size = ny, replace = TRUE))
      xrankboot <- rank(xboot)
      yrankboot <- rank(yboot)
      attributes(xboot)  <- attributes(x) 
      ##Simplified by assigning directly to attributes(x) or attributes(y)
      attributes(yboot)  <- attributes(y)
      rPboot <- Fastccf(xboot, yboot, lag.max = lag.max, 
                        plot = FALSE)$acf[, 
                                          1, 1]
      rSboot <- Fastccf(xrankboot, yrankboot, lag.max = lag.max, 
                        plot = FALSE)$acf[, 1, 1]
      
      
      cbind(rPboot, rSboot)
      
      
    },simplify = "array"  #Tested removal of array function. caused error
    )
  }
  alpha <- 1 - level
  crP <- apply(CCFs[, 1, ], 1, function(x) qnorm(1 - alpha/2, sd = sd(x))) ##Tried to change to vapply but caused error
  
  if (smooth) {
    crP <- loess(crP ~ lags, span = 0.25)$fitted
  }
  crP <- rbind(-crP, crP)
  crS <- apply(CCFs[, 2, ], 1, function(x) qnorm(1 - alpha/2, sd = sd(x)))
  if (smooth) {
    crS <- loess(crS ~ lags, span = 0.25)$fitted
  }
  crS <- rbind(-crS, crS)
  
  
  RESULT <- data.frame(Lag = lags, r_P = rP, lower_P = crP[1, 
  ], upper_P = crP[2, ], r_S = rS, lower_S = crS[1, ], 
  upper_S = crS[2, ])
  
  #Plot results
  if (plt == "Pearson") {
    TMP <- RESULT[, grepl("_P", names(RESULT))]
  }
  if (plt == "Spearman") {
    TMP <- RESULT[, grepl("_S", names(RESULT))]
  }
  if (plt == "Pearson" || plt == "Spearman") {
    matplot(lags, TMP, type = "n", xlab = "Lag", ylab = "CCF", 
            main = paste0(plt, " correlation of ", namex, "(t + Lag)", 
                          " and ", namey, "(t)\n", "with ", level * 100, 
                          "% bootstrap confidence region"), las = 1)
    grid(nx = 2, ny = NULL, lty = 1)
    polygon(x = c(lags, rev(lags)), y = c(TMP[, 2], rev(TMP[, 
                                                            3])), col = adjustcolor("deepskyblue", alpha.f = 0.8), 
            border = NA)
    lines(lags, TMP[, 1], type = "h")
    isoutside <- (TMP[, 1] < TMP[, 2]) | (TMP[, 3] < TMP[, 
                                                         1])
    points(lags, TMP[, 1], pch = c(1, 16)[1 + isoutside])
    return(invisible(RESULT))
  }
  else {
    return(RESULT)
  }
}

