#' Link function
#'
#' `linkFunction()` applies link function to numeric vector.
#'
#' @param x numeric input vector.
#' @param link character Link function, currently `cloglog`
#' @returns A numeric vector, transformed.
#' @seealso [invlinkFunction()] for inverse link transformation.
#' @md
#' @examples
#' mu <- runif(3)
#' eta <- linkFunction(mu)
#' invlinkFunction(eta) == mu
#' @export
linkFunction <- function(x, link = "cloglog") {

  if (!is.numeric(x))
    stop("input must be numeric")

  if (link != "cloglog")
    stop("only cloglog link function currently supported")

  if (link == "cloglog") {
    if (any(x <= 0) || any(x >= 1))
      stop("input bounded between zero and one for cloglog link")
    eta <- log(-log1p(-x))
  }

  eta

}

#' Inverse link function.
#'
#' `invlinkFunction()` applies inverse link function to numeric vector.
#'
#' @param x numeric Input vector.
#' @param link character Link function, currently `cloglog`
#' @returns A numeric vector, transformed.
#' @seealso [linkFunction()] for link transformation.
#' @md
#' @examples
#' mu <- runif(3)
#' eta <- linkFunction(mu)
#' invlinkFunction(eta) == mu
#' @export
invlinkFunction <- function(x, link = "cloglog") {

  if (!is.numeric(x))
    stop("input must be numeric")

  if (link != "cloglog")
    stop("only cloglog link function currently supported")

  # inverse ink functions
  if (link == "cloglog") {
    mu <- -expm1(-exp(x))
  }

  mu

}

#' Fit multivariate normal prior for unknown linear coefficients
#'
#' `betaPrior()` fits a multivariate normal prior for the elicited model.
#'
#' @param moddat data.frame that specifies expert's assessments that
#' correspond to a particular model. The data should include either two or three
#' timepoints represented by two or three rows. The fitted prior estimate uses
#' columns `TransitionTime` (years of assessment), `FracLo` (lower tertile) and
#' `FracHi` (higher tertile). These should all belong to a single expert for
#' a single transition from a beginning ecosystem state to an end ecosystem
#' state for a single driver (management action).
#' @param link character Link function, currently `cloglog`
#' @param projection logical, minimise projection into column space if design
#' matrix `X` has more rows (observations) than columns (parameters)
#' @param logt logical, use logarithm of time as covariate?
#' @param rho numeric, defines temporal autocorrelation `exp(-r*t)` for duration `t`.
#' Independence among years if `rho = Inf`, the default.
#' @returns A list with mean `delta` and covariance matrix `Sigma`
#' @md
#' @examples
#' edata <- data.frame(
#'   AliasID = rep("expert", 3),
#'   StartingState = rep("start", 3),
#'   EndingState = rep("end", 3),
#'   TransitionTime = c(1, 10, 100),
#'   FracLo = c(0.10, 0.20, 0.30),
#'   FracHi = c(0.15, 0.30, 0.50)
#' )
#' # check that tertiles are recovered (do not project)
#' # illustrate log transform of time
#' prior <- betaPrior(edata, projection = FALSE, logt = TRUE)
#' Xcheck <- cbind(
#'   1,
#'   log(edata$TransitionTime),
#'   log(edata$TransitionTime)^2
#' )
#' m <- Xcheck%*%prior$delta
#' V <- Xcheck%*%prior$Sigma%*%t(Xcheck)
#' # lower tertiles
#' pnorm(linkFunction(edata$FracLo), m, sqrt(diag(V))) # 1/3
#' # upper tertiles
#' pnorm(linkFunction(edata$FracHi), m, sqrt(diag(V))) # 2/3
#' @export
betaPrior <- function(moddat, link = "cloglog",
                      projection = TRUE, logt = FALSE,
                      rho = Inf) {

  if (link != "cloglog")
    stop("link function must be cloglog")
  if (nrow(moddat) < 2)
    stop("require at least two records to fit expert assessments")
  if (nrow(moddat) > 3)
    stop("more records to fit expert assessments than required")
  if (!"TransitionTime"%in%colnames(moddat))
    stop("missing TransitionTime covariate")
  if (!"FracLo"%in%colnames(moddat))
    stop("missing lower bound of elicited interval")
  if (!"FracHi"%in%colnames(moddat))
    stop("missing upper bound of elicited interval")
  if (any(duplicated(moddat[ , "TransitionTime"])))
    stop("duplicated transition times")
  if (length(unique(moddat$AliasID)) > 1)
    stop("only one expert allowed")
  if (length(unique(moddat$StartingState)) > 1)
    stop("only one starting state allowed")
  if (length(unique(moddat$EndingState)) > 1)
    stop("only one ending state allowed")

  stopifnot(length(projection) == 1 || is.logical(projection))
  stopifnot(length(logt) == 1 || is.logical(logt))
  stopifnot(length(rho) == 1 || is.numeric(rho) || rho > 0)

  if (logt) {
    tcov <- log(moddat[ , "TransitionTime"])
  } else {
    tcov <- moddat[ , "TransitionTime"]
  }

  # moddat has either 2 or three observations
  # if only two obs or projection = TRUE
  # then fit intercept and slope model
  # else fit quadratic
  if (nrow(moddat) == 2) {
    # only two observations, no projection
    X <- cbind(1, tcov)
    projection <- FALSE
  } else {
    # 3 observations
    if (projection) {
      X <- cbind(1, tcov)
    } else {
      X <- cbind(1, tcov, tcov^2)
    }
  }

  etaLo <- linkFunction(moddat[ , "FracLo"], link)
  etaHi <- linkFunction(moddat[ , "FracHi"], link)

  # marginal elicitations
  m <- (etaLo + etaHi)/2
  V <- diag(
    ((etaHi - m)/qnorm((1 + 1/3)/2))^2
  )

  # temporal dependence model
  # if rho = Inf then independence, else:
  if (is.finite(rho)) {
    dmat <- as.matrix(stats::dist(tcov))
    Rho <- exp(-dmat*rho)
    V <- diag(sqrt(diag(V)))%*%Rho%*%diag(sqrt(diag(V)))
  }

  if (projection) {
    Sigma <- solve(t(X)%*%solve(V)%*%X)
    delta <- Sigma%*%t(X)%*%solve(V)%*%m
  } else {
    delta <- solve(X)%*%m
    Sigma <- solve(X)%*%V%*%t(solve(X))
  }

  list(delta = delta, Sigma = Sigma)

}

#' Simulate from multivariate normal prior for unknown linear coefficients
#'
#' `MCPrior()` draws random realisations from multivariate normal prior and
#' predicts from years one to one hundred.
#'
#' @param prior.ls list with mean `delta` and covariance matrix `Sigma` of normal prior.
#' @param nsim numeric number of Monte Carlo realisations
#' @param link character Link function, currently `cloglog`
#' @param logt logical, use logarithm of time as covariate?
#' @returns A matrix of `nsim` realisations by columns and years by rows
#' @seealso [betaPrior()] for fitting prior of GLM
#' @md
#' @examples
#' edata <- data.frame(
#'   AliasID = rep("expert", 3),
#'   StartingState = rep("start", 3),
#'   EndingState = rep("end", 3),
#'   TransitionTime = c(1, 10, 100),
#'   FracLo = c(0.10, 0.20, 0.30),
#'   FracHi = c(0.15, 0.30, 0.50)
#' )
#' prior <- betaPrior(edata)
#' sims <- MCprior(prior)
#'
#' # check that predicted distributions are recovered
#' # compare with FracLo and FracHi in edata
#' quantile(sims[1, ], c(1/3, 2/3))    # year 1
#' quantile(sims[10, ], c(1/3, 2/3))   # year 10
#' quantile(sims[100, ], c(1/3, 2/3))  # year 100
#' @export
MCprior <- function(prior.ls, nsim = 1000, link = "cloglog",
                    logt = FALSE) {

  if (link != "cloglog")
    stop("link function must be cloglog")
  if (!is.numeric(nsim) || length(nsim) != 1 || nsim < 1)
    stop("number of simulations nsim should be a positive integer")
  if (!is.list(prior.ls) || length(prior.ls) != 2)
    stop("prior.ls should be list with mean and covariance")
  if (!"delta"%in%names(prior.ls))
    stop("missing mean delta")
  if (!"Sigma"%in%names(prior.ls))
    stop("missing covariance Sigma")
  if (any(length(prior.ls$delta) != dim(prior.ls$Sigma)))
    stop("delta and Sigma require conformal dimensions")
  if (length(prior.ls$delta) < 2 || length(prior.ls$delta) > 3)
    stop("delta should have length 2 or 3")

  stopifnot(length(logt) == 1 || is.logical(logt))

  if (logt) {
    Xpred <- cbind(1, log(1:100), log(1:100)^2)
  } else {
    Xpred <- cbind(1, 1:100, (1:100)^2)
  }
  colnames(Xpred) <- c("Intercept", "tcov", "tcov.sq")

  if (length(prior.ls$delta) == 2) {
    Xpred <- Xpred[ , 1:2]
  }

  betas <- mvtnorm::rmvnorm(nsim, mean = prior.ls$delta, sigma = prior.ls$Sigma)

  # predicted linear predictor
  lp <- tcrossprod(Xpred, betas)

  # inverse link transform
  mu <- invlinkFunction(lp)

  mu

}

#' Plot curves for mixture of experts
#'
#' `plotCurve()` plots predicted percentiles (deciles) of transition fraction
#' from years one to maximum year with a contributed assessment.
#'
#' @param edata data.frame that specifies experts' assessments that correspond to a
#' particular model. The experts are identified in column `AliasID`.
#' The data should for each expert include either two or three
#' timepoints represented by two or three rows. The fitted prior estimate uses
#' columns `TransitionTime` (years of assessment), `FracLo` (lower tertile) and
#' `FracHi` (higher tertile). All assessments should correspond to
#' a single transition from a beginning ecosystem state to an end ecosystem
#' state for a single driver (management action). Missing values not allowed.
#' @param title character plot title, denoting, e.g., ecosystems states and drivers.
#' @param nsim numeric number of Monte Carlo realisations
#' @param link character Link function, currently `cloglog`
#' @param clip logical if `TRUE` then clip plot to maximum reported assessment time,
#' otherwise plot one to 100 years. Default is `FALSE`.
#' @param projection logical, minimise projection into column space if design
#' matrix `X` has more rows (observations) than columns (parameters)
#' @param logt logical, use logarithm of time as covariate?
#' @param rho numeric, defines temporal autocorrelation `exp(-r*t)` for duration `t`.
#' Independence among years if `rho = Inf`, the default.
#' @returns No return value, called for plot side effect
#' @examples
#' edata <- data.frame(
#'   AliasID = c(rep("expert1", 3), rep("expert2", 2)),
#'   StartingState = rep("start", 5),
#'   EndingState = rep("end", 5),
#'   TransitionTime = c(1, 10, 100, 5, 25),
#'   FracLo = c(0.10, 0.20, 0.30, 0.33, 0.70),
#'   FracHi = c(0.15, 0.30, 0.50, 0.50, 0.80)
#' )
#' plotCurve(edata, title = "start to end")
#' @export
plotCurve <- function(edata, title = "Title", nsim = 1000, link = "cloglog",
                      clip = FALSE,
                      projection = TRUE,
                      logt = FALSE,
                      rho = Inf) {

  if (link != "cloglog")
    stop("link function must be cloglog")

  stopifnot(is.data.frame(edata))
  if (!"TransitionTime"%in%colnames(edata))
    stop("missing TransitionTime covariate")
  if (!"FracLo"%in%colnames(edata))
    stop("missing lower bound of elicited interval")
  if (!"FracHi"%in%colnames(edata))
    stop("missing upper bound of elicited interval")
  if (!"AliasID"%in%colnames(edata))
    stop("missing expert ids in AliasID")
  if (!is.numeric(nsim) || length(nsim) != 1 || nsim < 1)
    stop("number of simulations nsim should be a positive integer")
  if (any(is.na(
      edata[ , c("AliasID", "StartingState", "EndingState",
                 "TransitionTime", "FracLo", "FracHi")]
    )))
    stop("missing values not allowed")

  stopifnot(length(projection) == 1 || is.logical(projection))
  stopifnot(length(logt) == 1 || is.logical(logt))
  stopifnot(length(rho) == 1 || is.numeric(rho) || rho > 0)

  eids <- unique(edata$AliasID)

  bp1 <- betaPrior(edata[edata$AliasID == eids[1], ], link,
                   projection, logt, rho)
  sims <- MCprior(bp1, nsim, link, logt)
  if (length(eids) > 1) {
    for (i in 2:length(eids)) {
      bpi <- betaPrior(edata[edata$AliasID == eids[i], ], link,
                       projection, logt, rho)
      simsi <- MCprior(bpi, nsim, link, logt)
      sims <- cbind(sims, simsi)
    }
  }

  # deciles
  q <- matrixStats::rowQuantiles(sims, probs = seq(0.1, 0.9, by = 0.1))
  # tertiles
  tertiles <- matrixStats::rowQuantiles(sims, probs = c(1/3, 2/3))

  # plot function

  if (clip) {
    max.x <- max(edata$TransitionTime)
  } else {
    max.x <- 100
  }

  plot(c(1, max.x), c(0, 1), type = 'n',
       xlab = "Years Since Initiation of Project",
       ylab = "Predicted Fraction Transitioned",
       axes = FALSE
  )
  rug(1:max.x, ticksize = -0.01, side = 1)
  axis(1, at = seq(5, 100, by = 5))
  rug(seq(0, 1, by = 0.05), ticksize = -0.01, side = 2)
  axis(2, at = seq(0, 1, by = 0.1), las = 1)
  grid(NULL, NULL, lty = 1, lwd = 2, col = grey(0.9), equilogs = FALSE)

  u.expert <- unique(edata$AliasID)
  atimes <- matrix(NA, nrow = length(u.expert), ncol = 3,
                   dimnames = list(
                     expert = u.expert,
                     time = c("min", "med", "max")
                   ))
  for (u in u.expert) {
    all.times.sorted <- sort(edata$TransitionTime[edata$AliasID == u])
    if (length(all.times.sorted) == 2) {
      atimes[u, c("min", "max")] <- all.times.sorted
    } else if (length(all.times.sorted) == 3) {
      atimes[u, ] <- all.times.sorted
    } else {
      stop("missing assessment times")
    }
  }
  min.times <- atimes[ , "min"]
  max.times <- atimes[ , "max"]
  if (all(is.na(atimes[ , "med"]))) {
    med.times <- NULL
  } else {
    med.times <- atimes[!is.na(atimes[ , "med"]), "med"]
  }

  # rug plot for maximum reported times
  rug(jitter(max.times, amount = 0.5), side = 1,
      col = RColorBrewer::brewer.pal(11, "RdYlBu")[11])
  # medium times, if present
  if (!is.null(med.times)) {
    rug(jitter(med.times, amount = 0.5), side = 1,
        col = RColorBrewer::brewer.pal(11, "RdYlBu")[4])
  }
  # rug plot for minimum reported times
  rug(jitter(min.times, amount = 0.5), side = 1,
      col = RColorBrewer::brewer.pal(11, "RdYlBu")[1])

  # range from year one to max assessment time
  pts <- 1:max.x

  # plot deciles
  for (i in 1:9) {
    lines(pts, q[pts, i], lty = 2)
  }
  lines(pts, tertiles[pts, 1], lwd = 2, col = "green")
  lines(pts, tertiles[pts, 2], lwd = 2, col = "green")
  lines(pts, q[pts, 5], lwd = 4, col = "blue")
  title(main = title)
  box()

}

#' Table of predicted percentiles for mixture of experts
#'
#' `percentileTab()` calculates predicted percentiles (deciles) of transition fraction
#' for a given set of years
#'
#' @param edata data.frame that specifies experts' assessments that correspond to a
#' particular model. The experts are identified in column `AliasID`.
#' The data should for each expert include either two or three
#' timepoints represented by two or three rows. The fitted prior estimate uses
#' columns `TransitionTime` (years of assessment), `FracLo` (lower tertile) and
#' `FracHi` (higher tertile). All assessments should correspond to
#' a single transition from a beginning ecosystem state to an end ecosystem
#' state for a single driver (management action). Missing values not allowed.
#' @param percentiles numeric vector of percentiles
#' @param nsim numeric number of Monte Carlo realisations
#' @param link character Link function, currently `cloglog`
#' @param clip logical if `TRUE` then clip plot to maximum reported assessment time,
#' otherwise plot one to 100 years. Default is `FALSE`.
#' @param projection logical, minimise projection into column space if design
#' matrix `X` has more rows (observations) than columns (parameters)
#' @param logt logical, use logarithm of time as covariate?
#' @param rho numeric, defines temporal autocorrelation `exp(-r*t)` for duration `t`.
#' Independence among years if `rho = Inf`, the default.
#' @returns No return value, called for table side effect
#' @examples
#' edata <- data.frame(
#'   AliasID = c(rep("expert1", 3), rep("expert2", 2)),
#'   StartingState = rep("start", 5),
#'   EndingState = rep("end", 5),
#'   TransitionTime = c(1, 10, 100, 5, 25),
#'   FracLo = c(0.10, 0.20, 0.30, 0.33, 0.70),
#'   FracHi = c(0.15, 0.30, 0.50, 0.50, 0.80)
#' )
#' percentileTab(edata)
#' @export
percentileTab <- function(edata,
                      percentiles = seq(0.1, 0.9, by = 0.1),
                      nsim = 1000,
                      link = "cloglog",
                      clip = FALSE,
                      projection = TRUE,
                      logt = FALSE,
                      rho = Inf) {

  if (link != "cloglog")
    stop("link function must be cloglog")

  stopifnot(is.data.frame(edata))
  stopifnot(is.numeric(percentiles))
  stopifnot(all(percentiles > 0) && all(percentiles < 1))
  if (!"TransitionTime"%in%colnames(edata))
    stop("missing TransitionTime covariate")
  if (!"FracLo"%in%colnames(edata))
    stop("missing lower bound of elicited interval")
  if (!"FracHi"%in%colnames(edata))
    stop("missing upper bound of elicited interval")
  if (!"AliasID"%in%colnames(edata))
    stop("missing expert ids in AliasID")
  if (!is.numeric(nsim) || length(nsim) != 1 || nsim < 1)
    stop("number of simulations nsim should be a positive integer")
  if (any(is.na(
    edata[ , c("AliasID", "StartingState", "EndingState",
               "TransitionTime", "FracLo", "FracHi")]
  )))
    stop("missing values not allowed")

  stopifnot(length(projection) == 1 || is.logical(projection))
  stopifnot(length(logt) == 1 || is.logical(logt))
  stopifnot(length(rho) == 1 || is.numeric(rho) || rho > 0)

  eids <- unique(edata$AliasID)

  bp1 <- betaPrior(edata[edata$AliasID == eids[1], ], link,
                   projection, logt, rho)
  sims <- MCprior(bp1, nsim, link, logt)
  if (length(eids) > 1) {
    for (i in 2:length(eids)) {
      bpi <- betaPrior(edata[edata$AliasID == eids[i], ], link,
                       projection, logt, rho)
      simsi <- MCprior(bpi, nsim, link, logt)
      sims <- cbind(sims, simsi)
    }
  }

  q <- t(apply(sims, 1, quantile, probs = percentiles))
  dimnames(q) <- list(
    Year = 1:nrow(q),
    colnames(q)
  )

  q

}

#' Plot curves for marginal ordinal levels from mixture of experts
#'
#' `plotCurveMarginal()` plots predicted percentiles (deciles) of transition
#' fraction, marginalised over ordinal levels, from years one to maximum year
#' with a contributed assessment.
#'
#' @param edata.ls list of sequentially ordered data.frame's that specify the
#' experts' assessments that correspond to a
#' particular model, in sequential order of progression for shared driver.
#' The experts are identified in column `AliasID` of the dataframes.
#' The dataframes should for each expert include either two or three
#' timepoints represented by two or three rows. The fitted prior estimate uses
#' columns `TransitionTime` (years of assessment), `FracLo` (lower tertile) and
#' `FracHi` (higher tertile). All assessments should correspond to
#' a single transition from a beginning ecosystem state to an end ecosystem
#' state for a single driver (management action). Missing values not allowed.
#' @param title character plot title, denoting, e.g., ecosystems states and drivers.
#' @param nsim numeric number of Monte Carlo realisations
#' @param link character Link function, currently `cloglog`
#' @param clip logical if `TRUE` then clip plot to maximum reported assessment time,
#' otherwise plot one to 100 years. Default is `FALSE`.
#' @param projection logical, minimise projection into column space if design
#' matrix `X` has more rows (observations) than columns (parameters)
#' @param logt logical, use logarithm of time as covariate?
#' @param rho numeric, defines temporal autocorrelation `exp(-r*t)` for duration `t`.
#' Independence among years if `rho = Inf`, the default.
#' @returns No return value, called for plot side effect
#' @examples
#' edata1 <- data.frame(
#'   AliasID = c(rep("expert1", 3), rep("expert2", 2)),
#'   StartingState = rep("start", 5),
#'   EndingState = rep("end", 5),
#'   TransitionTime = c(1, 10, 100, 5, 25),
#'   FracLo = c(0.10, 0.20, 0.30, 0.33, 0.70),
#'   FracHi = c(0.15, 0.30, 0.50, 0.50, 0.80)
#' )
#' edata2 <- data.frame(
#'   AliasID = c(rep("expert1", 3), rep("expert2", 2)),
#'   StartingState = rep("start", 5),
#'   EndingState = rep("end", 5),
#'   TransitionTime = c(1, 10, 100, 5, 25),
#'   FracLo = c(0.10/2, 0.20/2, 0.30/2, 0.33*1.1, 0.70*1.1),
#'   FracHi = c(0.15/2, 0.30/2, 0.50/2, 0.50*1.1, 0.80*1.1)
#' )
#' edata.ls <- list(edata1, edata2)
#' plotCurveMarginal(edata.ls, title = "start to end, marginalised prediction")
#' @export
plotCurveMarginal <- function(edata.ls,
                              title = "Title",
                              nsim = 1000,
                              link = "cloglog",
                              clip = FALSE,
                              projection = TRUE,
                              logt = FALSE,
                              rho = Inf) {

  if (link != "cloglog")
    stop("link function must be cloglog")

  stopifnot(is.list(edata.ls))
  for (i in 1:length(edata.ls)) {
    stopifnot(is.data.frame(edata.ls[[i]]))
    if (!"TransitionTime"%in%colnames(edata.ls[[i]]))
      stop("missing TransitionTime covariate")
    if (!"FracLo"%in%colnames(edata.ls[[i]]))
      stop("missing lower bound of elicited interval")
    if (!"FracHi"%in%colnames(edata.ls[[i]]))
      stop("missing upper bound of elicited interval")
    if (!"AliasID"%in%colnames(edata.ls[[i]]))
      stop("missing expert ids in AliasID")
    if (any(is.na(
      edata.ls[[i]][ , c("AliasID", "StartingState", "EndingState",
                    "TransitionTime", "FracLo", "FracHi")]
    )))
      stop("missing values not allowed")
  }

  if (!is.numeric(nsim) || length(nsim) != 1 || nsim < 1)
    stop("number of simulations nsim should be a positive integer")

  stopifnot(length(projection) == 1 || is.logical(projection))
  stopifnot(length(logt) == 1 || is.logical(logt))
  stopifnot(length(rho) == 1 || is.numeric(rho) || rho > 0)

  oldpar <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(oldpar))

  # par(mfrow = c(ceiling((length(edata.ls) + 1)/2), 2))
  graphics::par(mfrow = c(length(edata.ls) + 1, 1))

  for (l in 1:length(edata.ls)) {

    edata <- edata.ls[[l]]
    eids <- unique(edata$AliasID)

    edata[ , c("FracLo", "FracHi")] <- 1 - edata[ , c("FracLo", "FracHi")]

    bp1 <- betaPrior(edata[edata$AliasID == eids[1], ], link,
                     projection, logt, rho)
    sims <- MCprior(bp1, nsim, link, logt)
    if (length(eids) > 1) {
      for (i in 2:length(eids)) {
        bpi <- betaPrior(edata[edata$AliasID == eids[i], ], link,
                         projection, logt, rho)
        simsi <- MCprior(bpi, nsim, link, logt)
        sims <- cbind(sims, simsi)
      }
    }

    # each dataframe in list corresponds to cut level
    if (l == 1) {
      MarginProbs <- sims
      CumulProbs <- 1 - sims
      sumMP <- MarginProbs
    } else {
      MarginProbs <- sims*CumulProbs
      CumulProbs <- CumulProbs*(1 - sims)
      sumMP <- sumMP + MarginProbs
    }

    # deciles
    q <- matrixStats::rowQuantiles(MarginProbs, probs = seq(0.1, 0.9, by = 0.1))
    # tertiles
    tertiles <- matrixStats::rowQuantiles(MarginProbs, probs = c(1/3, 2/3))

    if (clip) {
      max.x <- max(edata$TransitionTime)
    } else {
      max.x <- 100
    }

    plot(c(1, max.x), c(0, 1), type = 'n',
         xlab = "Years Since Initiation of Project",
         ylab = "Predicted Fraction Transitioned",
         axes = FALSE
    )
    rug(1:max.x, ticksize = -0.01, side = 1)
    axis(1, at = seq(5, 100, by = 5))
    rug(seq(0, 1, by = 0.05), ticksize = -0.01, side = 2)
    axis(2, at = seq(0, 1, by = 0.1), las = 1)
    grid(NULL, NULL, lty = 1, lwd = 2, col = grey(0.9), equilogs = FALSE)

    min.times <- tapply(edata$TransitionTime,
                        list(edata$AliasID),
                        min
    )
    max.times <- tapply(edata$TransitionTime,
                        list(edata$AliasID),
                        max
    )

    # rug plot for minimum reported times
    rug(jitter(min.times, amount = 0.5), side = 3, col = "cyan")
    # rug plot for maximum reported times
    rug(jitter(max.times, amount = 0.5), side = 1, col = "cyan")

    # range from year one to max assessment time
    pts <- 1:max.x

    # plot deciles
    for (i in 1:9) {
      lines(pts, q[pts, i], lty = 2)
    }
    lines(pts, tertiles[pts, 1], lwd = 2, col = "green")
    lines(pts, tertiles[pts, 2], lwd = 2, col = "green")
    lines(pts, q[pts, 5], lwd = 4, col = "blue")
    title(main = paste(title, "Level:", l))
    box()

    if (l == length(edata.ls)) {

      # deciles
      q <- matrixStats::rowQuantiles(CumulProbs, probs = seq(0.1, 0.9, by = 0.1))
      # tertiles
      tertiles <- matrixStats::rowQuantiles(CumulProbs, probs = c(1/3, 2/3))

      max.abs.err <- max(abs(sumMP + CumulProbs - 1))

      plot(c(1, max.x), c(0, 1), type = 'n',
           xlab = "Years Since Initiation of Project",
           ylab = "Predicted Fraction Transitioned",
           axes = FALSE
      )
      rug(1:max.x, ticksize = -0.01, side = 1)
      axis(1, at = seq(5, 100, by = 5))
      rug(seq(0, 1, by = 0.05), ticksize = -0.01, side = 2)
      axis(2, at = seq(0, 1, by = 0.1), las = 1)
      grid(NULL, NULL, lty = 1, lwd = 2, col = grey(0.9), equilogs = FALSE)

      min.times <- tapply(edata$TransitionTime,
                          list(edata$AliasID),
                          min
      )
      max.times <- tapply(edata$TransitionTime,
                          list(edata$AliasID),
                          max
      )

      # rug plot for minimum reported times
      rug(jitter(min.times, amount = 0.5), side = 3, col = "cyan")
      # rug plot for maximum reported times
      rug(jitter(max.times, amount = 0.5), side = 1, col = "cyan")

      # range from year one to max assessment time
      pts <- 1:max.x

      # plot deciles
      for (i in 1:9) {
        lines(pts, q[pts, i], lty = 2)
      }
      lines(pts, tertiles[pts, 1], lwd = 2, col = "green")
      lines(pts, tertiles[pts, 2], lwd = 2, col = "green")
      lines(pts, q[pts, 5], lwd = 4, col = "blue")
      title(main = paste(title, "Level:", l + 1))
      box()

    }

  }

}




