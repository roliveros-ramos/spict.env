library(TMB)
compile("spict/src/spict.cpp")
devtools::load_all("spict", compile = FALSE)

# GENERATE COVARIATES --------------------------------------------
inp <- pol$albacore
set.seed(123)

years <- inp$timeC
n <- length(years)

sst <- rnorm(n, mean = 0, sd = 1)
salinity <- rnorm(n, mean = 0, sd = 1)

# TEST WITH ONE COVARIATE IN K ----------------------------------
inp1 <- pol$albacore
inp1$logKcovariate <- cbind(sst = sst)
inp1$logKcovariatetime <- years

inp1 <- check.inp(inp1)

dim(inp1$logKcovariate)
dim(inp1$logKcovariatein)
inp1$ini$muK
inp1$parlist$muK

matplot(
  inp1$time,
  inp1$logKcovariatein,
  type = "l",
  lty = 1,
  col = "blue",
  xlab = "Year",
  ylab = "Covariates"
)

legend(
  "topright",
  legend = colnames(inp1$logKcovariate),
  col = "blue",
  lty = 1
)

res1 <- fit.spict(inp1)
summary(res1)

# TEST WITH MULTIPLE COVARIATES IN K ----------------------------
inp2 <- pol$albacore
inp2$logKcovariate <- cbind(
  sst = sst,
  salinity = salinity
)

inp2$logKcovariatetime <- years
inp2 <- check.inp(inp2)

dim(inp2$logKcovariate)
dim(inp2$logKcovariatein)
inp2$ini$muK
inp2$parlist$muK

matplot(
  inp2$time,
  inp2$logKcovariatein,
  type = "l",
  lty = 1,
  col = c("blue", "red"),
  xlab = "Year",
  ylab = "Covariates"
)

legend(
  "topright",
  legend = colnames(inp2$logKcovariate),
  col = c("blue", "red"),
  lty = 1
)

res2 <- fit.spict(inp2)
summary(res2)

# MODEL COMPARISON ----------------------------------------------

# Verify that SST is identical in both models
all.equal(
  inp1$logKcovariatein[, 1],
  inp2$logKcovariatein[, 1]
)

# Compare model diagnostics
comparison <- data.frame(
  model = c("Single covariate", "Multiple covariates"),
  n_covariates = c(
    ncol(inp1$logKcovariatein),
    ncol(inp2$logKcovariatein)
  ),
  objective = c(
    res1$opt$objective,
    res2$opt$objective
  ),
  convergence = c(
    res1$opt$convergence,
    res2$opt$convergence
  ),
  pdHess = c(
    res1$pdHess,
    res2$pdHess
  ),
  max_gradient = c(
    max(abs(res1$gradient.fixed)),
    max(abs(res2$gradient.fixed))
  )
)

print(comparison)

# Compare estimated covariate coefficients
res1$par.fixed[names(res1$par.fixed) == "muK"]
res2$par.fixed[names(res2$par.fixed) == "muK"]

# Plot model results
plot(res1)
plot(res2)
