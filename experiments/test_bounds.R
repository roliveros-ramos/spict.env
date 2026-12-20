library(TMB)
TMB::compile("spict/src/spict.cpp")
# compile = FALSE if only requires run new functions
# for compile put TRUE and restart R sesion
devtools::load_all("spict", compile = FALSE)
search()

# Default spict optimizer is nlminb()

# r_t = m_t/K_t (n^{n/(n-1)}) REF: Eq.(4) TOBIAS K. 2025
# Parameters of spict are m, K, and n, so 
# we have to make r a parameter for introduce
# bounds considering log(m)=log(r)+log(K)-n/(n-1)log(n)
# or m_t = r_t*K_t*n^{-n/(n-1)}


# Test for r ~ U(0.05, 0.20) -----------------------------------------------
## TEST FOR MODEL TIME VARYING --------------------------------------------
inp             <- pol$albacore
# Schaefer (n=2)
inp$ini$logn    <- log(2)
inp$phases$logn <- -1
inp$dteuler     <- 1/8

inp_tv                   <- inp
inp_tv$timevaryinggrowth <- TRUE
inp_tv$timevaryingK      <- TRUE

# valores iniciales
inp_tv$ini$logpsi  <- log(0.2)
inp_tv$ini$logsdm  <- log(0.2)
inp_tv$ini$logpsiK <- log(0.2)
inp_tv$ini$logsdK  <- log(0.2)

#inp_tv$ini$logr <- log(0.08)
inp_tv <- check.inp(inp = inp_tv)
#res_tv <- fit.spict(inp_tv) #r=0.3406177
res_tv <- fit.spict(inp_tv, 
                    par_bounds=c("logr"),
                    upper=c(log(0.20)),
                    lower=c(log(0.05))
          ) #r=0.2
summary(res_tv)

# Trayectorias r, k
K_tv <- get.par("logKvec", res_tv, exp = TRUE)
r_tv <- get.par("logrvec", res_tv, exp = TRUE)
par(mfrow = c(2, 1))
par(mar = c(4, 4, 1, 1))
par(oma = c(0, 0, 3, 0))
plot(res_tv$inp$time, K_tv[, 2], type = "l", ylab = "K")
plot(res_tv$inp$time, r_tv[, 2], type = "l", ylab = "r")
mtext("Bounds r",
  side = 3, outer = TRUE, line = 1,
  cex = 1.3, font = 2
)


# TEST logr AS VECTOR -----------------------------------------------------
# file.exists("spict/src/spict.dll")
TMB::compile("spict/src/spict.cpp")
devtools::load_all("spict", compile = FALSE)
inp <- pol$albacore
inp0 <- check.inp(inp)
# three productivity regimes
inp$MSYregime <- cut(
  inp0$time,
  breaks = c(-Inf, 1975, 1982, Inf),
  labels = c("1", "2", "3")
)
inp <- check.inp(inp)
inp$noms #3
length(inp$parlist$logr)#3
inp$parlist$logr#-0.2184301 -0.2184301 -0.2184301

# Start spict() function
inp <- check.inp(inp, verbose = TRUE)
datin <- make.datin(inp, dbg = 0)
pl <- inp$parlist
datin <- make.datin(inp, dbg = 0)
obj <- make.obj(datin, inp$parlist, inp, phase = 1)
obj$par
#logr       logr       logr       logK       logq 
#-0.2184301 -0.2184301 -0.2184301  5.0106353 -0.6414406 
#logn     logsdb     logsdf     logsdi     logsdc 
#0.6931472 -1.6094379 -1.6094379 -1.6094379 -1.6094379 
lower_bounds <- rep(-Inf, length(obj$par))
upper_bounds <- rep(Inf, length(obj$par))
par_bounds = c("logr")
seq_along(par_bounds) # 1
lower = log(c(0.1, 0.3, 0.5))# -2.3025851 -1.2039728 -0.6931472
upper = log(c(1.0, 1.5, 2.0))# 0.0000000 0.4054651 0.6931472
if(!is.null(par_bounds)) {
  for(i in seq_along(par_bounds)){
    # i = 1
    idx <- which(names(obj$par) == par_bounds[i])# 1 2 3
    lower_bounds[idx] <- lower[i]
    upper_bounds[idx] <- upper[i]
  }
}
# Only uses lower[1], upper[1]
lower_bounds
# -2.302585 -2.302585 -2.302585      -Inf      -Inf
#      -Inf      -Inf      -Inf      -Inf      -Inf
upper_bounds
#0   0   0 Inf Inf Inf Inf Inf Inf Inf

# Conclusion:
# When logr is a vector with different bounds for each element,
# the first lower and upper bounds are applied to all elements.


# FIX BOUNDS (AFTER CHANGE nlminb by optim2
# and control bounds because optim2 does not 
#automatically fill in missing parameter bounds) ------------------------------
TMB::compile("spict/src/spict.cpp")
devtools::load_all("spict", compile = FALSE)
inp <- pol$albacore
inp0 <- check.inp(inp)
# three productivity regimes
inp$MSYregime <- cut(
  inp0$time,
  breaks = c(-Inf, 1975, 1982, Inf),
  labels = c("1", "2", "3")
)
inp$ini$logr <- log(c(0.2, 0.35, 0.8))
inp <- check.inp(inp)
inp$noms #3
length(inp$parlist$logr)#3
inp$parlist$logr #-1.6094379 -1.0498221 -0.2231436
# default: inp$parlist$logr#-0.2184301 -0.2184301 -0.2184301
#exp(-0.2184301) #0.8037797
fit <- fit.spict(
  inp,
  lower = list(logr = log(c(0.1, 0.3, 0.5))), #-2.3025851 -1.2039728 -0.6931472
  upper = list(logr = log(c(1, 1.5, 2)))#0.0000000 0.4054651 0.6931472
)
fit

# RUNNING WITH NEW BOUNDS -------------------------------------------------

devtools::load_all("spict", compile = FALSE)
inp <- pol$albacore
inp0 <- check.inp(inp)
# three productivity regimes
inp$MSYregime <- cut(
  inp0$time,
  breaks = c(-Inf, 1975, 1982, Inf),
  labels = c("1", "2", "3")
)
inp$ini$logr <- log(c(0.2, 0.35, 0.8))# -1.6094379 -1.0498221 -0.2231436
inp <- check.inp(inp)
fit2 <- fit.spict(
  inp,
  lower = list(logr = log(c(0.1, 0.3, 0.5))), #-2.3025851 -1.2039728 -0.6931472
  upper = list(logr = log(c(0.4, 0.4, 2)))#-0.9162907 -0.9162907  0.6931472
)
fit2
summary(fit2)
