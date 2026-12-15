# Install tokami version r, k time varying
remotes::install_github(
  "tokami/spict/spict",
  ref = "mChangeK2"
)
packageVersion("spict")

library(spict)
inp             <- pol$albacore
# Schaefer (n=2)
inp$ini$logn    <- log(2)
inp$phases$logn <- -1
inp$dteuler     <- 1/8

# CONTINUOUS TIME VARIATION -----------------------------------------------
# r, K 
inp_tv                   <- inp
inp_tv$timevaryinggrowth <- TRUE
inp_tv$timevaryingK      <- TRUE

# valores iniciales
inp_tv$ini$logpsi  <- log(0.2)
inp_tv$ini$logsdm  <- log(0.2)
inp_tv$ini$logpsiK <- log(0.2)
inp_tv$ini$logsdK  <- log(0.2)

inp_tv <- check.inp(inp = inp_tv)
inp_tv$ini
#check.ini(input = inp)
res_tv <- fit.spict(inp_tv)
summary(res_tv)

# Trayectorias r, k
K_tv <- get.par("logKvec", res_tv, exp = TRUE)
r_tv <- get.par("logrvec", res_tv, exp = TRUE)
par(mfrow = c(2, 1))
par(mar = c(4, 4, 1, 1))
par(oma = c(0, 0, 3, 0))
plot(res_tv$inp$time, K_tv[, 2], type = "l", ylab = "K")
plot(res_tv$inp$time, r_tv[, 2], type = "l", ylab = "r")
mtext("Original tokami spict",
      side = 3, outer = TRUE, line = 1,
      cex = 1.3, font = 2
)

# REGIME SHIFTS -----------------------------------------------------------
inp_reg                   <- inp
inp_reg$timevaryinggrowth <- FALSE
inp_reg$timevaryingK      <- FALSE
time                      <- check.inp(inp_reg)$time
# Regime shift
inp_reg$MSYregime <- factor(ifelse(time < 1978, 1, 2))
inp_reg$Kregime   <- inp_reg$MSYregime
# Initial value for catchability
inp_reg$ini$logq  <- log(1)

res_reg           <- fit.spict(inp_reg)
summary(res_reg)

# Trayectorias r, k
K_reg <- get.par("logKvec", res_reg, exp = TRUE)
r_reg <- get.par("logrvec", res_reg, exp = TRUE)
par(mfrow = c(2, 1))
par(mar = c(4, 4, 1, 1))
plot(res_reg$inp$time, K_reg[, 2], type = "l", ylab = "K")
plot(res_reg$inp$time, r_reg[, 2], type = "l", ylab = "r")

# OPTIMIZERS ---------------------------------------------------------
f <- function(x, y){
  return((x-5)**2 + (y-10)**2)
}
# optim
res_optim <- optim(
  par    = c(2, 5),
  fn     = function(p) f(p[1], p[2]),
  method = "L-BFGS-B", # Bounds are only supported by this method
  lower  = c(1, 2),
  upper  = c(3, 15)
)
res_optim$par
# nlminb
res_nlminb <- nlminb(
  start     = c(2, 5),
  objective = function(p) f(p[1], p[2]),
  lower     = c(1, 2),
  upper     = c(3, 15)
)
res_nlminb$par

