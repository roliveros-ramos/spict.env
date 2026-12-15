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
