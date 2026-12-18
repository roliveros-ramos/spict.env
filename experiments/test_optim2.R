library(calibrar)
f <- function(par){
  x <- par[1]
  y <- par[2]
  return((x-2)**2 + (y-4)**2)
}
optim2(par = rep(4, 2), 
       fn = f,
       method = "nlminb",
       lower = c(3, -Inf),
       upper = c(5, Inf)
)


# TEST WITH LISTS ---------------------------------------------------------
par <- list(
  x = c(0, 0, 0),
  y = c(5, 6)
)
f <- function(par) {
  sum((par$x + 4)^2) +
    sum((par$y - c(3, 8))^2)
}
lower <- list(
  x = c(-3, -2, -1),
  y = c(4, 5)
)
upper <- list(
  x = c(1, 2, 3),
  y = c(6, 7)
)
opt <- optim2(par = par, fn = f, method = "nlminb", 
              lower = lower, upper = upper)
opt$par

unlist(opt$par)
unlist(upper)
unlist(lower)


# MISSING BOUNDS ----------------------------------------------------------
lower <- list(x = c(-3, -2, -1))
upper <- list(x = c(1, 2, 3))
opt <- optim2( #Error
  par = par,
  fn = f,
  method = "nlminb",
  lower = lower,
  upper = upper
)
length(unlist(par))    # 5
length(unlist(lower))  # 3
length(unlist(upper))  # 3

# FIXING
lower <- list(x = c(-3, -2, -1), y = c(-Inf, -Inf))
upper <- list(x = c(1, 2, 3), y = c(Inf, Inf))
length(obj$par)
opt <- optim2( #No error
  par = par,
  fn = f,
  method = "nlminb",
  lower = lower,
  upper = upper
)
opt
length(unlist(par))    
length(unlist(lower))  
length(unlist(upper))  
# Conclusion:
# optim2() fails when bounds are specified for only
# a subset of parameters without completing the remaining bounds.