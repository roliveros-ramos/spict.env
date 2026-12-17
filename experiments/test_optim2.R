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
