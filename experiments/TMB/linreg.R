library(TMB)
compile("experiments/TMB/linreg.cpp")# transforma el codigo c++ en una 
# biblioteca (coleccion de clases, funciones, etc) compartida, 
#se generan archivos .dll y .o

dyn.load( # carga la biblioteca
  dynlib("experiments/TMB/linreg")# nombre de archivo de la biblioteca
  )
set.seed(123)
data <- list(Y = rnorm(10) + 1:10, x=1:10)
parameters <- list(a=0, b=0, logSigma=0)
obj <- MakeADFun(data, parameters, DLL="linreg")
obj$hessian <- TRUE
opt <- do.call("optim", obj)
opt
opt$hessian ## <-- FD hessian from optim
obj$he()    ## <-- Analytical hessian
sdreport(obj)