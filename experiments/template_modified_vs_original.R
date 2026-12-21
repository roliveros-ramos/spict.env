library(TMB)

# Compilar template con cambios y original (tokami mChangeK2)
compile("spict/src/spict.cpp")
compile("spict/src/spict_original.cpp")

# Carga las funciones de R y el dll de la version modificada
devtools::load_all("spict", compile = FALSE)
# Carga el dll de la versión original
dyn.load(dynlib("spict/src/spict_original"))

names(getLoadedDLLs())

# TEST --------------------------------------------------------------------
inp <- pol$albacore
res_modified <- fit.spict(inp, DLL = "spict_modified")
summary(res_modified)
res_original <- fit.spict(inp, DLL = "spict_original")
summary(res_original)


# COMPARACION -------------------------------------------------------------
res_original$opt$value
res_modified$opt$value
all.equal(
  res_original$opt$value,
  res_modified$opt$value,
  tolerance = 1e-5
)

data.frame(
  model = c("Original", "Modified"),
  objective = c(
    res_original$opt$value,
    res_modified$opt$value
  ),
  convergence = c(
    res_original$opt$convergence,
    res_modified$opt$convergence
  ),
  pdHess = c(
    res_original$pdHess,
    res_modified$pdHess
  ),
  max_gradient = c(
    max(abs(res_original$gradient.fixed)),
    max(abs(res_modified$gradient.fixed))
  )
)
res_original$opt$message
res_modified$opt$message

res_original$opt$counts
res_modified$opt$counts

res_original$opt$par
res_modified$opt$par

setdiff(
  names(res_original$report),
  names(res_modified$report)
)

setdiff(
  names(res_original$value),
  names(res_modified$value)
)

setdiff(
  names(res_original$pl),
  names(res_modified$pl)
)

plot(res_original)
plot(res_modified)
