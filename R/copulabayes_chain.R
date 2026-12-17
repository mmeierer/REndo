# Define the chain column names at a single place
# - The only place that defines these names, everything else looks them up here
# - Positions: In the sampler, the positions in the chain are derived from the names,
#   eg `match(l.colnames$cor, colnames(chain))`
# - grouped by block: every col is in exactly 1 block
# - Parameters names.endo andnames.exo: Names of the regressors. Exo may be empty.
#
# Example: endo "z1", "z2" and exo "x1"
#   intercept:          (Intercept)
#   endo:               z1, z2
#   exo:                x1
#   sigma2:             sigma2
#   cor:                cor[z1,z2], cor[z1,x1], cor[z2,x1]
#   rho:                rho_z1, rho_z2 (endo with error)
#   cor.exo.error:      cor[x1,error] (always 0)
#   priorvar.intercept: priorvar[(Intercept)]
#   priorvar.endo:      priorvar[z1], priorvar[z2]
#   priorvar.exo:       priorvar[x1]
copulabayes_chain_colnames <- function(names.endo, names.exo) {
  # paste0() with no names.exo would still return 1 name ("priorvar[]")
  if (length(names.exo) == 0) {
    names.cor.exo.error <- character(0)
    names.priorvar.exo <- character(0)
  } else {
    names.cor.exo.error <- paste0("cor[", names.exo, ",error]")
    names.priorvar.exo <- paste0("priorvar[", names.exo, "]")
  }

  # Correlations: Every combination
  names.regs <- c(names.endo, names.exo)
  m.names.cor <- outer(names.regs, names.regs, function(row.i, col.i) {
    return(paste0("cor[", row.i, ",", col.i, "]"))
  })

  # Same extraction as for the values, guarantees the same order
  names.cor <- copulabayes_matrix2vector(m.names.cor)

  return(list(
    intercept = "(Intercept)",
    endo = names.endo,
    exo = names.exo,
    sigma2 = "sigma2",
    cor = names.cor,
    rho = paste0("rho_", names.endo),
    cor.exo.error = names.cor.exo.error,
    priorvar.intercept = "priorvar[(Intercept)]",
    priorvar.endo = paste0("priorvar[", names.endo, "]"),
    priorvar.exo = names.priorvar.exo
  ))
}


# Matrix to build the chain
# - empty matrix, filled by sampler
# - named after chain_colnames, exactly 1 col per param
# - 1 row per iteration
# - starting values: Additional first row
#
copulabayes_chain_build_matrix <- function(l.colnames, num.iterations) {

  # Col order: Same order that the sampler reads it atm!
  # - cor, rho, cor.exo.error: The upper triangle of the copula correlation (error in last col/row)
  names.cols <- c(
    l.colnames$intercept,
    l.colnames$endo,
    l.colnames$exo,
    l.colnames$sigma2,
    l.colnames$cor,
    l.colnames$rho,
    l.colnames$cor.exo.error,
    l.colnames$priorvar.intercept,
    l.colnames$priorvar.endo,
    l.colnames$priorvar.exo
  )

  return(matrix(
    NA_real_,
    nrow = num.iterations + 1,
    ncol = length(names.cols),
    dimnames = list(NULL, names.cols)
  ))
}


# Draws that are left after burn-in and thinning
# - Use conda::window(): dont use custom math
# - chain: Full coda chain, starting values as iter 0
# - burnin: Drop the starting values and iterations 1 up to `burnin`
# - thin: Of the remaining iters, keep the first and then every n-th
#
# Example: 10 iterations, burnin = 4, thin = 2 keeps iterations 5, 7, 9
#
#' @importFrom stats window
copulabayes_chain_retained_draws <- function(chain, burnin, thin) {
  # Use coda::window()
  return(window(chain, start = burnin + 1, thin = thin))
}
