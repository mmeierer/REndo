doc_rendocopulabayes_return <- function() {
  doc_intro <- c(
    return = "@return An object of class \\code{rendo.copula.bayes} which is a list that contains:"
  )

  doc_base <- doc_rendobase_return_list()
  doc_base[["coefficients"]] <- paste0(
    "\\item{\\code{coefficients}}{A named vector with posterior means of the ",
    "coefficients, the error variance (\\code{sigma2}), and the copula correlation of ",
    "each endogenous regressor with the error (\\code{rho_<name>}).}"
  )
  # fmt: skip
  doc_base[["fitted.values"]] <- "\\item{\\code{fitted.values}}{Fitted values of the structural model.}"
  doc_base[["residuals"]] <- "\\item{\\code{residuals}}{The structural residuals.}"

  doc_bayes <- c(
    chain = paste0(
      "\\item{\\code{chain}}{The full chain as \\code{coda::mcmc} object, ",
      "including the starting values (iteration 0) and the burn-in. Besides the ",
      "coefficients, it also contains the other copula correlations ",
      "(\\code{cor[<name>,<name>]}) and the prior variances of the coefficients ",
      "(\\code{priorvar[<name>]}).}"
    ),
    settings = paste0(
      "\\item{\\code{settings}}{A list with the sampler settings: \\code{method}, ",
      "\\code{num.iterations}, \\code{burnin}, and \\code{thin}.}"
    ),
    labels.endo = "\\item{\\code{labels.endo}}{The term labels of the endogenous regressors.}",
    labels.exo = "\\item{\\code{labels.exo}}{The term labels of the exogenous regressors.}"
  )

  # Empty line: Own paragraph after the list
  doc_mcmc <- c(
    "",
    "Use \\code{as.mcmc()} to get the draws after burn-in and thinning, for example for",
    "further diagnostics with the \\pkg{coda} package."
  )

  return(c(doc_intro, doc_base, doc_bayes, doc_mcmc))
}


new_rendo_copulabayes <- function(
  call,
  F.formula,
  mf,
  coefficients,
  names.main.coefs,
  fitted.values,
  residuals,
  chain,
  settings,
  labels.endo,
  labels.exo
) {
  return(.new_rendo_base(
    # Stuff for rendo.base
    call = call,
    F.formula = F.formula,
    mf = mf,
    # structural model coefficients, sigma2, and rhos
    coefficients = coefficients,
    # What to show in the coef table: Only structural coefs
    names.main.coefs = names.main.coefs,
    fitted.values = fitted.values,
    residuals = residuals,

    # Stuff specific to rendo.copula.bayes
    subclass = "rendo.copula.bayes",
    # full chain
    chain = chain,
    # sampler settings
    settings = settings,
    labels.endo = labels.endo,
    labels.exo = labels.exo
  ))
}
