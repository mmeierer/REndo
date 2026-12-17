new_rendo_copulabayes <- function(
  call,
  F.formula,
  mf,
  coefficients,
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
    # structural model coefficients
    coefficients = coefficients,
    # What to show in the coef table: All coefs
    names.main.coefs = names(coefficients),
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
