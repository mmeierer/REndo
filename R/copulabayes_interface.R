#' Bayesian Gaussian Copula Endogeneity Correction
#'
#' @description
#' Fits the Bayesian in a one-step Gaussian copula endogeneity correction.
#' The method treats the marginal distributions of all regressors, the full copula
#' correlation matrix, and the regression coefficients as random variables and
#' samples them jointly via Markov chain Monte Carlo (MCMC). This avoids the use
#' of plug-in estimates for CDFs and correlations which allows precise finite-sample
#' inference without having to rely on asymptotic assumptions or any bootstrap procedure.
#'
#' @templateVar data.addition Endogenous and exogenous regressors must be \code{numeric}.
#' @template template_param_formuladataverbose
#'
#' @param num.iterations a positive integer giving the total number of MCMC iterations.
#' From Haschka (2025), it is suggested to use 102000 as number of iterations, with a burnin of 2000
#' and a thinning by 100, in order to have 1000 posterior draws. For a 'quick' exploratory run, a smaller
#' value can be used for the number of iteration (e.g. 12000 with a thinning of 10). However, always check
#' convergence diagnostics first.
#'
#' @param burnin a non-negative integer giving the number of initial MCMC draws to discard as burn-in.
#' Default is 2000. Burn-in draws show the chain's dependence on the starting values and should not be used
#' for inference.
#'
#' @param thin a positive integer giving the thinning interval. Only keep the \code{thin} th draw after burn-in.
#' Default is 100 (for an iteration of 102000 and burning of 2000 in order to have 1000 posterior draws).
#' Thinning is used to reduce autocorrelation between consecutive draws.
#'
#' @param method a character string which specify the Metropolis-Hastings (MH) for the regression coefficients
#' and error variance
#'
#' - `"RW"`: Adaptive random walk Metropolis-Hastings.
#'     All parameters \eqn{(\alpha, \delta, \beta, \log\sigma^2)} are
#'     proposed jointly from a multivariate normal centered at the current values.
#'     The proposal scale is adapted every 50 iterations via Robbins-Monro scaling
#'     to target an acceptance rate of 20--40% (Roberts and Rosenthal, 2009).
#' - `"IWLS"`: Iteratively weighted least squares proposal from Haschka (2026),
#'     where coefficients are proposed using the IWLS information matrix and the error variance
#'     is proposed using a Laplace approximation to the log-posterior of \eqn{\log\sigma^2}.
#'
#' @details
#' ## Model
#'
#' Consider the following linear regression model
#' \deqn{Y_i = \alpha + X_i' \beta + Z_i' \delta + \varepsilon_i}
#'
#' where
#' \eqn{i = 1, \dots, N} indexes observations,
#' \eqn{Z_i} is a \eqn{(K \times 1)} vector of continuous
#' endogenous regressors correlated with \eqn{\varepsilon_i},
#' \eqn{X_i} is an \eqn{(L \times 1)} vector of exogenous regressors
#' uncorrelated with \eqn{\varepsilon_i},
#' \eqn{\varepsilon_i \sim N(0, \sigma^2)}.
#'
#'
#' ## Identification requirements
#' Endogenous regressors \eqn{Z} needs to be non-normal, otherwise the chain will fail to converge.
#' Only continuous endogenous regressors are supported.
#'
#'
#' ## Methodology
#'
#' The method jointly samples all unknowns in one step via MCMC
#' (from Appendix D online, see algorithm 1). Each iteration would go through the
#' following steps:
#'
#' \enumerate{
#'   \item {Regression coefficients and error variance}: \eqn{(\alpha, \boldsymbol{\delta}, \boldsymbol{\beta}, \sigma^2)}
#'         updated by Metropolis-Hastings. The proposal depends on \code{method}
#'   \item {Copula correlation matrix} \eqn{W \sim W^{-1}(I, K+L+1)} ( Haschka 2025, eq. 8).
#'         This is updated by Gibbs sampling via the inverse Wishart full conditional (Appendix A, W5):
#'         \eqn{W | \cdot \sim W^{-1}(\sum_i \xi_i \xi_i' + I,\, N + K + L + 1)}.
#'         Converted to a correlation matrix \eqn{\Sigma} via Cholesky factorisation.
#'         Correlations between exogenous regressors and the structural error are
#'         set to zero, enforcing exogeneity of \eqn{X}.
#'   \item {Marginal distributions} of all regressors modelled nonparametrically via
#'         Dirichlet probability masses \eqn{\lambda_\varpi \sim \text{Dir}(1,\ldots,1)} (from Haschka 2025 eq. 9).
#'         This is updated by Gibbs sampling (Appendix B, W7):
#'         \eqn{\lambda_\varpi | v_\varpi \sim \text{Dir}(m_\varpi, \,1 + n_1,\ldots, 1 + n_{m_\varpi})}.
#'         The marginal CDF is never fixed but re-estimated at every iteration.
#' }
#'
#' ## Convergence diagnostics for the RW method
#' The acceptance rate is printed every 500 iterations when \code{verbose = TRUE}.
#' A rate between 20% and 40% shows that the proposal scale is well-tuned (the sampler
#' adapts automatically every 50 iterations via Robbins-Monro scaling). This convergence
#' diagnostics should be verified before any conclusion.
#'
#' ##Starting values
#'
#' Starting values are chosen as follows (from Appendix D of Haschka 2025;
#' the paper states that starting values can be arbitrary):
#' \itemize{
#'   \item \eqn{(\alpha, \delta, \beta)}: OLS estimates from regressing
#'         \code{y} on all regressors.
#'   \item \eqn{\sigma^2}: sample variance of OLS residuals.
#'   \item Copula matrix \eqn{\Sigma}: identity matrix (no correlation
#'         assumed a priori).
#'   \item Dirichlet masses \eqn{\lambda_\varpi}: drawn from
#'         \eqn{\text{Dir}(1,\ldots,1)} (uniform over all possible
#'         discrete distributions on the observed values).
#'   \item Horseshoe hyperprior variances \eqn{(s_\alpha, s_\delta, s_\beta)}:
#'         initialised at 1000.
#' }
#'
#' ##Prior distributions
#'
#' \itemize{
#'   \item \strong{Regression coefficients} (horseshoe shrinkage,
#'         Haschka 2026, eq.\ 5--6):
#'         \eqn{\alpha \mid s_\alpha \sim N(0, s_\alpha)},
#'         \eqn{\delta_k \mid s_k \sim N(0, s_k)},
#'         \eqn{\beta_l \mid s_l \sim N(0, s_l)},
#'         where each variance \eqn{s} has a half-Cauchy hyperprior
#'   \item \strong{Error variance} (Haschka 2026, eq.\ 7):
#'         \eqn{\sigma^2 \sim \text{IG}(0.001, 0.001)}, a nearly flat
#'         prior on the positive real line.
#'   \item \strong{Copula covariance matrix} (Haschka 2026, eq.\ 8):
#'         \eqn{W \sim W^{-1}(I, K+L+1)}, prior centred at the identity
#'         matrix. No correlation assumed a priori.
#'   \item \strong{Marginal distributions} (Haschka 2026, eq.\ 9):
#'         \eqn{\lambda_\varpi \sim \text{Dir}(1,\ldots,1)}, uniform
#'         over all possible discrete distributions on the observed values.
#' }
#'
#' ## Plots
#'
#' The \code{plot()} method produces trace plots and posterior density
#' plots side by side for each parameter, using the \pkg{coda} package.
#' The \code{params} argument controls which set of parameters to display:
#'
#' \describe{
#'   \item{\code{params = "structural"}}{
#'     Shows trace and posterior density for the structural parameters:
#'     the intercept \eqn{\alpha}, the endogenous regressor coefficients
#'     \eqn{\delta_1,\ldots,\delta_K}, the exogenous regressor coefficients
#'     \eqn{\beta_1,\ldots,\beta_L} (if any), and the error variance
#'     \eqn{\sigma^2}.
#'   }
#'   \item{\code{params = "rho"}}{
#'     Shows trace and posterior density for the endogeneity strength
#'     parameters \eqn{\rho_1,\ldots,\rho_K}: the copula correlations
#'     between each endogenous regressor and the structural error.
#'     A positive \eqn{\rho_k} means OLS overestimates \eqn{\delta_k};
#'     A negative \eqn{\rho_k} means OLS underestimates \eqn{\delta_k}.
#'   }
#'   \item{\code{params = "all"} (default)}{
#'     Shows plots for structural parameters followed by endogeneity
#'     correlations.
#'   }
#' }
#'
#' Instead of a set, \code{params} also takes exact parameter names as returned by
#' \code{coef()}. Sets and names can be combined, for example
#' \code{params = c("structural", "rho_z1")}.
#'
#' Further arguments are passed on to the plot method of the \pkg{coda} package, for
#' example \code{trace = FALSE} to only show the densities.
#'
#' \strong{How to read the plots:}
#' \describe{
#'  \item{Trace plot (left panel)}{
#'     Shows the sampled value of the parameter at each retained draw.
#'     A well-converged chain looks like a stationary horizontal fuzzy band
#'     with no visible trend, no drift, and no long flat stretches.
#'     A visible upward or downward trend means the chain may not have reached
#'     its stationary point yet. One solution could be to increase \code{burnin}.
#'     Long flat stretches where the chain does not move mean the proposal
#'     is poorly tuned or the model is not identified. Check the acceptance
#'     rate and verify that the distribution of the endogenous regressor(s) (need to be non-normal)
#'   }
#'   \item{Posterior density (right panel)}{
#'     Shows the kernel density estimate of the marginal posterior
#'     distribution of the parameter. A symmetric, single-peaked (unimodal) density
#'     signals a well-identified parameter and a highly concentrated posterior.
#'     A flat or bimodal density suggests non-identification or poor mixing.
#'     Check ESS and Geweke diagnostics from \code{summary()}.
#'   }
#' }
#'
#' ## Formula interface
#' Formula follows a two-part notation:
#'
#' \preformatted{y ~ X + Z | Z #one endogenous regressor}
#' \preformatted{y ~ X + Z1 + Z2 | Z1 + Z2 #two endogenous regressors}
#'
#'
#' @eval doc_rendocopulabayes_return()
#'
#' @template template_references_parkgupta2012
#'
#'
#' @template template_references_haschka2025bayes
#'
#' @references
#' Roberts, G. O. and Rosenthal J. S. (2009) Examples of adaptive MCMC.
#' \emph{Journal of Computational and Graphical Statistics} 18(2), 349--367
#'
#' @family copula-based methods
#'
#' @seealso \code{\link[REndo:dataCopBayes]{dataCopBayes},
#' \link[REndo:dataCopBayesMulti]{dataCopBayesMulti}} for detailed
#' information about the simulated datasets
#'
#' @examples
#' \donttest{
#' # Example 1: Bayesian Gaussian copula endogeneity correction
#' # based on Section 4.1, eq. (12) to (16)
#' # N = 1000
#' # True parameters are: alpha=2, beta=6 (x), delta=-4 (z), sigma^2 =5
#' # z ~ lognormal(0,1): non-normal, required for identification as per section 2
#' # x ~ N(0,1) for exogenous regressor, correlated with z (rho_xz=0.3)
#' # Endogeneity strength is rho_ze = 0.7
#' # There is only one endogenous regressor(z_i) and one exogenous regressor (x_i) correlated
#' #with each other
#' #------------------------------------------------------------------------
#' data("dataCopBayes")
#' res_bayes <- copulaBayes(
#'   y ~ x + z | z,
#'   data           = dataCopBayes,
#'   num.iterations = 12000,
#'   burnin         = 2000,
#'   thin           = 10,
#'   verbose        = TRUE
#' )
#' summary(res_bayes)
#' plot(res_bayes)
#'
#' # Use the fitted object with the coda package: Draws after burn-in and thinning
#' coda::HPDinterval(as.mcmc(res_bayes))
#'
#' # Example 2: Multiple endogenous and exogenous regressors
#' # extension of example 1
#' # True parameters: alpha=1, delta1= -2 (z1), delta2=1.5 (z2), beta1=0.5 (x1), beta2=-1 (x2), sigma^2=3
#' # z1 ~ lognormal(0,1), z2 ~ Gamma(2,1): both non-normal
#' # Endogeneity strengths: rho_z1e=0.6, rho_z2e=0.5
#' #------------------------------------------------------------------------
#' data("dataCopBayesMulti")
#' res_bayes_multi <- copulaBayes(
#'   y ~ x1 + x2 + z1 + z2 | z1 + z2,
#'   data           = dataCopBayesMulti,
#'   num.iterations = 12000,
#'   burnin         = 2000,
#'   thin           = 10,
#'   method         = "IWLS",
#'   verbose        = TRUE
#' )
#' summary(res_bayes_multi)
#' plot(res_bayes_multi, params = "rho")
#' }
#'
#' @md
#' @export
#'
#' @importFrom stats terms
#' @importFrom Formula as.Formula
copulaBayes <- function(
  formula,
  data,
  num.iterations = 102000, #paper default but for quick testing 12000 iterations with 10 thin ?
  burnin = 2000,
  thin = 100,
  method = c("IWLS", "RW"),
  verbose = TRUE
) {
  cl <- match.call()

  allowed.methods <- c("IWLS", "RW")
  check_err_msg(checkinput_copula2stage_data_basics(data))


  # Structure: y ~ X + P | P
  # - >= 1 endogenous regressor
  # - exo: optional (not required)
  # - all regressors (endo & exo) and responses: numeric
  # - Interactions: Block (because uncertain whether really allowed, eg interaction with endo var)
  check_err_msg(checkinput_copula2stage_formula_data(
    formula = formula,
    data = data,
    min.num.exo = 0,
    allow.interactions = FALSE,
    allow.constant.regressors = FALSE,
    warn.low.card.endo = TRUE,
    allowed.classes.endo = "numeric",
    allowed.classes.exo = "numeric"
  ))
  check_err_msg(checkinput_copulabayes_formula_forbidden_names(
    formula = formula,
    data = data
  ))

  check_err_msg(checkinput_copulabayes_numiterations_burnin_thin(
    num.iterations = num.iterations,
    burnin = burnin,
    thin = thin
  ))
  check_err_msg(checkinput_copula2stage_verbose(verbose))
  check_err_msg(checkinput_copulabayes_method(method = method, allowed.methods = allowed.methods))

  method <- match.arg(method, choices = allowed.methods)

  F.formula <- Formula::as.Formula(formula)
  labels.main <- labels(terms(F.formula, data = data, rhs = 1))
  labels.endo <- labels(terms(F.formula, data = data, rhs = 2))
  labels.exo <- labels.main[!(labels.main %in% labels.endo)]

  ##note that paper  does not mention whether exogenous regressors are required explicitly.
  ##The paper also only epxlores cases when the exogenous regressor is present. But having no exogenous regressors in this case
  ##should be mathematically valid. I think we should warn the users if this case ?
  if (length(labels.exo) == 0) {
    warning(
      "No exogenous regressors found. Identification is based solely on non-normality of the endogenous regressor(s).",
      call. = FALSE
    )
  }

  l.parts <- copulabayes_build_model_parts(
    F.formula = F.formula,
    data = data
  )
  y <- l.parts$y
  z <- l.parts$z
  x <- l.parts$x

  # MCMC
  if (verbose) {
    message( "Fitting Bayesian copula model (",
      ifelse(method == "RW",
             "adaptive random walk MH",
             "IWLS proposal"),
      ") for ", ncol(z), " endogenous and ", ncol(x), " exogenous regressor(s), n = ", length(y), " observations."
    )
    if (method == "IWLS") {
      message("Note: IWLS proposal may freeze during warm-up (iterations 1-5000). ")
    }
  }

  chain.full <- if (method == "RW") {
    copulabayes_mcmc_rw(y = y, z = z, x = x, num.iterations = num.iterations, verbose = verbose)
  } else {
    copulabayes_mcmc_iwls(y = y, z = z, x = x, num.iterations = num.iterations, verbose = verbose)
  }

  # start=0: First row is start values and not a draw/iteration,
  # hence first obs = iteration number 0
  chain.full <- coda::mcmc(chain.full, start = 0)

  # Coefs: Posterior means
  chain.retained <- copulabayes_chain_retained_draws(
    chain = chain.full,
    burnin = burnin,
    thin = thin
  )
  l.colnames <- copulabayes_chain_colnames(
    names.endo = colnames(z),
    names.exo = colnames(x)
  )
  # main: Coefs of the structural model
  # labels.main: Same order as in formula
  names.main.coefs <- c(l.colnames$intercept, labels.main)
  names.coefs <- c(names.main.coefs, l.colnames$sigma2, l.colnames$rho)
  coefficients <- colMeans(chain.retained[, names.coefs, drop = FALSE])

  # Fitted vals and residuals of structural model
  # cannot use model.matrix(): Sampler always assumes intercept, but formula might not
  # have one.
  # use names.main.coefs to select and bring X to same order as coefs
  X <- cbind("(Intercept)" = 1, z, x)[, names.main.coefs, drop = FALSE]
  fitted.values <- drop(X %*% coefficients[names.main.coefs])
  residuals <- y - fitted.values

  return(new_rendo_copulabayes(
    call = cl,
    F.formula = F.formula,
    mf = l.parts$mf,
    coefficients = coefficients,
    names.main.coefs = names.main.coefs,
    fitted.values = fitted.values,
    residuals = residuals,
    chain = chain.full,
    # sampler settings
    settings = list(
      method = method,
      num.iterations = num.iterations,
      burnin = burnin,
      thin = thin
    ),
    labels.endo = labels.endo,
    labels.exo = labels.exo
  ))
}
