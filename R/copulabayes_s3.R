# Credible intervals: Quantiles
# - by default for all coefs, incl sigma2 and rhos
#
#' @importFrom coda as.mcmc
#' @importFrom stats coef confint quantile
#' @export
confint.rendo.copula.bayes <- function(object, parm, level = 0.95, ...) {
  chain.retained <- as.matrix(as.mcmc(object))

  # Min num draws: Same rules as for bootstrap
  if (nrow(chain.retained) < 1 / (1 - level)) {
    stop(
      "Not enough draws (<1/(1-level)) were retained to derive the credible interval!",
      call. = FALSE
    )
  }

  # Param selection: Same behavior as stats:::confint.lm
  names.coefs <- names(coef(object))
  if (missing(parm)) {
    parm <- names.coefs
  } else if (is.numeric(parm)) {
    parm <- names.coefs[parm]
  }

  req.a <- (1 - level) / 2
  req.a <- c(req.a, 1 - req.a)
  ci <- t(apply(
    chain.retained[, parm, drop = FALSE],
    MARGIN = 2,
    FUN = quantile,
    probs = req.a
  ))

  # from stats:::format.perc - cannot call with ::: as gives CRAN note
  names.perc <- paste(
    format(100 * req.a, trim = TRUE, scientific = FALSE, digits = 3),
    "%"
  )
  dimnames(ci) <- list(parm, names.perc)

  return(ci)
}


# Re-export generic to call as.mcmc() without loading coda
#' @importFrom coda as.mcmc
#' @export
coda::as.mcmc


# Coda chain: Thinned & main params only (like coef)
#' @importFrom coda as.mcmc
#' @importFrom stats coef
#' @export
as.mcmc.rendo.copula.bayes <- function(x, ...) {
  chain.retained <- copulabayes_chain_retained_draws(
    chain = x$chain,
    burnin = x$settings$burnin,
    thin = x$settings$thin
  )

  return(chain.retained[, names(coef(x)), drop = FALSE])
}


#' @importFrom coda as.mcmc effectiveSize geweke.diag
#' @importFrom stats coef confint nobs sd
#' @export
summary.rendo.copula.bayes <- function(object, ...) {
  #summary method: full posterior summaries and convergence diagnostics

  chain.retained <- as.mcmc(object)

  # Summary table with 1 row per param
  # - NA if they cannot be derived, eg because of too few draws
  get_table <- function(names.params) {
    chain.params <- chain.retained[, names.params, drop = FALSE]

    ci <- tryCatch(
      confint(object, parm = names.params, level = 0.95),
      error = function(e) {
        return(matrix(
          NA_real_,
          nrow = length(names.params),
          ncol = 2,
          dimnames = list(names.params, c("2.5 %", "97.5 %"))
        ))
      }
    )
    # Geweke: is a test for nonconvergence of a MCMC chain: diffenrece of means test that compares the mean
    # of early in the chain to the mean late in the chain.
    geweke.z <- tryCatch(
      geweke.diag(chain.params)$z,
      error = function(e) {
        return(rep(NA_real_, length(names.params)))
      }
    )

    return(cbind(
      Mean = coef(object)[names.params],
      SD = apply(chain.params, MARGIN = 2, FUN = sd),
      ci,
      ESS = effectiveSize(chain.params),
      `Geweke z` = geweke.z
    ))
  }

  l.colnames <- copulabayes_chain_colnames(
    names.endo = object$labels.endo,
    names.exo = object$labels.exo
  )

  return(structure(
    list(
      call = object$call,
      labels.endo = object$labels.endo,
      nobs = nobs(object),
      settings = object$settings,
      num.draws = nrow(chain.retained),
      table.struct = get_table(c(object$names.main.coefs, l.colnames$sigma2)),
      table.rho = get_table(l.colnames$rho)
    ),
    class = "summary.rendo.copula.bayes"
  ))
}


#' @export
print.summary.rendo.copula.bayes <- function(x, ...) {

  print_table <- function(tab) {
    digits <- c(4, 4, 4, 4, 0, 2) # Mean, SD, intervals (2 cols), ESS, Geweke z
    for (i in seq_len(ncol(tab))) {
      tab[, i] <- round(tab[, i], digits = digits[i])
    }
    print(tab, na.print = "-")
  }

  cat("Bayesian Gaussian Copula Endogeneity Correction\n")
  cat(rep("-", 65), "\n", sep = "")

  cat("\nCall:\n")
  print(x$call)

  cat("\nEndogenous regressor(s):", paste(x$labels.endo, collapse = ", "), "\n")
  cat("Observations:", x$nobs, "\n")

  if (x$settings$method == "RW") {
    name.sampler <- "Adaptive random walk MH"
  } else {
    name.sampler <- "IWLS"
  }
  cat("\nMCMC settings:\n")
  cat("  Sampler: ", name.sampler, "\n", sep = "")
  # fmt: skip
  cat(
    "  Iterations: ", x$settings$num.iterations, "  |  Burn-in: ", x$settings$burnin,
    "  |  Thinning: ", x$settings$thin, "  |  Draws retained: ", x$num.draws, "\n",
    sep = ""
  )

  # Structural parameters
  cat("\nStructural parameters:\n")
  print_table(x$table.struct)

  #Endogeneity strength
  cat("\nEndogeneity strength (copula correlation with structural error):\n")
  cat("rho > 0: positive endogeneity bias; rho < 0: negative bias.\n")
  cat("if the 95% credible interval excludes 0, endogeneity is significant.\n\n")
  print_table(x$table.rho)

  # Convergence guidance
  cat("\nConvergence guidance:\n")
  cat("ESS: effective sample size after autocorrelation correction.\n") #Recommended that ESS is around
  #400 (number of chains * 100)
  cat("Geweke: z-score comparing first 10% to last 50% of the chain.\n") #If the means are significantly different from each other,
  #then this is evidence that the chain has not converged.

  invisible(x)
}

# plot method
#' @export
#' @importFrom coda as.mcmc
#' @importFrom graphics mtext par
plot.rendo.copula.bayes <- function(x, which = c("structural", "rho", "both"), ...) {
  which <- match.arg(which)

  old.par <- par(no.readonly = TRUE)
  on.exit(par(old.par), add = TRUE)

  clean.param.names <- function(nms) {
    # No suffix for intercept and sigma2
    suffix <- rep("", length(nms))
    suffix[nms %in% x$labels.endo] <- " (endogenous)"
    suffix[nms %in% x$labels.exo] <- " (exogenous)"
    nms <- gsub("^sigma2$", "sigma^2 (error variance)", nms)
    return(paste0(nms, suffix))
  }

  clean.rho.names <- function(nms) {
    gsub("^rho_", "rho: endogeneity of ", nms)
  }

  plot_mcmc_label <- function(chain.mat, display.names, section.label){
    n.params <- ncol(chain.mat)

    info.line <- paste0("Sampler:", x$settings$method, "| Draws retained:", nrow(chain.mat),
                        " | Burnin:", x$settings$burnin, "| Thin:", x$settings$thin)

    par(mfrow = c(n.params, 2),
        mar = c(4, 4, 3, 1),
        oma = c(0, 0, 3, 0))

    for (p in seq_len(n.params)){
      pname <- display.names[p]

      #left panel: the trace plot
      coda::traceplot(chain.mat[, p],main  = paste0("Trace: ", pname),
                      ylab  = pname, xlab  = "Iteration", col   = "steelblue", ...)

      #right panel: density plot

      coda::densplot(chain.mat[, p], main  = paste0("Posterior: ", pname),
                     xlab  = pname,col   = "steelblue", ... )

      #title
      mtext( text  = paste0(section.label, "\n", info.line), outer = TRUE,
             cex   = 0.85, font  = 2, line  = 1)
    }
  }

    chain.retained <- as.mcmc(x)
    l.colnames <- copulabayes_chain_colnames(
      names.endo = x$labels.endo,
      names.exo = x$labels.exo
    )

    if (which %in% c("structural", "both")) {
      names.struct <- c(x$names.main.coefs, l.colnames$sigma2)
      chain.plot  <- chain.retained[, names.struct, drop = FALSE]
      param.names <- clean.param.names(colnames(chain.plot))
      plot_mcmc_label(chain.plot, param.names, "Structural parameters")
    }

    if (which %in% c("rho", "both")) {
      chain.rho.plot <- chain.retained[, l.colnames$rho, drop = FALSE]
      rho.names <- clean.rho.names(colnames(chain.rho.plot))
      plot_mcmc_label( chain.rho.plot, rho.names,
        paste0( "Endogeneity strength (rho)", "\nrho > 0: OLS overestimates  |  rho < 0: OLS underestimates",
          "\nCredible interval excluding 0 confirms endogeneity"
        )
      )
    }

  invisible(x)
}
