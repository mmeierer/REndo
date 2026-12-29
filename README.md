
<!-- README.md is generated from README.Rmd. Please edit that file -->

[![R CMD
checks](https://github.com/mmeierer/REndo/workflows/R-CMD-check/badge.svg?branch=development)](https://github.com/mmeierer/REndo/actions)
[![Tests](https://github.com/mmeierer/REndo/workflows/coverage/badge.svg?branch=development)](https://github.com/mmeierer/REndo/actions)
[![Coverage
Status](https://img.shields.io/codecov/c/github/mmeierer/REndo/development.svg)](https://app.codecov.io/github/mmeierer/REndo?branch=development)
[![CRAN
Status](https://www.r-pkg.org/badges/version/REndo)](https://cran.r-project.org/package=REndo)
[![CRAN
Downloads](https://cranlogs.r-pkg.org/badges/REndo)](https://cran.r-project.org/package=REndo)
[![Repo
Status](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![DOI:10.18637/jss.v107.i03](https://img.shields.io/badge/DOI-10.18637/jss.v107.i03-197DBE.svg)](https://doi.org/10.18637/jss.v107.i03)

See our publication in JSS for more details on the methods and usage:
[doi:10.18637/jss.v107.i03](https://doi.org/10.18637/jss.v107.i03)

# The REndo Package

Endogeneity arises when the independence assumption between an
explanatory variable and the error in a statistical model is violated.
Among its most common causes are omitted variable bias (e.g. like
ability in the returns to education estimation), measurement error
(e.g. survey response bias), or simultaneity (e.g. advertising and
sales).

Instrumental variable estimation is a common treatment when endogeneity
is of concern. However valid, strong external instruments are difficult
to find. Consequently, statistical methods to correct for endogeneity
without external instruments have been advanced. They are called
**internal instrumental variable models (IIV)**.

REndo implements the following instrument-free methods:

1)  latent instrumental variables approach (Ebbes, Wedel, Boeckenholt,
    and Steerneman 2005)

2)  joint estimation using copula (Park and Gupta 2012)

3)  higher moments estimation (Lewbel 1997)

4)  heteroskedastic error approach (Lewbel 2012)

5)  copula-based instrumental variable model (Haschka 2025)

6)  two-stage copula endogeneity correction (Yang et al. 2025)

7)  two-stage nonparametric copula endogeneity correction (Hu et
    al. 2025)

8)  Nonparametric control function with asymptotic theory (Breitung et
    al. 2024)

9)  multilevel GMM (Kim and Frees 2007)

## Walk-Through

Below, we present the syntax for each of the implemented instrument-free
methods:

### **Latent Instrumental Variables**

    latentIV(y ~ P, data, start.params=c()) 

The first argument is the formula of the model to be estimated, **y ~
P**, where **y** is the response and **P** is the endogenous regressor.
The second argument is the name of the dataset used and the last one,
**start.params=c()**, which is optional, is a vector with the initial
parameter values. When not indicated, the initial parameter values are
taken to be the coefficients returned by the OLS estimator of **y** on
**P**.

### **Copula Correction**

    copulaCorrection( y ~ X1 + X2 + P1 + P2 | continuous(P1) + discrete(P2), data, start.params=c(), num.boots)

The first argument is a two-part formula of the model to be estimated,
with the second part of the RHS defining the endogenous regressor, here
**continuous(P1) + discrete(P2)**. The second argument is the name of
the data, the third argument of the function, **start.params**, is
optional and represents the initial parameter values supplied by the
user (when missing, the OLS estimates are considered); while the fourth
argument, **num.boots**, also optional, is the number of bootstraps to
be performed (the default is 1000). Of course, defining the endogenous
regressors depends on the number of endogenous regressors and their
assumed distribution. Transformations of the explanatory variables, such
as I(X), ln(X) are supported.

### **Higher Moments**

    higherMomentsIV(y ~ X1 + X2 + P | P | IIV(iiv = gp, g= x2, X1, X2) + IIV(iiv = yp) | Z1, data)

Here, **y** is the response; the first RHS of the formula, **X1 + X2 +
P**, is the model to be estimated; the second part, **P**, specifies the
endogenous regressors; the third part, **IIV()**, specifies the format
of the internal instruments; the fourth part, **Z1**, is optional,
allowing the user to add any external instruments available.

Regarding the third part of the formula, **IIV()**, it has a set of
three arguments:

- **iiv** - specifies the form of the instrument,
- **g** - specifies the transformation to be done on the exogenous
  regressors,
- the set of exogenous variables from which the internal instruments
  should be built (it can be one or all of the exogenous variables).

A set of six instruments can be constructed, which should be specified
in the **iiv** argument of **IIV()**:

- **g** - for $(G_{t} - \bar{G})$,
- **gp** - for $(G_{t} - \bar{G})(P_{t}-\bar{P})$,
- **gy** - for $(G_{t} - \bar{G})(Y_{t}-\bar{Y})$,
- **yp** - for $(Y_{t} - \bar{Y})(P_{t}-\bar{P})$,
- **p2** - for $(P_{t} - \bar{P})^2$,
- **y2** - for $(Y_{t} - \bar{Y})^2$.

where $G=G(X_{t})$ can be either $x^2$, $x^3$, $ln(x)$ or $\frac{1}{x}$
and should be specified in the **g** argument of the third RHS of the
formula, as **x2, x3, lnx** or **1/x**. In case of internal instruments
built only from the endogenous regressor, e.g. **p2**, or from the
response and the endogenous regressor, like for example in **yp**, there
is no need to specify **g** or the set of exogenous regressors in the
**IIV()** part of the formula. The function returns a set of tests for
checking the validity of the instruments and the endogeneity assumption.

### **Heteroskedastic Errors**

     hetErrorsIV(y ~ X1 + X2 + X3 + P | P | IIV(X1,X2) | Z1, data)

Here, **y** is the response variable, **X1 + X2 + X3 + P** represents
the model to be estimated; the second part, **P**, specifies the
endogenous regressors, the third part, **IIV(X1, X2)**, specifies the
exogenous heteroskedastic variables from which the instruments are
derived, while the final part **Z1** is optional, allowing the user to
include additional external instrumental variables. Like in the higher
moments approach, allowing the inclusion of additional external
variables is a convenient feature of the function, since it increases
the efficiency of the estimates. Transformation of the explanatory
variables, such as I(X), ln(X) are possible both in the model
specification as well as in the IIV() specification.

### **Copula-based Instrumental Variable Model**

    copulaIMA(y ~ X + P | P, data, cdf, num.boots)

Haschka’s (2025) IMA corrects endogeneity with Gaussian copulas. Unlike
the copula correction of Park and Gupta (2012), it allows the endogenous
regressors **P** to be correlated with the exogenous regressors **X**.

It requires continuous endogenous regressors (at least one non-normal),
at least one exogenous regressor and a normally distributed error.
Exogenous regressors must be numeric but need not be continuous,
e.g. binary.

### **Two-Stage Copula Endogeneity Correction**

    copula2sCOPE(y ~ X + P | P, data, cdf, num.boots)

Yang et al.’s (2025) 2sCOPE generalises the copula correction of Park
and Gupta (2012). It allows the endogenous regressors **P** to be
correlated with the exogenous regressors **X**. If at least one
exogenous regressor is non-normal, **P** may even be normally
distributed.

It requires continuous endogenous regressors. Exogenous regressors can
be of any type. Without any, the method is equivalent to Park and Gupta
(2012) and **P** must be non-normal.

### **Two-Stage Nonparametric Copula Endogeneity Correction**

    copula2sCOPEnp(y ~ X + P | P, data, npcdistbw.args, bws, num.boots)

Hu et al.’s (2025) 2sCOPEnp builds the copula correction from a
nonparametric kernel estimate of the conditional CDF of each endogenous
regressor **P** given the exogenous regressors **X**. This relaxes the
Gaussian copula assumption and also supports discrete endogenous
regressors.

It requires at least one exogenous regressor. Endogenous regressors must
be numeric or ordered, exogenous regressors numeric, factor or ordered.
If **P** is independent of **X**, the method reduces to Park and Gupta
(2012).

### **Nonparametric Control Function**

    copulaBMW(y ~ X + P | P, data, cdf, num.boots)

Breitung et al.’s (2024) BMW is a copula-based control function approach
with asymptotic theory. It regresses each endogenous regressor **P** on
the exogenous regressors **X** and builds the correction terms from the
residuals. It does not require a Gaussian copula assumption and allows
conditional heteroskedasticity of the structural error.

It requires continuous endogenous regressors and at least one exogenous
regressor, which can be of any type. The part of **P** not explained by
**X** must be non-normal.

### **Multilevel GMM**

    multilevelIV(y ~ X11 + X12 + X21 + X22 + X23 + X31 + X33 + X34 + (1|CID) + (1|SID) | endo(X12), data)  

The call of the function has a two-part formula and an argument for data
specification. In the formula, the first part is the model
specification, with fixed and random parameter specification, and the
second part which specifies the regressors assumed endogenous, here
**endo(X12)**. The function returns the parameter estimates obtained
with fixed effects, random effects and the GMM estimator proposed by Kim
and Frees (2007), such that a comparison across models can be done.

## Installation Instructions

Install the stable version from CRAN:

    install.packages("REndo")

Install the development version from GitHub:

    devtools::install_github("mmeierer/REndo", ref = "development")
