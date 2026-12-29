# Comment from the authors

This is version 2.6.0 which:

- Adds the new methods `copula2sCOPE`, `copula2sCOPEnp` and `copulaBMW`. They were implemented from the original papers and are tested to recover the true parameters of data simulated after the papers' simulation designs
- Changes the formula specification of `copulaIMA` and its handling of `cdf = "ecdf"`

The examples of `copula2sCOPEnp` are only run in interactive sessions because the nonparametric bandwidth selection is slow.




## Test environments
* macbuilder 
* github actions: win, osx, linux (release and devel)
* win-builder: release and devel

## R CMD check results 
There were 0 ERRORs, 0 WARNINGs, and 1-3 insignificant NOTEs (mis-spellings, invalid DOI).
