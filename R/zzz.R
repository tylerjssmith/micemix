.onLoad = function(libname, pkgname) {
    packageStartupMessage(
        'micemix: Use Multiple Imputation with Exposure Mixture Models'
    )
}

utils::globalVariables(c(
    'imputation', 'estimate', 'Lower.CI', 'Upper.CI', 'weight',
    'emmval', 'component', 'mean_weight', 'emm_level',
    'll.diff', 'ul.diff', 'mean.diff', 'quantile'
))
