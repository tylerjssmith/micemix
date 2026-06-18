library(mice)

set.seed(1)
n  = 100
x1 = rnorm(n)
x2 = rnorm(n)
x3 = rnorm(n)
z  = rbinom(n, 1, prob = 0.5)
y = 1 + 2*x1 + 3*x2 - 4*x3 + z + rnorm(n, sd = 0.5)

dat = data.frame(x1, x2, x3, z, y)
dat$x1[sample(n, 10)] = NA
dat$x2[sample(n, 10)] = NA
test_mids = mice::mice(dat, m = 5, maxit = 2, seed = 1,
    printFlag = FALSE)

saveRDS(test_mids, testthat::test_path('fixtures', 'mids-basic.rds'))
