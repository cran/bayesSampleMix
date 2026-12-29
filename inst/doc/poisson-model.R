## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6, fig.height = 4)

## ----setup--------------------------------------------------------------------
library(bayesSampleMix)

## ----data---------------------------------------------------------------------
beta <- c(1.2, 0.5, -0.4)
d <- simulate_mixture_data("poisson", n_prob = 300, n_nonprob = 300,
                           contamination = 0.25, beta = beta, x_shift = 2,
                           seed = 301)

## ----fit----------------------------------------------------------------------
fit <- mixture_fit(y ~ x1 + x2, d$prob, d$nonprob, family = "poisson",
                   n_iter = 1500, burnin = 500, seed = 1)
pooled <- baseline_fit(y ~ x1 + x2, rbind(d$prob, d$nonprob[names(d$prob)]),
                       family = "poisson", n_iter = 1500, burnin = 500, seed = 1)
rbind(truth = beta, naive_pooled = coef(pooled), mixture = coef(fit))
summary(fit)

## ----scores-------------------------------------------------------------------
filter_auc(1 - d$nonprob$contaminated, filter_scores(fit))
plot(fit, type = "scores")

## ----predict------------------------------------------------------------------
predict(fit, data.frame(x1 = c(-1, 0, 1), x2 = 0))

## ----irls---------------------------------------------------------------------
fit25 <- mixture_fit(y ~ x1 + x2, d$prob, d$nonprob, family = "poisson",
                     n_iter = 1500, burnin = 500, seed = 1,
                     control = mixture_control(irls_steps = 25))
rbind(irls_3 = coef(fit), irls_25 = coef(fit25))
c(irls_3 = fit$acceptance, irls_25 = fit25$acceptance)

