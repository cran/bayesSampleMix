## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6, fig.height = 4)

## ----setup--------------------------------------------------------------------
library(bayesSampleMix)

## ----data---------------------------------------------------------------------
beta <- c(0.2, 1, -0.8)
d <- simulate_mixture_data("binomial", n_prob = 400, n_nonprob = 400,
                           contamination = 0.3, beta = beta, x_shift = 2,
                           seed = 201)
head(d$nonprob)

## ----fit----------------------------------------------------------------------
fit <- mixture_fit(y ~ x1 + x2, d$prob, d$nonprob, family = "binomial",
                   n_iter = 1500, burnin = 500, seed = 1)
pooled <- baseline_fit(y ~ x1 + x2, rbind(d$prob, d$nonprob[names(d$prob)]),
                       family = "binomial", n_iter = 1500, burnin = 500, seed = 1)
prob_only <- baseline_fit(y ~ x1 + x2, d$prob, family = "binomial",
                          n_iter = 1500, burnin = 500, seed = 1)
rbind(truth = beta, prob_only = coef(prob_only), naive_pooled = coef(pooled),
      mixture = coef(fit))
summary(fit)

## ----classification-----------------------------------------------------------
s <- filter_scores(fit)
filter_auc(1 - d$nonprob$contaminated, s)
boxplot(s ~ d$nonprob$contaminated, names = c("compatible", "contaminated"),
        ylab = "filter score", main = "Posterior P(compatible)")

## ----predict------------------------------------------------------------------
nd <- data.frame(x1 = c(-1, 0, 1), x2 = 0)
predict(fit, nd)

