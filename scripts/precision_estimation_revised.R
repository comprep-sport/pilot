# Script to perform a simulation to estimate the precision of the primary
# outcome for the project:
# "Computational Reproducibility in Sports Science"
# date: 05/2025
# author: Simon Nolte

# load packages
library(lme4)       # model fit
library(DescTools)  # binomial CI
library(dplyr)      # data wrangling
library(ggplot2)    # visualization

# default for study level reproducibility is beta(2, 2)
sim <- function(n = 50, beta = c(2, 2), type = "downsampled") {
  d <- data.frame(
    id = seq_len(n)
  )
  
  # use a negative binomial distribution with n = 1.5 and p = 0.25 to simulate 
  # the number of primary claims per study
  d$pcn <- rnbinom(n, 1.5, 0.25)
  
  # use a beta distribution to simulate the proportion per study
  d$prop <- rbeta(n, beta[[1]], beta[[2]])
  
  # drop studies with zero primary claims
  d <- d[d$pcn != 0, ]
  
  # create one row per primary claim
  d_long <- d[rep(1:nrow(d), d$pcn), ]
  
  # simulate success for each primary claim
  d_long$number <- ave(d_long$id, d_long$id, FUN = seq_along)
  d_long$value <- rbinom(nrow(d_long), 1, d_long$prop)
  
  # simulate the number of numbers per primary claim
  # informed by number per claim found in the pilot data
  d_long$nnum <- sample(1:4, nrow(d_long), replace = TRUE, prob = c(0.44, 0.49, 0.05, 0.02))
  
  # create one row per number
  d_max <- d_long[rep(1:nrow(d_long), d_long$nnum), ]
  d_max$code <- paste(d_max$id, d_max$number, sep = ".")
  d_max$numid <- ave(d_max$code, d_max$code, FUN = seq_along)
  d_max$code_final <- paste(d_max$code, d_max$numid, sep = ".")
  
  # calculate third-level probability
  d_max$result <- rbinom(nrow(d_max), 1, ifelse(d_max$value == 1, 0.9, 0.1))
  d_max_downsampled <- d_max[!duplicated(d_max$code), ]
  
  if (type == "downsampled") {
    mod <- glmer(result ~ 1 + (1 | id), family = binomial, data = d_max_downsampled)
  } else if (type == "threelevel") {
    mod <- glmer(result ~ 1 + (1 | id) + (1 | code), family = binomial, data = d_max)
  } else {
    stop("Give correct 'type' argument.")
  }
  prop <- plogis(fixef(mod))
  ci_logit <- confint(mod, parm = "(Intercept)", method = "Wald")
  ci_prop <- plogis(ci_logit)
  data.frame(
    x = prop[[1]],
    ci_lower = ci_prop[,1],
    ci_upper = ci_prop[,2]
  )
}

# set random seed
set.seed(4711)
# run 1000 simulations and save results (uncomment to run!)
#sim_results_revised_down <- purrr::map_dfr(1:1000, ~ sim(type = "downsampled"))
#save(sim_results_revised_down, file = "data/sim_results_revised_down.Rda")
set.seed(4711)
# run 1000 simulations and save results (uncomment to run!)
#sim_results_revised_three <- purrr::map_dfr(1:1000, ~ sim(type = "threelevel"))
#save(sim_results_revised_three, file = "data/sim_results_revised_three.Rda")

load("data/sim_results_revised_down.Rda")
load("data/sim_results_revised_three.Rda")

# calculate confidence interval width
sim_results_revised_down$width <- sim_results_revised_down$ci_upper - sim_results_revised_down$ci_lower
sim_results_revised_three$width <- sim_results_revised_three$ci_upper - sim_results_revised_three$ci_lower

# remove non-working fits
srvd <- sim_results_revised_down[sim_results_revised_down$width > 0.05,]
srvt <- sim_results_revised_three[sim_results_revised_three$width > 0.05,]

# number of fit not working
1000 - nrow(srvd)
#> 0
1000 - nrow(srvt)
#> 52

# mean values for parameter estimate and CI bounds
mean(srvd$x)
mean(srvd$ci_lower)
mean(srvd$ci_up)
#> 0.50 [0.41, 0.60]

mean(srvt$x)
mean(srvt$ci_lower)
mean(srvt$ci_up)
#> 0.51 [0.35, 0.66]
