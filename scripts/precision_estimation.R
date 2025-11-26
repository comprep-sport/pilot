# Script to perform a simulation to estimate the precision of the primary
# outcome for the project:
# "Computational Reproducibility in Sports Science"
# date: 11/2025
# author: Simon Nolte

# load packages
library(lme4)       # model fit
library(DescTools)  # binomial CI
library(dplyr)      # data wrangling
library(ggplot2)    # visualization

# default for study level reproducibility is beta(2, 2)
sim <- function(n = 50, beta = c(2, 2), response_rate = 1, beta_nonresponse = c(2, 2)) {
  d <- data.frame(
    id = seq_len(n)
  )
  
  # use a negative binomial distribution with n = 1.5 and p = 0.25 to simulate 
  # the number of primary claims per study
  d$pcn <- rnbinom(n, 1.5, 0.25)
  
  # use a beta distribution to simulate the proportion per study
  # separately for studies with raw data and without
  n_responded <- round(n * response_rate, 0)
  d$prop <- NA
  d$prop[seq_len(n_responded)] <- rbeta(n_responded, beta[[1]], beta[[2]])
  d$prop[is.na(d$prop)] <- rbeta(n - n_responded, beta_nonresponse[[1]], beta_nonresponse[[2]])
  
  # drop studies with zero primary claims
  d <- d[d$pcn != 0, ]
  
  # create one row per primary claim
  d_long <- d[rep(1:nrow(d), d$pcn), ]
  
  # simulate success for each primary claim
  d_long$number <- ave(d_long$id, d_long$id, FUN = seq_along)
  d_long$value <- rbinom(nrow(d_long), 1, d_long$prop)
  
  # partial pooling
  mod <- glmer(value ~ 1 + (1 | id), family = binomial, data = d_long)
  prop <- plogis(fixef(mod))
  ci_logit <- confint(mod, parm = "(Intercept)", method = "Wald")
  ci_prop <- plogis(ci_logit)
  data.frame(
    x = prop[[1]],
    ci_lower = ci_prop[,1],
    ci_upper = ci_prop[,2]
  )
}

# function to run the simulation
run_sim <- function(name, k = 1000, seed = 4711, save = TRUE, ...) {
  set.seed(seed)
  res <- purrr::map_dfr(seq_len(k), function(x) sim(...))
  if (save) {
    save(res, file = paste0("data/sim_results_", name,".Rda"))
  } else {
    res
  }
}

# function to load the simulation results
load_sim <- function(name) {
  data <- get(load(paste0("data/sim_results_", name, ".Rda")))
  data$width <- data$ci_upper - data$ci_lower
  data
}

# function to calculate mean values for simulation results
analyse_sim <- function(data) {
  # remove problematic fits
  d <- data[data$width > 0.03, ]
  c(
    mean = mean(d$x),
    ci_lower = mean(d$ci_lower),
    ci_upper = mean(d$ci_upper),
    width = mean(d$width),
    excluded = nrow(data) - nrow(d)
  )
}

# calculate beta distribution with fixed mean and var
calc_beta <- function(mu, var) {
  a <- ((1 - mu) / var - 1 / mu) * mu ^ 2
  b <- a * (1 / mu - 1)
  c(a, b)
}

# run and save simulations (uncomment to run!)
n_response <- 50
response_rate <- 0.3
n_total <- round(n_response / response_rate)

#run_sim(name = "norm", k = 1000, n = n_response, response_rate = 1)
#run_sim(name = "minus0", k = 1000, n = n_total, response_rate = response_rate, beta_nonresponse = calc_beta(0.5, 0.05))
#run_sim(name = "minus10", k = 1000, n = n_total, response_rate = response_rate, beta_nonresponse = calc_beta(0.9*0.5, 0.05))
#run_sim(name = "minus50", k = 1000, n = n_total, response_rate = response_rate, beta_nonresponse = calc_beta(0.5*0.5, 0.05))

# load and analyse simulation results
load_sim("norm") |> analyse_sim()
#> 0.500 [0.390, 0.609] # 4 excluded
load_sim("minus0") |> analyse_sim()
#> 0.502 [0.439, 0.564]
load_sim("minus10") |> analyse_sim()
#> 0.466 [0.395, 0.519]
load_sim("minus50") |> analyse_sim()
#> 0.253 [0.193, 0.325] # 138 excluded

o <- load_sim("norm")
p_sim <- ggplot(o, aes(x = width)) +
  geom_histogram(binwidth = 0.01, color = "black", fill = "grey80") +
  scale_x_continuous(name = "95% confidence interval width") +
  scale_y_continuous(name = "Count", expand = c(0.01,0.01)) +
  theme_minimal() +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank()
  )
ggsave("plots/sim_results.png", plot = p_sim, dpi = 300, width = 5, height = 3.5, bg = "white")  

# 100% reduction (coding all claims without shared data as "non-reproducible")
# even for modest response rates, a 100% reduction will lead to very small estimates
#run_sim(name = "minus100", k = 1000, n = n_total, response_rate = 0.5, beta_nonresponse = c(0,1))
load_sim("minus100") |> analyse_sim()
#> 0.064 [0.027, 0.134] # 122 excluded