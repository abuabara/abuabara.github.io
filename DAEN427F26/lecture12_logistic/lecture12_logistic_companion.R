#  Lecture 12: Bayesian Logistic Regression
#  DAEN 427 / ISEN 427 / ISEN 627 -- Fall 2026

# ---------------------------------------------------------------------
# Setup
# install.packages(c("bayesrules", "rstanarm", "bayesplot",
#                    "tidyverse", "tidybayes", "broom.mixed"))

library(bayesrules)   # data + classification_summary()
library(rstanarm)     # stan_glm(): Bayesian regression
library(bayesplot)    # MCMC diagnostic plots
library(tidyverse)    # data handling + ggplot
library(tidybayes)    # draw curves from the prior / posterior
library(broom.mixed)  # tidy() model summaries

# The running example: rain in Perth (1,000 days)
data(weather_perth)

weather <- weather_perth %>%
  select(raintomorrow, humidity9am, humidity3pm, raintoday)

head(weather)
table(weather$raintomorrow)            # how many rainy days?
mean(weather$raintomorrow == "Yes")    # overall rain rate (about 0.19)

# ---------------------------------------------------------------------
# 1. Why a binary Y needs a new model
# Y is "No"/"Yes". A straight line would predict values below 0 or above 1.

ggplot(weather,
       aes(x = humidity9am,
           y = as.numeric(raintomorrow == "Yes"))) +
  geom_jitter(height = 0.05, size = 0.5, alpha = 0.4) +
  geom_smooth(method = "lm", se = FALSE, color = "red") + # straight line
  labs(x = "9 a.m. humidity (%)", y = "rain tomorrow? (0/1)",
       title = "A straight line is not a probability")

# Rain rate by humidity bracket: the pattern looks like an S-curve
weather %>%
  mutate(humidity_bracket = cut(humidity9am, breaks = seq(10, 100, by = 10))) %>%
  group_by(humidity_bracket) %>%
  summarize(rain_rate = mean(raintomorrow == "Yes")) %>%
  ggplot(aes(x = humidity_bracket, y = rain_rate, group = 1)) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  geom_point(size = 3) +
  labs(x = "9 a.m. humidity bracket", y = "observed rain rate")

brackets <- weather %>%
  filter(!is.na(humidity9am)) %>%
  mutate(humidity_bracket = cut(humidity9am, breaks = seq(10, 100, by = 10),
                                include.lowest = TRUE),
         midpoint = (as.numeric(humidity_bracket) - 1) * 10 + 15) %>%
  group_by(humidity_bracket, midpoint) %>%
  summarize(rain_rate = mean(raintomorrow == "Yes"), n = n(), .groups = "drop")

ggplot(brackets, aes(x = midpoint, y = rain_rate)) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +  # straight line <------
  geom_smooth(data = weather,                              # logistic S-curve <---
              aes(x = humidity9am, y = as.numeric(raintomorrow == "Yes")),
              method = "glm", method.args = list(family = binomial),
              se = FALSE, color = "blue", inherit.aes = FALSE) +
  geom_point(aes(size = n)) +
  scale_x_continuous(breaks = seq(10, 100, by = 10)) +
  labs(x = "9 a.m. humidity (bracket midpoint)", y = "observed rain rate")

# ---------------------------------------------------------------------
# 2. Probability <-> odds <-> log-odds
prob_to_odds    <- function(p)    p / (1 - p)
odds_to_prob    <- function(odds) odds / (1 + odds)
prob_to_logodds <- function(p)    log(p / (1 - p))
logodds_to_prob <- function(lo)   exp(lo) / (1 + exp(lo))

p <- c(2/3, 1/2, 1/3, 0.8)

data.frame(prob = p,
           odds = prob_to_odds(p),
           log_odds = prob_to_logodds(p))

# Our prior belief: 20% chance of rain
prob_to_odds(0.2)       # 0.25
prob_to_logodds(0.2)    # about -1.4   <-- remember this number!

# ---------------------------------------------------------------------
# 3. Reading the coefficients
# Example: log(odds) = -4 + 0.1 * X
b0 <- -4
b1 <-  0.1

exp(b0) # odds when X = 0  (about 0.018)
exp(b1) # each +1 in X multiplies the odds by about 1.105

# Probability at a few humidity values
x <- c(0, 40, 80, 99)

data.frame(humidity = x,
           prob = logodds_to_prob(b0 + b1 * x))

# The S-curve: a line on the log-odds scale becomes an S on the prob. scale
curve(logodds_to_prob(b0 + b1 * x), from = 0, to = 100,
      xlab = "X", ylab = "probability", main = "log(odds) = -4 + 0.1 X")

# ---------------------------------------------------------------------
# 4. Tuning the priors
# Intercept (centered at typical humidity): beta0c ~ N(-1.4, 0.7^2)
# Slope:                                    beta1  ~ N(0.07, 0.035^2)

# What do these priors mean on familiar scales?
logodds_to_prob(-1.4 + c(-2, 2) * 0.7)   # rain chance on a typical day: ~0.06 to 0.50
exp(0.07 + c(-2, 2) * 0.035)             # odds multiplier per humidity point: ~1.00 to 1.15

# ---------------------------------------------------------------------
# 5. Simulate the priors
# By hand!!! draw 100 (beta0c, beta1) pairs and plot the curves -------
# NOTE: rstanarm puts the intercept prior on the *centered* intercept,
# ie. the log-odds of rain at the AVERAGE humidity, so we center X too.
set.seed(22)

x_bar <- mean(weather$humidity9am)

prior_draws <- tibble(
  draw   = 1:100,
  beta0c = rnorm(100, mean = -1.4, sd = 0.7),
  beta1  = rnorm(100, mean = 0.07, sd = 0.035)
)

prior_curves <- prior_draws %>%
  crossing(humidity9am = 0:100) %>%
  mutate(prob = logodds_to_prob(beta0c + beta1 * (humidity9am - x_bar)))

ggplot(prior_curves, aes(x = humidity9am, y = prob, group = draw)) +
  geom_line(alpha = 0.3) +
  labs(x = "9 a.m. humidity (%)", y = "P(rain tomorrow)",
       title = "100 models drawn from the prior (by hand)")

# 5b. With rstanarm: prior_PD = TRUE  -> sample from the PRIOR only ----
rain_model_prior <- stan_glm(
  raintomorrow ~ humidity9am,
  data = weather, family = binomial, # binomial = logistic regression
  prior_intercept = normal(-1.4, 0.7),
  prior           = normal(0.07, 0.035),
  chains = 4, iter = 5000*2, seed = 84735,
# !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
  prior_PD = TRUE) # <-- ignore the data
# !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

# 100 prior models (should look like the hand-made plot above)
set.seed(22)

weather %>%
  add_epred_draws(rain_model_prior, ndraws = 100) %>%
  ggplot(aes(x = humidity9am, y = .epred, group = .draw)) +
  geom_line(alpha = 0.3) +
  labs(x = "9 a.m. humidity (%)", y = "P(rain tomorrow)",
       title = "100 models drawn from the prior (rstanarm)")

# Proportion of rainy days in 100 fake datasets simulated from the prior
set.seed(22)

weather %>%
  add_predicted_draws(rain_model_prior, ndraws = 100) %>%
  group_by(.draw) %>%
  summarize(proportion_rain = mean(.prediction == 1)) %>%
  ggplot(aes(x = proportion_rain)) +
  geom_histogram(color = "white", bins = 20) +
  labs(x = "simulated rain rate", title = "Prior predictive: about 5% to 50%")

# ---------------------------------------------------------------------
# 6. The posterior: what the data say
# Same model, now WITH the data
rain_model_1 <- update(rain_model_prior,
                       prior_PD = FALSE)

# Did the MCMC chains behave? (look for "fuzzy caterpillars" that overlap)
mcmc_trace(rain_model_1)
mcmc_dens_overlay(rain_model_1)

# 80% posterior intervals
posterior_interval(rain_model_1, prob = 0.80)        # log-odds scale

exp(posterior_interval(rain_model_1, prob = 0.80))   # odds scale

# 15 more humidity points: how much do the odds multiply?
exp(15 * posterior_interval(rain_model_1, prob = 0.80)["humidity9am", ])

# 100 posterior models (compare with the prior plot!!)
set.seed(22)

weather %>%
  add_epred_draws(rain_model_1, ndraws = 100) %>%
  ggplot(aes(x = humidity9am, y = .epred, group = .draw)) +
  geom_line(alpha = 0.2) +
  labs(x = "9 a.m. humidity (%)", y = "P(rain tomorrow)",
       title = "100 models drawn from the posterior")

# ---------------------------------------------------------------------
# 7. Back to our bet: 99% humidity
# 7a. By hand!!! for every posterior draw -----------------------------
set.seed(22)

rain_model_1_df <- as.data.frame(rain_model_1) %>%
  mutate(log_odds = `(Intercept)` + humidity9am * 99,
         odds     = exp(log_odds),
         prob     = odds / (1 + odds),
         Y        = rbinom(n(), size = 1, prob = prob))   # simulate rain / no rain

head(rain_model_1_df, 2)
table(rain_model_1_df$Y) # about 54% rain -> answer (B), a coin flip!
mean(rain_model_1_df$Y)

# 7b. The shortcut: posterior_predict() ------------------------------
set.seed(22)

binary_prediction <- posterior_predict(
  rain_model_1, newdata = data.frame(humidity9am = 99))

table(binary_prediction)
colMeans(binary_prediction)

# ---------------------------------------------------------------------
# 8. From probability to decision: classification
# Rule: if the posterior P(rain) >= cutoff c, predict rain.

# 8a. By hand, cutoff c = 0.5 ----------------------------------------
set.seed(22)

rain_pred_1 <- posterior_predict(rain_model_1,
                                 newdata = weather)

dim(rain_pred_1) # 20,000 draws x 1,000 days

weather_classifications <- weather %>%
  mutate(rain_prob    = colMeans(rain_pred_1),          # P(rain) for each day
         rain_class_1 = as.numeric(rain_prob >= 0.5))   # cutoff c = 0.5

table(observed = weather_classifications$raintomorrow,
      predicted = weather_classifications$rain_class_1)  # confusion matrix

# 8b. The shortcut: classification_summary() ------------------------
set.seed(22)

classification_summary(model = rain_model_1,
                       data = weather,
                       cutoff = 0.5)

# Lower the cutoff: catch more rainy days, accept more false alarms
set.seed(2)

classification_summary(model = rain_model_1, data = weather,
                       cutoff = 0.2)

# Try it ... what happens with cutoff = 0.25? 0.75??

# 8c. Honest check: 10-fold cross-validation ------------------------
set.seed(22)

cv_accuracy_1 <- classification_summary_cv(
  model = rain_model_1, data = weather,
  cutoff = 0.2, k = 10)

cv_accuracy_1$cv

# ---------------------------------------------------------------------
# 9. Adding predictors, comparing models
rain_model_2 <- stan_glm(
  raintomorrow ~ humidity9am + humidity3pm + raintoday,
  data = weather, family = binomial,
  prior_intercept = normal(-1.4, 0.7),
  prior = normal(0, 2.5, autoscale = TRUE), # weakly informative default
  chains = 4, iter = 5000*2, seed = 22)

prior_summary(rain_model_2) # see the priors rstanarm actually used

# 80% intervals (log-odds), then odds multipliers
tidy(rain_model_2, effects = "fixed", conf.int = TRUE, conf.level = 0.80)
exp(posterior_interval(rain_model_2, prob = 0.80))   # rain today: odds x ~3

# Cross-validated classification for both models
set.seed(22)

cv_accuracy_2 <- classification_summary_cv(
  model = rain_model_2, data = weather, cutoff = 0.2, k = 10)

cv_accuracy_1$cv
#   sensitivity specificity overall_accuracy
# 1   0.6556843   0.7153919              0.7

cv_accuracy_2$cv
#   sensitivity specificity overall_accuracy
# 1    0.762456   0.8126942            0.801

# ELPD (higher is better, the better model is listed first, with 0 difference)
loo_1 <- loo(rain_model_1)
loo_2 <- loo(rain_model_2)

# This compares how well the two models are expected to predict new data,
# estimated with leave-one-out cross-validation (LOO)
loo_compare(loo_1, loo_2)
#        model elpd_diff se_diff p_worse diag_diff diag_elpd
# rain_model_2       0.0     0.0      NA                    
# rain_model_1     -80.2    13.5    1.00

# rain_model_2 predicts clearly and reliably better than rain_model_1

# Again: ELPD measures probabilistic prediction quality. 
# It won't tell you whether rain_model_2 is better at classifying rain days 
# at a given cutoff. For that, look at sensitivity and specificity!