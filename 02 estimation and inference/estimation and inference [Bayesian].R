library(tidyverse)

library(brms) # For model fitting (uses {Stan})
# library(stanli)
# stanli::stanli_install()
options(
  brms.iter = 4000, # default is 2000
  brms.backend = "stanli", # default is "rstan" (slow!)
  mc.cores = 4 # default is 1
)
library(loo)

library(performance)
library(parameters)


# In this script, we will use the same data as in "estimation and inference
# [frequentist].R", but we will fit the models using Bayesian methods. We will
# also discuss how to interpret the results of these models.

# Unfortunately, we don't have the time to get into all the details of Bayesian
# modeling - so we will mark some problems with "!" comments. For example:
#
# !Note that we are using {brms}'s default priors here!
# !This is BAD PRACTICE and you are heightly encouraged to specify your own
# !priors based on your knowledge of the field and the data. See
?get_prior
?set_prior


# Setup --------------------------------------------------------------------

# The data: 101 older adults were measured once a day, over a period of six
# days. Each day they preformed the same cognitive task The outcome - processing
# speed (average RT across trials) The purpose of the study: to assess
# individual differences in short-term learning; individual trajectories for the
# change in RT across the six occasions.

dataset <- datawizard::data_read(
  "https://www.pilesofvariance.com/Chapter3b/SPSS/SPSS_Chapter3b.zip"
)


dataset <- dataset |>
  mutate(
    PersonID = factor(PersonID) # Convert to factor
  )


glimpse(dataset) # this is already in a stacked\long format - cool!


## Understanding the data --------------------

# See "estimation and inference [frequentist].R"

# Intercept models -----------------------------------------------------------

# The most simple model- BP empty model:
mod_empty <- brm(
  rt ~ 1,
  data = dataset
)
summary(mod_empty) # !Always check RHat (<1.01) and ESS (>1000) for convergence


# The random intercepts model adds... random intercepts to the empty model:
mod_rndm.intr <- brm(
  rt ~ 1 + (1 | PersonID),
  data = dataset
)

# Note that we don't have confidence intervals or p-values,
# instead we have credible intervals and posterior probabilities.
model_parameters(mod_rndm.intr, effects = "all") # ! ESS is too low!


# This model's equations (using Hoffman's notation):

# Level-1 equation:
#     RT_ji = b_0j + eji
#
# Level-2 equation:
#     b_0j = gamma_00 + U_0j
#
# Composite equation:
#     RT_ji = (gamma_00 + U_0j) + eji
#   Reaction Time of person j during obs. i = sample's mean (fixed intercept) +
#   the individual's deviation from the mean intercept + error for person j in
#   obs. i.

# What is the best way to compare these BP and WP empty models?

# Unlike frequentist models, we can't use likelihood ratio tests to compare
# Bayesian models - nested or otherwise. Instead, we can use either Bayes
# Factors (BF) or LOO to compare the models.
?bayestestR::bayesfactor_models
?loo::loo_compare
# We will prefer LOO for model comparison (this is similiar to AIC comparisons)
# since Bayes factors require specifying proper priors, which we have not done
# here.

loo_empty <- loo(mod_empty)
loo_rndm.intr <- loo(mod_rndm.intr) # ! pareto_k > 0.7 - LOO approximation may not be accurate.
loo_compare(loo_empty, loo_rndm.intr)
# Conclusion - the random intercept model results in better fit.

# Had we looked at the ICC before testing, we would have expected this result:
icc(mod_rndm.intr)

# Report: ICC=0.82, ΔELPD=-459.1 p(worse) = 1.00

# What about this?
r2(mod_rndm.intr)
# In a random intercepts only model, the conditional R2 is the same as the ICC!
#
# Why is the marginal R2=0?

# Fixed effect for session ----------------------------------------
# (session - level 1 continuous predictor)

# In terms of FIXED effects - here we will add session to the intercept.
# Session is a level 1 predictor, so we have few options when adding session:
# A) adding session only as fixed.
# B) adding session as fixed and random.
# C) adding session as fixed and random + the co-variation of random effects.

## Fit model (A) ========
# FIXED EFFECTS: intercept, session
# RANDOM EFFECTS: intercept

# Level-1 equation:
#     RT_ji =  b_0j + b_1j * session_ij + eji
#
# Level-2 equations:
#     b_0j = gamma_00 + U_0j   (same as before )
#     b_1j = gamma_10
#
# Composite:
#     RT_ji =  (gamma_00 + U_0j) + gamma_10 * session_ij + eji
#   RT of person j during obs. i = mean intercept + the individual difference in
#   person j's intercept + general session effect * session value at obs. i +
#   error for person j in obs. i

mod_fixd.sssn <- brm(
  rt ~ session + (1 | PersonID),
  data = dataset
)
# (rt ~ session is the same as rt ~ 1 + session)

model_parameters(mod_fixd.sssn, effects = "all")


# Q: The fixed effect for session is strictly positive - how can we interpret this?

## Fit model (B)  ===============
# FIXED EFFECTS: intercept, session
# RANDOM EFFECTS: intercept, session (adding a random slope)

# Level-1 equation:
#     RT_ji =  b_0j + b_1j * session_ij + eji
#
# Level-2 equations:
#     b_0j = gamma_00 + U_0j   (same as before )
#     b_1j = gamma_10 + U_1j
#
# Composite:
#     RT_ji =  (gamma_00 + U_0j) + (gamma_10 + U_1j) * session_ij + eji
#   Person j's RT in obs. i= sample's mean (fixed intercept) + (Session effect
#   based on the general + individual effects) * session value at obs. i + the
#   individual difference in person j mean + error for person j in time i.

# Do you see the person-by-session interaction?

mod_rndm.sssn <- brm(
  rt ~ session + (1 + session | gr(PersonID, cor = FALSE)),
  data = dataset
)
# See "estimation and inference [frequentist].R" for other common (but less
# safe) ways to specify this model.

## Fit model (C) ============
# FIXED EFFECTS: intercept, session
# RANDOM EFFECTS: intercept, session, and their COV

# Hoffman's notation can't show cov between random effects, so the model's
# equations will be identical to those of model (B). But we can write out the
# full notation - which I will do on the board...

mod_full <- brm(
  rt ~ session + (session | PersonID),
  data = dataset
)


# let's see the full model's parameters:
model_parameters(mod_full, effects = "all")


## Models comparison ----------------------------------------------------------

# Now let's compare these models.

# Compare the models:
sjPlot::tab_model(
  mod_rndm.intr,
  mod_fixd.sssn,
  mod_rndm.sssn,
  mod_full
)


### compare: mod_rndm.intr VS mod_fixd.sssn

# - Are they nested?
#   Yes (mod_rndm.intr is nested within mod_fixd.sssn)
# Although this has no bearing on the comparison, knowing this will help you
# interpret the results.
loo_fixd.sssn <- loo(mod_fixd.sssn) # ! pareto_k > 0.7 - LOO approximation may not be accurate.

loo_compare(loo_rndm.intr, loo_fixd.sssn)

### compare: mod_fixd.sssn VS mod_rndm.sssn:

# - Are they nested?
#   Yes (mod_fixd.sssn is nested within mod_rndm.sssn)

loo_rndm.sssn <- loo(mod_rndm.sssn) # ! pareto_k > 0.7 - LOO approximation may not be accurate.

loo_compare(loo_fixd.sssn, loo_rndm.sssn)

# Conclusion: the change over session is heterogeneous!

### compare: mod_rndm.sssn VS mod_full:

# - Are they nested?
#   Yes (mod_rndm.sssn is nested within mod_full)

loo_full <- loo(mod_full) # ! pareto_k > 0.7 - LOO approximation may not be accurate.

loo_compare(loo_rndm.sssn, loo_full)
# What does this mean?

model_parameters(mod_full, effects = "random_var")
# Look at the correlation

# To understand this correlation, let's look at a plot:
random_effects_draws <- coef(mod_full, summary = FALSE)[["PersonID"]] |>
  as.data.frame.table(responseName = "Estimate") |>
  rename(
    Draw = Var1,
    PersonID = Var2,
    Parameter = Var3
  ) |>
  pivot_wider(names_from = Parameter, values_from = Estimate)

ggplot(random_effects_draws, aes(Intercept, session, color = PersonID)) +
  stat_ellipse() +
  stat_manual(
    fun = \(d) data.frame(x = mean(d$x), y = mean(d$y)),
  ) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  theme_bw() +
  scale_x_continuous(expression(Intercept[j]), labels = scales::label_comma()) +
  labs(y = expression(Session[j])) +
  guides(color = "none")
# What is the intercept here?

# What can we learn from these?
icc(mod_full)
r2(mod_full)
# The model explains very little variance in the population (fixed effects).
# It seems that A LOT of the variance in due to heterogeneity in the random
# effects, specifically in the random intercepts (as we saw with the
# unconditional ICC).

# Exercise --------------------------------------------------------------------

# See "estimation and inference [frequentist].R"
# But do it with Bayesian models!
