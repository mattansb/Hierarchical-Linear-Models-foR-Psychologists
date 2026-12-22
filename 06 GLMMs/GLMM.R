library(tidyverse)

library(lme4)

library(performance)
library(parameters)
library(marginaleffects)
library(MSBMisc) # for r2_pseudo()


# The data --------------------------------------------------------------

# Data from https://doi.org/10.31234/osf.io/mt3n9
SFON_data <- haven::read_sav("SFON.sav") |>
  mutate(
    ID = factor(ID),
    Task = as_factor(Task)
  )

# This data was collected from 46 children aged 3-5.
nlevels(SFON_data$ID)
# They were given two validated versions (Truck/Bird) of the same task (Task):
# In each version, they played with a toy together with an experimenter. For
# each of "game", their behavior was coded as either showing some attention to
# the quantitative properties of the game (counting, saying numbers, etc.) or
# not (Attend). Additionally, the children ability to discriminate between
# quantities was measured (weberFr).

## Understanding the data --------------------

# The outcome is "Attend"
# What is the random grouping variable? Why?
# What level are the other variables on? Person (2)? Measurement (1)?

SFON_data |>
  filter(ID == "102")


# Out question:
# Do children with better quantitative discrimination (smaller weberFr) attend
# quantitative information with a higher probability than those with worse
# quantitative discrimination (controlling for Age)?

# We can summarize the data by child
ggplot(SFON_data, aes(weberFr, Attend)) +
  stat_summary(aes(group = ID), geom = "point") +
  theme_bw() +
  labs(
    x = "Discrimination Ratio",
    y = "Probability of Attending Numerosity"
  )
# Looks like a negative trend - how can we model this?

# Learn more about GLMs here:
# https://github.com/mattansb/Practical-Applications-in-R-for-Psychologists/blob/master/11%20generalized%20linear%20models

# Random Intercepts Model -----------------------------------------------------

# Fitting a Binomial (logistic) random intercepts model.
mod_rndm.intr <- glmer(
  Attend ~ (1 | ID),
  family = binomial(link = "logit"),
  data = SFON_data
)


## On average, do children tend to attend more or less? --------------
model_parameters(mod_rndm.intr)
# Coefficient is negative, hard to tell...
model_parameters(mod_rndm.intr, exponentiate = TRUE)

# An Odds of 0.21 is ~1:4.5, or p = 0.17
plogis(fixef(mod_rndm.intr))
# This is the so called "generalized mean" of the outcome: the mean on the logit
# scale, inverse transformed to the probability scale.

# However, this is a _biased_ estimate. Why?
mean(SFON_data$Attend)

# Because inv(mean(logit)) != mean(inv(logit)):
# The fixed effect is the mean on the logit scale - inverse transforming it to
# the probability scale does not give the mean of the probability scale.

# We can get the unbiased estimate with {marginaleffects}:
# Predict the individual probabilities *including* the random effects:
predictions(mod_rndm.intr, re.form = NULL)
# (re.form = NULL because we *want* the random effects)
# And then average them:
avg_predictions(mod_rndm.intr, re.form = NULL)

# Does this matter? Depends on what you're doing. The biased estimates are
# sometimes called *generalized means*, and those are sometimes fine. See:
# https://rvlenth.github.io/emmeans/articles/transformations.html?q=bias#bias-adj

## What is the ICC? ----------------------
# Note that logistic models don't have "error variance".
# Instead level 1 variance is fixed at:
VarCorr(mod_rndm.intr)

# But the level 1 variance for the underlying logistic distribution is fixed at:
(pi^2) / 3
# So the ICC would be:
2.8961^2 / (2.8961^2 + (pi^2) / 3)

# Which is exactly what the performance package does for us:
icc(mod_rndm.intr)


# Age model -------------------------------------------------------------

mod_age <- glmer(
  Attend ~ Age + (1 | ID),
  family = binomial(link = "logit"),
  data = SFON_data
)

anova(mod_age, mod_rndm.intr) # We can see the Age is a significant predictor.
# Note no refitting - GLMMs are ML only

# We can compute pseudo R2 - Age is a level 2 variable, so it explained level 2
# variance:
VarCorr(mod_rndm.intr)
VarCorr(mod_age)

r2_pseudo(mod_age, mod_rndm.intr)
# Age explains 19% of the variance between children in their tendency to attend
# quantitative properties.

model_parameters(mod_age, exponentiate = TRUE)
range(SFON_data$Age)
# We can report the effect of age on the OR scale:
# Age had a positive effect on attending, with the odds of attending increasing
# of each year of age by a factor of OR = 65.37, 95% CI [4.43, 965.05], z =
# 3.04, p = .002.

# Or se can get average marginal slopes.
plot_predictions(mod_age, condition = "Age", re.form = NULL, rug = TRUE) +
  scale_y_continuous(
    expression(Pr(Attend)),
    limits = c(0, 1),
    labels = scales::label_percent(),
    oob = scales::oob_squish
  ) +
  theme_bw()
# The average marginal slopes are the average of the linear slopes across all
# values of Age.
avg_slopes(mod_age, variables = "Age", re.form = NULL)
# Age had a positive effect on attending, with the probability of attending
# increasing on average for each year of age by 45 percentage points, 95% CI
# [19, 72], z = 3.36, p < .001.

# Compare odds ratios for a one-year difference in age.
# At a fixed child intercept, one additional year multiplies the odds by
# exp(the Age coefficient). This multiplier is the same at every intercept
# in this model. The link-scale contrast returns this multiplier.
avg_comparisons(
  mod_age,
  variables = "Age",
  type = "link",
  transform = "exp",
  re.form = NA
)
exp(fixef(mod_age)[["Age"]]) # about 65.4

# We can also compare the odds formed from mean predicted probabilities.
# Include the fitted child intercepts in both sets of predictions.
avg_comparisons(
  mod_age,
  variables = "Age",
  type = "response",
  comparison = "lnor",
  transform = "exp",
  re.form = NULL
)
# This gives an odds ratio of about 11.2. To check it, predict at the observed
# ages and again after adding one year. Average each set of probabilities
# before converting to odds.
older_data <- transform(SFON_data, Age = Age + 1)
p_observed <- mean(predict(
  mod_age, newdata = SFON_data, type = "response", re.form = NULL
))
p_older <- mean(predict(
  mod_age, newdata = older_data, type = "response", re.form = NULL
))
(p_older / (1 - p_older)) / (p_observed / (1 - p_observed))

# The confidence interval and p-value use fixed-effect uncertainty only.
# The transformed table omits the z statistic.
# Averaging probabilities before computing the odds ratio changes the estimand.
# See this discussion of non-collapsibility.
# https://doi.org/10.1093/aje/kwaa267

# More families (distributions + link functions) -----------------------------

# glmer() naturally supports all the native families in R: poisson, binomial,
# Gamma, inverse.gaussian, etc.
?family
# For negative binomial models you would need a separate function, but it works
# similarly to what we've done so far:
?glmer.nb

# More complex models -- such as zero-inflated, hurdle, and other more complex
# models, including heteroscedastic gaussian models -- require more complex modelling
# packages.
# - The frequentist option: {glmmTMB}
?glmmTMB::nbinom2
# - The Bayesian option: {brms}
?brms::brmsfamily

# Exercise ---------------------------------------------------------------

# Fit a conditional model with a fixed effect for weberFr (on top of Age).
# - Does it have a better fit than the previous model?
# - How much *additional* variation in the random intercept is explained by
#   weberFr? (compute pseudo-R2.)
# - What what is the effect of weberFr? Is it in the expected direction?
#   - Use {marginaleffects} to plot the effect.
#   - Compute both OR and AME (average marginal effects)
# - Should we include "Task" as a random grouping variable? Why might we want
#   to, and why might we not?
