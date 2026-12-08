# Load libraries
library(tidyverse)
library(sf)
library(tmap)
library(ggplot2)
library(here)
library(betareg)

# Load cleaned data
sar <- read.csv("/home/clorey/MEDS/eds222/fishing-effort-analysis/output/clean_data.csv")

# Plot cleaned data
ggplot(sar, aes(year, dark_vessel_prop, color = iso)) + 
  geom_line() +
  geom_point() + 
  ylim(0, 1) + 
  labs(color = "Country") + 
  xlab("Year") + 
  ylab("Proportion of dark fishing vessels")

# Plot on log odds scale 
ggplot(sar, aes(year, qlogis(dark_vessel_prop), colour = iso)) +
  geom_line() + geom_point()

# Choose USA as the reference country, so each country's coefficient will be a comparison against the US
sar$iso <- relevel(factor(sar$iso), ref = "USA")

# Simple binomial model
simple_model <- glm(cbind(fish_unmatched, fish_matched) ~ iso, family = binomial, data = subset(sar, year == "2023"))
summary(simple_model)

# Interp: intercept = log odds that a US fishing vessel is dark, 
# each country coefficient is the difference in log odds between that country and the US

# Full binomial model
full_model <- glm(cbind(fish_unmatched, fish_matched) ~ iso + factor(year), family = binomial, data = sar)
summary(full_model)

# Convert to odds ratios
exp(cbind(OR = coef(full_model), confint(full_model)))

# Check for overdispersion 
deviance(full_model) / df.residual(full_model)

# Overdispersed!!

# Fit beta regression instead 
beta_reg_model <- betareg(dark_vessel_prop ~ iso + factor(year), data = sar)
summary(beta_reg_model)
