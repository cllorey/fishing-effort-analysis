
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

# Fit beta regression to look at proportions
dark_vessel_beta <- betareg(dark_vessel_prop ~ iso + factor(year), data = sar)
summary(dark_vessel_beta)

# Convert to odds ratios 
exp(cbind(OR = coef(dark_vessel_beta)))

# Odds are hard to think about, use predictions instead - how to do this?






