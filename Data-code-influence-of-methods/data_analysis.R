#####LOADING LIBRARIES#####
library(writexl)
library(ggplot2)
library(readr)
library(tidyverse)
library(dplyr)
library(ratdat)
library(scales)
library(agridat)
library(lme4)
library(performance)



#####READING DATA#####
dt <- read.csv("data/data.csv", sep = ",", dec=".")
view(dt)

#####CREATING VARIABLES#####
logmass_kg <- log(dt$bodymass_g_pantheria/1000)
log_Lat <- scale(log(abs(dt$Lat)))



class(dt$Altitude)
dt$Altitude <- as.numeric(dt$Altitude)
log_Altitude <- scale(log(dt$Altitude))
sqrt_rainfall <- sqrt(dt$annual_precipitation)



#####MODELS#####

#DENSITY#
full_model_d <- lmer(Log10.D ~ family + method +
                     logmass_kg + new_environment +
                     log_Lat + log_Altitude + 
                     sqrt_rainfall + I(sqrt_rainfall^2) + 
                     (1|species) +  (1|family) + (1|publication), 
                   data = dt)
summary(full_model_d)
plot(full_model_d)

icc(full_model_d, ci = 0.95)

without_family_d <- lmer(Log10.D ~ method +
                         logmass_kg + new_environment +
                         log_Lat + log_Altitude + 
                         sqrt_rainfall + I(sqrt_rainfall^2) + 
                         (1|species) +  (1|family) + (1|publication), 
                       data = dt)

without_method_d <- lmer(Log10.D ~ family +
                         logmass_kg + new_environment +
                         log_Lat + log_Altitude + 
                         sqrt_rainfall + I(sqrt_rainfall^2) + 
                         (1|species) +  (1|family) + (1|publication), 
                       data = dt)

without_logmass_d <- lmer(Log10.D ~ family + method +
                          new_environment +
                          log_Lat + log_Altitude + 
                          sqrt_rainfall + I(sqrt_rainfall^2) + 
                          (1|species) +  (1|family) + (1|publication), 
                        data = dt)

without_environment_d <- lmer(Log10.D ~ family + method +
                              logmass_kg +
                              log_Lat + log_Altitude + 
                              sqrt_rainfall + I(sqrt_rainfall^2) + 
                              (1|species) +  (1|family) + (1|publication), 
                            data = dt)


without_Lat_d <- lmer(Log10.D ~ family + method +
                      logmass_kg + new_environment +
                      log_Altitude + 
                      sqrt_rainfall + I(sqrt_rainfall^2) + 
                      (1|species) +  (1|family) + (1|publication), 
                    data = dt)

without_Altitude_d <- lmer(Log10.D ~ family + method +
                           logmass_kg + new_environment +
                           log_Lat + 
                           sqrt_rainfall + I(sqrt_rainfall^2) + 
                           (1|species) +  (1|family) + (1|publication), 
                         data = dt)

without_rainfall_d <- lmer(Log10.D ~ family + method +
                           logmass_kg + new_environment +
                           log_Lat + log_Altitude +
                           (1|species) +  (1|family) + (1|publication), 
                         data = dt)






#COEFICIENT OF VARIATION
full_model <- lmer(Coeficient.of.variation ~ family + method +
                     logmass_kg + new_environment +
                     log_Lat + log_Altitude + 
                     sqrt_rainfall + I(sqrt_rainfall^2) + 
                     (1|species) +  (1|family) + (1|publication), 
                   data = dt)
summary(full_model)
plot(full_model)

icc(full_model, ci = 0.95)

without_family <- lmer(Coeficient.of.variation ~ method +
                         logmass_kg + new_environment +
                         log_Lat + log_Altitude + 
                         sqrt_rainfall + I(sqrt_rainfall^2) + 
                         (1|species) +  (1|family) + (1|publication), 
                       data = dt)

without_method <- lmer(Coeficient.of.variation ~ family +
                         logmass_kg + new_environment +
                         log_Lat + log_Altitude + 
                         sqrt_rainfall + I(sqrt_rainfall^2) + 
                         (1|species) +  (1|family) + (1|publication), 
                       data = dt)

without_logmass <- lmer(Coeficient.of.variation ~ family + method +
                          new_environment +
                          log_Lat + log_Altitude + 
                          sqrt_rainfall + I(sqrt_rainfall^2) + 
                          (1|species) +  (1|family) + (1|publication), 
                        data = dt)

without_environment <- lmer(Coeficient.of.variation ~ family + method +
                              logmass_kg +
                              log_Lat + log_Altitude + 
                              sqrt_rainfall + I(sqrt_rainfall^2) + 
                              (1|species) +  (1|family) + (1|publication), 
                            data = dt)


without_Lat <- lmer(Coeficient.of.variation ~ family + method +
                      logmass_kg + new_environment +
                      log_Altitude + 
                      sqrt_rainfall + I(sqrt_rainfall^2) + 
                      (1|species) +  (1|family) + (1|publication), 
                    data = dt)

without_Altitude <- lmer(Coeficient.of.variation ~ family + method +
                           logmass_kg + new_environment +
                           log_Lat + 
                           sqrt_rainfall + I(sqrt_rainfall^2) + 
                           (1|species) +  (1|family) + (1|publication), 
                         data = dt)

without_rainfall <- lmer(Coeficient.of.variation ~ family + method +
                           logmass_kg + new_environment +
                           log_Lat + log_Altitude +
                           (1|species) +  (1|family) + (1|publication), 
                         data = dt)



#####TESTING AICS#####

#DENSITY
full_model_d <- AIC(full_model_d)
wf_d <- AIC(without_family_d)
wm_d <- AIC(without_method_d)
wb_d <- AIC(without_logmass_d)
we_d <- AIC(without_environment_d)
wl_d <- AIC(without_Lat_d)
wa_d <- AIC(without_Altitude_d)
wr_d <- AIC(without_rainfall_d)

aics <- c(full = full_model_d, fam = wf_d, met = wm_d, bdmass = wb_d, env = we_d, lat = wl_d, altitude = wa_d, rnfll = wr_d)
(daics <- aics - full_model_d)


#CV
full_model <- AIC(full_model)
wf <- AIC(without_family)
wm <- AIC(without_method)
wb <- AIC(without_logmass)
we <- AIC(without_environment)
wl <- AIC(without_Lat)
wa <- AIC(without_Altitude)
wr <- AIC(without_rainfall)

aics <- c(full = full_model, fam = wf, met = wm, bdmass = wb, env = we, lat = wl, altitude = wa, rnfll = wr)
(daics <- aics - full_model)



##### P-values #####

#Density
density_model_full <- lmer(Log10.D ~ family + method +
                             logmass_kg + new_environment +
                             log_Lat + log_Altitude + 
                             sqrt_rainfall + I(sqrt_rainfall^2) + 
                             (1|species) +  (1|family) + (1|publication), 
                           data = dt)
summary(density_model_full)

density_model_reduced <- lmer(Log10.D ~ family +
                                logmass_kg + new_environment +
                                log_Lat + log_Altitude + 
                                sqrt_rainfall + I(sqrt_rainfall^2) + 
                                (1|species) +  (1|family) + (1|publication), 
                              data = dt)
summary(density_model_reduced)

anova(density_model_reduced, density_model_full, test = "LRT")
AIC(density_model_reduced, density_model_full)



#CV
cv_model_full <- lmer(Coeficient.of.variation ~ family + method +
                        logmass_kg + new_environment +
                        log_Lat + log_Altitude + 
                        sqrt_rainfall + I(sqrt_rainfall^2) + 
                        (1|species) +  (1|family) + (1|publication), 
                      data = dt)
summary(cv_model_full)


cv_model_reduced <- lmer(Coeficient.of.variation ~ family +
                     logmass_kg + new_environment +
                     log_Lat + log_Altitude + 
                     sqrt_rainfall + I(sqrt_rainfall^2) + 
                     (1|species) +  (1|family) + (1|publication), 
                   data = dt)

anova(cv_model_reduced, cv_model_full, test = "LRT")
AIC(cv_model_reduced, cv_model_full)


icc(full_model, ci = 0.95)
