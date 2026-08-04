####LOADING LIBRARIES####
library(writexl)
library(ggplot2)
library(readr)
library(tidyverse)
library(dplyr)
library(ratdat)
library(scales)
library(agridat)
library(lme4)


#####READING DATA#####
dt <- read.csv("data_raw/dataset.csv", sep = ";", dec=",")
view(dt)

dt <- dt %>%
  mutate(publication = as.factor(paste(author, year)))%>%
  filter(!is.na(new_analitical_method)) %>%
  filter(!is.na(new_detection_method)) %>%
  filter(!is.na(new_environment)) %>%
  filter(!is.na(Coeficient.of.variation))%>%
  filter(!is.na(method)) %>%
  filter(!is.na(D)) %>%
  select(publication, family, species, genus, D, Log10.D, Coeficient.of.variation, new_detection_method, new_analitical_method, method, bodymass_g_pantheria, new_environment, Lat, Long, Altitude, annual_precipitation, country)
view(dt)

with(dt, tapply(D, list(new_detection_method, new_analitical_method), length))
table(dt$method)


#####SAVING THE DATA#####
write_xlsx(dt, "data/data.xlsx")
write.csv(dt, "data/data.csv")
