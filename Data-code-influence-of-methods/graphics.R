##### INSTALL PACKAGES ####
#install.packages("extrafont")
#install.packages("khroma")
#install.packages("ggeffects")


###### LOADING LIBRARIES #####
library(extrafont)
library(writexl)
library(ggplot2)
library(readr)
library(tidyverse)
library(dplyr)
library(ratdat)
library(scales)
library(agridat)
library(lme4)
library(plotly)
library(khroma)
library(ggeffects)
library(DHARMa)
library(emmeans)

mean(dt$D)

#IMPORTING THE SYSTEM FONTS (ONLY NEED TO DO IT ONCE)
#font_import(prompt = FALSE)  # IT MAY TAKE A LITTLE WHILE



# LOADING THE SYSTEM FONTS
#loadfonts(device = "win")



#####GRAPHICS#####

#CV X METHOD
cv_methods <- ggplot(dt, aes(x = method, y = Coeficient.of.variation)) +
  geom_boxplot(fill = "#6FA8C9", color = "black",
               alpha = 0.4,     
               linewidth = 0.5,
               width = 0.4,
               outlier.shape = NA
  ) +
  labs(
    x = "Métodos", 
    y = "Coeficiente de variação"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "lightgrey", linewidth = 0.5),
    legend.position = "none",
    axis.title.x = element_text(family = "Times New Roman", size = 12),
    axis.title.y = element_text(family = "Times New Roman", size = 12),
    axis.text.x = element_text(family = "Times New Roman", angle = 45, hjust = 1),
    axis.text.y = element_text(family = "Times New Roman")
  ) +
  scale_x_discrete(
    labels = c(
    "capture_CMR" = "Captura_CMR",
    "indirect methods_occupancy_model" = "MI_Modelo de ocupação",
    "indirect methods_pellets counts" = "MI_CP",
    "CT_CMR" = "AF_CMR",
    "CT_REM" = "AF_REM",
    "VD_Census" = "Avistamento_Censo",
    "VD_Distance" = "Avistamento_Distance"
    )
  ) +
  coord_cartesian(ylim = c(0, 2))

cv_methods


## CV x ENVIRONMENT
cv_environment <- ggplot(dt, aes(x = new_environment,y = Coeficient.of.variation, fill="darkgreen")) +
  geom_boxplot(
    fill = "#58B87A",
    alpha = 0.4,
    color = "black",
    linewidth = 0.5,
    width = 0.4,
    outlier.shape = NA
  ) +
  labs(
    x = "Ambientes",
    y = "Coeficiente de variação"
  ) +
  coord_cartesian(ylim = c(0, 1.5)) +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    axis.line = element_line(
      color = "lightgrey",
      linewidth = 0.5),
    axis.title.x = element_text(
      family = "Times New Roman",
      size = 12),
    axis.title.y = element_text(
      family = "Times New Roman",
      size = 12),
    axis.text.x = element_text(
      family = "Times New Roman",
      angle = 45,
      hjust = 1),
    axis.text.y = element_text(
      family = "Times New Roman")
    ) +
      scale_x_discrete(
        labels = c(
          "Field/Desert" = "Campos/Desertos",
          "Wetland" = "Áreas úmidas",
          "Open Forest" = "Floresta Aberta",
          "Dense Forest" = "Floresta Densa"
        )
      )

cv_environment



## CV X FAMILY
cv_family <- ggplot(dt, aes(x = family, y = Coeficient.of.variation))+
  geom_boxplot(
    width = 0.4,
    fill = "salmon",
    color = "black",
    alpha = 0.6,
    linewidth = 0.5,
    outlier.shape = NA
  ) +
  labs(x = "Families", y = "Coefficient of variation")+
  coord_cartesian(ylim = c(0, 1.5)) +
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    axis.line = element_line(color = "lightgrey", linewidth = 0.5),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      family = "Times New Roman"
    ),
    axis.title.x = element_text(
      family = "Times New Roman",
      size = 12
    ),
    axis.title.y = element_text(
      family = "Times New Roman",
      size = 12
    )
  )

cv_family



## NUMBER OF ESTIMATES X GENERA
cnt_genus <- dt %>%
  group_by(genus, family) %>%   
  summarise(quantity = n(), .groups = "drop") %>%
  arrange(desc(quantity))


qt_genus <- ggplot(cnt_genus, 
                   aes(x = fct_reorder(genus, quantity, .desc = TRUE),
                       y = quantity,
                       fill = family)) +
  
  geom_col(width = 0.75) +
  scale_x_discrete(expand = c(0.02, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  labs(x = "Gêneros",
       y = "Número de estimativas",
       fill = "Famílias") +
  
  theme_minimal() +
  scale_fill_manual(values = c("#A7B8E0", "#F7C97C", "#BFE3DA",
                               "#EFC7E6", "#A6D8E7", "#F4A6A0", "#CDE7A3")) +
  
  theme(
    axis.line = element_line(color = "lightgrey", linewidth = 0.5),
    text = element_text(family = "Times New Roman", size = 12),
    axis.text.x = element_text(angle = 45, hjust = 1, face = "italic"),
    panel.grid = element_blank()
  )

qt_genus


## COUNT METHODS
cnt_methods <- dt %>%
  group_by(method) %>% 
  summarise(quantity = n()) %>%
  arrange(desc(quantity))%>%
  mutate(percentage = (quantity / nrow(dt)) * 100)



## DETECTION METHODS PERCENTAGE
cnt_ndm <- dt %>%
  group_by(new_detection_method) %>%
  summarise(quantity = n()) %>%
  mutate(percentage = (quantity / nrow(dt)) * 100)
view(dt)


## ANALITICAL METHODS PERCENTAGE
cnt_nam <- dt %>%
  group_by(new_analitical_method) %>%
  summarise(quantity = n()) %>%
  mutate(percentage = (quantity / nrow(dt)) * 100)



## DENSITY HISTOGRAM
data_log <- dt$Log10.D

hist_dnstvls <- ggplot(data.frame(x = data_log), aes(x = x)) +
  geom_histogram(binwidth = 0.1, fill = "lightgrey") +
  scale_x_continuous(
    breaks = log10(c(0.1, 1, 10)),
    labels = c(0.1, 1, 10)  # CORRESPONDIN UNLOGARITHMIZED LABELS
  ) +
  theme_minimal() +
  labs(x = "Population density (Log10D)", y = "Frequency")  +
  theme(
    axis.title.x = element_text(family = "Times New Roman", size = 12),
    axis.title.y = element_text(family = "Times New Roman", size = 12),
    axis.text.x = element_text(family = "Times New Roman"),
    axis.text.y = element_text(family = "Times New Roman")
  )



## GRID: COEFICIENT OF VARIATION X FAMILY X ENVIRONMENT
cv_family_environment <- ggplot(dt, aes(x = method, y = Coeficient.of.variation, fill = method)) +
  geom_boxplot(color = "black", outlier.shape = NA) +
  facet_grid(
    family ~ new_environment,
    scales = "free_x",
    space = "free_x"
  ) +
  labs(
    y = "Coefficient of variation (CV)",
    x = "Methods",
    title = "Distribution of the coefficient of variation (CV) by family and environment"
  ) +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "lightgrey", linewidth = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1),
    text = element_text(family = "Times New Roman", size = 12),
    legend.position = "none"
  )+
  coord_cartesian(ylim = c(0, 2.5))+
  scale_x_discrete(labels = c(
    "capture_CMR" = "Capture_CMR",
    "indirect methods_occupancy_model" = "IM_Occupancy model",
    "indirect methods_pellets counts" = "IM_PC"
  ))



## DENSITY PREDICTION

mod <- lmer(log10(D) ~ family + method +
              logmass_kg + new_environment +
              log_Lat + log_Altitude + 
              sqrt_rainfall + I(sqrt_rainfall^2) + 
              (1|species) +  (1|family) + (1|publication), 
            data = dt)


emm <- emmeans(mod, ~ method)
emm

emm_df <- as.data.frame(emm)
head(emm_df)

emm_df$D <- 10^(emm_df$emmean)
emm_df$lower_D <- 10^(emm_df$lower.CL)
emm_df$upper_D <- 10^(emm_df$upper.CL)

prediction <- ggplot(emm_df,
                     aes(x = method, y = D)) +
  geom_col(fill = "grey") +
  geom_errorbar(
    aes(ymin = lower_D,
        ymax = upper_D),
    width = 0.15
  ) +
  labs(
    x = "Methods",
    y = "Density (ind/km²)"
  ) +
  scale_x_discrete(
    labels = c(
      "capture_CMR" = "Capture_CMR",
      "indirect methods_occupancy_model" = "IM_Ocuppancy model",
      "indirect methods_pellets counts" = "IM_PC",
      "CT_CMR" = "CT_CMR",
      "CT_REM" = "CT_REM",
      "VD_Census" = "VD_Census",
      "VD_Distance" = "VD_Distance"
    )
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.line = element_line(color = "lightgrey", linewidth = 0.5),
    strip.text = element_text(size = 14, face = "bold"),
    axis.text.x = element_text(size = 8, angle = 35, hjust = 1),
    axis.text.y = element_text(size = 10),
    panel.spacing = unit(1.5, "lines"),
    text = element_text(family = "Times New Roman", size = 12),
    plot.margin = margin(10, 20, 10, 20)
  )
prediction



##### SAVING PLOTS AS IMAGES #####

ggsave("images/cv_methods.png", plot = cv_methods, width = 6, height = 4, dpi = 300)

ggsave("images/cv_environments.png", plot = cv_environment, width = 6, height = 4, dpi = 300)

ggsave("images/cv_family.png", plot = cv_family, width = 6, height = 4, dpi = 300)

ggsave("images/img_portugues/qt_genus.png", plot = qt_genus, width = 6, height = 4, dpi = 300)

ggsave("images/hist_density_values.png", plot = hist_dnstvls, width = 6, height = 4, dpi = 300)

ggsave("images/cv_family_environment.png", plot = cv_family_environment, width = 10, height = 8, dpi = 1000)

ggsave("images/prediction.png", plot = prediction, width = 6, height = 4, dpi = 1000)


sunburst_data <- dt %>%
  count(family, new_detection_method, new_analitical_method)



