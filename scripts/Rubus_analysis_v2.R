# SCRIPT: "Rubus_analysis.R"
# DESCRIPTION:
#   1) Loading the data
#   2) 

# AUTHOR: Lukas Lindenthal
# DATE: Oktober 2025

#==============================================================================
# Dependencies
#==============================================================================
library(readr)
library(dplyr)
library(stringr)
library(ggplot2)
library(effects) # visualize model
library(emmeans) # post hoc test
library(pscl)
library(pROC)
library(ggtext)


#==============================================================================
# Global Settings and Paths
#==============================================================================
path <- file.path(getwd(), "data")

rubus_full <- read.csv(
  file     = file.path(path, "RubusArmeniacus_data_full.csv"),
  header   = TRUE,
  encoding = "UTF-8"
)

# # old reduced version
# rubus <- read.csv(
#   file     = file.path(path, "RubusArmeniacus_data_complete.csv"),
#   header   = TRUE,
#   encoding = "UTF-8"
# )

#==============================================================================
# Data cleaning section – use rubus_full as main dataset
#==============================================================================

rubus <- 
  rubus_full %>% 
  mutate(
    # Extract numeric class from strings like "Klasse 1"
    across(
      c(Urbanisierungsgrad, Flaechennutzung),
      ~ as.integer(str_extract(as.character(.x), "\\d+"))
    ),
    
    # Convert sampled column to TRUE/FALSE
    sampled = tolower(sampled) == "true",
    
    # Convert Rubus presence to TRUE/FALSE (robust to formatting)
    Rubus_armeniacus = tolower(as.character(Rubus_armeniacus)) %in% 
      c("true", "t", "1", "(true)"),
    
    # Numeric 0/1 version for modelling and summaries
    Rubus_numeric = as.integer(Rubus_armeniacus),
    
    # Ordered factors for classes 1–5
    Urbanisierungsgrad = factor(Urbanisierungsgrad, levels = 1:5, ordered = TRUE),
    Flaechennutzung    = factor(Flaechennutzung,    levels = 1:5, ordered = TRUE)
  )


# rubus <- 
#   rubus_full %>% 
#   mutate(
#     # "Klasse 1" ... "Klasse 5" -> Zahl 1–5
#     across(c(Urbanisierungsgrad, Flaechennutzung),
#            ~ str_extract(.x, "\\d+") |> as.integer()),
#     
#     # TRUE/FALSE-Spalten sauber machen
#     sampled          = sampled == "true",
#     Rubus_armeniacus = Rubus_armeniacus == "(true)",
#     Rubus_numeric    = as.numeric(rubus$Rubus_armeniacus),
#     # Rubus_numeric = as.numeric(rubus_full$Rubus_armeniacus),
#     
#     # optional: Faktoren mit Ordnung daraus machen
#     Urbanisierungsgrad = factor(Urbanisierungsgrad, levels = 1:5, ordered = TRUE),
#     Flaechennutzung    = factor(Flaechennutzung,    levels = 1:5, ordered = TRUE)
#   )


#==============================================================================
# Analysis
#==============================================================================

# 1) Amount of occurrences of R. armeniacus
sum(rubus$Rubus_armeniacus, na.rm = TRUE)  
# 75


# 2) Distribution according to urbanization (presence vs absence)
rubus %>%
  count(Urbanisierungsgrad, Rubus_armeniacus) %>%
  arrange(Urbanisierungsgrad, desc(Rubus_armeniacus))


# 3) Simple presence/absence distribution
table(rubus$Rubus_armeniacus, useNA = "ifany")


# 4) Distribution of predictor variables
# Urbanization classes
rubus %>% 
  count(Urbanisierungsgrad) %>%
  arrange(Urbanisierungsgrad)

# Land-use classes
rubus %>% 
  count(Flaechennutzung) %>%
  arrange(Flaechennutzung)

# Distance-to-structures categories (or numeric distribution)
rubus %>% 
  count(Distanz_Strukturen, sort = TRUE)

# If Distanz_Strukturen is numeric and you want summary statistics:
summary(rubus$Distanz_Strukturen)



#==============================================================================
# Simple presence/absence plots
#==============================================================================

# Ensure Rubus_armeniacus is a factor with clean labels
rubus <- rubus %>%
  mutate(
    Rubus_armeniacus = factor(
      Rubus_armeniacus,
      levels = c(FALSE, TRUE),
      labels = c("Absent", "Present")
    )
  )


presence_urban <- 
  rubus %>%
  ggplot(aes(x = Urbanisierungsgrad, fill = Rubus_armeniacus)) +
  geom_bar(position = "fill", color = "white") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_fill_manual(values = c("Absent" = "grey70", "Present" = "black")) +
  labs(
    x = "Urbanization level",
    y = "Proportion of plots",
    fill = "Rubus armeniacus"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    legend.position = "top"
  )

presence_urban

ggsave(
  filename = "outputs/presence_urban.png",
  plot     = presence_urban,
  bg       = "white",
  height   = 5, width = 6, dpi = 300
)



presence_dist <- 
  rubus %>%
  ggplot(aes(x = Distanz_Strukturen, 
             color = Rubus_armeniacus, 
             fill = Rubus_armeniacus)) +
  geom_density(alpha = 0.3, adjust = 1.2) +
  scale_color_manual(values = c("Absent" = "grey30", "Present" = "black")) +
  scale_fill_manual(values  = c("Absent" = "grey70", "Present" = "black")) +
  labs(
    x = "Distanz zu Strukturen (m)",
    y = "Dichte",
    color = "Rubus armeniacus",
    fill  = "Rubus armeniacus",
    # title = "Distribution of distances to structures"
  ) +
  theme_light(base_size = 14) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "top"
  )

presence_dist

ggsave(
  "outputs/presence_distance_density.png",
  plot = presence_dist,
  bg = "white",
  height = 4, width = 5, dpi = 300
)


presence_dist_box <- 
  rubus %>%
  ggplot(aes(x = Rubus_armeniacus, y = Distanz_Strukturen, fill = Rubus_armeniacus)) +
  geom_boxplot(alpha = 0.7) +
  scale_fill_manual(values = c("Absent" = "grey70", "Present" = "black")) +
  labs(
    x = "Rubus presence",
    y = "Distance to structures (m)",
    fill = "Rubus armeniacus",
    title = "Distance to structures by Rubus presence"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "none"
  )

presence_dist_box

ggsave(
  "outputs/presence_distance_boxplot.png",
  plot = presence_dist_box,
  bg = "white",
  height = 5, width = 6, dpi = 300
)


presence_dist_violin <- 
  rubus %>%
  ggplot(aes(x = Rubus_armeniacus, y = Distanz_Strukturen, fill = Rubus_armeniacus)) +
  geom_violin(alpha = 0.6, trim = TRUE) +
  geom_boxplot(width = 0.1, fill = "white", outlier.shape = NA) +
  scale_fill_manual(values = c("Absent" = "grey70", "Present" = "black")) +
  labs(
    x = expression(paste("Vorkommen von ", italic("Rubus armeniacus"))),
    y = "Distanz zu Strukturen (m)",
    fill = "Rubus armeniacus",
    # title = "Distribution of distances to structures"
  ) +
  theme_light(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "none"
  )

presence_dist_violin


ggsave(
  "outputs/presence_distance_violin.png",
  plot = presence_dist_violin,
  bg = "white",
  height = 4, width = 5, dpi = 300
)


#==============================================================================
# Direct ecological summaries
#==============================================================================

# Occurrence rates per urbanization class
occ_urban <- aggregate(
  Rubus_numeric ~ Urbanisierungsgrad,
  data = rubus,
  FUN = function(x) mean(x, na.rm = TRUE)
)
occ_urban


# Occurrence per land-use class
occ_flaeche <- aggregate(
  Rubus_numeric ~ Flaechennutzung,
  data = rubus,
  FUN = function(x) mean(x, na.rm = TRUE)
)
occ_flaeche


#==============================================================================
# Dotplots with confidence intervals
#==============================================================================

# --- Urbanization ------------------------------------------------------------

tab_urb <- rubus %>%
  group_by(Urbanisierungsgrad) %>%
  summarise(
    p  = mean(Rubus_numeric, na.rm = TRUE),       # proportion of plots with Rubus
    n  = n(),                                     # number of plots in class
    se = sqrt(p * (1 - p) / n),                   # binomial standard error
    .groups = "drop"
  )

dot_urban <- 
  ggplot(tab_urb, aes(x = Urbanisierungsgrad, y = p)) +
  geom_point(size = 4) +
  geom_errorbar(aes(ymin = p - 1.96 * se,
                    ymax = p + 1.96 * se),
                width = 0.1) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     limits = c(0, 1)) +
  labs(
    x     = "Urbanization level",
    y     = "Probability of Rubus occurrence",
    title = "Rubus occurrence by urbanization level"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid.minor = element_blank()
  )

dot_urban

ggsave(
  filename = "outputs/dotplot_proportion_urban.png",
  plot     = dot_urban,
  bg       = "white",
  height   = 5, width = 5, dpi = 300
)


# --- Land use ----------------------------------------------------------------

tab_flaeche <- rubus %>%
  group_by(Flaechennutzung) %>%
  summarise(
    p  = mean(Rubus_numeric, na.rm = TRUE),
    n  = n(),
    se = sqrt(p * (1 - p) / n),
    .groups = "drop"
  )

dot_flaeche <- 
  ggplot(tab_flaeche, aes(x = Flaechennutzung, y = p)) +
  geom_point(size = 4) +
  geom_errorbar(aes(ymin = p - 1.96 * se,
                    ymax = p + 1.96 * se),
                width = 0.1) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     limits = c(0, 1)) +
  labs(
    x     = "Land-use type",
    y     = "Probability of Rubus occurrence",
    title = "Rubus occurrence by land-use type"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid.minor = element_blank()
  )

dot_flaeche

ggsave(
  filename = "outputs/dotplot_proportion_flaeche.png",
  plot     = dot_flaeche,
  bg       = "white",
  height   = 5, width = 5, dpi = 300
)


#==============================================================================
# simple model
#==============================================================================

# Make sure predictors are unordered factors (better for interpretation)
rubus <- rubus %>% 
  mutate(
    Urbanisierungsgrad = factor(Urbanisierungsgrad, ordered = FALSE),
    Flaechennutzung    = factor(Flaechennutzung,    ordered = FALSE),
    
    # Presence as 0/1 numeric (or you can keep it logical; binomial glm accepts both)
    presence = Rubus_numeric
  )

table(rubus$presence, useNA = "ifany")
contrasts(rubus$Urbanisierungsgrad)
contrasts(rubus$Flaechennutzung)

model1 <- glm(
  presence ~ Urbanisierungsgrad + Flaechennutzung,
  data   = rubus,
  family = binomial
)

# Likelihood ratio tests for predictors
anova(model1, test = "Chisq")

# Coefficients and significance
summary(model1)

# effect plots ------------

# compute all effects
effect_mod1 <- allEffects(model1)

# Inspect on screen
plot(effect_mod1)

png(
  filename = "outputs/effectplots_model1.png",
  width    = 7,
  height   = 5,
  units    = "in",
  res      = 300
)
plot(effect_mod1)
dev.off()

#==============================================================================
# post hoc tests
#==============================================================================

# model1 <- glm(
#   presence ~ Urbanisierungsgrad + Flaechennutzung,
#   data = rubus,
#   family = binomial
# )

# psot hoc for urbanization
emmeans(model1, pairwise ~ Urbanisierungsgrad, type = "response")

# post hoc for land use
emmeans(model1, pairwise ~ Flaechennutzung, type = "response")

emm_fl <- emmeans(model1, ~ Flaechennutzung, type = "response")
emm_fl_df <- as.data.frame(emm_fl)

names(emm_fl_df)

emm_plot <- emmeans(model1, ~ Flaechennutzung, type = "response") %>%
  as.data.frame() %>%
  ggplot(aes(x = Flaechennutzung, y = prob)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = asymp.LCL, ymax = asymp.UCL), width = 0.1) +
  labs(
    y = "Predicted probability of Rubus occurrence",
    x = "Land-use type"
  ) +
  theme_minimal(base_size = 14)

emm_plot


ggsave(
  filename = "outputs/emm_landuse_probabilities.png",
  plot     = emm_plot,
  bg       = "white",
  height   = 5, width = 6, dpi = 300
)


exp(coef(model1))  # odds ratios

pR2(model1)

roc_obj <- roc(rubus$presence, fitted(model1))
auc(roc_obj)


#==============================================================================
# 2nd model distanz zu Strukturen
#==============================================================================

summary(rubus$Distanz_Strukturen)
hist(rubus$Distanz_Strukturen, breaks = 30)

# log transfomred 
# --> a change from 1 → 10 m matters more than 101 → 110 m
rubus <- rubus %>%
  mutate(
    dist_log = log1p(Distanz_Strukturen)  # log(1 + distance)
  )


# model --> Does distance to structures add explanatory power on top of land-use and urbanization?
model2 <- glm(
  presence ~ Urbanisierungsgrad + Flaechennutzung + dist_log,
  data   = rubus,
  family = binomial
)

summary(model2)
anova(model2, test = "Chisq")

AIC(model1, model2)

roc1 <- roc(rubus$presence, fitted(model1))
roc2 <- roc(rubus$presence, fitted(model2))

auc(roc1)
auc(roc2)


# visualization

emm_dist <- emmeans(
  model2,
  ~ dist_log,
  at = list(dist_log = seq(min(rubus$dist_log),
                           max(rubus$dist_log),
                           length.out = 50)),
  type = "response"
)

emm_dist_df <- as.data.frame(emm_dist)

ggplot(emm_dist_df, aes(x = dist_log, y = prob)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = asymp.LCL, ymax = asymp.UCL),
              alpha = 0.2) +
  labs(
    x = "Log distance to structures",
    y = "Predicted probability of Rubus occurrence"
  ) +
  theme_minimal(base_size = 14)

# overview of the model!
summary(model2)
anova(model1, model2, test = "Chisq")
AIC(model1, model2)
auc(roc1); auc(roc2)

emmeans(model2, pairwise ~ Flaechennutzung, type = "response")


