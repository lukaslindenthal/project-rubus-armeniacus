# SCRIPT: "scripts/Rubus_analysis.R"
# DESCRIPTION:
#   1) Loading the data
#   2) Data cleaning
#   3) Descriptive summaries
#   4) Simple plots (presence vs predictors)
#   5) Dotplots with confidence intervals
#   6) Simple logistic regression model + effect plots
#
# AUTHOR: Lukas Lindenthal
# DATE: Oktober 2025

# ==============================================================================
# Dependencies
# ==============================================================================
library(readr)
library(dplyr)
library(stringr)
library(ggplot2)
library(scales)
library(effects) # visualize model effects

source("scripts/functions.R")


# ==============================================================================
# Global Settings and Paths
# ==============================================================================
path <- file.path(getwd(), "data")
make_output_dir("outputs") # creates folder if not existing

# Data import
rubus <- read.csv(
  file.path(path, "RubusArmeniacus_data_complete.csv"),
  header = TRUE,
  encoding = "UTF-8"
)

rubus_full <- read.csv(
  file.path(path, "RubusArmeniacus_data_full.csv"),
  header = TRUE,
  encoding = "UTF-8"
)


# ==============================================================================
# Data cleaning
# ==============================================================================
rubus <-
  rubus_full %>%
  mutate(
    # make Klasse 1-5 to integer
    across(c(Urbanisierungsgrad, Flaechennutzung), klasse_to_int),
    
    # TRUE/FALSE columns
    sampled          = to_logical_robus(sampled),
    Rubus_armeniacus = to_logical_robus(Rubus_armeniacus),
    
    # numeric column (0/1) 
    Rubus_numeric    = as.numeric(Rubus_armeniacus),
    
    # ordered factors for plots
    Urbanisierungsgrad = factor(Urbanisierungsgrad, levels = 1:5, ordered = TRUE),
    Flaechennutzung    = factor(Flaechennutzung,    levels = 1:5, ordered = TRUE)
  )


# ==============================================================================
# Analysis: simple summaries
# ==============================================================================
# amount of occurrences of R. armeniacus
sum(rubus$Rubus_armeniacus, na.rm = TRUE)  # 75 samples

# distribution according to urbanization
rubus %>%
  count(Urbanisierungsgrad, Rubus_armeniacus)

# distribution of presence/absence
table(rubus$Rubus_armeniacus)

# distribution of predictors
rubus %>% count(Urbanisierungsgrad)
rubus %>% count(Flaechennutzung)
rubus %>% count(Distanz_Strukturen)


# ==============================================================================
# Simple presence/absence plots
# ==============================================================================
# Presence vs Urbanization
presence_urban <-
  rubus %>%
  ggplot(aes(x = Urbanisierungsgrad, fill = Rubus_armeniacus)) +
  geom_bar(position = "fill", color = "white") +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_fill_manual(
    values = c("FALSE" = "grey", "TRUE" = "black"),
    labels = c("Absent", "Present")
  ) +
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


# Presence vs Distance to structures
presence_dist <-
  rubus %>%
  ggplot(aes(x = Distanz_Strukturen, fill = Rubus_armeniacus)) +
  geom_bar(position = "fill", color = "white") +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_fill_manual(
    values = c("FALSE" = "grey", "TRUE" = "black"),
    labels = c("Absent", "Present")
  ) +
  labs(
    x = "Distance to structures",
    y = "Proportion of plots",
    fill = "Rubus armeniacus"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    legend.position = "top"
  )

presence_dist

ggsave(
  filename = "outputs/presence_distance.png",
  plot     = presence_dist,
  bg       = "white",
  height   = 5, width = 6, dpi = 300
)


# ==============================================================================
# Direct ecological summaries
# ==============================================================================
# occurrence rates per urbanization class
aggregate(
  Rubus_armeniacus ~ Urbanisierungsgrad,
  rubus,
  FUN = function(x) mean(x, na.rm = TRUE)
)

# occurrence rates per land-use class
aggregate(
  Rubus_armeniacus ~ Flaechennutzung,
  rubus,
  FUN = function(x) mean(x, na.rm = TRUE)
)


# ==============================================================================
# Dotplots with confidence intervals
# ==============================================================================
tab_urb <- rubus %>%
  group_by(Urbanisierungsgrad) %>%
  summarise(
    p  = mean(Rubus_numeric, na.rm = TRUE),
    n  = n(),
    se = sqrt(p * (1 - p) / n),
    .groups = "drop"
  )

dot_urban <-
  ggplot(tab_urb, aes(Urbanisierungsgrad, p)) +
  geom_point(size = 4) +
  geom_errorbar(aes(ymin = p - 1.96 * se, ymax = p + 1.96 * se),
                width = 0.05) +
  labs(
    x     = "Urbanization level",
    y     = "Probability of Rubus occurrence",
    title = "Rubus occurrence by urbanization level"
  ) +
  theme_minimal(base_size = 14)

dot_urban

ggsave(
  filename = "outputs/dotplot_proportion_urban.png",
  plot     = dot_urban,
  bg       = "white",
  height   = 5, width = 5, dpi = 300
)


tab_flaeche <- rubus %>%
  group_by(Flaechennutzung) %>%
  summarise(
    p  = mean(Rubus_numeric, na.rm = TRUE),
    n  = n(),
    se = sqrt(p * (1 - p) / n),
    .groups = "drop"
  )

dot_flaeche <-
  ggplot(tab_flaeche, aes(Flaechennutzung, p)) +
  geom_point(size = 4) +
  geom_errorbar(aes(ymin = p - 1.96 * se, ymax = p + 1.96 * se),
                width = 0.05) +
  labs(
    x     = "Land-use type",
    y     = "Probability of Rubus occurrence",
    title = "Rubus occurrence by land-use type"
  ) +
  theme_minimal(base_size = 14)

dot_flaeche

ggsave(
  filename = "outputs/dotplot_proportion_flaeche.png",
  plot     = dot_flaeche,
  bg       = "white",
  height   = 5, width = 5, dpi = 300
)


# ==============================================================================
# Simple model (logistic regression)
# ==============================================================================
# Presence response (0/1)
rubus$presence <- rubus$Rubus_numeric

model1 <- glm(
  presence ~ Urbanisierungsgrad + Flaechennutzung,
  data = rubus,
  family = binomial
)

anova(model1)
summary(model1)

# Effect plots (from {effects})
# NOTE: plot(allEffects()) creates a multi-panel plot
# To save use png()/dev.off().
# png("outputs/effectplots_model1.png", width = 1800, height = 1200, res = 200)
# plot(allEffects(model1))
# dev.off()


# ==============================================================================
# Presence/absence vs. predictors
# ==============================================================================
ggplot(rubus, aes(Urbanisierungsgrad, Rubus_numeric)) +
  geom_jitter(height = 0.05, alpha = 0.4) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"))

ggplot(rubus, aes(Flaechennutzung, Rubus_numeric)) +
  geom_jitter(height = 0.05, alpha = 0.4) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"))

ggplot(rubus, aes(Distanz_Strukturen, Rubus_numeric)) +
  geom_jitter(height = 0.05, alpha = 0.4) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"))















# # SCRIPT: "Rubus_analysis.R"
# # DESCRIPTION:
# #   1) Loading the data
# #   2) 
# 
# # AUTHOR: Lukas Lindenthal
# # DATE: Oktober 2025
# 
# #==============================================================================
# # Dependencies
# #==============================================================================
# library(readr)
# library(dplyr)
# library(stringr)
# library(ggplot2)
# library(effects) # visualize model
# 
# #==============================================================================
# # Global Settings and Paths
# #==============================================================================
# path <- paste0(getwd(), "/data/")
# rubus <- read.csv(paste0(path, "RubusArmeniacus_data_complete.csv"),header = TRUE, 
#                encoding = "UTF-8")
# rubus_full <- read.csv(paste0(path, "RubusArmeniacus_data_full.csv"),header = TRUE, 
#                        encoding = "UTF-8")
# 
# #==============================================================================
# # Data cleaning section
# #==============================================================================
# 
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
# 
# 
# #==============================================================================
# # Analysis
# #==============================================================================
# 
# # amount of occurences of R. armeniacus
# sum(rubus$Rubus_armeniacus) # 75 samples
# 
# 
# # distribution according to urbanization
# rubus %>%
#   count(Urbanisierungsgrad, Rubus_armeniacus)
# 
# 
# # Distribution of presence/absence
# table(rubus$Rubus_armeniacus)
# 
# # Distribution of predictors
# rubus %>% count(Urbanisierungsgrad)
# rubus %>% count(Flaechennutzung)
# rubus %>% count(Distanz_Strukturen)
# 
# 
# #==============================================================================
# # simple presence/ absence plots
# #==============================================================================
# 
# # Presence vs Land use
# # rubus %>%
# #   ggplot(aes(x = Urbanisierungsgrad, fill = Rubus_armeniacus)) +
# #   geom_bar(position = "fill") +
# #   labs(x = "Urbanisierungsgrad", y = "Anteil", fill = "Rubus armeniacus") +
# #   theme_minimal()
# 
# # Presence vs Urbanization 
# presence_urban <- 
#   rubus %>%
#   ggplot(aes(x = Urbanisierungsgrad, fill = Rubus_armeniacus)) +
#   geom_bar(position = "fill", color = "white") +
#   scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
#   scale_fill_manual(
#     values = c("FALSE" = "grey", "TRUE" = "black"),
#     labels = c("Absent", "Present")
#   ) +
#   labs(
#     x = "Urbanization level",
#     y = "Proportion of plots",
#     fill = "Rubus armeniacus"
#   ) +
#   theme_minimal(base_size = 14) +
#   theme(
#     panel.grid.minor = element_blank(),
#     panel.grid.major.x = element_blank(),
#     legend.position = "top"
#   )
# presence_urban
# 
# ggsave(
#   filename = "outputs/presence_urban.png",
#   plot     = presence_urban,
#   bg       = "white",
#   height   = 5, width = 6, dpi = 300
# )
# 
# # Presence vs Distance to structures
# # rubus %>%
# #   ggplot(aes(x = Distanz_Strukturen, fill = Rubus_armeniacus)) +
# #   geom_bar(position = "fill") +
# #   theme_minimal()
# 
# presence_dist <- 
# rubus %>%
#   ggplot(aes(x = Distanz_Strukturen, fill = Rubus_armeniacus)) +
#   geom_bar(position = "fill", color = "white") +
#   scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
#   scale_fill_manual(
#     values = c("FALSE" = "grey", "TRUE" = "black"),
#     labels = c("Absent", "Present")
#   ) +
#   labs(
#     x = "Distance to structures",
#     y = "Proportion of plots",
#     fill = "Rubus armeniacus"
#   ) +
#   theme_minimal(base_size = 14) +
#   theme(
#     panel.grid.minor = element_blank(),
#     panel.grid.major.x = element_blank(),
#     legend.position = "top"
#   )
# presence_dist
# 
# ggsave(
#   filename = "outputs/presence_distance.png",
#   plot     = presence_dist,
#   bg       = "white",
#   height   = 5, width = 6, dpi = 300
# )
# 
# #==============================================================================
# # direct ecological summaries
# #==============================================================================
# 
# # occurrence rates per urbanization class 
# aggregate(
#   Rubus_armeniacus ~ Urbanisierungsgrad,
#   rubus,
#   FUN = function(x) mean(x, na.rm = TRUE)
# )
# 
# # occurrence per land-use class
# aggregate(
#   Rubus_armeniacus ~ Flaechennutzung,
#   rubus,
#   FUN = function(x) mean(x, na.rm = TRUE)
# )
# 
# #==============================================================================
# # Dotplot with confidence intervals
# #==============================================================================
# tab_urb <- rubus %>%
#   group_by(Urbanisierungsgrad) %>%
#   summarise(
#     p  = mean(Rubus_numeric, na.rm = TRUE),
#     n  = n(),
#     se = sqrt(p * (1 - p) / n),
#     .groups = "drop"
#   )
# 
# # urbanization
# dot_urban <- 
#   ggplot(tab_urb, aes(Urbanisierungsgrad, p)) +
#   geom_point(size = 4) +
#   geom_errorbar(aes(ymin = p - 1.96 * se, ymax = p + 1.96 * se),
#                 width = 0.05) +
#   labs(
#     x     = "Urbanization level",
#     y     = "Probability of Rubus occurrence",
#     title = "Rubus occurrence by urbanization level"
#   ) +
#   theme_minimal(base_size = 14)
# dot_urban
# 
# ggsave(
#   filename = "outputs/dotplot_proportion_urban.png",
#   plot     = dot_urban,
#   bg       = "white",
#   height   = 5, width = 5, dpi = 300
# )
# 
# 
# # land use
# tab_flaeche <- rubus %>%
#   group_by(Flaechennutzung) %>%
#   summarise(
#     p  = mean(Rubus_numeric, na.rm = TRUE),
#     n  = n(),
#     se = sqrt(p * (1 - p) / n),
#     .groups = "drop"
#   )
# 
# dot_flaeche <- 
#   ggplot(tab_flaeche, aes(Flaechennutzung, p)) +
#   geom_point(size = 4) +
#   geom_errorbar(aes(ymin = p - 1.96 * se, ymax = p + 1.96 * se),
#                 width = 0.05) +
#   labs(
#     x     = "Land-use type",
#     y     = "Probability of Rubus occurrence",
#     title = "Rubus occurrence by land-use type"
#   ) +
#   theme_minimal(base_size = 14)
# dot_flaeche
# 
# ggsave(
#   filename = "outputs/dotplot_proportion_flaeche.png",
#   plot     = dot_flaeche,
#   bg       = "white",
#   height   = 5, width = 5, dpi = 300
# )
# 
# 
# 
# #==============================================================================
# # simple model
# #==============================================================================
# 
# # df$presence <- df$Rubus_armeniacus == "(true)"
# rubus$presence <- rubus$Rubus_numeric
# 
# model1 <- glm(presence ~ Urbanisierungsgrad + Flaechennutzung,
#               data = rubus, family = binomial)
# 
# anova(model1)
# 
# summary(model1)
# 
# effect_mod1 <- plot(allEffects(model1))
# 
# ggsave(
#   filename = "outputs/effectplots_model1.png",
#   plot     = effect_mod2,
#   height   = 5, width = 7, dpi = 300
# )
# 
# 
# # rubus$Urbanisierungsgrad <- factor(rubus$Urbanisierungsgrad)
# # rubus$Flaechennutzung    <- factor(rubus$Flaechennutzung)
# # 
# # model3 <- glm(
# #   presence ~ Urbanisierungsgrad + Flaechennutzung,
# #   data = rubus,
# #   family = binomial
# # )
# # 
# # summary(model3)
# # plot(allEffects(model3))
# 
# 
# 
# 
# #==============================================================================
# # Presence/absence vs. predictors
# #==============================================================================
# ggplot(rubus, aes(Urbanisierungsgrad, Rubus_numeric)) +
#   geom_jitter(height = 0.05, alpha = 0.4) +
#   geom_smooth(method = "glm", method.args = list(family = "binomial"))
# 
# ggplot(rubus, aes(Flaechennutzung, Rubus_numeric)) +
#   geom_jitter(height = 0.05, alpha = 0.4) +
#   geom_smooth(method = "glm", method.args = list(family = "binomial"))
# 
# ggplot(rubus, aes(Distanz_Strukturen, Rubus_numeric)) +
#   geom_jitter(height = 0.05, alpha = 0.4) +
#   geom_smooth(method = "glm", method.args = list(family = "binomial"))
# 
# 
