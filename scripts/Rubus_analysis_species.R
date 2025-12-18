# SCRIPT: "scripts/Rubus_analysis_species.R"
# DESCRIPTION:
#   1) Loading the data
#   2) Companion species frequency + barplots
#   3) PERMANOVA + dispersion check
#
# AUTHOR: Lukas Lindenthal
# DATE: Oktober 2025

# ==============================================================================
# Dependencies
# ==============================================================================
library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(vegan)
library(ggplot2)
library(scales)
library(ggtext)
library(tibble)
library(grid)

source("scripts/functions.R")


# ==============================================================================
# Data import
# ==============================================================================
path <- file.path(getwd(), "data")
make_output_dir("outputs")

data_species <- read.csv2(
  file.path(path, "RubusArmeniacus_data_species.csv"),
  header = TRUE,
  fileEncoding = "UTF-8"
)


# ==============================================================================
# Convert to long format (one row = one species per plot)
# ==============================================================================
rubus_long <- make_rubus_long(data_species) # use  make_rubus_long functions
head(rubus_long)


# ==============================================================================
# Filter: Rubus presence plots only
# ==============================================================================
rubus_species <- rubus_long %>%
  filter(Rubus_armeniacus == TRUE)


# ==============================================================================
# Frequency of companion species (per hexagon/plot)
# ==============================================================================
species_freq <- rubus_species %>%
  distinct(Sample_ID, species) %>%       # avoid double counts within the same plot
  count(species, name = "n_plots") %>%
  arrange(desc(n_plots))

# total number of Rubus presence plots
n_plots_total <- rubus_species %>%
  distinct(Sample_ID) %>%
  nrow()

# relative frequency (% of Rubus plots)
species_freq <- species_freq %>%
  mutate(rel_freq = n_plots / n_plots_total * 100)

head(species_freq, 10)

# species with >= 20% presence
species_freq %>% filter(rel_freq >= 20)


# ==============================================================================
# Plot 1: species >= 20% (simple bar plot)
# ==============================================================================
plot_species <- species_freq %>%
  filter(rel_freq >= 20) %>%
  arrange(rel_freq) %>%
  mutate(
    species_pretty = str_replace_all(species, "_", " "),
    species_pretty = factor(species_pretty, levels = species_pretty)
  )

p_species_bar <- ggplot(plot_species, aes(x = rel_freq, y = species_pretty)) +
  geom_col() +
  geom_text(
    aes(label = paste0(round(rel_freq, 1), "% (n=", n_plots, ")")),
    hjust = -0.05, size = 3.6
  ) +
  scale_x_continuous(
    labels = label_percent(scale = 1),
    expand = expansion(mult = c(0, 0.15))
  ) +
  labs(
    x = "Anteil der Rubus-Plots",
    y = NULL,
    title = "Häufigste Begleitarten in Rubus-Plots (≥ 20 %)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank()
  )

p_species_bar

ggsave(
  filename = "outputs/begleitarten_ge20_bar.png",
  plot     = p_species_bar,
  bg       = "white",
  height   = 5.5, width = 8, dpi = 300
)


# ==============================================================================
# Plot 2: Top 10 with italic names
# ==============================================================================
top10 <- species_freq %>%
  arrange(desc(rel_freq)) %>%
  slice(1:10) %>%
  mutate(
    species_pretty = str_replace_all(species, "_", " "),
    species_it     = paste0("<i>", species_pretty, "</i>"),
    species_it     = factor(species_it, levels = rev(species_it))
  )

p_top10 <- ggplot(top10, aes(x = rel_freq, y = species_it)) +
  geom_col(
    width = 0.65,
    fill = "grey",
    color = "black",
    linewidth = 0.4
  ) +
  geom_text(
    aes(label = paste0("n=", n_plots)),
    hjust = -0.15,
    size = 4
  ) +
  scale_x_continuous(
    name = "Anteil der Rubus-Plots (%)",
    limits = c(0, max(top10$rel_freq) * 1.15),
    breaks = pretty_breaks(n = 6),
    labels = function(x) paste0(x, ""),
    expand = c(0, 0)
  ) +
  labs(
    y = NULL,
    title = "Häufigste Begleitarten von Rubus armeniacus"
  ) +
  theme_classic(base_size = 14) +
  theme(
    axis.text.y = element_markdown(),
    plot.title  = element_text(face = "bold"),
    axis.line.y = element_blank()
  )

p_top10

ggsave(
  filename = "outputs/plot_top10_species.png",
  plot     = p_top10,
  bg       = "white",
  height   = 5.5, width = 11, dpi = 300
)


# ==============================================================================
# PERMANOVA
# ==============================================================================
# community matrix (plots x species) with Rubus plots
comm <- rubus_species %>%
  dplyr::select(Sample_ID, species) %>%  # here we actively need to use dply's select
  distinct() %>%                        # cause it is masked by other package
  mutate(presence = 1) %>%
  pivot_wider(
    names_from  = species,
    values_from = presence,
    values_fill = 0
  )

# Sample_ID as rownames
comm_mat <- as.data.frame(comm)
rownames(comm_mat) <- comm_mat$Sample_ID
comm_mat$Sample_ID <- NULL

# remove species that occur only once 
comm_mat <- comm_mat[, colSums(comm_mat) > 1]

# Environment matrix per plots
env <- rubus_species %>%        # same with dplyr::select() again here!
  dplyr::select(Sample_ID, Urbanisierungsgrad, Flaechennutzung, Distanz_Strukturen) %>%
  dplyr::distinct()

env <- as.data.frame(env)
rownames(env) <- env$Sample_ID
env$Sample_ID <- NULL

# log-transform distance
env$dist_log <- log1p(env$Distanz_Strukturen)

# Distance matrix (here Jaccard and binary presence/absence)
dist_jac <- vegdist(comm_mat, method = "jaccard", binary = TRUE)# actual PERMANOVA 
perm <- adonis2(
  dist_jac ~ Urbanisierungsgrad + Flaechennutzung + dist_log,
  data = env,
  permutations = 999
)

perm

# Dispersion check (for interpretation of perm)
bd <- betadisper(dist_jac, env$Flaechennutzung)
anova(bd)