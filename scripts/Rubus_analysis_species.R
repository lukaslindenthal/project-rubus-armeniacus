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

















# # SCRIPT: "Rubus_analysis_species.R"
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
# library(tidyr)
# library(stringr)
# library(vegan)
# library(ggplot2)
# library(scales)
# library(ggtext)
# library(patchwork)
# library(tibble)
# library(grid)
# 
# path <- file.path(getwd(), "data")
# 
# # file.exists(file.path(path, "Rubus_data_species.csv")) ## quick check for file
# data_species <- read.csv2(file.path(path, "RubusArmeniacus_data_species.csv"),
#                   header = TRUE,
#                   fileEncoding = "UTF-8")
# 
# # convert into long fomrat
# rubus_long <- data_species %>%
#   separate_rows(species_raw, sep = ",") %>%
#   rename(species = species_raw)
# head(rubus_long)
# 
# 
# # rubus_long <- data_species %>%
# #   mutate(
# #     Rubus_armeniacus = as.logical(gsub("[()]", "", Rubus_armeniacus)),
# #     species_raw = na_if(species_raw, "")
# #   ) %>%
# #   separate_rows(species_raw, sep = "\\s*,\\s*") %>%   # splits on commas + trims surrounding spaces
# #   transmute(
# #     Sample_ID,
# #     Grid_ID, NAME, Urbanisierungsgrad, Flaechennutzung, Distanz_Strukturen,
# #     Rubus_armeniacus,
# #     species = str_trim(species_raw)
# #   ) %>%
# #   filter(!is.na(species), species != "")
# # 
# # # quick check
# # rubus_long %>% count(species, sort = TRUE) %>% head(20)
# 
# 
# 
# # filter data for presence only
# rubus_species <- rubus_long %>%
#   filter(Rubus_armeniacus == "(true)") %>%
#   filter(!is.na(species), species != "")
# 
# # clean data for spaces and caps spelling
# rubus_species <- rubus_species %>%
#   mutate(
#     species = str_trim(species),
#     species = str_replace_all(species, " ", "_")
#   )
# 
# # frequency of companion species
# species_freq <- rubus_species %>%
#   distinct(Sample_ID, species) %>%  # "distinct" avoids doubled species for plots
#   count(species, name = "n_plots") %>%
#   arrange(desc(n_plots))
# 
# # relative frequency
# n_plots_total <- rubus_species %>%
#   distinct(Sample_ID) %>%
#   nrow()
# 
# species_freq <- species_freq %>%
#   mutate(
#     rel_freq = n_plots / n_plots_total * 100
#   )
# 
# # top company species
# head(species_freq, 10)
# 
# # all species with ≥20 % presence in presence pltos
# species_freq %>%
#   filter(rel_freq >= 20)
# 
# 
# # --------------- visualization ----------------
# # Daten für Plot: nur Arten >= 20% und sortieren
# plot_species <- species_freq %>%
#   filter(rel_freq >= 20) %>%
#   arrange(rel_freq) %>%
#   mutate(
#     # schönerer Name für Plot (Leerzeichen statt _)
#     species_pretty = str_replace_all(species, "_", " "),
#     # Reihenfolge für horizontale Balken
#     species_pretty = factor(species_pretty, levels = species_pretty)
#   )
# 
# # Plot
# p_species_bar <- ggplot(plot_species, aes(x = rel_freq, y = species_pretty)) +
#   geom_col() +
#   geom_text(
#     aes(label = paste0(round(rel_freq, 1), "% (n=", n_plots, ")")),
#     hjust = -0.05, size = 3.6
#   ) +
#   scale_x_continuous(
#     labels = label_percent(scale = 1),
#     expand = expansion(mult = c(0, 0.15))
#   ) +
#   labs(
#     x = "Anteil der Rubus-Plots",
#     y = NULL,
#     title = "Häufigste Begleitarten in Rubus-Plots (≥ 20 %)"
#   ) +
#   theme_minimal(base_size = 14) +
#   theme(
#     panel.grid.minor = element_blank(),
#     panel.grid.major.y = element_blank()
#   )
# 
# p_species_bar
# 
# # Speichern
# ggsave(
#   filename = "outputs/begleitarten_top20_bar.png",
#   plot     = p_species_bar,
#   bg       = "white",
#   height   = 5.5, width = 8, dpi = 300
# )
# 
# #######################################################
# # slithly advanced plot with coloring and species italic
# 
# # Top 10 Arten auswählen (nach rel_freq)
# top10 <- species_freq %>%
#   arrange(desc(rel_freq)) %>%
#   slice(1:10) %>%
#   mutate(
#     species_pretty = str_replace_all(species, "_", " "),
#     species_it     = paste0("<i>", species_pretty, "</i>"),
#     # Reihenfolge: oben = häufigste
#     species_it     = factor(species_it, levels = rev(species_it))
#   )
# 
# # Plotten
# p_top10 <- ggplot(top10, aes(x = rel_freq, y = species_it)) +
#   geom_col(
#     width = 0.65,
#     fill = "grey",
#     color = "black",
#     linewidth = 0.4
#   ) +
#   geom_text(
#     aes(label = paste0("n=", n_plots)),
#     hjust = -0.15,
#     size = 4
#   ) +
#   scale_x_continuous(
#     name = "Anteil der Rubus-Plots (%)",
#     limits = c(0, max(top10$rel_freq) * 1.15),
#     breaks = pretty_breaks(n = 6),
#     labels = function(x) paste0(x, ""),
#     expand = c(0, 0)
#   ) +
#   labs(
#     y = NULL,
#     title = "Häufigste Begleitarten von Rubus armeniacus"
#   ) +
#   theme_classic(base_size = 14) +
#   theme(
#     axis.text.y = element_markdown(),
#     plot.title  = element_text(face = "bold"),
#     axis.line.y = element_blank()
#   )
# 
# p_top10
# 
# 
# ggsave(
#   filename = "outputs/plot_top10_species.png",
#   plot     = p_top10,
#   bg       = "white",
#   height   = 5.5, width = 11, dpi = 300
# )
# 
# 
# 
# ##################
# # nmds
# ##########################################
# 
# # nur Plots mit Rubus armeniacus
# rubus_plots <- rubus_long %>%
#   filter(Rubus_armeniacus == "(true)")
# 
# 
# # Community-Matrix (Plots x Arten)
# comm <- rubus_plots %>%
#   dplyr::select(Sample_ID, species) %>%
#   dplyr::distinct() %>%
#   dplyr::mutate(presence = 1) %>%
#   tidyr::pivot_wider(
#     names_from  = species,
#     values_from = presence,
#     values_fill = list(presence = 0)
#   )
# 
# comm <- rubus_plots %>%
#   select(Sample_ID, species) %>%
#   distinct() %>%                       # doppelte Nennungen entfernen
#   mutate(presence = 1) %>%
#   pivot_wider(
#     names_from  = species,
#     values_from = presence,
#     values_fill = 0
#   )
# 
# # Sample_ID als Rowname
# comm_mat <- as.data.frame(comm)
# rownames(comm_mat) <- comm_mat$Sample_ID
# comm_mat$Sample_ID <- NULL
# 
# # Arten, die nur in einem Plot vorkommen
# comm_mat <- comm_mat[, colSums(comm_mat) > 1]
# 
# # Umweltmatrix erstellen
# env <- rubus_plots %>%
#   dplyr::select(
#     Sample_ID,
#     Urbanisierungsgrad,
#     Flaechennutzung,
#     Distanz_Strukturen
#   ) %>%
#   distinct()
# 
# rownames(env) <- env$Sample_ID
# env$Sample_ID <- NULL
# 
# # Distanz log-transformieren
# env$dist_log <- log1p(env$Distanz_Strukturen)
# 
# 
# # nmds berechnen
# set.seed(123)
# 
# nmds <- metaMDS(
#   comm_mat,
#   distance = "bray",
#   k = 2,
#   trymax = 100,
#   autotransform = FALSE
# )
# 
# nmds
# 
# # Umweltfaktoren testen (envfit)
# fit_env <- envfit(
#   nmds,
#   env[, c("Urbanisierungsgrad", "Flaechennutzung", "dist_log")],
#   permutations = 999
# )
# 
# fit_env
# 
# 
# # scores_sites <- as.data.frame(scores(nmds, display = "sites"))
# # scores_sites$Sample_ID <- rownames(scores_sites)
# # 
# # plot_df <- scores_sites %>%
# #   dplyr::left_join(
# #     tibble::rownames_to_column(env, var = "Sample_ID"),
# #     by = "Sample_ID"
# #   )
# # 
# # plot_df
# 
# # nmds plot
# # Sites-Scores
# scores_sites <- as.data.frame(scores(nmds, display = "sites"))
# scores_sites$Sample_ID <- rownames(scores_sites)
# 
# # Umweltvariablen als DataFrame mit Sample_ID
# env_df <- rownames_to_column(env, var = "Sample_ID")
# 
# plot_df <- left_join(scores_sites, env_df, by = "Sample_ID")
# 
# # envfit Vektor (nur dist_log ist bei dir ein Vektor)
# vec <- as.data.frame(fit_env$vectors$arrows)
# vec$var <- rownames(vec)
# 
# # Plot
# p_nmds <- ggplot(plot_df, aes(x = NMDS1, y = NMDS2)) +
#   geom_point(aes(color = Urbanisierungsgrad, shape = Flaechennutzung),
#              size = 3, alpha = 0.85) +
#   # dist_log als Pfeil
#   geom_segment(
#     data = vec,
#     aes(x = 0, y = 0, xend = NMDS1 * 1.2, yend = NMDS2 * 1.2),
#     inherit.aes = FALSE,
#     arrow = arrow(length = unit(0.25, "cm")),
#     linewidth = 0.6
#   ) +
#   geom_text(
#     data = vec,
#     aes(x = NMDS1 * 1.3, y = NMDS2 * 1.3, label = var),
#     inherit.aes = FALSE,
#     size = 4
#   ) +
#   theme_minimal(base_size = 14) +
#   labs(
#     title = "NMDS der Begleitvegetation in Rubus-Plots",
#     subtitle = paste("Stress =", signif(nmds$stress, 3)),
#     color = "Urbanisierungsgrad",
#     shape = "Flächennutzung"
#   )
# 
# p_nmds
# 
# 
# dim(comm_mat)                 # wie viele Plots x Arten?
# sum(duplicated(comm_mat))     # wie viele identische Zeilen (Plots)?
# summary(rowSums(comm_mat))    # Artenzahl pro Plot (min/median/max)
# summary(colSums(comm_mat))    # Häufigkeit der Arten
# 
# 
# 
# 
# ###########################
# # PERMANOva
# ####################################
# # nur Plots mit Rubus armeniacus
# rubus_plots <- rubus_long %>%
#   filter(Rubus_armeniacus == "(true)")
# 
# 
# # Community-Matrix (Plots x Arten)
# comm <- rubus_plots %>%
#   dplyr::select(Sample_ID, species) %>%
#   dplyr::distinct() %>%
#   dplyr::mutate(presence = 1) %>%
#   tidyr::pivot_wider(
#     names_from  = species,
#     values_from = presence,
#     values_fill = list(presence = 0)
#   )
# 
# comm <- rubus_plots %>%
#   select(Sample_ID, species) %>%
#   distinct() %>%                       # doppelte Nennungen entfernen
#   mutate(presence = 1) %>%
#   pivot_wider(
#     names_from  = species,
#     values_from = presence,
#     values_fill = 0
#   )
# 
# # Sample_ID als Rowname
# comm_mat <- as.data.frame(comm)
# rownames(comm_mat) <- comm_mat$Sample_ID
# comm_mat$Sample_ID <- NULL
# 
# 
# # Distanzmatrix (Jaccard)
# dist_jac <- vegdist(comm_mat, method = "jaccard", binary = TRUE)
# 
# # PERMANOVA (additiv, ohne Interaktionen)
# perm <- adonis2(dist_jac ~ Urbanisierungsgrad + Flaechennutzung + dist_log,
#                 data = env, permutations = 999)
# 
# perm
# 
# bd <- betadisper(dist_jac, env$Flaechennutzung)
# anova(bd)     # Test auf unterschiedliche Dispersion zwischen Gruppen
# 
# 
# 
# 
# 
# 
# 
# # # create plot metadata
# # meta <- rubus_long %>%
# #   distinct(Sample_ID, .keep_all = TRUE)
# # 
# # comm_pa <- rubus_long %>%
# #   distinct(Sample_ID, species) %>%   # ensures presence/absence per plot
# #   mutate(value = 1) %>%
# #   pivot_wider(names_from = species, values_from = value, values_fill = 0)
# # 
# # # matrix for vegan etc.
# # comm_mat <- comm_pa %>%
# #   select(-Sample_ID) %>%
# #   as.matrix()
# # 
# # # keep IDs aligned
# # rownames(comm_mat) <- comm_pa$Sample_ID
# # meta <- meta %>% filter(Sample_ID %in% rownames(comm_mat))
# # 
# # # what plants occur with R. armeniacus
# # top_neighbours <- rubus_long %>%
# #   distinct(Sample_ID, species) %>%
# #   count(species, sort = TRUE) %>%
# #   mutate(freq_plots = n)
# # 
# # top_neighbours %>% head(30)
# # 
# # # by Urbanisierungsgrad / Flaechennutzung
# # by_group <- rubus_long %>%
# #   distinct(Sample_ID, Urbanisierungsgrad, Flaechennutzung, species) %>%
# #   count(Urbanisierungsgrad, Flaechennutzung, species, sort = TRUE)
# # 
# # by_group %>% group_by(Urbanisierungsgrad) %>% slice_max(n, n = 10)
# # 
# # 
# # 
# # 
# # # Diversity in presence plots (richness, Shannon) + models vs gradients
# # meta_div <- meta %>%
# #   mutate(
# #     richness = rowSums(comm_mat > 0),
# #     shannon  = diversity(comm_mat, index = "shannon")
# #   )
# # 
# # # richness vs predictors (often overdispersed → negbin is a good default)
# # library(MASS)
# # m_rich <- glm.nb(richness ~ Urbanisierungsgrad + Flaechennutzung + log1p(Distanz_Strukturen),
# #                  data = meta_div)
# # summary(m_rich)
# # 
# # m_shan <- lm(shannon ~ Urbanisierungsgrad + Flaechennutzung + log1p(Distanz_Strukturen),
# #              data = meta_div)
# # summary(m_shan)
# # 
# # # Community composition (NMDS)
# # set.seed(1)
# # nmds <- metaMDS(comm_mat, distance = "jaccard", k = 2, trymax = 100)
# # 
# # # PERMANOVA: composition ~ environment
# # adon <- adonis2(comm_mat ~ Urbanisierungsgrad + Flaechennutzung + log1p(Distanz_Strukturen),
# #                 data = meta, method = "jaccard")
# # adon
# # 
# # fit <- envfit(nmds, meta %>% select(Distanz_Strukturen), permutations = 999)
# # fit
# 
