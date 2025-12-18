# FILE: "scripts/functions.R"

# DESCRIPTION:
# This files stores all the  functions that are used in the analysis script.


# AUTHOR: Lukas Lindenthal
# DATE: Oktober 2025
# ==============================================================================


# ==============================================================================
# Helper: Make output folder (if missing)
# ==============================================================================
make_output_dir <- function(dir_path = "outputs") {
  if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
}


# ==============================================================================
# Helper: Convert Rubus_armeniacus column to logical
# ==============================================================================
# in the original data the column "Rubus_armeniacus" looks like "(true)", because it
# is the way it is exported from QGIS. With this function we turn it into TRUE/FALSE.
to_logical_rubus <- function(x) {
  x <- as.character(x)
  x <- gsub("[()]", "", x)            # remove parentheses
  x <- trimws(tolower(x))             # trim + lower-case
  x %in% c("true", "t", "1", "yes")    # TRUE for these values, FALSE otherwise
}


# ==============================================================================
# Helper: Convert species column to a long format
# ==============================================================================
make_rubus_long <- function(df) {
  
  df %>%
    mutate(
      Rubus_armeniacus = to_logical_rubus(Rubus_armeniacus),
      species_raw      = na_if(species_raw, "")
    ) %>%
    separate_rows(species_raw, sep = "\\s*,\\s*") %>%   # split on commas, trim spaces
    transmute(
      Sample_ID,
      Grid_ID, NAME, Urbanisierungsgrad, Flaechennutzung, Distanz_Strukturen,
      Rubus_armeniacus,
      species = str_trim(species_raw)
    ) %>%
    filter(!is.na(species), species != "") %>%
    mutate(
      species = str_replace_all(species, "\\s+", "_")   # spaces -> underscores
    )
}


# ==============================================================================
# Helper: Create output folder (if missing)
# ==============================================================================
make_output_dir <- function(dir_path = "outputs") {
  if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
}


# ==============================================================================
# Helper: Convert TRUE/FALSE columns that are stored as strings
# ==============================================================================
# Handles values like "(true)", "true", "TRUE" (and parentheses).
to_logical_robus <- function(x) {
  x <- as.character(x)
  x <- gsub("[()]", "", x)     # remove parentheses
  x <- trimws(tolower(x))      # trim + lower-case
  x %in% c("true", "t", "1", "yes", "y")
}


# ==============================================================================
# Helper: Convert "Klasse 1" ... "Klasse 5" to integer 1..5
# ==============================================================================
klasse_to_int <- function(x) {
  as.integer(stringr::str_extract(as.character(x), "\\d+"))
}
