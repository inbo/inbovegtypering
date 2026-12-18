# Benchmark script for Dutch VVN (VegetatieVanNederland.xlsx) vs Turboveg test
library(dplyr)
library(tidyr)
library(readxl)
library(inbovegtypering)

vvn_raw <- read_excel("voorbeelden-lokaal/VegetatieVanNederland.xlsx", sheet = 1)
synoptic_table <- vvn_raw |>
  transmute(
    syntaxon_code = trimws(as.character(Syntaxoncode)),
    species_number = as.integer(Soortnummer),
    frequency = as.numeric(Frequentie),
    mean_if_present = as.numeric(MeanIfPresent)
  )

tv_path <- "voorbeelden-lokaal/test_tubovegopnames_manuele_toekenning.xlsx"
tv_meta <- read_excel(tv_path, range = "A1:YV15", col_names = FALSE)
n_plots <- ncol(tv_meta) - 9L
plot_ids <- paste0("opn_", sprintf("%03d", seq_len(n_plots)))

col_names <- c(
  "sci_name", "laag", plot_ids,
  "nr", "species_nr", "nl_name",
  "species_nr2", "family", "genus", "soort"
)

tv_sp <- read_excel(tv_path, range = "A17:YV454", col_names = FALSE)
colnames(tv_sp) <- col_names

recordings_long <- tv_sp |>
  mutate(across(all_of(plot_ids), as.numeric)) |>
  pivot_longer(
    cols = all_of(plot_ids),
    names_to = "recording",
    values_to = "pct_value"
  ) |>
  filter(!is.na(pct_value), pct_value > 0) |>
  transmute(
    recording = recording,
    species_number = as.integer(species_nr),
    pct_value = pct_value,
    layer_code = ifelse(is.na(laag), "ALL", as.character(laag))
  )

# Run vectorized ASSOCIA classification across all 663 plots at lowest level
classifications <- classify_vegetation(
  data = recordings_long,
  synoptics = synoptic_table,
  layer = "ALL",
  syntaxon_level = "lowest",
  cover_transform = "log",
  combine_layers = "overlap",
  unmatched_species = "ignore"
)

summary(classifications[["opn_001"]], top_n = 5)
summary(classifications[["opn_011"]], top_n = 5)
summary(classifications[["opn_014"]], top_n = 10)
summary(classifications[["opn_052"]], top_n = 10)
summary(classifications[["opn_091"]], top_n = 10)
summary(classifications[["opn_100"]], top_n = 10)
summary(classifications[["opn_104"]], top_n = 5)
summary(classifications[["opn_122"]], top_n = 5)

# Species-level diagnosis for plot 1
species_lookup <- tv_sp |>
  transmute(
    species_number = as.integer(species_nr),
    species_name = as.character(sci_name)
  ) |>
  distinct()

diag_1 <- diagnose_recording(
  classifications[["opn_001"]],
  synoptics = synoptic_table,
  top_types = 3,
  species_names = species_lookup
)
plot_species_diagnosis(diag_1, max_species = 15)
