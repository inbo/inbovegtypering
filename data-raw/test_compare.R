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


# Load manual assignments
row_1  <- read_excel(tv_path, range = "A1:YO1",
                     col_names = FALSE, .name_repair = "minimal")
row_2  <- read_excel(tv_path, range = "A2:YO2",
                     col_names = FALSE, .name_repair = "minimal")
row_16 <- read_excel(tv_path,, range = "A16:YO16",
                     col_names = FALSE, .name_repair = "minimal")

# Drop columns A and B (indices 1 and 2) and flatten C:YO into a vector
extract_values <- function(row_tbl) {
  cells <- unname(as.list(row_tbl)[-c(1, 2)])
  tryCatch(
    do.call(vctrs::vec_c, cells),  # keeps numbers and Excel dates intact
    error = function(e) unlist(cells)
  )
}

# Build the 663-row, 2-column dataset using A2 and A16 as column names
test_refdata <- setNames(
  tibble::tibble(
    extract_values(row_1),
    extract_values(row_2),
    extract_values(row_16)
  ),
  c(as.character(row_1[[1]]), as.character(row_2[[1]]), as.character(row_16[[1]]))
) |>
  dplyr::mutate(recording = paste0("opn_", sprintf("%03d", dplyr::row_number()))) |>
  dplyr::filter(!is.na(`Manuele toekenning`))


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


classifications_check <- classifications[test_refdata[[1]]]
all_results_check <- lapply(classifications_check, summary, top_n = 1000)

df_results_check <- dplyr::bind_rows(all_results_check, .id = "recording") |>
  dplyr::left_join(
    dplyr::select(test_refdata, recording, manueel = `Manuele toekenning`),
    by = "recording"
  )

  first_pos <- function(syntaxon, manueel, n) {
    hits <- which(substr(syntaxon, 1, n) == substr(manueel, 1, n))
    if (length(hits) == 0) NA_integer_ else hits[1]
  }

  cod_diff_from_pos1 <- function(cod, pos) {
    if (is.na(pos)) NA_real_ else cod[pos] - cod[1]
  }

  df_summary <- df_results_check %>%
    group_by(recording) %>%
    arrange(cod, .by_group = TRUE) %>% # ensures position 1 is the lowest cod
    summarise(
      manueel        = first(manueel),
      cod_pos1       = first(cod),
      complete_match = first_pos(syntaxon, manueel, 6),
      first_4_match  = first_pos(syntaxon, manueel, 4),
      first_2_match  = first_pos(syntaxon, manueel, 2),
      dist_complete  = cod_diff_from_pos1(cod, complete_match),
      dist_first_4   = cod_diff_from_pos1(cod, first_4_match),
      dist_first_2   = cod_diff_from_pos1(cod, first_2_match),
      .groups = "drop"
    )









summary(classifications[["opn_001"]], top_n = 5)
summary(classifications[["opn_011"]], top_n = 5)
summary(classifications[["opn_014"]], top_n = 10)
summary(classifications[["opn_052"]], top_n = 10)
summary(classifications[["opn_081"]], top_n = 10)
summary(classifications[["opn_091"]], top_n = 10)
summary(classifications[["opn_100"]], top_n = 10)
summary(classifications[["opn_104"]], top_n = 5)
summary(classifications[["opn_108"]], top_n = 5)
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
