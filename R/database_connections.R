#' Connect to the INBO Veg Database
#'
#' Connects to the hosted INBOVEG database via `inbodb::connect_inbo_dbase()`,
#' falling back to a local SQLite test database if unavailable or `test = TRUE`.
#'
#' @param db Character. Name of the INBO hosted database. Defaults to
#'   `"D0010_00_Cydonia"`.
#' @param test Logical. Whether to force test mode (`FALSE` by default).
#'
#' @return A `DBIConnection` object.
#' @importFrom inbodb connect_inbo_dbase
#' @export
connect_db_inboveg <- function(db = "D0010_00_Cydonia", test = FALSE) {
  if (!test) {
    con <- tryCatch(
      connect_inbo_dbase(db),
      error = function(e) {
        message(
          "Could not connect to inboveg database; using test database instead."
        )
        NULL
      }
    )
    if (!is.null(con)) {
      return(con)
    }
  }
  test_db_path <- system.file(
    "testdata",
    "test_cydonia.sqlite",
    package = "inbovegtypering"
  )
  if (test_db_path == "" || !file.exists(test_db_path)) {
    test_db_path <- create_test_inboveg_database()
  }
  DBI::dbConnect(RSQLite::SQLite(), test_db_path)
}


#' Create a Temporary SQLite Test Database
#'
#' @return Path to a temporary SQLite database file.
#' @noRd
create_test_inboveg_database <- function() {
  tempfile(fileext = ".sqlite")
}


#' Link Species Names to GBIF Taxonomy via INBO FUTON Database
#'
#' Links species names to their corresponding GBIF taxonomy keys by matching
#' against the `TaxonSourceTaxonGbifMatch` table (`FUTON` source) in the INBO
#' taxonomy database.
#'
#' @param con A `DBIConnection` to the INBO taxonomy database.
#' @param species_names A character vector of species names to match.
#'
#' @return A `data.frame` linking input `name` to GBIF `usageKey`,
#'   `acceptedUsageKey`, `scientificName`, and higher taxonomic keys.
#'
#' @examples
#' \dontrun{
#' con <- connect_db_inboveg("D0156_00_Taxon")
#' link_taxa_db(con, c("Nardus stricta L.", "Fraxinus excelsior L."))
#' }
#'
#' @importFrom dplyr left_join filter select distinct mutate tbl sql collect
#' @importFrom dplyr join_by bind_rows any_of
#' @importFrom DBI dbGetQuery
#' @importFrom stats setNames na.omit
#' @importFrom rgbif name_usage
#' @importFrom tibble as_tibble
#' @export
link_taxa_db <- function(con, species_names) {
  species_patterns <- paste(
    paste0("TaxonNameExact LIKE '", species_names, "%'"),
    collapse = " OR "
  )

  taxons <- tbl(con, "TaxonSourceTaxonGbifMatch") |>
    filter(sql("taxonsourcename LIKE 'FUTON%'")) |>
    filter(sql(paste0("(", species_patterns, ")"))) |>
    select(
      "TaxonNameExact",
      "gbif_usageKey",
      "gbif_matchType",
      "gbif_acceptedusageKey"
    ) |>
    collect() |>
    as_tibble() |>
    mutate(
      name_match = substr(
        .data$TaxonNameExact,
        1L,
        nchar(.data$TaxonNameExact)
      )
    ) |>
    filter(.data$name_match %in% species_names)

  species_data <- data.frame(name = species_names, stringsAsFactors = FALSE) |>
    left_join(taxons, join_by("name" == "name_match"))

  result <- species_data |>
    select("name", usageKey = "gbif_usageKey") |>
    distinct()

  usage_keys <- na.omit(unique(result$usageKey))
  if (!length(usage_keys)) {
    stop("No non-NA usageKeys found.")
  }

  tree_raw <- lapply(usage_keys, function(x) rgbif::name_usage(x)$data) |>
    bind_rows()

  acc_col <- if ("acceptedKey" %in% names(tree_raw)) {
    tree_raw$acceptedKey
  } else {
    rep(NA_integer_, nrow(tree_raw))
  }

  tree <- tree_raw |>
    mutate(acceptedUsageKey = acc_col) |>
    select(
      usageKey = "nubKey",
      "acceptedUsageKey",
      "scientificName",
      any_of(c(
        "speciesKey", "genusKey", "familyKey",
        "orderKey", "classKey", "phylumKey", "kingdomKey"
      ))
    )

  result |>
    left_join(tree, join_by("usageKey" == "usageKey"))
}
