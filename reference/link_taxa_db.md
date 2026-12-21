# Link Species Names to GBIF Taxonomy via INBO FUTON Database

Links species names to their corresponding GBIF taxonomy keys by
matching against the `TaxonSourceTaxonGbifMatch` table (`FUTON` source)
in the INBO taxonomy database.

## Usage

``` r
link_taxa_db(con, species_names)
```

## Arguments

- con:

  A `DBIConnection` to the INBO taxonomy database.

- species_names:

  A character vector of species names to match.

## Value

A `data.frame` linking input `name` to GBIF `usageKey`,
`acceptedUsageKey`, `scientificName`, and higher taxonomic keys.

## Examples

``` r
if (FALSE) { # \dontrun{
con <- connect_db_inboveg("D0156_00_Taxon")
link_taxa_db(con, c("Nardus stricta L.", "Fraxinus excelsior L."))
} # }
```
