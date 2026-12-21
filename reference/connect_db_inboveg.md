# Connect to the INBO Veg Database

Connects to the hosted INBOVEG database via
[`inbodb::connect_inbo_dbase()`](https://inbo.github.io/inbodb/reference/connect_inbo_dbase.html),
falling back to a local SQLite test database if unavailable or
`test = TRUE`.

## Usage

``` r
connect_db_inboveg(db = "D0010_00_Cydonia", test = FALSE)
```

## Arguments

- db:

  Character. Name of the INBO hosted database. Defaults to
  `"D0010_00_Cydonia"`.

- test:

  Logical. Whether to force test mode (`FALSE` by default).

## Value

A `DBIConnection` object.
