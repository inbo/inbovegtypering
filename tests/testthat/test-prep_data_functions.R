test_that("prepare_synoptic_table validates columns and filters hierarchy", {
  bad_df <- data.frame(syntaxon_code = "01AA01", species_number = 1L)
  expect_error(
    inbovegtypering:::prepare_synoptic_table(bad_df),
    "missing required columns"
  )

  hier_syn <- data.frame(
    syntaxon_code = c(
      "12", "12A", "12AA", "12AA01", "12AA02", "12AA02A", "12RG01"
    ),
    species_number = rep(1L, 7),
    frequency = rep(50, 7),
    mean_if_present = rep(10, 7)
  )

  low_df <- inbovegtypering:::prepare_synoptic_table(
    hier_syn,
    syntaxon_level = "lowest"
  )
  # 12AA02 has child 12AA02A so 12AA02 is excluded; 12AA01 & 12RG01 have none
  expect_setequal(
    unique(low_df$syntaxon_code),
    c("12AA01", "12AA02A", "12RG01")
  )

  ass_df <- inbovegtypering:::prepare_synoptic_table(
    hier_syn,
    syntaxon_level = "association"
  )
  expect_setequal(unique(ass_df$syntaxon_code), c("12AA01", "12AA02", "12RG01"))
})

test_that("create_synoptic_table builds valid reference tables", {
  data("dummy_recordings")
  labels <- data.frame(
    recording = c("REC-01", "REC-02", "REC-03", "REC-04"),
    syntaxon_code = c("T1", "T1", "T2", "T2")
  )

  syn <- create_synoptic_table(dummy_recordings, labels)
  expect_true(all(
    c("syntaxon_code", "species_number", "frequency", "mean_if_present") %in%
      names(syn)
  ))
  expect_true(all(syn$frequency > 0 & syn$frequency <= 100))

  fit <- classify_vegetation(dummy_recordings[1:5, ], syn)
  expect_s3_class(fit, "inbovegclassification_list")
})
