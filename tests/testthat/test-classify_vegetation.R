test_that("species-poor unrelated syntaxon does not beat true grassland type", {
  # Regression test for the sparse synoptic join bug (e.g. Ruppietea '03AA')
  syn <- data.frame(
    syntaxon_code = c(
      "03AA", "03AA",
      "12AA01", "12AA01", "12AA01", "12AA01"
    ),
    species_number = c(
      901L, 902L,
      101L, 102L, 103L, 104L
    ),
    frequency = c(
      40, 30,
      90, 85, 75, 60
    ),
    mean_if_present = c(
      15, 10,
      35, 20, 10, 5
    )
  )

  grassland_plot <- data.frame(
    recording = "P1",
    species_number = c(101L, 102L, 103L),
    pct_value = c(30, 25, 8),
    layer_code = "K"
  )

  res <- classify_vegetation(grassland_plot, syn)[["P1"]]$results
  best_type <- res$syntaxon[which.min(res$cod)]
  aquatic_wrd <- res$weirdness[res$syntaxon == "03AA"]

  expect_equal(best_type, "12AA01")
  # 3 unexpected terrestrial species -> 3 * (-2 * ln(1e-4)) > 55
  expect_gt(aquatic_wrd, 55)
})

test_that("unmatched species emit warning and summary/diagnose/plots work", {
  data("dummy_recordings")
  data("dummy_synoptics")

  rec_extra <- rbind(
    dummy_recordings[dummy_recordings$recording == "REC-01", ],
    data.frame(
      recording = "REC-01",
      species_number = 9999L,
      pct_value = 3,
      layer_code = "K"
    )
  )

  expect_warning(
    res <- classify_vegetation(rec_extra, dummy_synoptics),
    "missing from `synoptics`"
  )

  s_df <- summary(res[["REC-01"]], top_n = 3)
  expect_s3_class(s_df, "summary.inbovegclassification")
  expect_equal(nrow(s_df), 3L)

  diag_df <- diagnose_recording(
    res[["REC-01"]],
    dummy_synoptics,
    top_types = 2,
    min_abs_score = 0.5
  )
  expect_true(nrow(diag_df) > 0L)
  expect_s3_class(plot_species_diagnosis(diag_df), "ggplot")
  expect_s3_class(plot(res[["REC-01"]], types = 5), "ggplot")
  expect_s3_class(barplot(res[["REC-01"]], types = 5), "ggplot")
})
