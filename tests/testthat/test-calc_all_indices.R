test_that("calc_all_indices preserves legacy aliases and handles zero freq", {
  test_data <- data.frame(
    presence = c(TRUE, FALSE, FALSE),
    pct_presence = c(0.8, 0.3, 0.0),
    pct_value = c(0.6, 0.0, 0.0),
    cover_if_present = c(0.7, 0.4, 0.0)
  )

  res_3 <- calc_all_indices(test_data, r = 0.5, s = 0.6, t = 0.5)
  res_2 <- calc_all_indices(test_data[1:2, ], r = 0.5, s = 0.6, t = 0.5)

  expect_true(all(c("wrd", "inc", "llk", "oddity") %in% colnames(res_3)))
  expect_equal(res_3$wrd, res_3$nrm_wrd)
  expect_equal(res_3$inc, res_3$nrm_inc)
  expect_equal(res_3$llk, res_3$nrm_llk)

  # Adding an absent species with 0 frequency in the syntaxon must not alter
  # raw or normalized indices!
  expect_equal(res_3$weirdness, res_2$weirdness)
  expect_equal(res_3$incompleteness, res_2$incompleteness)
  expect_equal(res_3$nrm_wrd, res_2$nrm_wrd)
  expect_equal(res_3$nrm_inc, res_2$nrm_inc)
  expect_equal(res_3$med, res_2$med)
  expect_equal(res_3$cod, res_2$cod)
})

test_that("matrix engine matches calc_all_indices bit-for-bit", {
  syn <- data.frame(
    syntaxon_code = c("S1", "S1", "S2", "S2"),
    species_number = c(1L, 2L, 2L, 3L),
    frequency = c(80, 40, 25, 90),
    mean_if_present = c(30, 10, 5, 50)
  )
  rec <- data.frame(
    recording = c("R1", "R1"),
    species_number = c(1L, 3L),
    pct_value = c(25, 10),
    layer_code = c("K", "K")
  )

  cls <- classify_vegetation(
    rec,
    syn,
    cover_transform = "log",
    unmatched_species = "penalize"
  )
  res_mat <- cls[["R1"]]$results
  s1_mat <- res_mat[res_mat$syntaxon == "S1", ]

  # Manual single-pair dataframe across union of species 1, 2, 3 for S1
  df_s1 <- data.frame(
    presence = c(TRUE, FALSE, TRUE),
    pct_presence = c(0.80, 0.40, 0.0),
    pct_value = c(log(25), 0, log(10)),
    cover_if_present = c(log(30), log(10), 0)
  )
  s1_single <- calc_all_indices(df_s1, r = 0.5, s = 0.6, t = 0.5)

  expect_equal(s1_mat$weirdness, s1_single$weirdness)
  expect_equal(s1_mat$incompleteness, s1_single$incompleteness)
  expect_equal(s1_mat$med, s1_single$med)
  expect_equal(s1_mat$cod, s1_single$cod)
  expect_equal(s1_mat$nrm_llk, s1_single$nrm_llk)
})
