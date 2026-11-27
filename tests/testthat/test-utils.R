test_that("input normalization handles named lists and data.frames", {
  lst <- list(
    L1 = c("A", "B", "C"),
    L2 = c("A", "B", "D")
  )
  df <- metromap:::normalize_metromap_data(lst)
  expect_s3_class(df, "data.frame")
  expect_equal(nrow(df), 6L)
  expect_equal(df$order, c(1, 2, 3, 1, 2, 3))

  input_df <- data.frame(
    line = c("L1", "L1", "L2", "L2"),
    station = c("B", "A", "A", "C"),
    order = c(2, 1, 1, 2),
    type = c("terminus", "hub", "hub", "terminus"),
    stringsAsFactors = FALSE
  )
  norm_df <- metromap:::normalize_metromap_data(input_df)
  expect_equal(norm_df$station[norm_df$line == "L1"], c("A", "B"))
})

test_that("input validation rejects malformed inputs clearly", {
  expect_error(metromap:::normalize_metromap_data(NULL))
  expect_error(metromap:::normalize_metromap_data(list()))
  expect_error(metromap:::normalize_metromap_data(list(c("A", "B"))))
  expect_error(metromap:::normalize_metromap_data(list(A = "only_one")))
  expect_error(metromap:::normalize_metromap_data(data.frame(line = "L1")))
  expect_error(metromap:::normalize_metromap_data(data.frame(
    line = c("L1", "L1"),
    station = c("A", NA)
  )))
})
