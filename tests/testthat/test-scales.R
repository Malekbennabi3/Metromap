test_that("metromap_pal returns exact 6 nf-core colors and interpolates above 6", {
  pal6 <- metromap_pal()
  expect_equal(
    pal6,
    c("#24B064", "#ECDC86", "#F18046", "#3F2B29", "#3d95fd", "#FA6863")
  )
  expect_equal(metromap_pal(3), pal6[1:3])
  expect_equal(metromap_pal(6, reverse = TRUE), rev(pal6))

  pal10 <- metromap_pal(10)
  expect_length(pal10, 10)
  expect_true(all(grepl("^#[0-9A-Fa-f]{6}$", pal10)))

  expect_error(metromap_pal(0))
  expect_error(metromap_pal(-2))
  expect_error(metromap_pal(reverse = "yes"))
})

test_that("scale_color_metromap and scale_fill_metromap build valid ggplot scales", {
  sc <- scale_color_metromap()
  sc_uk <- scale_colour_metromap()
  sf <- scale_fill_metromap()

  expect_s3_class(sc, "ScaleDiscrete")
  expect_s3_class(sc_uk, "ScaleDiscrete")
  expect_s3_class(sf, "ScaleDiscrete")
})
