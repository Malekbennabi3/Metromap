test_that("layout engine detects correspondences, termini, and parallel offsets", {
  pathways <- list(
    Anaerobic = c("Glucose", "G6P", "Pyruvate", "Lactate"),
    Aerobic = c("Glucose", "G6P", "Pyruvate", "Acetyl-CoA", "Citrate"),
    Krebs = c("Oxaloacetate", "Citrate", "Isocitrate", "Fumarate", "Malate"),
    Shunt = c("Isocitrate", "Glyoxylate", "Malate")
  )

  lay <- compute_metromap_layout(pathways, layout = "hybrid", parallel_offset = 0.2)
  expect_s3_class(lay, "metromap_layout")
  expect_equal(unname(lay$line_layouts["Krebs"]), "circular")
  expect_equal(unname(lay$line_layouts["Shunt"]), "chord")

  # Shared segment Glucose -> G6P should have m_shared == 2 and distinct y offsets
  shared_segs <- lay$segments[lay$segments$edge_key == "G6P||Glucose", ]
  expect_true(all(shared_segs$m_shared == 2L))
  y_by_line <- tapply(shared_segs$y, shared_segs$line, mean)
  expect_equal(abs(diff(unname(y_by_line))), 0.2, tolerance = 1e-6)

  # Hubs & termini: Glucose, Pyruvate, Lactate, Citrate, Isocitrate, Malate
  hubs <- lay$stations$station[lay$stations$role == "hub"]
  expect_true(all(c("Glucose", "Pyruvate", "Lactate", "Citrate", "Isocitrate", "Malate") %in% hubs))

  # Standard intermediate stations on shared trunk should be deduplicated to 1 centered point
  g6p_pts <- lay$stations[lay$stations$station == "G6P", ]
  expect_equal(nrow(g6p_pts), 1L)
  expect_equal(g6p_pts$role, "standard")
  expect_equal(g6p_pts$y, 0, tolerance = 1e-6)

  # Horizontal 45-degree labels should share exact baseline (hjust = 0, vjust = 0.5)
  lbl_g <- lay$labels[lay$labels$station == "Glucose", ]
  lbl_g6p <- lay$labels[lay$labels$station == "G6P", ]
  expect_equal(lbl_g$angle, 45)
  expect_equal(lbl_g$hjust, 0)
  expect_equal(lbl_g$vjust, 0.5)
  expect_equal(lbl_g6p$hjust, 0)
  expect_equal(lbl_g6p$vjust, 0.5)

  # Circular loop should be high-resolution (>= 720 points) and explicitly closed
  krebs_seg <- lay$segments[lay$segments$line == "Krebs", ]
  expect_gte(nrow(krebs_seg), 720L)
  expect_equal(krebs_seg$x[1L], krebs_seg$x[nrow(krebs_seg)], tolerance = 1e-10)
  expect_equal(krebs_seg$y[1L], krebs_seg$y[nrow(krebs_seg)], tolerance = 1e-10)
})

test_that("circular layout places stations evenly with dynamic radial hjust", {
  krebs <- list(
    Krebs = c("Oxaloacetate", "Citrate", "Isocitrate", "Succinate", "Fumarate", "Malate")
  )
  lay <- compute_metromap_layout(krebs, layout = "circular", cycle_start = TRUE)
  pts <- lay$stations
  radii <- sqrt(pts$x^2 + pts$y^2)
  expect_true(all(abs(radii - radii[1]) < 1e-6))
  expect_equal(pts$icon_type[pts$station == "Oxaloacetate"], "cycle_start")
  expect_true(all(pts$is_isolated))

  # Top should be hjust = 0.5, right hjust = 0, left hjust = 1
  lbls <- lay$labels
  expect_equal(lbls$hjust[lbls$station == "Oxaloacetate"], 0.5)
  expect_equal(lbls$hjust[lbls$station == "Citrate"], 0)
  expect_equal(lbls$hjust[lbls$station == "Malate"], 1)
})

test_that("vertical layout progresses along -Y with horizontal right-aligned labels", {
  vert <- list(
    LineV = c("Step 1", "Step 2", "Step 3", "Step 4")
  )
  lay <- compute_metromap_layout(vert, layout = "vertical", nudge_label = 0.3)
  pts <- lay$stations
  expect_equal(pts$x, rep(0, 4), tolerance = 1e-6)
  expect_equal(sort(pts$y, decreasing = TRUE), c(0, -1, -2, -3))
  lbls <- lay$labels
  expect_true(all(lbls$angle == 0))
  expect_true(all(lbls$hjust == 0))
  expect_true(all(lbls$x > 0.3))
})

test_that("diagonal layout respects angle = 30 and angle = 45 with parallel normal offsets", {
  diag_net <- list(
    L1 = c("S1", "S2", "S3", "S4"),
    L2 = c("S1", "S2", "S3", "S5")
  )

  for (ang in c(30, 45)) {
    lay <- compute_metromap_layout(
      diag_net,
      layout = "diagonal",
      angle = ang,
      parallel_offset = 0.2
    )
    rad <- ang * pi / 180
    s1 <- lay$stations[lay$stations$station == "S1", ]
    s2 <- lay$stations[lay$stations$station == "S2", ]
    s3 <- lay$stations[lay$stations$station == "S3", ]

    # Median station axis progresses by (cos(alpha), sin(alpha))
    expect_equal(s2$x - s1$x, cos(rad), tolerance = 1e-6)
    expect_equal(s2$y - s1$y, sin(rad), tolerance = 1e-6)

    # Deduplicated shared intermediate station S2 sits on median axis
    expect_equal(nrow(s2), 1L)
    expect_equal(s3$x - s2$x, cos(rad), tolerance = 1e-6)
    expect_equal(s3$y - s2$y, sin(rad), tolerance = 1e-6)

    # Parallel shared segments S1 -> S2 are separated by parallel_offset along normal
    seg_12 <- lay$segments[lay$segments$edge_key == "S1||S2", ]
    p_l1 <- colMeans(seg_12[seg_12$line == "L1", c("x", "y")])
    p_l2 <- colMeans(seg_12[seg_12$line == "L2", c("x", "y")])
    dist_perp <- sqrt(sum((p_l1 - p_l2)^2))
    expect_equal(dist_perp, 0.2, tolerance = 1e-6)

    # Labels are placed orthogonally along (-sin(alpha), cos(alpha)) with angle = 0
    lbl_s2 <- lay$labels[lay$labels$station == "S2", ]
    expect_equal(lbl_s2$angle, 0)
    expect_equal(lbl_s2$hjust, 1) # upper-left of upward diagonal
    expect_lt(lbl_s2$x, s2$x)
    expect_gt(lbl_s2$y, s2$y)
  }
})
