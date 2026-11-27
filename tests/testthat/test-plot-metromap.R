test_that("plot_metromap renders valid ggplot objects across all topologies and ggplot2 args", {
  # 1. Hybrid metabolic network with ggplot2-aligned arguments
  pathways <- list(
    `Anaerobic Glycolysis` = c(
      "Glucose", "G6P", "F6P", "Pyruvate", "Lactate"
    ),
    `Aerobic Glycolysis` = c(
      "Glucose", "G6P", "F6P", "Pyruvate", "Acetyl-CoA", "Citrate"
    ),
    `Krebs Cycle` = c(
      "Oxaloacetate", "Citrate", "Isocitrate", "alpha-KG",
      "Succinyl-CoA", "Succinate", "Fumarate", "Malate"
    ),
    `Glyoxylate Shunt` = c("Isocitrate", "Glyoxylate", "Malate")
  )

  p_hybrid <- plot_metromap(
    pathways,
    layout = "hybrid",
    colour = c(
      `Anaerobic Glycolysis` = "#9D26F0",
      `Aerobic Glycolysis` = "#006400",
      `Krebs Cycle` = "#EE0000",
      `Glyoxylate Shunt` = "#FFA500"
    ),
    linewidth = 4,
    size = 3.5,
    stroke = 0.8,
    text_size = 3.8,
    nudge_label = 0.25,
    expand = 0.25,
    title = "Central Metabolism",
    subtitle = "Glycolysis, Krebs Cycle, and Glyoxylate Shunt",
    caption = "metromap package"
  )
  expect_s3_class(p_hybrid, "ggplot")
  expect_silent(ggplot2::ggplotGrob(p_hybrid))
  expect_equal(p_hybrid$labels$title, "Central Metabolism")
  expect_equal(p_hybrid$labels$subtitle, "Glycolysis, Krebs Cycle, and Glyoxylate Shunt")
  expect_equal(p_hybrid$labels$caption, "metromap package")

  # 2. Pure circular with double concentric start node & color alias
  p_circ <- metromap(
    list(Krebs = pathways$`Krebs Cycle`),
    layout = "circular",
    color = c(Krebs = "#EE0000"),
    cycle_start = "Oxaloacetate",
    family = "sans"
  )
  expect_s3_class(p_circ, "ggplot")
  expect_silent(ggplot2::ggplotGrob(p_circ))

  # 3. Vertical & Diagonal orientations (angle = 30 and angle = 45)
  p_vert <- plot_metromap(
    list(V = c("Top", "Middle", "Bottom")),
    layout = "vertical",
    title = "Vertical Line"
  )
  expect_s3_class(p_vert, "ggplot")
  expect_silent(ggplot2::ggplotGrob(p_vert))

  p_diag30 <- plot_metromap(
    list(
      D1 = c("Start", "Node A", "Node B", "End 1"),
      D2 = c("Start", "Node A", "Node B", "End 2")
    ),
    layout = "diagonal",
    angle = 30,
    title = "Diagonal 30"
  )
  expect_s3_class(p_diag30, "ggplot")
  expect_silent(ggplot2::ggplotGrob(p_diag30))

  p_diag45 <- plot_metromap(
    list(D = c("Alpha", "Beta", "Gamma")),
    layout = "diagonal",
    angle = 45,
    label_angle = 15
  )
  expect_s3_class(p_diag45, "ggplot")
  expect_silent(ggplot2::ggplotGrob(p_diag45))

  # 4. Pure horizontal nf-core style pipeline with file badges
  df_pipe <- data.frame(
    line = c(
      rep("QC", 3), rep("Alignment", 4), rep("Quantification", 4)
    ),
    station = c(
      "Reads", "FastQC", "MultiQC",
      "Reads", "STAR", "MarkDuplicates", "MultiQC",
      "Reads", "Salmon", "DESeq2", "MultiQC"
    ),
    order = c(1, 2, 3, 1, 2, 3, 4, 1, 2, 3, 4),
    type = c(
      "double", "standard", "triple",
      "double", "standard", "standard", "triple",
      "double", "standard", "standard", "triple"
    ),
    stringsAsFactors = FALSE
  )
  p_pipe <- plot_metromap(
    df_pipe,
    layout = "horizontal",
    bend_style = "octilinear",
    badges = c(Reads = "fastq", MarkDuplicates = "bam", DESeq2 = "tsv"),
    title = "RNA-seq Pipeline"
  )

  expect_s3_class(p_pipe, "ggplot")
  expect_silent(ggplot2::ggplotGrob(p_pipe))
})

test_that("long station names (35+ chars) expand bounds without clipping across orientations", {
  long_stations <- list(
    LongLine = c(
      "Phosphoribosylaminoimidazolecarboxamide",
      "5-Aminoimidazole-4-carboxamide ribonucleotide",
      "Fructose-1,6-bisphosphate aldolase complex",
      "Dihydrolipoyllysine-residue acetyltransferase"
    )
  )
  expect_true(all(nchar(long_stations$LongLine) >= 35L))

  for (orient in c("horizontal", "diagonal", "circular")) {
    p_long <- plot_metromap(
      long_stations,
      layout = orient,
      angle = 45,
      title = "Very Long Station Names Test Across Multiple Orientations"
    )
    expect_s3_class(p_long, "ggplot")
    expect_silent(ggplot2::ggplotGrob(p_long))

    built <- ggplot2::ggplot_build(p_long)
    x_range <- built$layout$panel_params[[1]]$x.range
    y_range <- built$layout$panel_params[[1]]$y.range

    lay <- compute_metromap_layout(long_stations, layout = orient, angle = 45)
    bounds <- metromap:::estimate_label_bounds(lay$labels, text_size = 3.8)
    expect_true(all(c("x_text_min", "x_text_max", "y_text_min", "y_text_max") %in% names(bounds)))
    expect_gte(x_range[2], max(bounds$x_text_max))
    expect_lte(x_range[1], min(bounds$x_text_min))
    expect_gte(y_range[2], max(bounds$y_text_max))
    expect_lte(y_range[1], min(bounds$y_text_min))
  }
})
