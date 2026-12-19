test_that("bootstrap tables retain zero SDs for both outcomes of one antecedent", {
  data <- data.frame(
    x = c(2, 3, 6, 9),
    y = c(1, 4, 8, 9),
    z = c(3, 1, 4, 1)
  )
  mm <- constructs(
    composite("X", single_item("x")),
    composite("Y", single_item("y")),
    composite("Z", single_item("z"))
  )
  sm <- relationships(paths(from = "X", to = c("Y", "Z")))
  model <- estimate_pls(data, mm, sm)

  # The two resamples are identical for this seed, so both path SDs are zero.
  boot <- bootstrap_model(model, nboot = 2, cores = 1, seed = 360L)
  expect_s3_class(boot, "boot_seminr_model")
  expect_equal(boot$boots, 2)
  expect_identical(boot$boot_paths[, , 1L], boot$boot_paths[, , 2L])

  columns <- c("Y PLS Est.", "Z PLS Est.", "Y Boot Mean", "Z Boot Mean",
               "Y Boot SD", "Z Boot SD")
  expect_identical(dimnames(boot$paths_descriptives), list("X", columns))
  expect_equal(unname(boot$paths_descriptives["X", c("Y Boot SD", "Z Boot SD")]),
               c(0, 0))
  expect_identical(boot$total_paths_descriptives, boot$paths_descriptives)
})
