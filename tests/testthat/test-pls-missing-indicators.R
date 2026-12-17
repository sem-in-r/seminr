test_that("PLS estimation names missing measurement indicators", {
  measurement <- constructs(
    composite("Image", c("IMAG1", "IMGA2")),
    composite("Satisfaction", c("CUSA1", "CUSAA2"))
  )
  structural <- relationships(paths(from = "Image", to = "Satisfaction"))
  expected <- "The data are missing measurement model indicators (IMGA2, CUSAA2)."

  expect_error(estimate_pls(mobi, measurement, structural), expected, fixed = TRUE)
  model <- specify_model(measurement, structural)
  expect_error(estimate_pls(mobi, model = model), expected, fixed = TRUE)
})
