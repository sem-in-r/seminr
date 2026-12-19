context("SEMinR has proper summary structure for CBSEM and CFA models")
# TODO: Tests of summary result contents

mobi <- mobi

#seminr syntax for creating measurement model
mobi_mm <- constructs(
  reflective("Image",        multi_items("IMAG", 1:5)),
  reflective("Quality",      multi_items("PERQ", 1:7)),
  reflective("Value",        multi_items("PERV", 1:2)),
  reflective("Satisfaction", multi_items("CUSA", 1:3)),
  reflective("Complaints",   single_item("CUSCO")),
  reflective("Loyalty",      multi_items("CUSL", 1:3))
)

#seminr syntax for freeing up item-item covariances
mobi_am <- associations(
  item_errors(c("PERQ1", "PERQ2"), "IMAG1")
)

#seminr syntax for creating structural model
mobi_sm <- relationships(
  paths(from = c("Image", "Quality"), to = c("Value", "Satisfaction")),
  paths(from = c("Value", "Satisfaction"), to = c("Complaints", "Loyalty")),
  paths(from = "Complaints",   to = "Loyalty")
)

# Estimate model and get results
mobi_cbsem <- estimate_cbsem(mobi, mobi_mm, mobi_sm, mobi_am)
cbsem_summary <- summary(mobi_cbsem)

cbsem_summary_tree <- list(
  meta = list(
    seminr = list(pkgname = NULL, version = NULL),
    engine = list(pkgname = NULL, version = NULL, estimator = NULL),
    syntax = NULL,
    call = NULL
  ),
  model = list(item_names = NULL, construct_names = NULL, estimation = NULL),
  descriptives = list(
    correlations = list(items = NULL, constructs = NULL)
  ),
  loadings = list(coefficients = NULL, significance = NULL),
  paths = list(coefficients = NULL, significance = NULL),
  quality = list(
    fit = list(
      all = NULL,
      curated = list(ordinary = NULL, robust = NULL)
    ),
    reliability = NULL,
    antecedent_vifs = list(
      Complaints = NULL,
      Loyalty = NULL,
      Satisfaction = NULL,
      Value = NULL
    )
  )
)

test_that("Summary of CBSEM has proper structure", {
  expect_equal(traverse_names(cbsem_summary),
               traverse_names(cbsem_summary_tree))
})

test_that("CBSEM summary path significance row names show IV -> DV direction", {
  path_names <- rownames(cbsem_summary$paths$significance)
  # Paths defined as: from = c("Image", "Quality") to = c("Value", "Satisfaction")
  # Row names should read antecedent -> outcome, not outcome -> antecedent
  expect_true(any(grepl("^Image ->", path_names)))
  expect_true(any(grepl("^Quality ->", path_names)))
  expect_false(any(grepl("^Value -> Image", path_names)))
  expect_false(any(grepl("^Satisfaction -> Image", path_names)))
})


# CFA Summary
#seminr syntax for creating measurement model
mobi_mm <- constructs(
  reflective("Image",          multi_items("IMAG", 1:5)),
  reflective("Expectation",  multi_items("CUEX", 1:3)),
  reflective("Quality",      multi_items("PERQ", 1:7))
)

#seminr syntax for freeing up item-item covariances
mobi_am <- associations(
  item_errors(c("PERQ1", "PERQ2"), "CUEX3"),
  item_errors("IMAG1", "CUEX2")
)

mobi_cfa <- estimate_cfa(mobi, mobi_mm, mobi_am)
cfa_summary <- summary(mobi_cfa)

cfa_summary_tree <- list(
  meta = list(
    seminr = list(pkgname = NULL, version = NULL),
    engine = list(pkgname = NULL, version = NULL, estimator = NULL),
    syntax = NULL,
    call = NULL
  ),
  model = list(item_names = NULL, construct_names = NULL, estimation = NULL),
  descriptives = list(
    correlations = list(items = NULL, constructs = NULL)
  ),
  loadings = list(coefficients = NULL, significance = NULL),
  quality = list(
    fit = list(
      all = NULL,
      curated = list(ordinary = NULL, robust = NULL)
    ),
    reliability = NULL
  )
)

test_that("Summary of CFA has proper structure", {
  expect_equal(traverse_names(cfa_summary),
               traverse_names(cfa_summary_tree))
})

test_that("Summary of CFA has reliability values", {
  expect_equal(nrow(cfa_summary$quality$reliability), 3)
  expect_true(all(cfa_summary$quality$reliability > 0))
})

test_that("Item correlations for complete data are ordinary correlations", {
  items <- intersect(names(mobi), cfa_summary$model$item_names)
  expect_equal(cfa_summary$descriptives$correlations$items,
               stats::cor(mobi[, items]))
})

test_that("Item correlations follow the fitted missing data method", {
  data <- mobi[1:200, ]
  data$IMAG2[1:10] <- NA
  data$CUEX1[11:20] <- NA
  data$CUSA3[21:30] <- NA
  mm <- constructs(
    reflective("Image", multi_items("IMAG", 1:5)),
    reflective("Expectation", multi_items("CUEX", 1:3)),
    reflective("Satisfaction", multi_items("CUSA", 1:3))
  )
  sm <- relationships(
    paths(from = c("Image", "Expectation"), to = "Satisfaction")
  )
  items <- intersect(names(data), construct_items(mm))

  # Default fit is listwise: Pearson correlations on the complete cases
  listwise_cor <- summary(estimate_cbsem(data, mm, sm))$descriptives$correlations$items
  expect_false(anyNA(listwise_cor))
  expect_equal(dimnames(listwise_cor), list(items, items))
  expect_equal(listwise_cor,
               stats::cor(data[stats::complete.cases(data[, items]), items]))

  # FIML: the EM estimate of the saturated model's correlations
  em_cor <- lavaan::lavCor(data[, items], missing = "ml", output = "cor")
  fits <- list(
    estimate_cbsem(data, mm, sm, missing = "ml"),
    estimate_cfa(data, mm, missing = "ml")
  )
  for (fit in fits) {
    fiml_cor <- summary(fit)$descriptives$correlations$items
    expect_false(anyNA(fiml_cor))
    expect_equal(fiml_cor, em_cor[items, items], tolerance = 1e-6,
                 ignore_attr = TRUE)
    expect_false(isTRUE(all.equal(fiml_cor, listwise_cor)))
  }
})

test_that("Ordinal summaries retain Pearson item correlations", {
  data <- mobi
  mm <- constructs(
    reflective("Image", multi_items("IMAG", 1:5)),
    reflective("Expectation", multi_items("CUEX", 1:3)),
    reflective("Satisfaction", multi_items("CUSA", 1:3))
  )
  items <- intersect(names(data), construct_items(mm))
  data[items] <- lapply(data[items], function(item) {
    as.numeric(cut(item, c(-Inf, 6, 8, Inf)))
  })
  incomplete <- data
  incomplete$IMAG2[1:10] <- NA
  incomplete$CUSA3[11:20] <- NA

  # pairwise and available.cases must both give Pearson, never polychoric
  for (method in c("pairwise", "available.cases")) {
    for (observed in list(data, incomplete)) {
      fit <- estimate_cfa(observed, mm, estimator = "WLSMV",
                          ordered = items, missing = method)
      expect_equal(summary(fit)$descriptives$correlations$items,
                   stats::cor(observed[, items], use = "pairwise.complete.obs"))
    }
  }
})
