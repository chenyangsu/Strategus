test_that(".metaAnalyzeSingleCovariate uses after-adjustment balance columns", {
  skip_if_not_installed("metafor")

  group <- dplyr::tibble(
    targetComparatorId = c(1L, 1L),
    outcomeId = c(10L, 10L),
    analysisId = c(1L, 1L),
    covariateId = c(100L, 100L),
    stdDiffBefore = c(0.40, 0.50),
    stdDiffVarBefore = c(0.01, 0.01),
    stdDiffAfter = c(0.01, 0.02),
    stdDiffVarAfter = c(0.02, 0.02)
  )

  expectedBefore <- suppressWarnings(
    metafor::rma(yi = group$stdDiffBefore, vi = group$stdDiffVarBefore, control = list(iter.max = 2000))
  )
  expectedAfter <- suppressWarnings(
    metafor::rma(yi = group$stdDiffAfter, vi = group$stdDiffVarAfter, control = list(iter.max = 2000))
  )

  sharedRes <- suppressWarnings(.metaAnalyzeSingleCovariate(group, shared = TRUE))
  expect_equal(sharedRes$stdDiffBefore, expectedBefore$beta[1, 1])
  expect_equal(sharedRes$stdDiffVarBefore, expectedBefore$se^2)
  expect_equal(sharedRes$stdDiffAfter, expectedAfter$beta[1, 1])
  expect_equal(sharedRes$stdDiffVarAfter, expectedAfter$se^2)

  groupMissingBefore <- dplyr::tibble(
    targetComparatorId = c(1L, 1L),
    outcomeId = c(10L, 10L),
    analysisId = c(1L, 1L),
    covariateId = c(101L, 101L),
    stdDiffBefore = c(NA_real_, NA_real_),
    stdDiffVarBefore = c(0, NA_real_),
    stdDiffAfter = c(0.03, 0.05),
    stdDiffVarAfter = c(0.01, 0.01)
  )

  expectedAfterMissingBefore <- suppressWarnings(
    metafor::rma(
      yi = groupMissingBefore$stdDiffAfter,
      vi = groupMissingBefore$stdDiffVarAfter,
      control = list(iter.max = 2000)
    )
  )

  outcomeRes <- suppressWarnings(.metaAnalyzeSingleCovariate(groupMissingBefore, shared = FALSE))
  expect_true(is.na(outcomeRes$stdDiffBefore))
  expect_true(is.na(outcomeRes$stdDiffVarBefore))
  expect_equal(outcomeRes$stdDiffAfter, expectedAfterMissingBefore$beta[1, 1])
  expect_equal(outcomeRes$stdDiffVarAfter, expectedAfterMissingBefore$se^2)
  expect_equal(outcomeRes$outcomeId, 10L)
})
