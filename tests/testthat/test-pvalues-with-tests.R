test_that("p-values with tests match occurrences across texts with identical names", {
  texts <- c(
    paper = "Earlier p = .073. t(28) = 2.2, p = .073. Later p < .01.",
    paper = "Earlier p = .073. t(18) = 2.0, p = .06."
  )
  combined <- statcheck(texts, AllPValues = "with_tests", messages = FALSE)
  complete <- as.data.frame(statcheck(texts, messages = FALSE))
  pvalues <- statcheck(texts, AllPValues = TRUE, messages = FALSE)

  expect_identical(combined$reported_p, pvalues$reported_p)
  expect_identical(combined$p_comp, pvalues$p_comp)
  expect_identical(combined$test_type, c(NA, "t", NA, NA, "t"))
  expect_identical(combined$raw[c(1L, 3L, 4L)], c("p = .073", "p < .01", "p = .073"))
  expect_true(all(is.na(combined$error[c(1L, 3L, 4L)])))
  expect_true(all(is.na(combined$decision_error[c(1L, 3L, 4L)])))
  selected <- combined[!is.na(combined$test_type), , drop = FALSE]
  rownames(selected) <- NULL
  expect_identical(selected, complete)
})

test_that("complete and standalone nonsignificant results remain distinct", {
  txt <- "The first was n.s. A second t(28) = 1.0, n.s. was reported."
  combined <- statcheck(txt, AllPValues = "with_tests", messages = FALSE)

  expect_identical(combined$p_comp, c("ns", "ns"))
  expect_identical(combined$test_type, c(NA, "t"))
  expect_true(all(is.na(combined$reported_p)))
  expect_true(is.finite(combined$computed_p[2L]))
})

test_that("p-values with no selected tests retain the regular result columns", {
  txt <- c(paper = "t(28) = 2.2, p = .073.")
  combined <- statcheck(txt, stat = "F", AllPValues = "with_tests", messages = FALSE)

  expect_identical(names(combined), names(statcheck(txt, messages = FALSE)))
  expect_identical(combined$source, "paper")
  expect_identical(combined$raw, "p = .073")
  expect_identical(combined$reported_p, .073)
  expect_true(is.na(combined$computed_p))
  expect_true(is.na(combined$test_type))
  expect_message(
    result <- statcheck("No results.", AllPValues = "with_tests", messages = FALSE),
    "did not find any p-values"
  )
  expect_null(result)
})
