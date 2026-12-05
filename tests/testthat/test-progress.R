test_that("progress reaches completion after all statistics are checked", {
  recompute <- process_stats
  apa_factor <- calc_APA_factor
  local_mocked_bindings(process_stats = function(...) {
    cat("\n<recomputing>\n")
    recompute(...)
  }, calc_APA_factor = function(...) {
    cat("\n<assembling>\n")
    apa_factor(...)
  })
  texts <- rep("t(21) = 2.2, p < .05", 3)

  output <- capture.output(suppressMessages(result <- statcheck(texts)))
  output <- paste(output, collapse = "\n")
  expect_match(output, paste0("(?s)17%.*33%.*50%.*<recomputing>.*66%.*",
                              "<recomputing>.*83%.*<recomputing>.*99%.*",
                              "<assembling>.*100%"),
               perl = TRUE)
  expect_false(grepl("(?s)100%.*<recomputing>", output, perl = TRUE))
  expect_equal(nrow(result), 3L)
})

test_that("progress ends when no statistics are found", {
  output <- capture.output(suppressMessages(result <- statcheck("No tests.")))
  expect_match(paste(output, collapse = "\n"), "100%")
  expect_null(result)
  expect_output(suppressMessages(statcheck("No tests.", messages = FALSE)), NA)
})

test_that("the progress bar closes once even if recalculation fails", {
  close_count <- 0L
  make_bar <- utils::txtProgressBar
  local_mocked_bindings(txtProgressBar = function(...) {
    bar <- make_bar(...)
    close_bar <- bar$kill
    bar$kill <- function() {
      close_count <<- close_count + 1L
      close_bar()
    }
    bar
  }, .package = "utils")
  text <- "t(21) = 2.2, p < .05"

  invisible(capture.output(suppressMessages(statcheck(text))))
  expect_equal(close_count, 1L)

  local_mocked_bindings(process_stats = function(...) stop("Recalculation failed"))
  output <- capture.output(suppressMessages({
    expect_error(statcheck(text), "Recalculation failed")
  }))
  expect_equal(close_count, 2L)
  expect_false(any(grepl("100%", output)))
})
