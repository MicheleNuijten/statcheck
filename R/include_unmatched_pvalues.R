include_unmatched_pvalues <- function(results, pvalues, test_locations) {
  class(results) <- "data.frame"
  if (!nrow(pvalues)) {
    return(results)
  }

  # The text index distinguishes documents that have the same source name.
  test_ids <- paste(test_locations$text_index, test_locations$p_start)
  p_ids <- paste(pvalues$text_index, pvalues$p_start)
  unmatched <- pvalues[!p_ids %in% test_ids, , drop = FALSE]
  if (!nrow(unmatched)) {
    return(results)
  }

  if (!ncol(results)) {
    results <- data.frame(
      source = character(), test_type = character(),
      df1 = numeric(), df2 = numeric(), test_comp = character(),
      test_value = numeric(), p_comp = character(), reported_p = numeric(),
      computed_p = numeric(), raw = character(), error = logical(),
      decision_error = logical(), one_tailed_in_txt = logical(),
      apa_factor = numeric(), stringsAsFactors = FALSE
    )
  }

  standalone <- results[rep(NA_integer_, nrow(unmatched)), , drop = FALSE]
  standalone$source <- as.character(unmatched$Source)
  standalone$p_comp <- unmatched$p_comp
  standalone$reported_p <- unmatched$p_value
  standalone$raw <- unmatched$p_raw

  combined <- rbind(results, standalone)
  combined <- combined[order(
    c(test_locations$text_index, unmatched$text_index),
    c(test_locations$p_start, unmatched$p_start)
  ), , drop = FALSE]
  rownames(combined) <- NULL
  combined
}
