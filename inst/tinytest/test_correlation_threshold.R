library(tinytest)

# Which Kendall tau values pass plot_correlations()'s `min_corr` filter.
# Expected values are listed by hand (not re-derived from the transform):
# with the Greiner transform, min_corr = 0.95 corresponds to tau > 0.798.

ns <- asNamespace("sapid")
apply_greiner_idempotent <- get("apply_greiner_idempotent", envir = ns)
select_top_positive_correlations <- get(
  "select_top_positive_correlations",
  envir = ns
)

# One taste per tau value, so every row that passes `min_corr` is the top row
# of its own taste and appears in the output.
passing_taus <- function(taus, n_fractions, greiner_kendall, min_corr = 0.95) {
  corr <- data.frame(
    id_ion = seq_along(taus),
    id_taste = sprintf("T%02d", seq_along(taus)),
    fractions = paste(seq_len(n_fractions), collapse = " "),
    correlation = taus,
    p_adjusted = 0.01,
    method = "kendall",
    stringsAsFactors = FALSE
  )
  corr <- apply_greiner_idempotent(corr, greiner_kendall = greiner_kendall)
  corr$fractions.x <- corr$fractions
  res <- select_top_positive_correlations(
    corr,
    candidates = data.frame(
      feature_id = seq_along(taus),
      score_final = 0.9,
      stringsAsFactors = FALSE
    ),
    min_corr = min_corr,
    min_confidence = 0.45
  )
  sort(taus[as.integer(sub("T", "", unique(res$id_taste)))])
}

# 5-point window (10 pairs): tau = 1, 0.8, 0.6, ... for 0, 1, 2, ... discordant
taus_5 <- c(1, 0.8, 0.6, 0.4)
expect_identical(
  passing_taus(taus_5, 5L, greiner_kendall = TRUE),
  c(0.8, 1)
)
expect_identical(
  passing_taus(taus_5, 5L, greiner_kendall = FALSE),
  1
)

# 9-point window (36 pairs): 0, 1, ..., 4 discordant pairs
taus_9 <- 1 - 2 * (0:4) / 36
expect_identical(
  passing_taus(taus_9, 9L, greiner_kendall = TRUE),
  sort(taus_9[1:4])
)
expect_identical(
  passing_taus(taus_9, 9L, greiner_kendall = FALSE),
  1
)

# Rows already transformed upstream are not transformed again
pre <- data.frame(
  correlation = 0.9,
  method = "kendall_greiner",
  stringsAsFactors = FALSE
)
expect_identical(
  apply_greiner_idempotent(pre, greiner_kendall = TRUE)$correlation,
  0.9
)
