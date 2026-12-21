library(tinytest)

ns <- asNamespace("sapid")
detect_spec_peaks <- get("detect_spec_peaks", envir = ns)
with_speaq_fallback <- get("with_speaq_fallback", envir = ns)

# Synthetic spectrum: Lorentzian peaks on noise, plus a flat spectrum
set.seed(1)
ppm <- seq(0, 10, length.out = 3000)
centers <- c(1.5, 3.2, 5.1, 7.4, 8.8)
spec <- stats::rnorm(length(ppm), 0, 50)
for (ctr in centers) {
  spec <- spec + 1e5 / (1 + ((ppm - ctr) / 0.005)^2)
}
X <- rbind(spec, rep(1, length(ppm)))

peaks <- detect_spec_peaks(X, baselineThresh = 1000, verbose = FALSE)
expect_equal(length(peaks), 2L)
expect_true(length(peaks[[1L]]) >= length(centers))
expect_false(is.unsorted(peaks[[1L]], strictly = TRUE))
expect_true(all(X[1L, peaks[[1L]]] > 1000))
for (ctr in centers) {
  expect_true(any(abs(ppm[peaks[[1L]]] - ctr) < 0.02))
}
expect_null(peaks[[2L]])

# Errors from MassSpecWavelet are skipped, as in speaq, leaving no peaks
expect_null(
  detect_spec_peaks(X[1L, , drop = FALSE], scales = 0, SNR.Th = 1)[[1L]]
)

# speaq available: the expression is evaluated untouched
expect_equal(with_speaq_fallback(42L, speaq_available = TRUE), 42L)

# speaq unavailable: AlpsNMR's speaq caller and the parallel backend are
# swapped while the expression runs, then restored
alps <- asNamespace("AlpsNMR")
original_caller <- get("callDetectSpecPeaks", envir = alps)
original_param <- BiocParallel::bpparam()
inside <- with_speaq_fallback(
  list(
    caller = get("callDetectSpecPeaks", envir = alps),
    param = BiocParallel::bpparam()
  ),
  speaq_available = FALSE
)
expect_false(identical(inside$caller, original_caller))
expect_true(inherits(inside$param, "SerialParam"))
expect_equal(
  inside$caller(X = X[1L, , drop = FALSE], baselineThresh = 1000),
  peaks[[1L]]
)
expect_identical(get("callDetectSpecPeaks", envir = alps), original_caller)
expect_identical(class(BiocParallel::bpparam()), class(original_param))

# Missing callDetectSpecPeaks in AlpsNMR namespace errors cleanly
expect_error(
  with_speaq_fallback(
    1L,
    speaq_available = FALSE,
    ns = new.env(parent = emptyenv())
  ),
  "callDetectSpecPeaks"
)
