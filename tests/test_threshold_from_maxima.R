source("R/threshold_from_maxima.R")
source("R/cusum_panel.R")
source("R/double_cusum.R")
source("R/double_cusum_scan.R")
source("R/double_cusum_decision.R")

# Illustrative maxima, not generated bootstrap samples.
# Sort to 1,2,4,8. At probability .75, rank = 1 + 3*.75 = 3.25.
# Interpolate a quarter of the way from 4 to 8: threshold = 5.
maxima <- c(a = 8, b = 1, c = 4, d = 2)
original <- maxima
stopifnot(identical(threshold_from_maxima(maxima, q = 0.25), 5),
          identical(threshold_from_maxima(maxima, q = 0), 8),
          identical(threshold_from_maxima(maxima, q = 1), 1),
          identical(threshold_from_maxima(c(0, 0, 0)), 0),
          identical(threshold_from_maxima(2L), 2),
          identical(maxima, original))

# R의 분위수 함수를 쓰지 않고 정렬한 두 값 사이에서 직접 계산함.
# type 7: https://stat.ethz.ch/R-manual/R-devel/library/stats/html/quantile.html
reference_threshold <- function(values, q) {
  ordered <- sort(as.double(values))
  position <- 1 + (length(ordered) - 1) * (1 - q)
  lower <- floor(position)
  upper <- ceiling(position)
  fraction <- position - lower
  (1 - fraction) * ordered[lower] + fraction * ordered[upper]
}
# 기존 손계산과 양끝, 값 한 개로 비교 계산 자체를 먼저 확인함.
stopifnot(reference_threshold(maxima, 0.25) == 5,
          reference_threshold(maxima, 0) == 8,
          reference_threshold(maxima, 1) == 1,
          reference_threshold(2, 0.01) == 2)

# 정렬하면 0,2,2,7,11임. 중복된 2도 각각 하나의 점수로 남겨야 함.
# 위치 2.5에서는 2, 위치 3.5에서는 (2+7)/2 = 4.5가 나옴.
# 기본 q=.01의 위치는 4.96이므로 7 + .96*(11-7) = 10.84임.
tied <- c(11, 0, 2, 2, 7)
original_tied <- tied
tail_fractions <- c(0.625, 0.375, 0.01)
hand_values <- c(2, 4.5, 10.84)
for (i in seq_along(tail_fractions)) {
  reference <- reference_threshold(tied, tail_fractions[i])
  actual <- threshold_from_maxima(tied, q = tail_fractions[i])
  stopifnot(isTRUE(all.equal(reference, hand_values[i], tolerance = 1e-12)),
            isTRUE(all.equal(actual, reference, tolerance = 1e-12)))

  # 모의 자료별 최대 점수의 나열 순서만 바꿈. 시계열의 시간 순서는 아님.
  for (reordered in list(rev(tied), tied[c(2, 5, 1, 3, 4)])) {
    stopifnot(isTRUE(all.equal(
      threshold_from_maxima(reordered, q = tail_fractions[i]),
      reference, tolerance = 1e-12)))
  }
  # 최대 점수의 단위를 함께 바꾸면 기준값도 같은 배수로 바뀌어야 함.
  for (multiplier in c(0.5, 3)) {
    stopifnot(isTRUE(all.equal(
      threshold_from_maxima(multiplier * tied, q = tail_fractions[i]),
      multiplier * reference, tolerance = 1e-12)))
  }
}
stopifnot(identical(tied, original_tied),
          isTRUE(all.equal(threshold_from_maxima(tied), hand_values[3],
                          tolerance = 1e-12)))

# The scalar can be passed to the existing decision function after scaling.
# A score equal to the selected threshold must still be rejected.
panel <- rbind(c(0, 0, 4, 4), c(0, 0, 4, 4))
decision_maxima <- c(0.5, 1, 1.5, 2)
cutoff <- threshold_from_maxima(decision_maxima, q = 0.5)
accepted <- double_cusum_decision(panel, cutoff, scale = c(2, 2))
equal <- double_cusum_decision(panel,
  threshold_from_maxima(decision_maxima, q = 0), scale = c(2, 2))
stopifnot(cutoff == 1.25, accepted$statistic == 2,
          isTRUE(accepted$exceeds_threshold), accepted$split == 2L,
          identical(equal$exceeds_threshold, FALSE), is.na(equal$split))

# scale을 고정해 점수와 기준값의 단위를 함께 바꿈. scale 재추정 검사는 아님.
for (multiplier in c(0.5, 3)) {
  scaled <- double_cusum_decision(multiplier * panel,
    threshold_from_maxima(multiplier * decision_maxima, q = 0.5),
    scale = c(2, 2))
  scaled_equal <- double_cusum_decision(multiplier * panel,
    threshold_from_maxima(multiplier * decision_maxima, q = 0),
    scale = c(2, 2))
  stopifnot(scaled$statistic == multiplier * accepted$statistic,
            scaled$threshold == multiplier * accepted$threshold,
            identical(scaled$exceeds_threshold, accepted$exceeds_threshold),
            identical(scaled$split, accepted$split),
            identical(scaled$m, accepted$m),
            scaled_equal$statistic == scaled_equal$threshold,
            identical(scaled_equal$exceeds_threshold, FALSE),
            is.na(scaled_equal$split), is.na(scaled_equal$m))
}

# A matrix of all split scores is not one maximum per replicate.
for (bad in list(numeric(0), NULL, -1, c(1, NA), Inf, NaN, TRUE,
                 "2", 1 + 0i, matrix(1:4, 2), list(1, 2))) {
  caught <- tryCatch({ threshold_from_maxima(bad); FALSE },
                     error = function(e) TRUE)
  stopifnot(caught)
}
for (bad in list(numeric(0), NULL, -0.1, 1.1, NA, Inf, NaN,
                 TRUE, "0.01", 0.1 + 0i, c(0.1, 0.2), matrix(0.1))) {
  caught <- tryCatch({ threshold_from_maxima(maxima, bad); FALSE },
                     error = function(e) TRUE)
  stopifnot(caught)
}
cat("All threshold-from-maxima tests passed, including independent interpolation.\n")
