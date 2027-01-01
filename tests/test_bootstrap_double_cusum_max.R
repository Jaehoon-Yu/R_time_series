source("R/draw_circular_blocks.R")
source("R/circular_block_indices.R")
source("R/resample_circular_blocks.R")
source("R/estimate_residual_scale.R")
source("R/cusum_panel.R")
source("R/double_cusum.R")
source("R/double_cusum_scan.R")
source("R/bootstrap_double_cusum_max.R")
source("R/bootstrap_double_cusum_maxima.R")
source("R/threshold_from_maxima.R")

# 두 구간에서 각각 평균을 뺀 자료임. 같은 난수로 시작하면 점수도 같아야 함.
residuals <- rbind(a = c(-1, 1, -1, 1), b = c(0, 0, -2, 2))
set.seed(1, kind = "Mersenne-Twister", sample.kind = "Rejection")
score <- bootstrap_double_cusum_max(residuals, prob = 0.5, trim = 1)
set.seed(1)
stopifnot(is.double(score), length(score) == 1L, is.null(names(score)),
          is.finite(score), score >= 0,
          identical(score, bootstrap_double_cusum_max(residuals, 0.5, trim = 1)))

# 같은 난수로 boot 1.3-32의 tsboot(sim = "geom", l = 2)에서 뽑힌 열은 3, 3, 4, 2임.
# a는 (-1, -1, 1, 1), b는 (-2, -2, 2, 0)이 됨. trim = 1이면 가운데만 나눔.
# 양쪽 평균 차이의 크기는 2와 3임. a는 MAD, b는 다시 뽑은 뒤의 표준편차가 더 큼.
a <- 2 / 1.4826
b <- 3 / sqrt(11 / 3)
# b가 더 크므로 한 행만 묶을 때는 b를 먼저 씀.
one_row <- sqrt(3 / 4) * (b - a / 3)
both_rows <- (a + b) / 2
stopifnot(abs(score - max(one_row, both_rows)) < 1e-12)

# 한 행이 전부 0이면 어떻게 다시 뽑아도 그 행의 변화가 없음.
flat <- matrix(0, nrow = 1, ncol = 4)
stopifnot(identical(bootstrap_double_cusum_max(flat, prob = 0.5), 0))

# 한 번씩 연달아 뽑은 점수와 세 번을 한꺼번에 요청한 결과가 같은지 확인함.
set.seed(1)
maxima <- bootstrap_double_cusum_maxima(residuals, prob = 0.5, B = 3, trim = 1)
set.seed(1)
separate <- replicate(3, bootstrap_double_cusum_max(residuals, 0.5, trim = 1))
stopifnot(identical(maxima, separate), identical(maxima[1], score),
          identical(threshold_from_maxima(maxima, q = 0.5), median(maxima)))

# 점수가 모두 같아도 뽑은 횟수만큼 남김.
stopifnot(identical(bootstrap_double_cusum_maxima(flat, 0.5, B = 3), numeric(3)))
for (bad in list(0, -1, 1.5, Inf, NA_real_, TRUE, c(1, 2), matrix(1), 2^31)) {
  result <- try(bootstrap_double_cusum_maxima(residuals, 0.5, B = bad), silent = TRUE)
  stopifnot(inherits(result, "try-error"))
}
cat("Single and repeated bootstrap maximum checks passed.\n")
