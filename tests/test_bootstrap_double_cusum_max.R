source("R/draw_circular_blocks.R")
source("R/circular_block_indices.R")
source("R/resample_circular_blocks.R")
source("R/estimate_residual_scale.R")
source("R/cusum_panel.R")
source("R/double_cusum.R")
source("R/double_cusum_scan.R")
source("R/bootstrap_double_cusum_max.R")

# 두 구간에서 각각 평균을 뺀 자료임. 같은 난수로 시작하면 점수도 같아야 함.
residuals <- rbind(a = c(-1, 1, -1, 1), b = c(0, 0, -2, 2))
set.seed(1)
score <- bootstrap_double_cusum_max(residuals, prob = 0.5, trim = 1)
set.seed(1)
stopifnot(is.double(score), length(score) == 1L, is.null(names(score)),
          is.finite(score), score >= 0,
          identical(score, bootstrap_double_cusum_max(residuals, 0.5, trim = 1)))

# 한 행이 전부 0이면 어떻게 다시 뽑아도 그 행의 변화가 없음.
flat <- matrix(0, nrow = 1, ncol = 4)
stopifnot(identical(bootstrap_double_cusum_max(flat, prob = 0.5), 0))
cat("Single bootstrap maximum checks passed.\n")
