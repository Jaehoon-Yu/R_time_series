source("R/circular_block_indices.R")
source("R/resample_circular_blocks.R")
source("R/draw_circular_blocks.R")

# 매번 새로 시작하면 길이가 모두 1임. 시작 번호는 다시 뽑을 수 있음.
set.seed(7)
single <- draw_circular_blocks(1, prob = 1, size = 3)
stopifnot(identical(single$starts, rep(1L, 3)),
          identical(single$block_lengths, rep(1L, 3)))

# 아주 긴 묶음도 요청한 열 수까지만 사용함. size를 빼면 원래 길이를 씀.
set.seed(1)
long <- draw_circular_blocks(5, prob = 1e-320)
stopifnot(identical(long$block_lengths, 5L))

panel <- rbind(a = 1:5, b = 10L * (1:5))
has_boot <- requireNamespace("boot", quietly = TRUE)
if (!has_boot) message("Skipping reference comparison because boot is unavailable.")
for (seed in c(1, 4)) {
  set.seed(seed)
  blocks <- draw_circular_blocks(ncol(panel), prob = 0.5, size = 8)
  result <- resample_circular_blocks(panel, blocks$starts, blocks$block_lengths)
  stopifnot(all(blocks$block_lengths >= 1L), sum(blocks$block_lengths) == 8L,
            identical(result$sampled[2, ], 10L * result$sampled[1, ]))

  # boot 1.3-32에서 첫 예제는 끝을 넘어가고 둘째는 마지막 묶음이 잘림.
  # prob가 0.5이면 자르기 전 평균 길이는 2임. 같은 난수로 두 행을 통째로 비교함.
  if (has_boot) {
    set.seed(seed)
    ref <- boot::tsboot(t(panel), statistic = as.vector, R = 1, l = 2,
                        sim = "geom", n.sim = 8, orig.t = FALSE, parallel = "no")
    stopifnot(identical(as.numeric(t(result$sampled)), as.numeric(ref$t[1, ])))
  }
}

for (bad in list(0, -1, 1.1, Inf, NA_real_, TRUE, c(0.3, 0.5), matrix(1))) {
  stopifnot(inherits(try(draw_circular_blocks(5, bad), silent = TRUE), "try-error"))
}
for (bad in list(0, 1.5, NA_real_, 2^31, c(1, 2))) {
  stopifnot(inherits(try(draw_circular_blocks(bad, 0.5), silent = TRUE), "try-error"),
            inherits(try(draw_circular_blocks(5, 0.5, bad), silent = TRUE), "try-error"))
}
cat("All random circular-block tests passed.\n")
