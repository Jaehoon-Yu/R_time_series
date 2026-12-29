# n은 원자료의 열 수, size는 뽑을 열 수임.
# prob는 다음 칸에서 새 묶음을 시작할 확률임. 클수록 묶음이 짧아짐.
# boot 1.3-32의 tsboot(sim = "geom")처럼 길이를 먼저 뽑음.
# https://github.com/cran/boot/blob/1.3-32/R/bootfuns.q#L3097-L3111
# hdbinseg 1.0.3은 rgeom 값을 그대로 쓰지만 여기서는 최소 한 칸을 뽑음.
# https://github.com/cran/hdbinseg/blob/1.0.3/R/dcbs.R#L324-L331
draw_circular_blocks <- function(n, prob, size = n) {
  is_number <- function(x) {
    is.numeric(x) && !is.complex(x) && is.null(dim(x)) &&
      length(x) == 1L && is.finite(x)
  }
  is_count <- function(x) {
    is_number(x) && x >= 1 && x <= .Machine$integer.max && x == floor(x)
  }
  if (!is_count(n) || !is_count(size)) {
    stop("n and size must be positive integers.")
  }
  if (!is_number(prob) || prob <= 0 || prob > 1) {
    stop("prob must be greater than 0 and at most 1.")
  }

  # 가장 짧은 묶음은 한 칸이므로 묶음은 최대 size개임.
  block_lengths <- integer(size)
  remaining <- as.integer(size)
  k <- 0L
  while (remaining > 0L) {
    # rgeom은 0부터 시작함. 마지막 묶음은 남은 칸만큼만 씀.
    if (prob < .Machine$double.eps) {
      # 확률이 아주 작으면 rgeom이 NA를 줄 수 있어 같은 분포에서 직접 길이를 찾음.
      length_draw <- 1 + stats::qgeom(stats::runif(1L), prob)
    } else {
      length_draw <- 1 + stats::rgeom(1L, prob)
    }
    k <- k + 1L
    block_lengths[k] <- as.integer(min(length_draw, remaining))
    remaining <- remaining - block_lengths[k]
  }
  # 같은 시작 번호를 여러 번 뽑을 수 있음.
  starts <- sample.int(n, k, replace = TRUE)
  list(starts = starts, block_lengths = block_lengths[seq_len(k)])
}
