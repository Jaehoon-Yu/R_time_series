# 시작 번호와 묶음 길이를 받아 연속된 시간 번호를 이어 붙임.
# n 다음 번호는 1로 돌아감. 마지막 묶음은 size개를 채우는 만큼만 씀.
# hdbinseg 1.0.3 dcbs.thr의 연속 번호 구성 부분을 참고함.
# https://github.com/cran/hdbinseg/blob/1.0.3/R/dcbs.R#L315-L336
# 시작과 길이는 직접 넣음. 무작위로 뽑거나 모의 자료 전체를 만드는 함수는 아님.
# 길이 0은 거절함. 공개 코드의 rgeom 추출을 그대로 재현한 것은 아님.
# x[, indices, drop = FALSE]로 모든 시계열에 같은 번호를 적용할 수 있음.
circular_block_indices <- function(n, starts, block_lengths,
                                   size = sum(block_lengths)) {
  positive_integers <- function(x) {
    is.numeric(x) && !is.complex(x) && is.null(dim(x)) &&
      length(x) > 0L && all(is.finite(x)) &&
      all(x >= 1 & x <= .Machine$integer.max & x == floor(x))
  }
  if (!positive_integers(n) || length(n) != 1L ||
      !positive_integers(starts) || !positive_integers(block_lengths)) {
    stop("n, starts and block_lengths must contain positive finite integers.")
  }
  if (length(starts) != length(block_lengths) || any(starts > n)) {
    stop("Each block needs one start between 1 and n and one length.")
  }
  if (!positive_integers(size) || length(size) != 1L ||
      sum(block_lengths) < size) {
    stop("size must be a positive integer no larger than the total block length.")
  }

  # 더하는 도중 정수 범위를 넘지 않도록 실수로 계산함.
  n <- as.double(n)
  starts <- as.double(starts)
  indices <- integer(size)
  filled <- 0
  for (i in seq_along(starts)) {
    take <- min(block_lengths[i], size - filled)
    offsets <- seq_len(take) - 1
    positions <- filled + seq_len(take)
    indices[positions] <- as.integer((starts[i] - 1 + offsets) %% n + 1)
    filled <- filled + take
    if (filled == size) break
  }
  indices
}
