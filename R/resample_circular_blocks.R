# 행마다 하나의 시계열, 열마다 같은 시점의 값이 들어 있는 자료를 받음.
# 자료의 열 개수에서 n을 구하므로 따로 길이를 맞춰 넣지 않아도 됨.
# hdbinseg의 같은 시간 번호를 여러 행에 적용하는 부분을 참고함.
# https://github.com/cran/hdbinseg/blob/1.0.3/R/dcbs.R#L315-L331
# 시작과 길이는 직접 넣음. 무작위로 자료를 만드는 전체 과정은 아님.
# sampled는 뽑은 자료, indices는 원자료에서 가져온 열 번호임.
resample_circular_blocks <- function(x, starts, block_lengths,
                                     size = sum(block_lengths)) {
  if (!is.matrix(x) || !(is.double(x) || is.integer(x)) ||
      nrow(x) < 1L || ncol(x) < 1L || any(!is.finite(x))) {
    stop("x must be a nonempty finite numeric matrix.")
  }
  indices <- circular_block_indices(ncol(x), starts, block_lengths, size)
  # drop = FALSE는 한 행이나 한 열만 남아도 행렬 모양을 유지함.
  list(sampled = x[, indices, drop = FALSE], indices = indices)
}
