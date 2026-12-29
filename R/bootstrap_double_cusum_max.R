# 구간별 평균을 뺀 자료(prepare_double_cusum의 residuals)를 넣음.
# hdbinseg 1.0.3의 dcbs.thr에서 한 번 뽑아 최대 점수를 구하는 순서를 참고함.
# https://github.com/cran/hdbinseg/blob/1.0.3/R/dcbs.R#L324-L343
# prob는 다음 칸에서 새 묶음을 시작할 확률임. 원래 열 수만큼 뽑음.
# 기존 함수대로 묶음은 한 칸 이상, 행별 크기는 0.01 이상으로 둠.
# trim으로 양끝을 제외한 모든 후보를 살펴봄. 기준값을 정하는 단계는 별도임.
bootstrap_double_cusum_max <- function(residuals, prob, trim = 0L) {
  # 잘못된 입력으로 무작위 추출을 시작하지 않도록 미리 확인함.
  if (!is.matrix(residuals) || !(is.double(residuals) || is.integer(residuals)) ||
      nrow(residuals) < 1L || ncol(residuals) < 2L || any(!is.finite(residuals))) {
    stop("residuals must be a finite numeric matrix with at least two columns.")
  }
  if (!(is.double(trim) || is.integer(trim)) || !is.null(dim(trim)) ||
      length(trim) != 1L || !is.finite(trim) || trim < 0 || trim != floor(trim) ||
      trim > floor((ncol(residuals) - 2L) / 2)) {
    stop("trim must be a non-negative integer leaving at least one split.")
  }

  # 한 번 뽑은 묶음을 모든 행에 함께 적용함.
  blocks <- draw_circular_blocks(ncol(residuals), prob)
  sample_data <- resample_circular_blocks(residuals, blocks$starts,
                                          blocks$block_lengths)$sampled
  # 같은 열이 여러 번 뽑힐 수 있으므로 행별 크기도 다시 구함.
  scale <- estimate_residual_scale(sample_data)
  double_cusum_scan(sample_data, scale = scale, trim = trim)$statistic
}
