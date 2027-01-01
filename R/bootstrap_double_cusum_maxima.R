# hdbinseg 1.0.3의 dcbs.thr처럼 자료를 B번 다시 뽑아 최대 점수를 하나씩 모음.
# https://github.com/cran/hdbinseg/blob/1.0.3/R/dcbs.R#L308-L347
# residuals는 구간별 평균을 뺀 자료임. prob와 trim은 매번 같은 값을 씀.
# 같은 결과를 다시 보려면 이 함수를 부르기 전에 set.seed를 한 번만 씀.
bootstrap_double_cusum_maxima <- function(residuals, prob, B, trim = 0L) {
  if (!is.numeric(B) || is.complex(B) || !is.null(dim(B)) || length(B) != 1L ||
      !is.finite(B) || B < 1 || B > .Machine$integer.max || B != floor(B)) {
    stop("B must be one positive integer.")
  }

  # 점수 B개를 담을 자리를 만들고 뽑은 순서대로 채움.
  maxima <- numeric(B)
  for (i in seq_len(B)) {
    maxima[i] <- bootstrap_double_cusum_max(residuals, prob, trim = trim)
  }
  # 같은 점수도 나온 횟수만큼 남겨서 threshold_from_maxima에 넘길 수 있음.
  maxima
}
