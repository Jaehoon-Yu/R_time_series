# 모의 자료마다 구한 최대 Double CUSUM 점수를 하나씩 넣음.
# hdbinseg 1.0.3 dcbs.thr의 마지막 quantile(ns, 1 - q) 계산을 따름.
# https://github.com/cran/hdbinseg/blob/1.0.3/R/dcbs.R#L308-L348
# q는 큰 쪽에 남길 비율임. q = 0.01이면 99% 위치의 값을 고름.
# q만으로 실제로 변화를 잘못 고르는 비율이 정해지는 것은 아님.
# R 기본 방식(type = 7)으로 두 점수 사이의 값도 구할 수 있음.
# 이름 없는 기준값 하나를 돌려줌. 기준값과 같은 점수는 변화로 고르지 않음.
# 모의 자료를 만들거나 최대 점수를 계산하는 함수는 아님.
# 점수는 관측 자료와 같은 크기 조정과 후보 탐색 규칙으로 계산해야 함.
threshold_from_maxima <- function(bootstrap_maxima, q = 0.01) {
  if (!is.numeric(bootstrap_maxima) || is.complex(bootstrap_maxima) ||
      !is.null(dim(bootstrap_maxima)) || length(bootstrap_maxima) < 1L ||
      any(!is.finite(bootstrap_maxima)) || any(bootstrap_maxima < 0)) {
    stop("bootstrap_maxima must be a nonempty vector of finite non-negative real scores.")
  }
  if (!is.numeric(q) || is.complex(q) || !is.null(dim(q)) ||
      length(q) != 1L || !is.finite(q) || q < 0 || q > 1) {
    stop("q must be one finite real number between 0 and 1.")
  }
  stats::quantile(as.double(bootstrap_maxima), probs = 1 - as.double(q),
                  type = 7, names = FALSE)
}
