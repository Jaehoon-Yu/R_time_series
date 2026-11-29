# 임시 후보 찾기, 구간 평균 빼기, 행별 크기 계산을 한 번에 이어서 함.
# hdbinseg 1.0.3의 clean.cp와 dcbs.alg(temporal = FALSE) 순서를 따름.
# https://github.com/cran/hdbinseg/blob/1.0.3/R/code.R#L42-L57
# https://github.com/cran/hdbinseg/blob/1.0.3/R/dcbs.R#L62-L69
# height와 trim은 기존 나무 함수에 그대로 전달함. 높이는 직접 정함.
# initial_tree는 임시 후보, residuals는 구간 평균을 뺀 값, scale은 행별 크기임.
# scale은 표준편차, MAD, 0.01 중 큰 값이며 행 순서대로 돌려줌.
# 이후 CUSUM에는 원자료 x와 scale을 넣음. residuals로 원자료를 바꾸지 않음.
# 실제 변화 판정, 기준값 자동 선택, 시간상 이웃한 값들의 관계 보정은 하지 않음.
prepare_double_cusum <- function(x, height, trim = 0L) {
  initial_tree <- double_cusum_tree(x, height = height, trim = trim)
  residuals <- center_by_segments(x, change_points = initial_tree$change_points)
  scale <- estimate_residual_scale(residuals)
  list(initial_tree = initial_tree, residuals = residuals, scale = scale)
}
