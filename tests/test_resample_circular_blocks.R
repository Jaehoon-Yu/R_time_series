source("R/circular_block_indices.R")
source("R/resample_circular_blocks.R")

# 첫 세트의 같은 예제를 자료를 뽑는 함수에 연결함.
panel <- rbind(1:5, 10 * (1:5))
original <- panel
result <- resample_circular_blocks(panel, c(4, 2), c(4, 3), size = 6)
expected <- rbind(c(4, 5, 1, 2, 2, 3), c(40, 50, 10, 20, 20, 30))
stopifnot(identical(names(result), c("sampled", "indices")),
          identical(result$indices, c(4L, 5L, 1L, 2L, 2L, 3L)),
          identical(result$sampled, expected), identical(panel, original))

# 한 행 또는 한 열을 뽑아도 자료의 모양을 유지함.
one_row <- resample_circular_blocks(panel[1, , drop = FALSE],
                                    c(4, 2), c(4, 3), 6)
one_column <- resample_circular_blocks(panel, 4, 1)
stopifnot(identical(one_row$sampled, expected[1, , drop = FALSE]),
          identical(one_column$sampled, matrix(c(4, 40), ncol = 1)))

# 번호 함수를 쓰지 않고 실제 열 묶음을 붙여 전체 결과와 비교함.
# 같은 값의 정수 자료와 실수 자료에서 이름과 원자료도 유지되는지 확인함.
for (storage_type in c("double", "integer")) {
  named_panel <- panel
  storage.mode(named_panel) <- storage_type
  dimnames(named_panel) <- list(c("a", "b"), paste0("t", 1:5))
  named_original <- named_panel
  joined <- cbind(named_panel[, 4:5, drop = FALSE],
                  named_panel[, 1:2, drop = FALSE],
                  named_panel[, 2:4, drop = FALSE])
  full <- resample_circular_blocks(named_panel, c(4, 2), c(4, 3))
  trimmed <- resample_circular_blocks(named_panel, c(4, 2), c(4, 3), 6)
  stopifnot(identical(full$sampled, joined),
            identical(full$indices, c(4L, 5L, 1L, 2L, 2L, 3L, 4L)),
            identical(trimmed$sampled, joined[, 1:6, drop = FALSE]),
            identical(trimmed$indices, result$indices),
            identical(named_panel, named_original))
}

for (bad_x in list(1:5, as.data.frame(panel), matrix(numeric(0), 0, 5),
                   matrix(numeric(0), 2, 0), matrix(NA_real_), matrix(Inf),
                   matrix(TRUE), matrix("1"), matrix(1 + 1i))) {
  caught <- tryCatch({ resample_circular_blocks(bad_x, 1, 1); FALSE },
                     error = function(e) TRUE)
  stopifnot(caught)
}
# 시작 번호의 범위는 실제 자료의 열 개수로 판단함.
caught <- tryCatch({ resample_circular_blocks(panel, 6, 1); FALSE },
                   error = function(e) TRUE)
stopifnot(caught)
cat("All circular-block data tests passed.\n")
