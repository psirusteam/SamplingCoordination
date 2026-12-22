# Share of sub-panels in common between consecutive periods
consecutive_overlap <- function(panels) {
  common <- utils_create_common_elements_matrix(panels)
  i <- seq_len(nrow(common) - 1)
  common[cbind(i, i + 1)] / ncol(panels)
}

test_that("4-0-0 keeps 75% overlap between consecutive periods", {
  panels <- rotating_panels(A = 4, B = 0, C = 0, period = 18)
  expect_equal(dim(panels), c(18, 4))
  expect_equal(consecutive_overlap(panels), rep(0.75, 17))
})

test_that("5-0-0 keeps 80% overlap between consecutive periods", {
  panels <- rotating_panels(A = 5, B = 0, C = 0, period = 18)
  expect_equal(dim(panels), c(18, 5))
  expect_equal(consecutive_overlap(panels), rep(0.8, 17))
})

test_that("rotating_panels() labels columns from value_initial", {
  panels <- rotating_panels(A = 4, B = 0, C = 0, period = 3, value_initial = "E")
  expect_named(panels, c("E", "F", "G", "H"))
  expect_equal(panels[1, "E"], "E1")
})

test_that("2-2-2 satisfies all its overlap properties", {
  panels <- rotating_panel_222(40)
  expect_equal(dim(panels), c(40, 4))
  expect_equal(utils_test_contiguous_222(panels)$globalTest, 100)
})
