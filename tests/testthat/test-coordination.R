test_that("SI_coord() minimizes or maximizes the overlap", {
  negative <- SI_coord("negative", Q = 2, N = 100, vctr_n = c(20, 20), seed = 1)
  positive <- SI_coord("positive", Q = 2, N = 100, vctr_n = c(20, 20), seed = 1)
  expect_equal(c(sum(negative$s1), sum(negative$s2)), c(20, 20))
  expect_equal(sum(negative$s1 * negative$s2), 0)
  expect_equal(sum(positive$s1 * positive$s2), 20)
})

coord_frame <- data.frame(
  psu     = paste0("PSU", 1:20),
  stratum = rep(c("A", "B"), each = 10),
  xi      = rep((1:10) / 11, 2),
  prev    = rep(c(1, 1, 1, 1, 0, 0, 0, 0, 0, 0), 2)
)

test_that("select_coordinated_PSUs() controls the overlap by stratum", {
  select <- function(type) {
    select_coordinated_PSUs(
      frame = coord_frame, n = c(A = 4, B = 3), prev_columns = "prev",
      order_column = "xi", type = type, stratum_column = "stratum"
    )$verification
  }
  negative <- select("negative")
  positive <- select("positive")
  expect_equal(negative$n_selected, c(4, 3))
  expect_equal(negative$overlap_prev, c(0, 0))
  expect_equal(positive$n_selected, c(4, 3))
  expect_equal(positive$overlap_prev, c(4, 3))
})

test_that("select_coordinated_PSUs() reports a shortfall with rule = 'strict'", {
  expect_warning(
    res <- select_coordinated_PSUs(
      frame = coord_frame, n = c(A = 8, B = 3), prev_columns = "prev",
      order_column = "xi", rule = "strict", stratum_column = "stratum"
    ),
    "without enough eligible PSUs"
  )
  expect_equal(res$verification$shortfall, c(2, 0))
  expect_equal(res$verification$status, c("SHORTFALL", "OK"))
})

test_that("overlap_sample() keeps the target share of the previous sample", {
  res <- suppressMessages(overlap_sample(
    psu_frame = coord_frame, strata = stratum, id_psu = psu,
    n_h = data.frame(stratum = c("A", "B"), n_h = c(4, 4)),
    overlap = 0.75, prev_sample = prev, sort_var = xi
  ))
  expect_equal(res$psu, coord_frame$psu)
  expect_equal(as.numeric(tapply(res$in_sample, res$stratum, sum)), c(4, 4))
  expect_equal(sum(res$type == "retained", na.rm = TRUE), 6)
  expect_equal(sum(res$type == "new", na.rm = TRUE), 2)
})
