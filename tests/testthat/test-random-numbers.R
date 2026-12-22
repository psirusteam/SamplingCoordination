test_that("generate_random() is reproducible and returns numbers in (0, 1)", {
  x <- generate_random(N = 50, seed = 123)
  expect_identical(x, generate_random(N = 50, seed = 123))
  expect_true(all(x$Xi_Perman > 0 & x$Xi_Perman < 1))
  expect_true(all(x$Xi_Coloc > 0 & x$Xi_Coloc < 1))
  expect_equal(rank(x$Xi_Coloc), rank(x$Xi_Perman))
})

test_that("generate_random_frame() computes Pareto scores within strata", {
  frame <- data.frame(
    psu       = paste0("PSU", 1:20),
    strata    = rep(c("A", "B"), each = 10),
    dwellings = seq(50, 145, by = 5)
  )
  xi <- (1:20) / 21
  out <- generate_random_frame(
    data = frame, id_psu = psu, method = "Pareto", size_var = dwellings,
    n_sample = 3, strata = strata, permanent_random = xi
  )
  expect_equal(out$Xi_Perman, xi)
  expect_equal(as.numeric(tapply(out$pi_i, out$strata, sum)), c(3, 3),
               tolerance = 1e-4)
  expect_equal(out$Xi_Pareto,
               (xi / (1 - xi)) / (out$pi_i / (1 - out$pi_i)))
})
