test_that("redistribution functions split units as evenly as possible", {
  for (x in list(redistribution_PSU(53, 10), redistribution_PSU_sample(53, 10))) {
    expect_equal(x[["Num_large_panels"]], 3)
    expect_equal(x[["Num_normal_panels"]], 7)
    expect_equal(
      x[["Num_large_panels"]] * x[["Num_PSU_large_panels"]] +
        x[["Num_normal_panels"]] * x[["Num_PSU_normal_panels"]],
      53
    )
  }
})
