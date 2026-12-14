test_that("prototype dimensions are correct", {

  data(sim_likert7)

  # Small, balanced subset: 15 rows from each simulated group
  small <- sim_likert7[c(1:15, 101:115, 201:215), ]

  result <- fcmTFN(
    data = small,
    option = "B",
    k_values = 2:3,
    n_init = 1,
    seed = 123,
    verbose = FALSE
  )

  protos <- result$prototypes

  # One prototype per cluster
  expect_length(protos, result$best_k)

  # Each prototype: one row per variable, three columns (l, c, r)
  expect_true(all(sapply(protos, function(p) ncol(p) == 3)))
  expect_true(all(sapply(protos, function(p) nrow(p) == ncol(small))))

})
