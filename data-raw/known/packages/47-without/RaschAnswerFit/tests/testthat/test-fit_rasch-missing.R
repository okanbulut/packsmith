test_that("missing responses are omitted and empty rows and columns retain NA estimates", {
  # Each person observes four items and has 1, 2, or 3 correct answers.
  # Each item has six correct and six incorrect observed answers. Thus the
  # likelihood equations are solved by zero item difficulties and person
  # abilities log(1/3), 0, and log(3), whose mean is zero.
  x <- matrix(NA_real_, nrow = 25, ncol = 9,
              dimnames = list(paste0("p", 1:25), paste0("i", 1:9)))
  for (k in 1:3) {
    for (shift in 0:7) {
      person <- (k - 1) * 8 + shift + 1
      items <- ((shift + 0:3) %% 8) + 1
      x[person, items] <- as.numeric(0:3 < k)
    }
  }

  fit <- fit_rasch(x)
  expect_identical(as.character(fit$persons$person), rownames(x))
  expect_identical(as.character(fit$items$item), colnames(x))
  expect_true(is.na(fit$persons$ability[25]))
  expect_true(is.na(fit$items$difficulty[9]))
  expect_true(all(is.finite(fit$persons$ability[1:24])))
  expect_true(all(is.finite(fit$items$difficulty[1:8])))
  expect_lt(max(abs(fit$persons$ability[1:24] - rep(c(-log(3), 0, log(3)), each = 8))), 0.01)
  expect_lt(max(abs(fit$items$difficulty[1:8])), 0.01)
})

test_that("insufficient observed data produce an error", {
  expect_error(fit_rasch(matrix(NA_real_, nrow = 2, ncol = 2)))
  x <- matrix(NA_real_, nrow = 2, ncol = 2)
  x[1, 1] <- 1
  expect_error(fit_rasch(x))
})
