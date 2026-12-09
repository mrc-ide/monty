test_that("can used assert_named_with", {
  x <- list(a = 1, b = 2, c = 3)
  nms <- names(x)
  expect_no_error(assert_named_with(x, nms))
  expect_no_error(assert_named_with(unname(x), nms, required = FALSE))
  expect_error(
    assert_named_with(unname(x), nms, required = TRUE),
    "Unexpected names for")
  expect_error(
    assert_named_with(x, toupper(nms), required = TRUE),
    "Unexpected names for")
  
  row_nms <- letters[1:5]
  y <- array(0, c(5, 1), dimnames = list(row_nms, NULL))
  expect_no_error(assert_named_with(y, row_nms, type = "row names"))
  expect_no_error(assert_named_with(unname(y), row_nms, type = "row names",
                                    required = FALSE))
  expect_error(
    assert_named_with(unname(y), row_nms, type = "row names", required = TRUE),
    "Unexpected row names for")
  expect_error(
    assert_named_with(y, toupper(row_nms), type = "row names", required = TRUE),
    "Unexpected row names for")
})
