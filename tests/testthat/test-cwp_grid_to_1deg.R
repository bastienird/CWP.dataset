test_that("a 5 degree square gives its 25 1 degree squares", {
  squares <- cwp_grid_to_1deg("6205170")
  expect_equal(names(squares), c("code_5deg", "code_1deg"))
  expect_equal(nrow(squares), 25)
  expect_true(all(squares$code_5deg == "6205170"))
  expect_equal(
    squares$code_1deg[c(1, 2, 6, 25)],
    c("5205170", "5205171", "5206170", "5209174")
  )
  expect_equal(anyDuplicated(squares$code_1deg), 0L)
})

test_that("it is the opposite of cwp_grid_to_5deg() in every quadrant", {
  codes <- c("6100000", "6205170", "6320150", "6485175")
  squares <- cwp_grid_to_1deg(codes)
  expect_equal(nrow(squares), 100)
  expect_equal(cwp_grid_to_5deg(squares$code_1deg), squares$code_5deg)
})

test_that("each distinct code is listed once, numeric codes included", {
  squares <- cwp_grid_to_1deg(c("6100000", "6100000", 6230150))
  expect_equal(nrow(squares), 50)
  expect_equal(unique(squares$code_5deg), c("6100000", "6230150"))
})

test_that("other codes are an error", {
  bad <- c(
    "5100000", "IOTC_WEST", "6122000", "6500000", "6190000", "61000001", NA
  )
  for (code in bad) {
    expect_error(cwp_grid_to_1deg(code), "Not CWP 5 degree square codes")
  }
})

test_that("no code gives no row", {
  squares <- cwp_grid_to_1deg(character(0))
  expect_equal(nrow(squares), 0)
  expect_equal(names(squares), c("code_5deg", "code_1deg"))
})
