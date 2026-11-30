test_that("compare_new() gives the units of the first dataset only", {
  expect_equal(compare_new(fx_cube$First, fx_cube$Second)$ID, "a")
  expect_equal(compare_new(fx_cube_key$First, fx_cube_key$Second)$stateID, "a")
  expect_message(out <- compare_new(fx_cube$First, fx_cube$First))
  expect_null(out)
  expect_error(compare_new(data.frame(aID = 1), data.frame(bID = 1)),
               "ID")
})

test_that("compare_diff() gives the cells that differ for the same unit", {
  out <- compare_diff(fx_cube$First, fx_cube$Second)
  expect_equal(rownames(out), "b") # "c" agrees where both have values
  expect_equal(unname(out["b", c("Begin", "Value")]), c("2002", "2"))
  expect_true(is.na(out["b", "End"]))
})

test_that("compare_diff() matches units by ID, not by row order", {
  second <- fx_cube$Second[c(3, 2, 1), ]
  expect_equal(compare_diff(fx_cube$First, second),
               compare_diff(fx_cube$First, fx_cube$Second))
})

test_that("compare_diff() leaves out units below the threshold", {
  # "b" differs in Begin and Value, and in the excluded Coder
  expect_equal(nrow(compare_diff(fx_cube$First, fx_cube$Second,
                                 diff_threshold = 2)), 0)
  expect_equal(nrow(compare_diff(fx_cube$First, fx_cube$Second,
                                 diff_threshold = 2, exclude = "Title")), 1)
})

test_that("compare_diff() finds a key of another name", {
  out <- compare_diff(fx_cube_key$First, fx_cube_key$Second)
  expect_equal(rownames(out), "b")
})

test_that("compare_diff() counts a missing value as no difference", {
  d1 <- data.frame(ID = c("a", "b"), V = c(1, 2), W = c("x", "y"))
  d2 <- data.frame(ID = c("a", "b"), V = c(NA, 2), W = c("x", "z"))
  out <- compare_diff(d1, d2)
  expect_equal(rownames(out), "b")
})

test_that("compare_diff() always shows the Title of a unit that differs", {
  d1 <- data.frame(ID = c("a", "b"), Title = c("A", "B"), V = c(1, 2))
  d2 <- data.frame(ID = c("a", "b"), Title = c("A", "B"), V = c(1, 3))
  out <- compare_diff(d1, d2)
  expect_equal(unname(out["b", "Title"]), "B")
  expect_equal(nrow(compare_diff(d1[1, ], d2[1, ])), 0)
})
