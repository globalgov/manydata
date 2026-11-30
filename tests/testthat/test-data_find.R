test_that("find_ID() takes the ID column, or else a column ending in ID", {
  expect_equal(find_ID(fx_cube$First), "ID")
  expect_equal(find_ID(fx_cube_key$First), "stateID")
  expect_error(find_ID(data.frame(x = 1)), "ID")
})

test_that("find_common_ID() finds the ID column that all data frames share", {
  expect_equal(find_common_ID(fx_cube$First, fx_cube$Second), "ID")
  expect_equal(find_common_ID(fx_cube_key$First, fx_cube_key$Second), "stateID")
  expect_equal(find_common_ID(data.frame(ID = 1, stateID = 1),
                              data.frame(stateID = 1, ID = 1)), "ID")
  expect_error(find_common_ID(data.frame(aID = 1), data.frame(bID = 1)),
               "ID")
  expect_error(find_common_ID(fx_cube$First))
})

test_that("find_year() keeps the year of the first date", {
  expect_equal(find_year(c("2001-01-01", "1999-05-05:1999-06-06")),
               c("2001", "1999"))
})

test_that("find_duplicates() gives the rows whose ID is repeated", {
  df <- data.frame(ID = c("a", "a", "b", NA, NA))
  expect_equal(find_duplicates(df)$ID, c("a", "a")) # missing IDs do not count
  expect_message(out <- find_duplicates(fx_cube$First))
  expect_null(out)
})

test_that("find_year() keeps a year that has no month or day", {
  expect_equal(find_year("2001"), "2001")
})
