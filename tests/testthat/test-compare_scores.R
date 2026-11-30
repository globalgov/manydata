# Values worked out by hand on fx_cube$First (see helper-fixtures.R)
first <- fx_cube$First

test_that("the size scores count observations and variables", {
  expect_equal(score_obs_no(first), 3)
  expect_equal(score_var_no(first), 6) # all but the ID
  expect_equal(score_var_info(first), 7) # all
})

test_that("score_completeness() gives the share of cells that are not missing", {
  # 18 cells outside the ID; End, Category, and Comments miss one each
  expect_message(out <- score_completeness(first), "End")
  expect_equal(out, 1 - 3 / 18)
})

test_that("score_date_consistency() gives the share of End dates on or before Begin", {
  # "2002" resolves to the end of 2002 for Begin, the same day as End
  expect_message(capture.output(out <- score_date_consistency(first)))
  expect_equal(out, 1 / 3)
  expect_error(score_date_consistency(first[, c("ID", "End")]), "Begin")
  expect_error(score_date_consistency(first[, c("ID", "Begin")]), "End")
  expect_message(score_date_consistency(first[1, ]))
})

test_that("score_date_scope() gives the days from the first Begin to the last End", {
  expect_message(out <- score_date_scope(first), "2001-01-01.*2002-12-31")
  expect_equal(as.numeric(out), 729)
})

test_that("score_obs_info() gives the share of duplicated IDs", {
  expect_equal(suppressMessages(score_obs_info(first)), 0)
  dup <- rbind(first, first[1, ])
  expect_message(capture.output(out <- score_obs_info(dup)))
  expect_equal(out, 2 / 4)
})

test_that("score_coding() and score_comments() count coders and comments", {
  expect_equal(suppressMessages(score_coding(first)), 4 / 3)
  expect_message(out <- score_coding(first[, "ID"]), "Coder")
  expect_equal(out, 0)
  expect_equal(suppressMessages(score_comments(first)), 1 / 3) # "" is no comment
  expect_message(score_comments(first[, "ID"]), "Comments")
})

test_that("score_dataset() multiplies size by completeness", {
  expect_equal(suppressMessages(score_dataset(first)), 3 * 6 * (1 - 3 / 18))
  expect_error(score_var_info(first[, 0]))
})

test_that("score messages name only what they find", {
  expect_message(score_completeness(fx_cube$Second), "Coder")
  msg <- tryCatch(score_completeness(fx_cube$Second), message = conditionMessage)
  expect_no_match(msg, "Value")
  expect_message(score_obs_info(first))
  df <- data.frame(ID = 1:3, Comments = c("x", "", "y"))
  expect_equal(suppressMessages(score_comments(df)), 2 / 3)
})
