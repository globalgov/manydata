# Test for compare_ family of functions

test_that("plot for compare_categories returns the correct output format", {
  db <- plot(compare_categories(datacube = emperors, key = "ID"))
  expect_true(inherits(db, c("ggplot", "ggplot2::ggplot")))
  expect_named(db, names(ggplot2::ggplot()))
})

test_that("compare_categories() returns the correct output format", {
  db <- compare_categories(datacube = emperors, key = "ID")
  db1 <- compare_categories(datacube = emperors, key = "ID", variable = "Begin")
  db2 <- compare_categories(datacube = emperors, key = "ID",
                            variable = c("Begin", "End"), category = "conflict")
  expect_true(inherits(db, "compare_categories"))
  expect_true(inherits(db1, "compare_categories"))
  expect_true(inherits(db2, "compare_categories"))
  expect_s3_class(db, "tbl")
  expect_s3_class(db1, "tbl")
  expect_s3_class(db2, "tbl")
  expect_length(db, 35)
  expect_length(db1, 5)
  expect_length(db2, 9)
  expect_equal(nrow(db), nrow(db1))
  expect_named(db1, c("ID", "Wikipedia$Begin", "UNRV$Begin",
                      "Britannica$Begin", "Begin (3)"))
  expect_true(db2[1,5] == db2[10,5])
})

test_that("compare_dimensions() returns the correct output format", {
  db <- compare_dimensions(emperors)
  expect_type(db, "list")
  expect_length(db, 5)
  expect_s3_class(db, "tbl_df")
  expect_equal(db$Earliest_Date,
               c("-0062-09-23", "-0063-01-01", "-0031-01-01"))
  expect_equal(db$Latest_Date,
               c("0421-09-02", "0518-12-31", "0491-12-31"))
})

test_that("compare_overlap() and return the correct output format", {
  db <- compare_overlap(emperors, key = "ID")
  expect_type(db, "list")
  expect_s3_class(plot(db), "ggplot")
})

test_that("plot.compare_overlap() counts the keys in each combination of datasets", {
  pl <- plot(compare_overlap(fx_cube, key = "ID"))
  bars <- ggplot2::layer_data(pl, 1)
  # b and c are in both datasets; a and d in one each
  expect_equal(sort(bars$y, decreasing = TRUE), c(2, 1, 1))
  expect_true(all(c("First (3)", "Second (3)") %in%
                    ggplot2::ggplot_build(pl)$layout$panel_params[[1]]$y$get_labels()))
})

test_that("compare_missing() and plot_missing() returns the correct output format", {
  db <- compare_missing(emperors)
  expect_type(db, "list")
  expect_length(db, 6)
  expect_s3_class(db, "tbl_df")
  pl <- plot(db)
  expect_true(inherits(pl, c("ggplot", "ggplot2::ggplot")))
  expect_length(pl, length(ggplot2::ggplot()))
  expect_true(ggplot2::is_ggplot(pl))
  expect_named(pl, names(ggplot2::ggplot()))
})

test_that("compare_*() functions accept two named datasets", {
  two <- c("First", "Second")
  expect_equal(nrow(compare_dimensions(fx_cube, dataset = two)), 2)
  expect_length(compare_overlap(fx_cube, dataset = two, key = "ID"), 2)
  expect_s3_class(compare_missing(fx_cube, dataset = two), "compare_missing")
  expect_error(compare_dimensions(fx_cube, dataset = "First"), "dataset")
})

test_that("compare_missing() reports the variables of the data only", {
  cube <- lapply(fx_cube, function(x) dplyr::mutate(x, LongText = "a text"))
  vars <- unique(compare_missing(cube)$Variable)
  expect_setequal(vars, c("Begin", "End", "Value", "Category", "Coder", "Comments"))
})

test_that("compare_categories() sorts each value by how the datasets agree", {
  out <- compare_categories(fx_cube, key = "ID")
  # a and d are in one dataset; b conflicts; c agrees
  expect_equal(out[["Value (2)"]], c("unique", "conflict", "confirmed", "unique"))
  # b agrees; c has a value in one dataset only
  expect_equal(out[["Category (2)"]], c("unique", "confirmed", "unique", "unique"))
  expect_equal(out[["Coder (2)"]], c("unique", "conflict", "conflict", "missing"))
})

test_that("compare_categories() asks a memberships datacube for two keys", {
  Memberships <- fx_cube
  expect_error(compare_categories(Memberships, key = "ID"), "key")
})

test_that("compare_categories() counts blank values as missing", {
  expect_equal(.categorise(c("", NA)), "missing")
  expect_equal(.categorise(c(" ", "x")), "unique")
  expect_equal(compare_categories(fx_cube, key = "ID")[["Comments (2)"]],
               c("missing", "unique", "missing", "unique"))
})

test_that("compare_categories() reads values that contain NA as values", {
  expect_equal(.categorise(c("NATO", "NAFTA")), "conflict")
  expect_equal(.categorise(c("NATO", NA)), "unique")
})

test_that("compare_categories() finds a majority among three or more datasets", {
  expect_equal(.categorise(c("a", "b", "a")), "majority")
  expect_equal(.categorise(c("a", "a", "b", "b")), "conflict")
  expect_equal(.categorise(c("a", NA, "a")), "confirmed")
})
