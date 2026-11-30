# Test wrangling functions

# names <- c(NA, "JH", NA, "HS", "HS", NA, NA)
# group <- data.frame(group = c("A", "A", "A", "B", "B", "B", "B"))
# dat <- data.frame(cbind(names, group))
# 
# test_that("first non NA value is gotten", {
#   expect_equal(coalesce_rows(dat), group)
#   expect_equal(coalesce_rows(dat$names), "JH")
#   expect_equal(coalesce_rows(dat$group), "A")
# })

data1 <- data.frame(ID = c(1, 2, 3, 3, 2, 1),
                    One = c(1, NA, 3, NA, 2, NA),
                    Two = c(NA, "B", NA, "C", NA, "A"))

test_that("observations recollected correctly", {
  expect_equal(recollect(data1$One), "1_3_2")
  expect_equal(recollect(data1$Two), "B_C_A")
})

data1 <- data.frame(ID = c(1, 2, 3, 3, 2, 1),
                    One = c(1, NA, 3, NA, 2, NA),
                    Two = c(NA, "B", NA, "C", NA, "A"))
data2 <- data.frame(ID = c(1, 2, 3, 3, 2, 1),
                    One = c(1, 2, 3, 3, 2, 1),
                    Two = c("A", "B", "C", "C", "B", "A"))

test_that("observations painted correctly", {
  expect_equal(repaint(data1, "ID", c("One", "Two")), data2)
})

# data <- data.frame(fir = c(NA, "two", "three", NA),
#                    sec = c("one", NA, "three", NA), stringsAsFactors = F)
# dat2 <-  data.frame(single = c("one", "two", "three", NA), stringsAsFactors = F)
# 
# test_that("missing values dropped", {
#   expect_equal(transmutate(data, single = reunite(fir, sec)),
#                dat2)
# })

transp <- data.frame(bikes = 5, skates = 4)

test_that("transmutate function works for category", {
  expect_named(transmutate(transp, tmode = bikes + skates), "tmode")
})

test_that("transmutate drops variables", {
  expect_output(str(transmutate(transp, tmode = bikes + skates)), "1 variable")
})

test_that("reunite() joins two columns, and keeps one copy where they agree", {
  expect_equal(reunite(c("a", NA, "c", "d"), c("a", "b", NA, "e")),
               c("a", "b", "c", "d_e"))
})

test_that("filter_datacube() keeps the observations current on a date", {
  out <- filter_datacube(fx_cube, date = messydates::as_messydate("2001-06-01"))
  expect_equal(out$First$ID, "a")
  expect_equal(nrow(out$Second), 0)
})

test_that("filter_datacube() includes the first and last days", {
  out <- filter_datacube(fx_cube, date = messydates::as_messydate("2001-01-01"))
  expect_equal(out$First$ID, "a")
  out <- filter_datacube(fx_cube, date = messydates::as_messydate("2001-12-31"))
  expect_equal(out$First$ID, "a")
})

test_that("repaint() fills the missing values of a unit from its other rows", {
  df <- data.frame(ID = c("a", "a", "b", "b"), V = c(1, NA, NA, NA))
  out <- repaint(df, "ID", "V")
  expect_equal(out$V, c(1, 1, NA, NA))
})
