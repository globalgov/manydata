# Fixtures shared by the test files.
# Each fixture is small and built here, so that a function is tested
# on data other than the data it was written for (see CONTRIBUTING).

# A datacube of two datasets on the same units, with:
# - units in one dataset only ("a" and "d"),
# - a conflict on a shared unit ("b": Value 2 against 20),
# - agreement on a shared unit ("c"),
# - missing values, imprecise dates, and coder and comment columns.
fx_cube <- list(
  First = dplyr::tibble(
    ID = c("a", "b", "c"),
    Begin = messydates::as_messydate(c("2001-01-01", "2002", "2003-03-03")),
    End = messydates::as_messydate(c("2001-12-31", "2002-12-31", NA)),
    Value = c(1, 2, 3),
    Category = c("x", "y", NA),
    Coder = c("AB", "AB,CD", "CD"),
    Comments = c(NA, "checked", "")),
  Second = dplyr::tibble(
    ID = c("b", "c", "d"),
    Begin = messydates::as_messydate(c("2002-01-01", "2003-03-03", "2004")),
    End = messydates::as_messydate(c("2002-12-31", "2003-12-31", "2004-12-31")),
    Value = c(20, 3, 4),
    Category = c("y", "z", "z"),
    Coder = c("EF", "EF", NA),
    Comments = c(NA, NA, "new"))
)

# The same datacube with a key of another name,
# to show that functions do not depend on the name "ID".
fx_cube_key <- lapply(fx_cube, function(x) dplyr::rename(x, stateID = ID))

# The datacubes that every function of a family must accept.
fx_cubes <- list(fx_cube = fx_cube, fx_cube_key = fx_cube_key,
                 emperors = emperors)

# Conflicting values, one row per unit, one column per source.
# The last row has no values at all.
fx_conflicts <- data.frame(first = c(1, 6, NA, NA),
                           second = c(1, 3, 3, NA),
                           third = c(NA, 3.3, 4.1, NA))

# The exported functions of a family, found by their prefix,
# so that a new function is tested without a new test.
family <- function(prefix) {
  fns <- getNamespaceExports("manydata")
  sort(fns[startsWith(fns, prefix)])
}
