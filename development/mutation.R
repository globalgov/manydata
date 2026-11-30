# Mutation testing for manydata, in base R and testthat only.
#
# A mutant is a copy of the package with one small change to the code,
# such as `<` for `<=` or `&&` for `||`. If the tests still pass,
# the mutant *survived*: the tests do not check the behaviour that changed.
# Each survivor points to a test to write (or to code that does nothing).
#
# Usage, from the package root:
#   Rscript development/mutation.R                     # the core files
#   Rscript development/mutation.R R/merge_resolve.R   # named files
#
# Each mutant runs the tests whose file name starts with the name of the
# mutated R file, plus test-functional.R. The results go to
# development/mutation-results.csv, which is not committed.

files <- commandArgs(trailingOnly = TRUE)
if (length(files) == 0) {
  files <- c("R/compare_diff.R", "R/compare_dimensions.R",
             "R/compare_scores.R", "R/data_find.R", "R/data_wrangling.R",
             "R/merge_consolidate.R", "R/merge_resolve.R")
}

# The changes, by parser token
swaps <- list(EQ = c("==" = "!="), NE = c("!=" = "=="),
              LT = c("<" = "<="), LE = c("<=" = "<"),
              GT = c(">" = ">="), GE = c(">=" = ">"),
              AND2 = c("&&" = "||"), OR2 = c("||" = "&&"),
              AND = c("&" = "|"), OR = c("|" = "&"),
              NUM_CONST = c("TRUE" = "FALSE", "FALSE" = "TRUE"))

# Work on a copy, so that the package itself never changes
copy <- file.path(tempdir(), "manydata-mutants")
unlink(copy, recursive = TRUE)
dir.create(copy)
keep <- c("DESCRIPTION", "NAMESPACE", "R", "data", "inst", "man", "tests")
invisible(file.copy(keep, copy, recursive = TRUE))

run_tests <- function(filter) {
  script <- sprintf(paste0(
    "Sys.setenv(TESTTHAT_PARALLEL = 'false');",
    "r <- as.data.frame(testthat::test_local('%s', filter = '%s',",
    "reporter = 'silent', stop_on_failure = FALSE));",
    "cat(sum(r$failed) + sum(r$error))"), copy, filter)
  out <- suppressWarnings(system2("Rscript", c("-e", shQuote(script)),
                                  stdout = TRUE, stderr = FALSE))
  failed <- suppressWarnings(as.numeric(utils::tail(out, 1)))
  # No count back means the package did not load or the tests crashed
  if (length(failed) == 0 || is.na(failed)) Inf else failed
}

stem <- function(f) sub("\\.R$", "", basename(f))
if (run_tests("functional") > 0) stop("The tests fail before any mutation.")

results <- list()
for (f in files) {
  target <- file.path(copy, f)
  original <- readLines(target)
  pd <- utils::getParseData(parse(target, keep.source = TRUE))
  pd <- pd[pd$token %in% names(swaps), ]
  pd <- pd[pd$token != "NUM_CONST" | pd$text %in% c("TRUE", "FALSE"), ]
  filter <- paste0("^(", stem(f), "|functional)")
  message(f, ": ", nrow(pd), " mutants")
  for (i in seq_len(nrow(pd))) {
    tok <- pd[i, ]
    swap <- swaps[[tok$token]]
    new <- unname(swap[tok$text])
    line <- original[tok$line1]
    mutated <- original
    mutated[tok$line1] <- paste0(substr(line, 1, tok$col1 - 1), new,
                                 substr(line, tok$col2 + 1, nchar(line)))
    writeLines(mutated, target)
    failed <- run_tests(filter)
    writeLines(original, target)
    status <- if (failed > 0) "killed" else "survived"
    message(sprintf("  %s:%d %s -> %s: %s", f, tok$line1, tok$text, new, status))
    results[[length(results) + 1]] <- data.frame(
      file = f, line = tok$line1, from = tok$text, to = new, status = status,
      code = trimws(line))
  }
}

results <- do.call(rbind, results)
utils::write.csv(results, "development/mutation-results.csv", row.names = FALSE)
score <- mean(results$status == "killed")
message(sprintf("\nMutation score: %.0f%% (%d of %d mutants killed)",
                100 * score, sum(results$status == "killed"), nrow(results)))
survivors <- results[results$status == "survived", ]
if (nrow(survivors)) {
  message("Survivors:")
  message(paste0("  ", survivors$file, ":", survivors$line, "  ",
                 survivors$from, " -> ", survivors$to, "  ", survivors$code,
                 collapse = "\n"))
}
