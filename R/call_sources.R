# Call sources ####

# #' Call sources for datacubes and datasets in 'many' packages
# #' @details `call_sources()` displays sources of the datacubes and datasets
# #' in 'many' packages.
# #' Please declare datacube, and dataset.
# #' @family call_
# #' @param datacube A datacube from one of the many packages.
# #' @param dataset A dataset in a datacube from one of the many packages.
# #' NULL by default.
# #' That is, all datasets in the datacube are used.
# #' For multiple datasets, please declare datasets as a vector
# #' (e.g. c("dataset1", "dataset2")).
# #' @param open_script Would you like to open the preparation script
# #' for the dataset?
# #' By default false.
# #' @param open_codebook Would you like to open the codebook for the dataset?
# #' By default false.
# #' @importFrom utils help browseURL
# #' @importFrom dplyr relocate as_tibble
# #' @importFrom stringr str_extract_all str_remove_all str_trim
# #' @examples
# #' \donttest{
# #' call_sources("manydata", "emperors")
# #' }
# #' @return
# #' `call_sources` returns a tibble with information on the dataset,
# #' their sources, URL, and mapping to facilitate understanding
# #' variable name changes from original data.
# #' @export
# call_sources <- function(datacube, dataset = NULL,
#                          open_script = FALSE, open_codebook = FALSE) {
# 
#   if(is.list(datacube)) datacube <- deparse(substitute(datacube))
# 
#   cli::cli_progress_message("Inferring package...")
#   pkgname <- find(datacube)
#   pkgname <- package[grepl("package:",pkgname)][1]
#   pkgname <- gsub("package:","",pkgname)
#   cli::cli_alert_success("Found {.var {datacube}} in the {.pkg {pkgname}} package.")
# 
#   # return package link for help
#   # cli::cli_alert_info(paste0("Please see ",
#   #                            cli::style_hyperlink(package,
#   #                                                 paste0("https://globalgov.github.io/",
#   #                                                        package)),
#   #                            " for  more information."))
# 
#   # Get help file as clean(ish) text ####
#   helpfile <- paste0(path.package(pkgname),"/help/",datacube)
#   # helpfile <- utils::help(topic = datacube, try.all.packages = TRUE)
#   # cli::cli_progress_message("Calling for help from {helpfile}...")
#   helptext <- .get_help_file(helpfile, pkgname)
# 
#   # Get names if one or more datasets are declared
#   cli::cli_progress_message("Calling for help...")
#   if (!is.null(dataset)) {
#     names <- unlist(dataset)
#   } else {
#     names <- trimws(unlist(strsplit(gsub(
#       "following \\d datasets\\:", "", stringr::str_extract(
#         helptext, "((following \\d datasets\\:)[^\\.]*)")), ", ")))
#   }
# 
#   # keep only portions we are interested in
#   helptext <- paste0(sub('.*</div>', '', helptext), " \\item")
#   # get sections
#   sections <- .get_sections(helptext)
# 
#   # organize information into lists of list
#   out <- list()
#   for (i in names) {
#     out[i] <- stringr::str_extract_all(helptext, paste0(i, "\\s*(.*?)\\s*\\\\item"))
#   }
#   # bind list
#   out <- .check_and_bind_df(out, names)
#   # clean observations
#   out <- data.frame(t(apply(out, 1, function(x) {
#     stringr::str_squish(gsub(
#       paste0(paste(names, collapse = "|"),
#              "|\\\\item|\\\\tabular|\\\\url|\\\\emph|\\\\section|\\\\source|Variable Mapping"), "", x))
#   })))
#   # add names to data frame
#   tryCatch({
#     colnames(out) <- sections
#   }, error = function(e) {
#     stop(paste0("Unable to get sources from documentation file,
#                 please try the help file `?", package, "::", datacube, "`"))
#   })
#   rownames(out) <- gsub(":", "", names)
#   out[] <- lapply(out, function(x) gsub("^: ", "", x))
#   # clean variable mapping
#   out$Mapping <- unlist(lapply(out$Mapping, function(x) {
#     gsub("\\|", " | ", gsub("\\_", " ", gsub("\\(|\\)", "", gsub(
#       " ", " - ", gsub("(\\S* \\S*) ","\\1|", gsub(
#         "\\s+(?=[^()]*\\))", "_", gsub("('.*?')", "(\\1)", x), perl=TRUE))))))
#   }))
#   # open preparation script if declared
#   if (open_script == TRUE & !is.null(dataset)) {
#     url <- paste0("https://github.com/globalgov/", package, "/blob/main/data-raw/",
#                   datacube, "/", dataset, "/", "prepare-", dataset, ".R")
#     tryCatch({
#       utils::browseURL(url, browser = getOption("browser"), encodeIfNeeded = FALSE)
#     }, error = function(e) {
#       message(paste0("Unable to open preparation script, please visit: ", url))
#     })
#   } else if (open_script == TRUE & is.null(dataset)) {
#     message("Please declare a dataset to open a preparation script.")
#   }
#   # open codebook if declared
#   if (open_codebook == TRUE & !is.null(dataset)) {
#     url <- paste0("https://github.com/globalgov/", package, "/raw/develop/data-raw/",
#                   datacube, "/", dataset)
#     tryCatch({
#       utils::browseURL(paste0(url, "/", "OriginalCodebook.pdf"),
#                        browser = getOption("browser"), encodeIfNeeded = FALSE)
#     }, error = function(e) {
#       message(paste0("Unable to open codebook, please visit: ", url))
#     })
#   } else if (open_codebook == TRUE & is.null(dataset)) {
#     message("Please declare a dataset to open codebook.")
#   }
#   # out a with a tibble
#   dplyr::as_tibble(out, rownames = "Dataset") |>
#     dplyr::relocate(Dataset, Source, URL, Mapping)
# }
# 
# # Helper function to get help file into text
# .get_help_file <- function(helpfile, pkgname) {
#   path <- dirname(helpfile)
#   dirpath <- dirname(path)
#   # if (!dir.exists(dirpath)){
#   #   stop(gettextf("invalid %s argument", sQuote("file")),
#   #        domain = NA)
#   # }
#   # pkgname <- basename(dirpath)
#   RdDB <- file.path(path, pkgname)
#   fetchRdDB <- function(db) {
#     vals <- db$vals
#     vars <- db$vars
#     datafile <- db$datafile
#     compressed <- db$compressed
#     envhook <- db$envhook
#     key <- basename(file)
#     fetch <- function(key) lazyLoadDBfetch(vals[key][[1L]],
#                                            datafile, compressed, envhook)
#     fetch(key)
#   }
#   out <- as.character(lazyLoadDBexec(RdDB, fetchRdDB))
#   out <- stringr::str_remove_all(out, "\\\n|\\{|\\}|\\\\tab$|\\\\cr$|^cc$")
#   out <- paste(stringr::str_trim(out[nzchar(out)]), collapse = " ")
#   out
# }
# 
# # Helper function to get sections
# .get_sections <- function(x) {
#   sections <- c(unlist(stringr::str_extract_all(x, "section \\w*")), "Source")
#   sections <- stringr::str_trim(gsub("section", "", sections))
#   sections
# }
# 
# # Helper file for checking information
# .check_and_bind_df <- function(x, names) {
#   if (length(names) == 1) {
#     x <- data.frame(x[[1]])
#   } else {
#     if (length(unique(lengths(x))) > 1) {
#       for (i in names(x)) {
#         if (length(x[[i]]) < 3) {
#           if (all(!grepl("\\url", x[[i]]))) {
#             x[[i]] <- c(paste0(i, ": \\url NA \\item"), x[[i]])
#           } else if (all(!grepl("Variable Mapping", x[[i]]))) {
#             x[[i]] <- c(x[[i]][1], paste0(i, ": Variable Mapping \\tabular  \\emph from   \\emph to  NA NA \\item"), x[[i]][2])
#           } else x[[i]] <- c(x[[i]], paste0(i, ": NA \\item"))
#         }
#       }
#     }
#     x <- data.frame(do.call(rbind, x))
#   }
#   x
# }


#' Call sources and citations
#' @description
#'   These functions call any source or citation information that is available 
#'   for a datacube or dataset.
#'   The function can be used on its own to the console, 
#'   called during another function call such as `consolidate()` or `pluck()`,
#'   or is used to automatically and consistently populate help files.
#' @name call_sources
NULL

#' @rdname call_sources
#' @param x A datacube or dataset,
#'   e.g. `emperors`, `manystates::states`, or `manystates::states$COW`.
#'   Naming the package helps the function find the information
#'   where the package is not loaded.
#' @export
call_sources <- function(x){
  if(is.list(x)) cube <- deparse(substitute(x)) else
    cube <- as.character(x)
  cube <- .parse_cube(cube)
  cinfo <- find_info(paste0("info_", cube$datacube), pkg = cube$pkg)
  if(is.null(cinfo)){
    .no_info(cube)
    return(invisible())
  }
  if(!is.null(cube$dataset)) cinfo <- dplyr::filter(cinfo, Dataset == cube$dataset)
  if(length(cinfo)==0) cli::cli_abort("Sorry, no information found for {x}.")
  cinfo
}


#' @rdname call_sources
#' @param output Whether the output should be formatted for "console"
#'   or the "help" page.
#' @export
call_citations <- function(x, output = c("console","help")){
  if(is.list(x)){
    cube <- deparse(substitute(x))
  } else cube <- as.character(x)
  cube <- .parse_cube(cube)
  output <- match.arg(output)
  cinfo <- find_info(paste0("info_", cube$datacube), pkg = cube$pkg)
  if(is.null(cinfo)){
    if(output == "console") .no_info(cube)
    return(invisible())
  }
  if(!is.null(cube$dataset)) cinfo <- dplyr::filter(cinfo, Dataset == cube$dataset)
  if(length(cinfo)==0) cli::cli_abort("Sorry, no citation data found for {x}.")

  if(output == "console"){
    if(nrow(cinfo)>1)
      cat("Please cite the included datasets: \n") else 
        cat("Please cite the dataset: \n")
    cli::cat_bullet(cinfo$Source) 
  } else if(output == "help"){
    paste0("* ", cinfo$Source, collapse = "\n\n")
  }
}

# Splits a call such as "manystates::states$COW" into its package,
# datacube, and dataset
.parse_cube <- function(cube){
  pkg <- dataset <- NULL
  if(grepl("::", cube)){
    parts <- strsplit(cube, ":::?")[[1]]
    pkg <- parts[1]
    cube <- parts[2]
  }
  if(grepl("\\$", cube)){
    parts <- strsplit(cube, "\\$")[[1]]
    cube <- parts[1]
    dataset <- parts[2]
  }
  list(pkg = pkg, datacube = cube, dataset = dataset)
}

.no_info <- function(cube){
  if(is.null(cube$pkg)){
    cli::cli_inform(c("No source information found for {.val {cube$datacube}}.",
                      "i" = "If the datacube is in a package, name the package,
                      e.g. {.code call_sources(<package>::{cube$datacube})}."))
  } else {
    cli::cli_inform("No source information found for {.val {cube$datacube}}
                    in {.pkg {cube$pkg}}.")
  }
}

# Looks for an `info_<datacube>` object, and stops at the first match:
# 1. in the package that the user named, if it is installed;
# 2. in every loaded namespace, manydata first;
# 3. in the installed packages that depend on manydata.
find_info <- function(infos, pkg = NULL) {
  if (!is.null(pkg) && requireNamespace(pkg, quietly = TRUE)) {
    val <- get0(infos, envir = asNamespace(pkg), inherits = FALSE)
    if (!is.null(val)) return(val)
  }
  loaded <- unique(c("manydata", loadedNamespaces()))
  for (p in loaded) {
    val <- get0(infos, envir = asNamespace(p), inherits = FALSE)
    if (!is.null(val)) return(val)
  }
  for (p in setdiff(.manydata_dependents(), loaded)) {
    if (requireNamespace(p, quietly = TRUE)) {
      val <- get0(infos, envir = asNamespace(p), inherits = FALSE)
      if (!is.null(val)) return(val)
    }
  }
  NULL
}

# The installed packages that depend on manydata,
# found once in each session because the search reads every library
.manydata_dependents <- function() {
  if (is.null(.manydata_cache$dependents)) {
    pkgs <- setdiff(.packages(all.available = TRUE), "manydata")
    uses <- vapply(pkgs, function(p) {
      desc <- system.file("DESCRIPTION", package = p)
      if (desc == "") return(FALSE)
      fields <- read.dcf(desc, fields = c("Depends", "Imports"))
      any(grepl("\\bmanydata\\b", fields))
    }, logical(1))
    .manydata_cache$dependents <- pkgs[uses]
  }
  .manydata_cache$dependents
}
