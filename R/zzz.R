.onAttach <- function(lib, pkg) {
  msg <- c(paste0("manydata ", utils::packageVersion("manydata")),
           "\nPlease see ",
           cli::style_hyperlink("manydata.ch", "http://manydata.ch"),
           " for more information.",
           "\nType 'citation(\"manydata\")' for citing this R package in publications.")
  packageStartupMessage(msg)      
  invisible()
}

# Cache for values that are slow to find, kept for the session
.manydata_cache <- new.env(parent = emptyenv())

# defining global variables more centrally
utils::globalVariables(c("Dataset","Source","URL","Mapping",":=",".","value",
                         "emb_texts","probability","current","suggestion",
                         "Begin","End"))

#' @importFrom dplyr %>%
#' @export
dplyr::`%>%`

# Helper function for checking and downloading packages
thisRequires <- function(pkgname){
  if (!requireNamespace(pkgname, quietly = TRUE)) {
    if(interactive() &&
       isTRUE(utils::askYesNo(msg = paste("The", pkgname,
                                          "package is required to run this function. Would you like to install", pkgname, "from CRAN?")))) {
      utils::install.packages(pkgname)
    } else {
      cli::cli_abort(c("This function needs the {.pkg {pkgname}} package.",
                       "i" = "Install it with {.code install.packages(\"{pkgname}\")}."))
    }
  }
}


