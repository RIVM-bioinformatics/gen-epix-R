# Startup file of the launch configuration template.retrieve_line_list, so that
# the template runs in an interactive R session.
.First <- function() {
    # R attaches the default packages only after .First().
    for (package in c("methods", "datasets", "utils", "grDevices", "graphics", "stats")) {
        library(package, character.only = TRUE)
    }
    options(width = 200)
    # Use the source of this repository instead of an installed version.
    pkgload::load_all(quiet = TRUE)
    source("inst/templates/retrieve_line_list.R")
}
