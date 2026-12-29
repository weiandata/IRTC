# IRTC - GPL-2.0-or-later
Sys.setenv(LANGUAGE = "en")

# A fixed debt inventory permits fixes but never offsets a new warning with
# a removed one. Use source text instead of volatile line numbers.
lint_keys <- function(rows) {
    fields <- c("filename", "type", "linter", "message", "line")
    if (!nrow(rows)) return(character())
    keys <- do.call(paste, c(as.list(rows[fields]), sep = "\r"))
    paste(keys, ave(seq_along(keys), keys, FUN = seq_along), sep = "\r")
}

verify_lints <- function(rows, known) {
    issues <- rows[rows$type != "style", , drop = FALSE]
    issues$line <- trimws(issues$line)
    new <- !lint_keys(issues) %in% lint_keys(known)
    message(nrow(issues), " non-style diagnostics, ", sum(new), " new. ",
            nrow(rows) - nrow(issues), " style diagnostics.")
    if (any(new)) {
        print(issues[new, ], row.names = FALSE)
        stop("New lint diagnostics")
    }
    invisible(TRUE)
}

if (sys.nframe() == 0L) {
    # Resolve internal calls against this checkout, even with an older
    # package of the same version installed in the default library.
    pkgload::load_all(".", export_all = FALSE, helpers = FALSE, quiet = TRUE)
    known <- utils::read.csv("scripts/lint-baseline.csv", stringsAsFactors = FALSE)
    rows <- as.data.frame(lintr::lint_package(cache = FALSE))
    verify_lints(rows, known)
}
