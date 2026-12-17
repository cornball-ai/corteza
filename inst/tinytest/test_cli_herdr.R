source("isolate.R", local = TRUE)
local({
    cli <- new.env(parent = globalenv())
    defs <- parse(system.file("bin", "corteza", package = "corteza"))
    for (expr in defs) {
        if (is.call(expr) && identical(expr[[1L]], as.name("<-")) &&
            as.character(expr[[2L]])[1L] %in% c("parse_args", "herdr_status",
                                              "cli_approval_line")) eval(expr, cli)
    }
    cli$commandArgs <- function(...) character()
    expect_null(cli$parse_args()$initial_context)
    cli$commandArgs <- function(...) "--initial-context"
    expect_error(cli$parse_args(), "requires text")
    for (bad in c("", " ", "--trace", "-r")) {
        cli$commandArgs <- function(...) c("--initial-context", bad)
        expect_error(cli$parse_args(), "requires text")
    }
    cli$commandArgs <- function(...) c("--initial-context", "a\nb", "--trace")
    opts <- cli$parse_args()
    expect_identical(opts$initial_context, "a\nb")
    expect_true(opts$trace)

    writes <- character()
    cli$cat <- function(..., file, sep) {
        stopifnot(identical(file, stderr()))
        writes <<- c(writes, paste0(..., collapse = sep))
    }
    cli$Sys.getenv <- function(x) {
        stopifnot(identical(x, "TERM_PROGRAM"))
        "herdr"
    }
    cli$isatty <- function(...) FALSE
    cli$herdr_status("working")
    expect_length(writes, 0L)
    cli$isatty <- function(...) TRUE
    cli$cli_read_line <- function(...) stop("cancelled")
    expect_error(cli$cli_approval_line("Approve?"), "cancelled")
    expect_identical(writes, paste0("\033]7501;state=", c("blocked", "idle"),
                                   ":app=corteza\033\\"))
    cli$herdr_status("working")
    cli$cli_read_line <- function(...) "yes"
    expect_identical(cli$cli_approval_line("Approve?"), "yes")
    expect_identical(tail(writes, 1L), "\033]7501;state=working:app=corteza\033\\")
    cli$Sys.getenv <- function(...) "other"
    cli$herdr_status("idle")
    expect_length(writes, 5L)
})
