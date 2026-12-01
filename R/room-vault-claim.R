# Share Cerebelo's numbered hard-link election so a private note revision and
# an archive fold cannot both replace the same wiki page. The handler never
# deserializes existing claims or exposes the internal lock path to the model.
.room_vault_claim <- function(root) {
    dir <- root
    for (component in c(".pensar", "cerebelo-page-writes")) {
        dir <- file.path(dir, component)
        if (.room_vault_link(dir)) stop("The wiki writer lock is unavailable.")
        if (!dir.exists(dir)) dir.create(dir, mode = "0700", showWarnings = FALSE)
        if (!dir.exists(dir) || .room_vault_link(dir)) stop("The wiki writer lock is unavailable.")
    }
    claims <- list.files(dir, pattern = "^[1-9][0-9]*$")
    last <- max(c(0L, suppressWarnings(as.integer(claims))))
    if (!is.finite(last) || last >= .Machine$integer.max) stop("Invalid wiki writer lock.")
    host <- Sys.info()[["nodename"]]
    tag <- substr(digest::digest(host, algo = "sha256", serialize = FALSE), 1L, 16L)
    owner <- function(generation) paste0(".writer-", generation, "-", tag, "-")
    claim_data <- function(pid) serialize(list(host = host, pid = pid), NULL, version = 2)
    current <- file.path(dir, as.character(last))
    if (last && !file.exists(paste0(current, ".done"))) {
        # A dead chat writer can be reclaimed safely: its temp name supplies
        # the PID and its exact known bytes establish which writer won. Leave
        # recovery of a dead foreign writer to the package that created it.
        recover <- FALSE
        if (.Platform$OS.type != "windows" && !.room_vault_link(current) &&
            utils::file_test("-f", current)) {
            candidates <- list.files(dir, all.files = TRUE,
                                     pattern = paste0("^\\", owner(last), "[0-9]+-"))
            data <- .room_vault_bytes(current, 4096L)
            for (name in candidates) {
                digits <- sub("-.*", "", substring(name, nchar(owner(last)) + 1L))
                pid <- suppressWarnings(as.integer(digits))
                if (!is.na(pid) && pid > 0L && identical(data, claim_data(pid)) &&
                    !isTRUE(tools::pskill(pid, signal = 0L))) recover <- TRUE
            }
        }
        if (!recover) stop("The wiki is being updated. Retry after the other writer finishes.")
    }
    next_id <- as.integer(last + 1L)
    worker <- tempfile(paste0(owner(next_id), Sys.getpid(), "-"), tmpdir = dir)
    writeBin(claim_data(Sys.getpid()), worker)
    claim <- file.path(dir, as.character(next_id))
    if (!suppressWarnings(file.link(worker, claim))) {
        unlink(worker)
        stop("The wiki is being updated. Retry after the other writer finishes.")
    }
    function() {
        # Never truncate a preexisting path (including a dangling link).
        if (!suppressWarnings(file.link(worker, paste0(claim, ".done"))))
            stop("Could not release the wiki writer lock.")
        unlink(worker)
    }
}
