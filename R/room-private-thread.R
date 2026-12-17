.room_legacy_file <- function(root, ref) {
    tryCatch({
        if (!.room_vault_string(root, 4096L) || !.room_vault_string(ref, 128L) ||
            !identical(root, normalizePath(root, winslash = "/", mustWork = TRUE)) ||
            !grepl("^raw/matrix/[A-Za-z0-9._-]{1,80}\\.md\\z", ref, perl = TRUE)) return(NULL)
        file <- .room_vault_path(root, .room_vault_parts(ref))
        if (isTRUE(file.size(file) > 0)) file
    }, error = function(e) NULL)
}

# An archive may be much longer than the context a reply needs. A non-empty
# regular file checked under the vault can be read from its tail in bounded
# memory, skipping a partial leading UTF-8 character.
.room_archive_tail <- function(path) {
    size <- file.size(path)
    if (!isTRUE(size > 0)) return(NULL)
    con <- file(path, "rb")
    on.exit(close(con))
    offset <- max(0, size - 24000L)
    seek(con, offset, origin = "start")
    bytes <- readBin(con, "raw", 24000L)
    if (offset > 0) {
        for (i in 1:3) {
            if (!length(bytes) || bitwAnd(as.integer(bytes[[1L]]), 192L) != 128L) break
            bytes <- bytes[-1L]
        }
    }
    text <- .room_vault_text(bytes)
    if (nzchar(trimws(text))) substr(text, max(1L, nchar(text) - 5999L), nchar(text))
}

# Only a positive, authenticated thread relation selects a private archive.
# Recheck its source and target with the host as well as the local vault
# grant. The excerpt is transient provider input, just like first-turn recall.
.room_private_thread_sender <- function(archive, incoming, self) {
    # Read the relation from the decrypted message content, independently
    # of an outer routing hint a homeserver could replace.
    rel <- incoming$raw$content[["m.relates_to"]]
    isTRUE(incoming$encrypted) && isTRUE(incoming$sender_verified) &&
        identical(archive$bot, self) &&
        (identical(incoming$sender, self) || identical(incoming$sender, archive$owner)) &&
        identical(rel$rel_type, "m.thread") && .room_vault_string(incoming$thread, 1024L) &&
        identical(rel$event_id, incoming$thread)
}

.room_private_thread <- function(session, hook, chat, incoming, self) {
    archive <- session$private_thread
    if (is.null(archive)) return(NULL)
    vault_check <- session$room_vault_check
    session$room_vault_check <- function() FALSE
    if (!is.function(hook) || !identical(incoming$kind, "message") ||
        !.room_private_thread_sender(archive, incoming, self) ||
        !identical(archive$owner, incoming$sender) || is.null(session$room_vault) ||
        !identical(session$room_vault$owner, archive$owner)) return(NULL)
    room <- incoming$channel
    thread <- incoming$thread
    check <- function() {
        isTRUE(vault_check()) && identical(archive, tryCatch(
            bot_thread_context(hook, chat, room, thread), error = function(e) NULL))
    }
    session$room_vault_check <- check
    tryCatch({
        if (!check() || !isTRUE(session$room_vault$seal())) return(NULL)
        root <- .room_vault_root(session$room_vault$archive %||% session$room_vault$root)
        file <- .room_vault_path(root, .room_vault_parts(archive$vault))
        excerpt <- .room_archive_tail(file)
        if (is.null(excerpt) || !check()) return(NULL)
        list(summaries = excerpt)
    }, error = function(e) NULL)
}
