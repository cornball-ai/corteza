# The caller supplies the bot's granted canonical root. Paths in a tool call
# are data within that root. Never fall back to cwd, PENSAR_VAULT or user config.
.room_vault_string <- function(x, limit) {
    is.character(x) && length(x) == 1L && !is.na(x) && validUTF8(x) &&
        nchar(x, type = "bytes") <= limit && nzchar(trimws(x))
}

.room_vault_link <- function(path) {
    value <- Sys.readlink(path)
    !is.na(value) & nzchar(value)
}

.room_vault_root <- function(root) {
    if (!.room_vault_string(root, 4096L) || !dir.exists(root) ||
        !identical(root, normalizePath(root, winslash = "/", mustWork = FALSE)) ||
        identical(root, dirname(root))) stop("The configured vault is unavailable.")
    schema <- file.path(root, "schema.md")
    if (.room_vault_link(schema) || !utils::file_test("-f", schema) ||
        !isTRUE(file.size(schema) > 0))
        stop("The configured Pensar vault is unavailable.")
    root
}

.room_vault_parts <- function(path, write = FALSE) {
    invalid <- function() stop("Use a vault-relative Markdown page under ",
                               if (write) "wiki/." else "wiki/ or raw/.", call. = FALSE)
    if (!.room_vault_string(path, 2048L) ||
        grepl("[[:cntrl:]:\\\\]|//|/$", path) ||
        !grepl("\\.md$", path, ignore.case = TRUE)) invalid()
    parts <- strsplit(path, "/", fixed = TRUE)[[1L]]
    roots <- if (write) "wiki" else c("raw", "wiki")
    restricted <- c("agents.md", "claude.md", "global.md", "schema.md", "index.md", "log.md")
    if (length(parts) < 2L || !parts[1L] %in% roots ||
        any(!nzchar(parts) | startsWith(parts, ".") | startsWith(parts, "~") |
            trimws(parts) != parts | tolower(parts) %in% restricted)) invalid()
    parts
}

.room_vault_nested <- function(path) {
    file.exists(file.path(path, ".git")) ||
        (file.exists(file.path(path, "schema.md")) &&
         any(dir.exists(file.path(path, c("wiki", "raw")))))
}

.room_vault_directory <- function(root, parts) {
    loc <- root
    for (part in parts) {
        loc <- file.path(loc, part)
        if (.room_vault_link(loc) || !dir.exists(loc) || .room_vault_nested(loc))
            stop("The page directory is unavailable within this vault.")
    }
    loc
}

.room_vault_path <- function(root, parts, new = FALSE) {
    loc <- .room_vault_directory(root, utils::head(parts, -1L))
    loc <- file.path(loc, utils::tail(parts, 1L))
    if (.room_vault_link(loc) || (!new || file.exists(loc)) && !utils::file_test("-f", loc))
        stop("The page is unavailable within this vault.")
    loc
}

.room_vault_bytes <- function(path, limit) {
    # Named pipes, sockets and device nodes can also pass R's -f test.
    # They have no Markdown bytes and must never be opened by a room.
    if (!isTRUE(file.size(path) > 0)) stop("The vault page has no readable Markdown bytes.")
    bytes <- tryCatch(suppressWarnings(readBin(path, "raw", limit + 1L)),
                      error = function(e) NULL)
    if (is.null(bytes)) stop("The vault page could not be read.")
    bytes
}

.room_vault_text <- function(bytes) {
    if (any(bytes == as.raw(0))) stop("The vault page contains binary data.")
    text <- rawToChar(bytes)
    if (!validUTF8(text)) stop("The vault page is not UTF-8 text.")
    Encoding(text) <- "UTF-8"
    text
}

.room_vault_read <- function(root, path, line = NULL) {
    root <- .room_vault_root(root)
    file <- .room_vault_path(root, .room_vault_parts(path))
    if (!is.null(line)) {
        if (!is.numeric(line) || length(line) != 1L || !is.finite(line) ||
            line < 1 || line != floor(line)) stop("Supply a positive line number.")
        if (!requireNamespace("pensar", quietly = TRUE) ||
            !"recall_read" %in% getNamespaceExports("pensar"))
            stop("Passage reads require an installed pensar with recall support.")
        passage <- getExportedValue("pensar", "recall_read")(path, root, line)
        return(paste0("Path: ", path, "\n", substr(passage, 1L, 6400L)))
    }
    bytes <- .room_vault_bytes(file, 65536L)
    if (length(bytes) > 65536L) stop("The page exceeds the complete-read limit of 64 KiB.")
    paste0("Path: ", path, "\nRevision: ", digest::digest(bytes, algo = "sha256", serialize = FALSE),
           "\n\n", .room_vault_text(bytes))
}

.room_vault_search <- function(root, query) {
    root <- .room_vault_root(root)
    if (!.room_vault_string(query, 512L) || grepl("[[:cntrl:]]", query))
        stop("Use a single line of search text.")
    needle <- tolower(trimws(query))
    if (requireNamespace("pensar", quietly = TRUE) &&
        "recall_search" %in% getNamespaceExports("pensar")) {
        hits <- tryCatch(getExportedValue("pensar", "recall_search")(query, root),
                         error = function(e) NULL)
        # The room excludes additional files such as indexes and agent
        # instructions, even if the search provider returns them.
        if (is.data.frame(hits) && is.character(hits$path) && is.integer(hits$line) &&
            is.character(hits$excerpt) && !anyNA(hits) && all(hits$line >= 1L)) {
            if (!nrow(hits)) return("No matching vault pages.")
            hits <- utils::head(hits, 16L)
            allowed <- vapply(hits$path, function(path) tryCatch({
                .room_vault_path(root, .room_vault_parts(path))
                TRUE
            }, error = function(e) FALSE), logical(1))
            if (all(allowed)) {
                return(paste(sprintf("%s  L%d  %s", hits$path, hits$line,
                                     substr(hits$excerpt, 1L, 241L)), collapse = "\n"))
            }
        }
    }
    paths <- c("wiki", "raw")
    hits <- character()
    # list.files(recursive=TRUE) and Pensar's general registry both follow
    # directory links. Descend only into checked native directories here.
    while (length(paths) && length(hits) < 16L) {
        dir <- paths[[1L]]
        paths <- paths[-1L]
        location <- tryCatch(.room_vault_directory(root, strsplit(dir, "/", fixed = TRUE)[[1L]]),
            error = function(e) NULL)
        if (is.null(location)) next
        for (part in list.files(location, all.files = FALSE, no.. = TRUE)) {
            if (grepl("[[:cntrl:]:\\\\]", part) || startsWith(part, "~") || part != trimws(part)) next
            relative <- paste(dir, part, sep = "/")
            full <- file.path(root, relative)
            if (.room_vault_link(full)) next
            if (dir.exists(full)) {
                if (!.room_vault_nested(full)) paths <- c(paths, relative)
                next
            }
            safe <- tryCatch(.room_vault_path(root, .room_vault_parts(relative)),
                             error = function(e) NULL)
            if (is.null(safe)) next
            # Search larger pages too, without loading an entire vault or
            # reading an unbounded line into the model's tool result.
            source <- tryCatch({
                data <- .room_vault_bytes(safe, 512L * 1024L)
                if (length(data) > 512L * 1024L) {
                    data <- data[seq_len(512L * 1024L)]
                    # A prefix may cut a UTF-8 character in its last four bytes.
                    for (i in 1:3) {
                        if (validUTF8(rawToChar(data))) break
                        data <- utils::head(data, -1L)
                    }
                }
                .room_vault_text(data)
            }, error = function(e) NULL)
            if (is.null(source)) next
            at <- regexpr(needle, tolower(source), fixed = TRUE)[[1L]]
            if (at < 0L && !grepl(needle, tolower(relative), fixed = TRUE)) next
            start <- max(1L, at - 60L)
            snippet <- gsub("[[:space:]]+", " ", substr(source, start, start + 240L))
            hits <- c(hits, paste(relative, trimws(snippet), sep = "  "))
            if (length(hits) == 16L) break
        }
    }
    if (!length(hits)) "No matching vault pages." else paste(hits, collapse = "\n")
}

.room_vault_frontmatter <- function(text) {
    match <- regexpr("(?m)\\A---[[:blank:]]*\\r?\\n(?s:.*?)^---[[:blank:]]*(?:\\r?\\n|\\z)",
                     text, perl = TRUE)
    if (match[1L] < 0L) return("")
    substr(text, 1L, attr(match, "match.length"))
}

.room_vault_note <- function(path, body, existing = NULL) {
    if (!is.null(existing)) {
        # Preserve the vault's metadata byte for byte. A caller may send
        # just the revised body, or the complete page returned by vault_read.
        header <- .room_vault_frontmatter(existing)
        if (!nzchar(header)) {
            if (startsWith(body, "---\n") || startsWith(body, "---\r\n"))
                stop("Keep the note's original frontmatter or send only its revised body.")
            return(body)
        }
        if (startsWith(body, header)) return(body)
        if (startsWith(body, "---\n") || startsWith(body, "---\r\n"))
            stop("Keep the note's original frontmatter or send only its revised body.")
        return(paste0(header, "\n", body))
    }
    # The public ingest() writes raw sources and may auto-commit. Reuse
    # Pensar's wiki renderer in an isolated temporary workspace instead.
    stage <- tempfile("pensar-room-note-")
    if (!dir.create(stage, mode = "0700")) stop("Could not prepare the vault note.")
    on.exit(unlink(stage, recursive = TRUE), add = TRUE)
    title <- gsub("[-_]+", " ", tools::file_path_sans_ext(basename(path)))
    fields <- list(title = title, type = "summary", source = "conversation",
                   date = format(Sys.Date(), "%Y-%m-%d"), tags = "conversation")
    writer <- utils::getFromNamespace("write_wiki_page", "pensar")
    writer("note", fields, body, vault = stage, overwrite = FALSE)
    file <- file.path(stage, "wiki", "note.md")
    .room_vault_text(.room_vault_bytes(file, 65536L))
}

.room_vault_write <- function(root, path, text, revision = NULL) {
    root <- .room_vault_root(root)
    parts <- .room_vault_parts(path, write = TRUE)
    file <- .room_vault_path(root, parts, new = TRUE)
    if (!.room_vault_string(text, 65536L)) stop("Supply a non-empty note of at most 64 KiB.")
    if (!is.null(revision) && (!.room_vault_string(revision, 64L) ||
        !grepl("^[a-f0-9]{64}$", revision))) stop("Use the exact revision from vault_read.")
    if (!requireNamespace("pensar", quietly = TRUE)) stop("The Pensar note writer is unavailable.")
    # The installed Pensar parser uses the process YAML option by default.
    # Schema frontmatter is data, independently of site YAML settings.
    old <- options(yaml.eval.expr = FALSE)
    on.exit(options(old), add = TRUE)
    adopted <- utils::getFromNamespace("vault_is_adopted", "pensar")
    if (adopted(root)) stop("This adopted Pensar vault is read-only.")
    release <- .room_vault_claim(root)
    on.exit(release(), add = TRUE)

    file <- .room_vault_path(root, parts, new = TRUE)
    exists <- file.exists(file)
    before <- NULL
    existing <- NULL
    if (exists) {
        before <- .room_vault_bytes(file, 65536L)
        if (length(before) > 65536L) stop("The existing note exceeds the complete-read limit.")
        existing <- .room_vault_text(before)
    }
    if (!is.null(revision) && (!exists ||
        !identical(revision, digest::digest(before, algo = "sha256", serialize = FALSE))))
        stop("The page changed. Read it again before saving a revision.")
    note <- .room_vault_note(path, text, existing)
    if (!endsWith(note, "\n")) note <- paste0(note, "\n")
    bytes <- charToRaw(enc2utf8(note))
    if (length(bytes) > 65536L) stop("The note including metadata exceeds 64 KiB.")
    if (exists && (identical(bytes, before) || identical(existing, text)))
        return(paste("Already saved", path))
    if (exists && is.null(revision))
        stop("That wiki page already exists. Read it and supply its revision to update it.")

    stage <- tempfile(".corteza-note-", tmpdir = dirname(file))
    if (!dir.create(stage, mode = "0700")) stop("Could not prepare the vault note.")
    on.exit(unlink(stage, recursive = TRUE), add = TRUE)
    temp <- file.path(stage, "note")
    tryCatch(suppressWarnings(writeBin(bytes, temp)),
             error = function(e) stop("Could not write the temporary note."))
    if (exists && !Sys.chmod(temp, file.info(file)$mode, use_umask = FALSE))
        stop("Could not preserve the note's permissions.")
    file <- .room_vault_path(root, parts, new = TRUE)
    if (exists) {
        if (!identical(.room_vault_bytes(file, 65536L), before))
            stop("The page changed before it could be saved. Read it again.")
        published <- suppressWarnings(file.rename(temp, file))
    } else {
        # An exclusive hard link cannot replace a page another writer created.
        published <- suppressWarnings(file.link(temp, file))
    }
    if (!published) stop("The vault page could not be published. Read it again.")
    paste("Saved", path)
}
