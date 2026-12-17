source("isolate.R", local = TRUE)
local({
    ns <- asNamespace("corteza")
    root <- tempfile()
    dir.create(root)
    root <- normalizePath(root, winslash = "/")
    dir.create(file.path(root, "raw", "conversations"), recursive = TRUE)
    dir.create(file.path(root, "wiki"))
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    writeLines("Fixture", file.path(root, "schema.md"))
    ref <- paste0("raw/conversations/", strrep("a", 64L), ".md")
    writeLines("Archive reference content", file.path(root, ref))
    owner <- "@owner:example.org"
    bot <- "@bot:example.org"
    room <- "!subject:example.org"
    thread <- "$root"
    archive <- list(private = TRUE, owner = owner, bot = bot, segment = "!old:example.org", vault = ref)
    callback <- function(...) archive
    s <- new.env(parent = emptyenv())
    s$history <- list(list(role = "user", content = "Actual previous message."))
    s$room_vault <- list(root = root, owner = owner, seal = function() TRUE)
    s$room_vault_check <- function() TRUE
    old <- s$history
    # The same lookup is used in startup backfill and live delivery.
    expect_false(ns$bot_maybe_rehydrate(s, NULL, room, thread, callback))
    expect_identical(s$history, old)
    expect_identical(s$private_thread, archive)
    m <- list(id = "$reply", channel = room, thread = thread, sender = owner,
        encrypted = TRUE, sender_verified = TRUE, kind = "message",
        raw = list(content = list("m.relates_to" = list(rel_type = "m.thread", event_id = thread))))
    read <- function(message = m) {
        s$room_vault_check <- function() TRUE
        ns$.room_private_thread(s, callback, NULL, message, bot)
    }
    expect_true(grepl("Archive reference content", read()$summaries, fixed = TRUE))
    expect_identical(s$history, old)
    saved <- archive
    archive <- NULL
    expect_false(s$room_vault_check())
    expect_null(read())
    archive <- saved
    for (bad in list(list(sender_verified = FALSE), list(encrypted = FALSE), list(raw = list()),
                     list(sender = "@third:example.org"), list(thread = "$different"))) {
        invalid <- utils::modifyList(m, bad)
        if (!is.null(bad$raw)) invalid$raw <- bad$raw
        expect_false(ns$.room_private_thread_sender(archive, invalid, bot))
        expect_null(read(invalid))
        expect_false(s$room_vault_check())
    }
    archive$private <- FALSE
    expect_null(ns$bot_thread_context(callback, NULL, room, thread))
    archive$private <- TRUE
    archive$vault <- "/tmp/outside.md"
    expect_null(ns$bot_thread_context(callback, NULL, room, thread))
    dir.create(file.path(root, "raw", "matrix"))
    path <- file.path(root, "raw", "matrix", "example.md")
    writeLines("Public legacy fixture", path)
    expect_identical(ns$.room_legacy_file(root, "raw/matrix/example.md"), path)
    matrix_chat <- structure(list(), class = "chat_matrix")
    legacy <- list(segment = room, vault = "raw/matrix/example.md")
    lookup <- function(...) legacy
    expect_null(ns$bot_thread_context(lookup, matrix_chat, room, thread))
    legacy$legacy_root <- root
    expect_identical(ns$bot_thread_context(lookup, matrix_chat, room, thread)$legacy_root, root)
    for (bad in c(path, "raw/matrix/../conversations/private.md", "./raw/matrix/example.md",
                  "raw/matrix/sub/example.md", "raw/matrix/example.md\n")) {
        expect_null(ns$.room_legacy_file(root, bad))
    }
    if (.Platform$OS.type != "windows" &&
        file.symlink(file.path(root,ref), file.path(root,"raw","matrix","link.md"))) {
        expect_null(ns$.room_legacy_file(root,"raw/matrix/link.md"))
    }
    # Verify the byte boundary and suffix with both Unix and Windows archives.
    for (ending in c("\n", "\r\n")) {
        text <- paste0(strrep("\u00e9", 12001L), "tail", ending)
        writeBin(charToRaw(enc2utf8(text)), path)
        tail <- ns$.room_archive_tail(path)
        expect_true(validUTF8(tail))
        expect_equal(nchar(tail), 6000)
        expect_true(endsWith(tail, paste0("tail", ending)))
    }
})

local({
    # Clean each provider history boundary, including checkpoint compaction,
    # without dropping a real prior user message with the same body.
    ns <- asNamespace("corteza")
    data <- list(instructions = "Host policy", summaries = "Private fixture")
    old <- list(list(role = "user", content = "Prior conversation summaries:\nPrivate fixture"),
                list(role = "assistant", content = "Actual older answer"))
    heard <- list()
    args <- list(system = "Base persona", history = old, prompt = "Actual current question",
        history_callback = function(h) heard[[length(heard) + 1L]] <<- h,
        checkpoint_callback = function(h, context) list(history = h))
    tool <- list(role = "tool", content = "Actual result")
    call <- function(args) {
        stopifnot(grepl("Host policy", args$system, fixed = TRUE),
                  !grepl("Private fixture", args$system, fixed = TRUE))
        q <- list(role = "user", content = args$prompt)
        h <- c(args$history, list(q, tool))
        args$history_callback(h)
        clean <- args$checkpoint_callback(h, list())$history
        args$history_callback(clean)
        list(history = clean)
    }
    result <- ns$.room_first_call(args, data, call)
    expected <- c(old, list(list(role = "user", content = args$prompt), tool))
    expect_identical(result$history, expected)
    expect_identical(heard, list(expected, expected))
    expect_error(ns$.room_first_call(args, data, function(x) list(history = old)),
                 "Unexpected provider history")
    expect_null(ns$.room_first_call(args, data, function(x) list(history = NULL))$history)
    args$checkpoint_callback <- function(h, context) NULL
    result <- ns$.room_first_call(args, data, function(x) {
        x$checkpoint_callback(x$history, list())
        list(history = x$history)
    })
    expect_identical(result$history, old)
})
