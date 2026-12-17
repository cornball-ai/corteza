# A host terminal serves one explicitly enrolled bot/owner/room. The bot reads
# its inputs from a read-only host mount. Only the existing Matrix loop sends,
# receives and decrypts messages. A separate writable mount carries the view.
.terminal_id <- function(bot, room) {
    paste0("corteza_", substr(digest::digest(paste(bot, room, sep = "\n"),
           algo = "sha256", serialize = FALSE), 1L, 32L))
}

.terminal_string <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)

bot_is_rc_command <- function(body) identical(trimws(body), "/rc")

.terminal_owner <- function(chat, cfg, room, bot) {
    if (!inherits(chat, "chat_matrix")) return(NULL)
    info <- chat.api::chat_channel_info(chat, room, audience = TRUE)
    a <- info$audience
    if (!identical(info$id, room) || !identical(a$room_type, "") ||
        !identical(a$join_rule, "invite") || !identical(a$history_visibility, "joined") ||
        !identical(a$third_party_invites, character()) || !is.character(a$membership) ||
        is.null(names(a$membership)) || anyDuplicated(names(a$membership)) ||
        !all(a$membership %in% c("join", "leave", "ban"))) return(NULL)
    members <- names(a$membership)[a$membership == "join"]
    owner <- setdiff(members, bot)
    if (length(members) == 2L && bot %in% members && length(owner) == 1L &&
        owner %in% bot_operators(cfg)) owner
}

.terminal_path <- function(path, directory = FALSE) {
    if (!.terminal_string(path) || !startsWith(path, "/") ||
        !identical(normalizePath(path, mustWork = FALSE), path) || !file.exists(path)) return(FALSE)
    info <- file.info(path)
    isTRUE(info$isdir == directory) && identical(info$uname, Sys.info()[["effective_user"]]) &&
        bitwAnd(info$mode, 63L) == 0L && (directory || utils::file_test("-f", path))
}

.terminal_readonly <- function(path, mounts = readLines("/proc/self/mountinfo", warn = FALSE)) {
    # Mode 0400 alone is insufficient: the bot may own the file and can chmod it.
    fields <- strsplit(mounts, " ", fixed = TRUE)
    dirs <- vapply(fields, "[[", "", 5L)
    dirs <- gsub("\\040", " ", dirs, fixed = TRUE)
    matches <- which(dirs == "/" | dirs == path | startsWith(path, paste0(dirs, "/")))
    if (!length(matches)) return(FALSE)
    nearest <- matches[which.max(nchar(dirs[matches]))]
    "ro" %in% strsplit(fields[[nearest]][[6L]], ",", fixed = TRUE)[[1L]]
}

.terminal_target <- function(cfg, chat, room, bot) {
    input <- Sys.getenv("CORTEZA_TERMINAL_INPUT")
    output <- Sys.getenv("CORTEZA_TERMINAL_OUTPUT")
    id <- .terminal_id(bot, room)
    from <- file.path(input, id)
    to <- file.path(output, id)
    file <- file.path(from, "pane.json")
    if (!nzchar(input) || !nzchar(output) || !.terminal_path(input, TRUE) || !.terminal_readonly(input) ||
        !.terminal_path(from, TRUE) || !.terminal_readonly(from) ||
        !.terminal_path(file) || !.terminal_readonly(file) ||
        !.terminal_path(output, TRUE) || !.terminal_path(to, TRUE)) return(NULL)
    pane <- job_read_file(file)
    age <- as.numeric(difftime(Sys.time(), file.mtime(file), units = "secs"))
    if (age < 0 || age > 20 || !identical(pane$room, room) || !identical(pane$bot, bot) ||
        !identical(pane$session, id) || !.terminal_string(pane$host) ||
        !grepl("^[A-Za-z0-9][A-Za-z0-9_-]{0,62}$", pane$host) ||
        !.terminal_string(pane$instance) || !grepl("^[0-9a-f]{32}$", pane$instance) ||
        !isTRUE(chat.api::chat_capabilities(chat)$e2ee) ||
        !identical(chat.api::chat_get_state(chat, room, "m.room.encryption")$algorithm,
                   "m.megolm.v1.aes-sha2")) return(NULL)
    owner <- .terminal_owner(chat, cfg, room, bot)
    if (is.null(owner) || !identical(owner, pane$owner)) return(NULL)
    list(pane = pane, from = from, to = to)
}

.terminal_history <- function(chat, room, bot, owner, after = NULL) {
    # One page per refresh. A redacted or old anchor ends the handoff.
    page <- chat.api::chat_history(chat, room, limit = 100L, require_complete = TRUE)
    if (!isTRUE(page$complete)) stop("This adapter cannot verify room history.", call. = FALSE)
    rows <- Filter(function(x) identical(x$channel, room) && is.null(x$thread) &&
        (!inherits(chat, "chat_matrix") || (isTRUE(x$encrypted) && isTRUE(x$sender_verified))) &&
        x$kind %in% c("message", "notice", "emote") && x$sender %in% c(bot, owner) &&
        .terminal_string(x$id) && .terminal_string(x$body), utils::tail(page$messages, 100L))
    if (!is.null(after)) {
        hit <- match(after, vapply(rows, "[[", "", "id"))
        if (is.na(hit)) stop("Room terminal lost its history position.")
        rows <- rows[seq_along(rows) > hit]
    }
    cleared <- which(vapply(rows, function(x) identical(x$sender, owner) &&
        identical(trimws(x$body), "/clear"), FALSE))
    if (length(cleared)) rows <- rows[seq_along(rows) > max(cleared)]
    lapply(rows, function(x) {
        operator <- identical(x$sender, bot) && identical(x$kind, "notice") &&
            is.list(x$raw) && is.list(x$raw$content) &&
            isTRUE(x$raw$content[["ai.cornball.terminal_input"]])
        list(id = x$id, sender = x$sender, text = x$body,
             actor = if (operator) "operator" else if (identical(x$sender, owner)) "owner" else "bot")
    })
}

# Only the host can discard inputs. Each connection owns a separate view.
.terminal_purge <- function(to, token, from = NULL) {
    if (is.null(token)) return(invisible(NULL))
    job_check_id(token)
    view <- file.path(to, token)
    if (.terminal_path(view, TRUE)) {
        files <- list.files(view, "^(history|[0-9]{12})[.]json$", full.names = TRUE)
        unlink(files, expand = FALSE)
        # Only remove an empty directory. Never recurse into unrecognised files.
        if (nzchar(Sys.which("rmdir"))) {
            system2("rmdir", shQuote(view), stdout = FALSE, stderr = FALSE)
        }
    }
    if (!is.null(from) && .terminal_path(from, TRUE)) {
        pattern <- paste0("^", token, "-[0-9]{8}[.]json$")
        unlink(list.files(from, pattern, full.names = TRUE), expand = FALSE)
    }
    invisible(NULL)
}

.terminal_close <- function(session) {
    a <- session$operator_terminal
    if (is.null(a)) return(invisible(NULL))
    session$operator_terminal <- NULL
    try({
        .terminal_purge(a$to, a$token)
        state <- file.path(a$to, "active.json")
        if (.terminal_path(state) && identical(job_read_file(state)$token, a$token)) {
            job_write_file(state, list(status = "closed", instance = a$instance))
        }
    }, silent = TRUE)
    invisible(NULL)
}

.terminal_available <- function(cfg, chat, m, bot) {
    if (!is.null(m$thread) || !isTRUE(m$encrypted) || !isTRUE(m$sender_verified) ||
        !m$sender %in% bot_operators(cfg)) return(NULL)
    t <- .terminal_target(cfg, chat, m$channel, bot)
    if (is.null(t) || !identical(t$pane$owner, m$sender)) return(NULL)
    rows <- .terminal_history(chat, m$channel, bot, m$sender)
    fresh <- .terminal_target(cfg, chat, m$channel, bot)
    if (is.null(fresh) || !identical(fresh$pane, t$pane)) return(NULL)
    list(target = list(version = 1L, status = "ready", host = t$pane$host,
                       session = t$pane$session), endpoint = t, rows = rows)
}

# Refresh the view after the ready reply. A clear, membership change or
# pane replacement can happen while the server acknowledges the message.
.terminal_activate <- function(session, cfg, chat, m, bot, proposal) {
    fresh <- .terminal_available(cfg, chat, m, bot)
    t <- fresh$endpoint
    if (is.null(t) || !identical(t, proposal$endpoint)) return(invisible(FALSE))
    rows <- fresh$rows
    active <- list(instance = t$pane$instance, owner = m$sender, bot = bot, room = m$channel, to = t$to,
                   token = job_new_id(), expires = as.numeric(Sys.time()) + 3600, seq = 0L,
                   last = if (length(rows)) utils::tail(rows, 1L)[[1L]]$id)
    dir <- file.path(t$to, active$token)
    if (!dir.create(dir, mode = "0700", showWarnings = FALSE)) return(NULL)
    active$delta <- 0L
    tryCatch({
        job_write_file(file.path(dir, "history.json"), list(token = active$token, rows = rows))
        job_write_file(file.path(t$to, "active.json"), active)
    }, error = function(e) {
        .terminal_purge(t$to, active$token)
        stop(e)
    })
    session$operator_terminal <- active
    invisible(TRUE)
}

.terminal_reply <- function(session, cfg, chat, m, bot) {
    if (!isTRUE(m$encrypted) || !isTRUE(m$sender_verified) ||
        !m$sender %in% bot_operators(cfg)) return(NULL)
    supports <- tryCatch("content" %in% names(formals(utils::getFromNamespace(
        "chat_send.chat_matrix", "chat.api"))), error = function(e) FALSE)
    if (is.null(m$thread)) .terminal_close(session)
    proposal <- if (supports && is.null(m$thread)) {
        tryCatch(.terminal_available(cfg, chat, m, bot), error = function(e) NULL)
    }
    target <- proposal$target
    if (is.null(target)) target <- list(version = 1L, status = "unavailable")
    request <- m$terminal_request
    if (.terminal_string(request) && grepl("^[A-Za-z0-9_-]{16,128}\\z", request, perl = TRUE)) {
        target$request_id <- request
    }
    text <- if (identical(target$status, "ready")) "Terminal found. Wait for Connected in the pane." else
        "This conversation has no verified live terminal."
    if (!is.null(m$thread)) {
        text <- "Terminal handoff is unavailable for Matrix threads. The main room has a separate conversation."
    } else if (identical(target$status, "unavailable") && supports) {
        profile <- Sys.getenv("CORTEZA_TERMINAL_PROFILE")
        if (grepl("^[a-z][a-z0-9_-]{0,39}$", profile) &&
            grepl("^![a-zA-Z0-9_.:=-]+$", m$channel) &&
            identical(tryCatch(.terminal_owner(chat, cfg, m$channel, bot), error = function(e) NULL), m$sender)) {
            text <- paste0(text, " On the SSH host, run\ncorteza-room-terminal ", profile,
                           " '", m$channel, "'\nThen send /rc again.")
        } else if (nzchar(profile)) {
            text <- paste("Please start a new private conversation with this bot",
                          "and send /rc there.")
        }
    }
    if (!supports) return(bot_reply_send(chat, m$channel, text, thread = m$thread))
    thread <- if (isTRUE(chat.api::chat_capabilities(chat)$threads)) m$thread
    id <- bot_event_id(chat.api::chat_send(chat, m$channel, text, thread = thread,
                       content = list(ai.cornball.terminal = target)))
    if (!.terminal_string(id)) return(NULL)
    if (!is.null(proposal)) {
        # Preserve the reply ID even when a final check or local write fails.
        tryCatch(.terminal_activate(session, cfg, chat, m, bot, proposal),
                 error = function(e) FALSE)
    }
    id
}

.terminal_tick <- function(chat, cfg, sessions, bot) {
    if (is.null(sessions) || !nzchar(Sys.getenv("CORTEZA_TERMINAL_INPUT"))) return(list())
    input <- list()
    for (s in bot_sessions_list(sessions)) {
        a <- s$operator_terminal
        if (is.null(a)) next
        item <- tryCatch({
            t <- .terminal_target(cfg, chat, a$room, bot)
            if (is.null(t) || !identical(t$pane$instance, a$instance) ||
                !identical(t$pane$owner, a$owner) || as.numeric(Sys.time()) >= a$expires) {
                stop("Terminal authorization ended.")
            }
            if (!identical(a$to, t$to)) stop("Terminal directory changed.")
            view <- .terminal_history(chat, a$room, bot, a$owner, a$last)
            file <- file.path(t$from, sprintf("%s-%08d.json", a$token, a$seq + 1L))
            pending <- file.exists(file)
            if (length(view) || pending) {
                fresh <- .terminal_target(cfg, chat, a$room, bot)
                if (is.null(fresh) || !identical(fresh$pane, t$pane)) stop("Terminal authorization ended.")
            }
            if (length(view)) {
                a$last <- utils::tail(view, 1L)[[1L]]$id
                dir <- file.path(t$to, a$token)
                if (!.terminal_path(dir, TRUE)) stop("Insecure terminal view.")
                a$delta <- a$delta + 1L
                job_write_file(file.path(dir, sprintf("%012d.json", a$delta)), list(rows = view))
            }
            prompt <- NULL
            if (pending) {
                a$seq <- a$seq + 1L
                if (!.terminal_path(file) || !.terminal_readonly(file)) stop("Insecure input.")
                req <- job_read_file(file)
                if (!identical(req$token, a$token) || !.terminal_string(req$text) ||
                    nchar(req$text, type = "bytes") > 8192L) stop("Invalid terminal input.")
                text <- paste0("Operator (terminal): ", req$text)
                text <- .redact_text(text, c(.chat_secrets(chat), s$secret_values))
                # Consume before any send. An ambiguous send is never retried.
                s$operator_terminal <- a
                id <- bot_event_id(chat.api::chat_send(chat, a$room, text, kind = "notice",
                                   content = list(ai.cornball.terminal_input = TRUE)))
                if (!.terminal_string(id)) stop("Matrix did not acknowledge the terminal notice.")
                prompt <- chat.api::chat_message(id, a$room, a$owner, text, Sys.time())
                class(prompt) <- c("corteza_terminal_input", class(prompt))
            }
            s$operator_terminal <- a
            job_write_file(file.path(t$to, "active.json"), a)
            prompt
        }, error = function(e) {
            .terminal_close(s)
            NULL
        })
        if (!is.null(item)) input[[length(input) + 1L]] <- item
    }
    input
}
