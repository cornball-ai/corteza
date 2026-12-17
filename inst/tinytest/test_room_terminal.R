source("isolate.R", local = TRUE)
if (!requireNamespace("chat.api", quietly = TRUE)) exit_file("requires chat.api")
if ("require_complete" %in% names(formals(getFromNamespace("chat_history.chat_loopback", "chat.api")))) local({
    chat <- chat.api::chat_loopback()
    room <- chat.api::chat_channel_create(chat, "console-roles")
    bot <- "@bot:example.invalid"
    owner <- "@owner:example.invalid"
    send <- function(sender, kind, tagged) {
        chat.api::chat_send(chat, room, "Operator (terminal): quoted", kind = kind,
            identity = list(name = sender), content = list(ai.cornball.terminal_input = tagged))
    }
    send(bot, "notice", TRUE)
    send(bot, "message", TRUE)
    send(owner, "notice", TRUE)
    send(bot, "notice", FALSE)
    rows <- corteza:::.terminal_history(chat, room, bot, owner)
    expect_identical(vapply(rows, "[[", "", "actor"), c("operator", "bot", "owner", "bot"))
})
local({
    ns <- asNamespace("corteza")
    expect_true(ns$bot_is_rc_command("/rc"))
    expect_false(ns$bot_is_rc_command("/rc other"))
    expect_false(ns$bot_is_rc_command("Operator (terminal): /rc"))
    id <- ns$.terminal_id("@bot:example.invalid", "!a:example.invalid")
    expect_true(grepl("^corteza_[0-9a-f]{32}$", id))
    expect_false(identical(id, ns$.terminal_id("@bot:example.invalid", "!b:example.invalid")))
    expect_false(identical(id, ns$.terminal_id("@other:example.invalid", "!a:example.invalid")))
    table <- c("21 1 0:2 / / rw - root / rw",
               "22 1 0:2 /hostinput /in ro,nosuid - ext4 /dev/fixture rw",
               "23 1 0:2 /sub /in/nested rw - ext4 /dev/fixture rw")
    expect_true(ns$.terminal_readonly("/in/room/token", table))
    expect_false(ns$.terminal_readonly("/input/token", table))
    expect_false(ns$.terminal_readonly("/in/nested/request", table))
    expect_false(ns$.terminal_readonly("/other", table))
    if (.Platform$OS.type == "unix") {
        root <- tempfile()
        dir.create(root, mode = "0700")
        root <- normalizePath(root)
        on.exit(unlink(root, recursive = TRUE), add = TRUE)
        expect_true(ns$.terminal_path(root, TRUE))
        ns$job_write_file(file.path(root, "ok"), list(value = 1))
        expect_true(ns$.terminal_path(file.path(root, "ok")))
        if (file.symlink(file.path(root, "ok"), file.path(root, "link")))
            expect_false(ns$.terminal_path(file.path(root, "link")))
    }
})

local({
    original <- Sys.getenv("CORTEZA_TERMINAL_PROFILE", unset = NA_character_)
    on.exit(if (is.na(original)) Sys.unsetenv("CORTEZA_TERMINAL_PROFILE") else
        Sys.setenv(CORTEZA_TERMINAL_PROFILE = original))
    Sys.setenv(CORTEZA_TERMINAL_PROFILE = "fixture")
    chat <- chat.api::chat_loopback()
    channel <- chat.api::chat_channel_create(chat, "legacy")
    bot <- "@bot:example.invalid"
    owner <- "@owner:example.invalid"
    m <- list(channel = channel, sender = owner, encrypted = TRUE, sender_verified = TRUE)
    nonce <- "0123456789abcdef_ABC"
    incoming <- chat.api::chat_message("$rc", channel, owner, "/rc", Sys.time(),
        raw = list(content = list(ai.cornball.terminal_request = nonce)))
    m$terminal_request <- corteza:::bot_msg_record(incoming)$terminal_request
    expect_identical(m$terminal_request, nonce)
    id <- corteza:::.terminal_reply(new.env(), list(operators = owner), chat, m, bot)
    expect_true(length(id) == 1L)
    event <- chat.api::chat_history(chat, channel)$messages[[1L]]
    body <- event$body
    if (!"content" %in% names(formals(utils::getFromNamespace("chat_send.chat_matrix", "chat.api")))) {
        expect_true(grepl("no verified live terminal", body, fixed = TRUE))
        return(invisible(NULL))
    }
    expect_identical(event$raw$content$ai.cornball.terminal,
                     list(version = 1L, status = "unavailable", request_id = nonce))
    expect_true(grepl("start a new private conversation", body, fixed = TRUE))
    expect_false(grepl("corteza-room-terminal", body, fixed = TRUE))
    m$terminal_request <- paste0(nonce, "\n")
    corteza:::.terminal_reply(new.env(), list(operators = owner), chat, m, bot)
    events <- chat.api::chat_history(chat, channel)$messages
    expect_null(utils::tail(events, 1L)[[1L]]$raw$content$ai.cornball.terminal$request_id)
})

if (identical(Sys.info()[["sysname"]], "Linux")) local({
    # Exercise both sides of the bot's file protocol without a live room.
    ns <- asNamespace("corteza")
    saved <- list()
    patch <- function(name, fun, pkg = "chat.api") {
        saved[[length(saved) + 1L]] <<- list(name, get(name, asNamespace(pkg)), pkg)
        assignInNamespace(name, fun, pkg)
    }
    on.exit(for (x in rev(saved)) assignInNamespace(x[[1L]], x[[2L]], x[[3L]]), add = TRUE)
    root <- tempfile()
    dir.create(root, mode = "0700")
    root <- normalizePath(root)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    input <- file.path(root, "in")
    output <- file.path(root, "out")
    bot <- "@bot:example.invalid"
    owner <- "@owner:example.invalid"
    room <- "!fixture:example.invalid"
    id <- ns$.terminal_id(bot, room)
    from <- file.path(input, id)
    to <- file.path(output, id)
    for (p in c(input, output, from, to)) dir.create(p, mode = "0700")
    env <- Sys.getenv(c("CORTEZA_TERMINAL_INPUT", "CORTEZA_TERMINAL_OUTPUT"), unset = NA)
    on.exit({
        Sys.unsetenv(names(env))
        if (any(!is.na(env))) do.call(Sys.setenv, as.list(env[!is.na(env)]))
    }, add = TRUE)
    Sys.setenv(CORTEZA_TERMINAL_INPUT = input, CORTEZA_TERMINAL_OUTPUT = output)
    patch(".terminal_readonly", function(...) TRUE, "corteza")
    chat <- structure(list(), class = "chat_matrix")
    cfg <- list(operators = owner)
    sessions <- new.env(parent = emptyenv())
    s <- sessions$room <- new.env(parent = emptyenv())
    members <- stats::setNames(c("join", "join"), c(bot, owner))
    patch("chat_channel_info", function(...) list(id = room, audience = list(
        room_type = "", join_rule = "invite", history_visibility = "joined",
        membership = members, third_party_invites = character())))
    patch("chat_get_state", function(...) list(algorithm = "m.megolm.v1.aes-sha2"))
    patch("chat_capabilities", function(...) list(e2ee = TRUE))
    event <- function(id, text, verified = TRUE, encrypted = TRUE) {
        list(id = id, body = text, sender = owner, channel = room, kind = "message",
             encrypted = encrypted, sender_verified = verified)
    }
    m <- event("$ok", "/rc")
    rows <- list(event("$old", "past"), event("$clear", "/clear"), m,
                 event("$forged", "forged", FALSE), event("$plain", "plain", TRUE, FALSE))
    patch("chat_history", function(..., limit, require_complete) {
        stopifnot(identical(limit, 100L), isTRUE(require_complete))
        list(messages = rows, complete = TRUE, cursor = "older")
    })
    expect_null(ns$.terminal_available(cfg, chat, m, bot))
    ns$job_write_file(file.path(from, "pane.json"), list(session = id, room = room, bot = bot,
        owner = owner, instance = strrep("f", 32L), host = "fixture"))
    # The fake transport implements structured sends even on older chat.api.
    # Keep the installed Matrix method and its S3 registration intact.
    patch(".room_content_supported", function(chat) TRUE, "corteza")
    ack <- "error"
    acknowledge <- function(..., content) {
        stopifnot(identical(content$ai.cornball.terminal$status, "ready"),
                  is.null(s$operator_terminal))
        if (identical(ack, "error")) stop("ready reply failed")
        if (identical(ack, "changed")) members["@another:example.invalid"] <<- "join"
        if (identical(ack, "cleared")) rows <<- c(rows, list(event("$again", "/clear")))
        ack
    }
    patch("chat_send", acknowledge)
    request <- function() ns$.terminal_reply(s, cfg, chat, m, bot)
    expect_error(request(), "ready reply failed")
    expect_length(list.files(to), 0L)
    ack <- NULL
    expect_null(request())
    expect_null(s$operator_terminal)
    expect_length(list.files(to), 0L)
    for (ack in c("", NA_character_)) {
        expect_null(request())
        expect_null(s$operator_terminal)
        expect_length(list.files(to), 0L)
    }
    ack <- "changed"
    expect_identical(request(), ack)
    expect_null(s$operator_terminal)
    expect_length(list.files(to), 0L)
    members <- members[c(bot, owner)]
    original <- rows
    ack <- "cleared"
    expect_identical(request(), ack)
    folder <- file.path(to, s$operator_terminal$token)
    expect_length(ns$job_read_file(file.path(folder, "history.json"))$rows, 0L)
    rows <- original
    write <- ns$job_write_file
    fail <- TRUE
    patch("job_write_file", function(path, x) {
        if (fail && identical(basename(path), "active.json") && !is.null(x$token))
            stop("failed to activate")
        write(path, x)
    }, "corteza")
    ack <- "$no-disk"
    expect_identical(request(), ack)
    expect_null(s$operator_terminal)
    expect_identical(ns$job_read_file(file.path(to, "active.json"))$status, "closed")
    expect_length(list.files(to, pattern = "^20"), 0L)
    fail <- FALSE
    ack <- "$ready"
    expect_identical(request(), ack)
    token <- s$operator_terminal$token
    view <- file.path(to, token)
    history <- ns$job_read_file(file.path(view, "history.json"))
    expect_identical(vapply(history$rows, "[[", "", "id"), "$ok")
    expect_error(ns$.terminal_history(chat, room, bot, owner, "$missing"), "lost its history")
    sent <- character()
    patch("chat_send", function(client, channel, text, kind, content) {
        stopifnot(channel == room, kind == "notice", isTRUE(content$ai.cornball.terminal_input))
        sent <<- c(sent, text)
        "$notice"
    })
    ns$job_write_file(file.path(from, paste0(token, "-00000001.json")),
                      list(token = token, text = "/clear"))
    rows <- c(rows, list(event("$next", "next")))
    tick <- function() ns$.terminal_tick(chat, cfg, sessions, bot)
    prompt <- tick()
    expect_length(prompt, 1L)
    expect_identical(sent, "Operator (terminal): /clear")
    expect_true(inherits(prompt[[1L]], "corteza_terminal_input"))
    expect_equal(ns$job_read_file(file.path(to, "active.json"))$seq, 1L)
    delta <- file.path(view, "000000000001.json")
    expect_identical(ns$job_read_file(delta)$rows[[1L]]$id, "$next")
    unlink(delta)
    rows <- c(rows, list(event("$more", "next page")))
    expect_length(tick(), 0L)
    expect_true(file.exists(file.path(view, "000000000002.json")))
    expect_length(sent, 1L)
    members["@another:example.invalid"] <- "join"
    expect_length(tick(), 0L)
    expect_null(s$operator_terminal)
    expect_length(list.files(view), 0L)
    expect_identical(ns$job_read_file(file.path(to, "active.json"))$status, "closed")
    members <- members[c(bot, owner)]
    patch("chat_send", acknowledge)
    expect_identical(request(), ack)
    old <- s$operator_terminal$token
    expect_identical(request(), ack)
    expect_false(file.exists(file.path(to, old, "history.json")))
    s$operator_terminal$expires <- 0
    expect_length(tick(), 0L)
    expect_null(s$operator_terminal)
    expect_identical(request(), ack)
    ns$job_write_file(file.path(from, paste0(s$operator_terminal$token, "-00000001.json")),
                      list(token = s$operator_terminal$token, text = "only once"))
    attempts <- 0L
    patch("chat_send", function(...) {
        attempts <<- attempts + 1L
        stop("ambiguous response")
    })
    expect_length(tick(), 0L)
    expect_length(tick(), 0L)
    expect_equal(attempts, 1L)
    expect_null(s$operator_terminal)
})
