source("isolate.R", local = TRUE)
if (!requireNamespace("chat.api", quietly = TRUE) ||
    !requireNamespace("mx.client", quietly = TRUE) ||
    !requireNamespace("pensar", quietly = TRUE)) exit_file("needs Matrix and pensar")

local({
    ns <- asNamespace("corteza")
    root <- tempfile("vault-room-")
    dir.create(root)
    root <- normalizePath(root, winslash = "/", mustWork = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    Sys.setenv(CORTEZA_STATE_DIR = file.path(root, "state"),
               XDG_CONFIG_HOME = file.path(root, "config"), R_USER_CONFIG_DIR = file.path(root, "config"))
    cfg <- list(user_id = "@bot:example.org", device_id = "TEST", token = "fixture",
                operators = "@owner:example.org", server = "https://matrix.invalid",
                provider = "ollama", model = "test")
    room <- "!fresh:example.org" # No canonical DM is configured.
    instance <- file.path(root, "instance")
    vault <- file.path(root, "registered")
    dir.create(instance)
    dir.create(vault)
    dir.create(file.path(vault, "wiki"))
    dir.create(file.path(vault, "raw"))
    writeLines("Fixture vault", file.path(vault, "schema.md"))
    hook <- function() list(instance = instance, vault = vault)
    expect_true("instance_vault" %in% corteza::bot_hook_names())
    expect_null(ns$.room_vault_scope(function() list(instance = instance, vault = root)))
    expect_null(ns$.room_vault_scope(function() list(instance = instance, vault = instance)))
    expect_null(ns$.room_vault_scope(function() list(instance = instance, vault = "wiki")))
    expect_null(ns$.room_vault_scope(function() list(instance = instance, vault_path = vault)))

    members <- stats::setNames(c("join", "join"), c(cfg$user_id, cfg$operators))
    info <- function(room) list(id = room, audience = list(room_type = "", join_rule = "invite",
        history_visibility = "joined", membership = members, third_party_invites = character()))
    sent <- character()
    record <- function(text) {
        sent <<- c(sent, text)
        paste0("$sent", length(sent))
    }
    chat <- ns$bot_chat_client(cfg, save_cursor = FALSE,
        .members = function(...) names(members)[members == "join"],
        .info = function(...) list(), .get_state = function(...) NULL,
        .state = function(...) "$state", .read = function(...) TRUE,
        .typing = function(...) TRUE,
        .send = function(client, text, ...) record(text),
        .rich = function(session, room_id, body, ...) record(body))
    patched <- list()
    patch <- function(name, fn, pkg = "corteza") {
        patched[[length(patched) + 1L]] <<- list(name, get(name, asNamespace(pkg)), pkg)
        assignInNamespace(name, fn, pkg)
    }
    on.exit(for (x in rev(patched)) assignInNamespace(x[[1L]], x[[2L]], x[[3L]]), add = TRUE)
    patch("chat_channel_info", function(client, channel, ...) info(channel), "chat.api")
    s <- corteza::new_session("matrix", provider = "ollama", model_map = list(cloud = "test"))
    s$cwd <- ns$bot_scratch_cwd()
    s$unbound <- TRUE
    ns$talker_enable(s, list(model = "test"))
    s$web_search <- TRUE
    bind <- function(filter = NULL, callback = hook, where = room, sender = cfg$operators) {
        ns$.room_vault_bind(s, callback, cfg, function() chat, where, cfg$user_id, sender, filter)
    }
    tools <- function(session = s) vapply(ns$session_request_parts(session)$tools, "[[", "", "name")
    allowed <- c("vault_search", "vault_read", "vault_write")
    scoped <- function(owner, workspace) {
        if (identical(owner, cfg$operators) && is.null(workspace))
            list(instance = instance, vault = vault, read_only = TRUE, archive = vault)
    }
    expect_true(bind(callback = scoped))
    expect_identical(tools(), c("vault_search", "vault_read"))
    expect_false("vault_write" %in% s$room_vault$tools)
    restricted <- ns$.make_tool_handler(s, function(...) stop("generic executor called"))
    for (name in c("vault_write", "write_file", "run_r", "bash")) {
        expect_true(grepl("unavailable", restricted(name, list())))
    }
    for (bad in list("TRUE", 1L, NA, c(TRUE, FALSE))) {
        expect_null(ns$.room_vault_scope(function() c(hook(), list(read_only = bad))))
    }
    expect_null(ns$.room_vault_scope(function() c(hook(), list(read_only = TRUE))))
    bound <- function(workspace, owner) {
        if (identical(workspace, instance) && identical(owner, cfg$operators))
            list(instance = instance, vault = vault, read_only = TRUE, archive = vault)
    }
    expect_true(ns$.room_vault_scope(bound, cfg$operators, instance)$read_only)
    expect_true(bind())
    expect_identical(tools(), allowed)
    expect_true(ns$.session_web_search(s))
    expect_null(ns$.prefix_tool(s, "read_file"))
    h <- ns$.make_tool_handler(s, function(...) stop("generic executor called"))
    for (name in c("read_file", "run_r", "bash", "delegate", "ask_room", "edit_context")) {
        expect_true(grepl("unavailable", h(name, list())))
    }
    path <- "wiki/Music.md"
    note <- function(text, revision = NULL) {
        args <- list(path = path, text = text)
        if (!is.null(revision)) args$revision <- revision
        h("vault_write", args)
    }
    s$dry_run <- TRUE
    expect_true(grepl("Dry run", note("dry run")))
    expect_false(file.exists(file.path(vault, path)))
    s$dry_run <- FALSE
    note("Fixture likes jazz.")
    expect_true(file.exists(file.path(vault, path)))
    expect_true(s$room_vault_used)
    read <- h("vault_read", list(path = path))
    expect_true(grepl("Fixture likes jazz", read))
    if ("recall_read" %in% getNamespaceExports("pensar")) {
        for (line in list(-1, 1.5, Inf, c(1, 2), "1")) {
            expect_error(corteza:::.room_vault_read(vault, path, line), "positive line")
        }
        passage <- h("vault_read", list(path = path, line = 1L))
        expect_true(grepl("1  ---", passage, fixed = TRUE))
        expect_false(grepl("Revision:", passage, fixed = TRUE))
    }
    expect_true(grepl("wiki/Music.md", h("vault_search", list(query = "jazz")), fixed = TRUE))
    writeLines("hidden-header-word", file.path(vault, "wiki", "AGENTS.md"))
    expect_identical(corteza:::.room_vault_search(vault, "hidden-header-word"),
                     "No matching vault pages.")
    if (.Platform$OS.type == "unix") {
        outside <- tempfile(fileext = ".md")
        on.exit(unlink(outside), add = TRUE)
        writeLines("outside-link-word", outside)
        stopifnot(file.symlink(outside, file.path(vault, "wiki", "Alias.md")))
        expect_identical(corteza:::.room_vault_search(vault, "outside-link-word"),
                         "No matching vault pages.")
    }
    revision <- sub(".*Revision: ([a-f0-9]{64}).*", "\\1", read)
    expect_true(grepl("^[0-9a-f]{64}$", revision))
    note("Fixture likes blues.", revision)
    expect_true(grepl("blues", h("vault_read", list(path = path))))
    note("Stale fixture.", revision)
    expect_false(any(grepl("Stale", readLines(file.path(vault, path)))))

    s$plan_mode <- TRUE
    expect_true(grepl("denied", note("plan write")))
    s$plan_mode <- FALSE
    s$config$permissions <- list(vault_write = "deny")
    expect_true(grepl("denied", note("denied write")))
    s$config$permissions <- list(vault_write = "ask")
    expect_true(grepl("declined", note("declined write")))
    s$config$permissions <- NULL
    opt <- options(corteza.personal_paths = file.path(vault, "wiki"))
    on.exit(options(opt), add = TRUE)
    expect_true(grepl("denied", note("personal write")))
    s$recent_classes <- character()
    h("vault_search", list(query = "jazz"))
    expect_true("personal" %in% s$recent_classes)
    options(opt)
    s$recent_classes <- character()
    expect_true(bind("vault_read"))
    expect_identical(tools(), "vault_read")
    expect_true(grepl("unavailable", note("filtered write")))
    expect_true(bind())
    ns$session_request_prefix(s, ns$.room_vault_schemas("vault_read"))
    expect_true(grepl("unavailable", note("caller-filtered write")))
    tools()
    members["@other:example.org"] <- "invite"
    expect_true(grepl("unavailable", h("vault_read", list(path = path))))
    expect_false(ns$.room_vault_check(s))
    # llm.api swallows ordinary errors in its request observer. A cancellation
    # condition must cross that boundary and abort the next model request.
    stopped <- ns$.turn_request_callback(s, NULL)
    expect_true(tryCatch({ stopped(list(phase = "start")); FALSE }, corteza_stop = function(e) TRUE))
    expect_false(bind())
    members <- members[1L:2L]
    expect_false(bind(sender = "@stranger:example.org"))
    expect_false(bind(callback = NULL))
    expect_true(bind())
    s$room_vault_check <- NULL
    expect_false(ns$.room_vault_check(s))

    other <- "!other:example.org"
    s$room_vault_used <- FALSE
    expect_true(bind(callback = NULL, where = other))
    expect_null(s$room_vault)
    for (binding in list(list(state = "none"), list(state = "unknown"),
                         list(state = "bound", dir = instance), list(state = "bound", dir = "missing"))) {
        ns$bot_room_state_write(cfg, other, list(binding = binding))
        expect_true(bind(where = other))
        expect_null(s$room_vault)
    }
    # Exercise the actual bot_poll boundaries, including restart and backfill.
    # The model double uses the session's advertised tools and real executor.
    sessions <- ns$bot_new_session_registry()
    private <- "!poll:example.org"
    incoming <- NULL
    calls <- backfills <- 0L
    change_during_turn <- FALSE
    patch("bot_load_config", function(...) cfg)
    patch("bot_chat_client", function(...) chat)
    patch("chat_poll", function(...) list(first_run = FALSE, messages = list(incoming),
        invites = list(), reactions = list()), "chat.api")
    patch("chat_channels", function(...) private, "chat.api")
    patch("chat_history", function(...) {
        backfills <<- backfills + 1L
        list(messages = list())
    }, "chat.api")
    patch("bot_run_turn_in_cwd", function(prompt, session) {
        calls <<- calls + 1L
        stopifnot(identical(tools(session), allowed))
        handler <- ns$.make_tool_handler(session)
        result <- handler("vault_read", list(path = path))
        stopifnot(grepl("Fixture likes blues", result))
        if (change_during_turn) members["@other:example.org"] <<- "invite"
        paste("PRIVATE-POLL-RESULT", result)
    })
    poll <- function(id) {
        incoming <<- chat.api::chat_message(id = id, channel = private, sender = cfg$operators,
                                            body = "Read my note", ts = Sys.time())
        corteza::bot_poll(sessions = sessions, timeout = 0, system = "fixture",
                          hooks = list(instance_vault = hook))
    }
    expect_equal(poll("$first"), 1L)
    expect_true(any(grepl("PRIVATE-POLL-RESULT", sent)))
    incoming <- chat.api::chat_message(id = "$capture", channel = private, sender = cfg$operators,
                                        body = "A short idea\nvault", ts = Sys.time())
    incoming$encrypted <- incoming$sender_verified <- TRUE
    captured <- NULL
    save <- function(text, root) {
        stopifnot(identical(root, vault))
        captured <<- text
        "raw/articles/saved-note.md"
    }
    expect_equal(corteza::bot_poll(sessions = sessions, timeout = 0, system = "fixture",
                 hooks = list(instance_vault = hook, vault_capture = save)), 1L)
    expect_equal(captured, "A short idea")
    expect_true(any(grepl("Saved raw/articles/saved-note.md", sent, fixed = TRUE)))
    sent <- character()
    change_during_turn <- TRUE
    expect_equal(poll("$during"), 0L)
    expect_false(any(grepl("PRIVATE-POLL-RESULT|likes blues", sent)))
    expect_equal(calls, 2L)
    sessions <- ns$bot_new_session_registry()
    expect_equal(poll("$after-restart"), 0L)
    expect_equal(calls, 2L)
    ns$bot_backfill_sessions(chat, sessions, cfg)
    expect_equal(backfills, 0L)
    members <- members[1L:2L]
    ns$bot_backfill_sessions(chat, sessions, cfg)
    expect_equal(backfills, 1L)
})
