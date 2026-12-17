source("isolate.R", local = TRUE)
if (!requireNamespace("chat.api", quietly = TRUE) ||
    !requireNamespace("mx.client", quietly = TRUE)) exit_file("requires Matrix")

local({
    ns <- asNamespace("corteza")
    root <- tempfile("first-question-")
    dir.create(root)
    root <- normalizePath(root, winslash = "/", mustWork = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    Sys.setenv(CORTEZA_STATE_DIR = file.path(root, "state"),
               R_USER_CONFIG_DIR = file.path(root, "config"))
    bot <- "@bot:example.org"
    owner <- "@owner:example.org"
    room <- "!new:example.org"
    cfg <- list(user_id = bot, device_id = "TEST", token = "fixture", operators = owner,
                server = "https://example.invalid", provider = "ollama", model = "fixture")
    instance <- file.path(root, "instance")
    vault <- file.path(instance, "vault")
    dir.create(vault, recursive = TRUE)
    cfg$models <- "chosen-fixture ollama"
    base <- "Existing bot persona."
    team <- "Registered instance policy."
    memory <- "Synthetic private memory."
    marker <- list(state = "conversation", bot = bot)
    encryption <- "m.megolm.v1.aes-sha2"
    members <- stats::setNames(c("join", "join"), c(bot, owner))
    creator <- owner
    sent <- character()
    send <- function(text) {
        sent <<- c(sent, text)
        paste0("$sent", length(sent))
    }
    chat <- ns$bot_chat_client(cfg, save_cursor = FALSE,
        .members = function(...) names(members)[members == "join"],
        .info = function(...) list(),
        .get_state = function(s, room, type, ...) switch(type,
            "ai.cornball.lifecycle" = marker, "m.room.encryption" = list(algorithm = encryption)),
        .state = function(...) "$state", .read = function(...) TRUE, .typing = function(...) TRUE,
        .send = function(client, text, ...) send(text),
        .rich = function(session, room_id, body, ...) send(body))
    saved <- list()
    patch <- function(name, fn, pkg = "corteza") {
        saved[[length(saved) + 1L]] <<- list(name, get(name, asNamespace(pkg)), pkg)
        assignInNamespace(name, fn, pkg)
    }
    on.exit(for (x in rev(saved)) assignInNamespace(x[[1L]], x[[2L]], x[[3L]]), add = TRUE)
    patch("bot_load_config", function(...) cfg)
    patch("bot_chat_client", function(...) chat)
    patch("chat_channel_info", function(client, channel, ...) list(id = channel,
        audience = list(creator = creator, room_type = "", join_rule = "invite",
            history_visibility = "joined", membership = members, third_party_invites = character())),
        "chat.api")
    incoming <- NULL
    patch("chat_poll", function(...) list(first_run = FALSE,
        messages = if (is.null(incoming)) list() else list(incoming),
        invites = list(), reactions = list()), "chat.api")
    message <- function(id, text, sender = owner, thread = NULL, first = FALSE) {
        chat.api::chat_message(id, room, sender, text, ts = Sys.time(), thread = thread,
            encrypted = TRUE, sender_verified = TRUE,
            raw = list(content = list(ai.cornball.first_prompt = first)))
    }
    history <- list()
    visible_create <- FALSE
    patch("chat_history", function(client, channel, ..., require_complete = FALSE) {
        list(messages = history, complete = require_complete, creator = if (visible_create) creator)
    }, "chat.api")
    patch("chat_channels", function(...) room, "chat.api")
    systems <- prompts <- histories <- list()
    used_models <- character()
    patch("agent", function(prompt, system, tools, history, history_callback,
                            model, provider = "ollama", ...) {
        systems[[length(systems) + 1L]] <<- system
        used_models <<- c(used_models, model)
        prompts[[length(prompts) + 1L]] <<- prompt
        histories[[length(histories) + 1L]] <<- if (is.null(history)) list() else history
        tool_names <<- vapply(tools, "[[", "", "name")
        h <- c(history, list(list(role = "user", content = prompt),
            list(role = "assistant", content = "Public answer.")))
        history_callback(h)
        list(content = "Public answer.", model = model, provider = provider, history = h, turns = 1L,
             usage = list(input_tokens = 1L, output_tokens = 1L))
    }, "llm.api")
    tool_names <- character()
    sessions <- ns$bot_new_session_registry()
    hooks <- list(instance_vault = function() list(instance = instance, vault = vault),
        first_turn_context = function(chat, room_id, sender, topic) {
            calls <<- calls + 1L
            stopifnot(identical(sender, owner), identical(room_id, room), identical(topic, incoming$body))
            if (revoke) members["@third:example.org"] <<- "invite"
            list(instructions = team, summaries = memory)
        })
    calls <- 0L
    revoke <- FALSE
    poll <- function(m) {
        incoming <<- m
        history <<- c(history, list(m))
        suppressMessages(corteza::bot_poll(sessions = sessions, hooks = hooks, system = base))
    }
    expect_true("first_turn_context" %in% corteza::bot_hook_names())
    expect_equal(poll(message("$setup", "/model fixture ollama")), 1L)
    menu <- ns$bot_model_content(ns$bot_sessions_list(sessions)[[1L]], cfg)[["ai.cornball.model"]]
    method <- tryCatch(utils::getFromNamespace("chat_history.chat_matrix", "chat.api"),
                       error = function(e) NULL)
    supported <- is.function(method) && "require_complete" %in% names(formals(method))
    expect_identical(isTRUE(menu$first_prompt_model), supported)
    expect_equal(calls, 0L)
    opening <- message("$first", "My first question", first = TRUE)
    opening$raw$content[["ai.cornball.first_prompt_model"]] <- "/model chosen-fixture ollama"
    expect_equal(poll(opening), 1L)
    expect_equal(calls, 1L)
    expect_identical(used_models, "chosen-fixture")
    expect_length(systems, 1L)
    expect_true(all(vapply(c(base, team, "reference data"), grepl, FALSE,
                           x = systems[[1L]], fixed = TRUE)))
    expect_false(grepl(memory, systems[[1L]], fixed = TRUE))
    expect_identical(tail(histories[[1L]], 1L)[[1L]]$role, "user")
    expect_true(grepl(memory, tail(histories[[1L]], 1L)[[1L]]$content, fixed = TRUE))
    expect_identical(tool_names, ns$.room_vault_names)
    expect_identical(prompts[[1L]], "My first question")
    expect_equal(poll(message("$second", "Next question")), 1L)
    expect_identical(used_models, rep("chosen-fixture", 2L))
    expect_equal(calls, 1L)
    expect_false(grepl(memory, systems[[2L]], fixed = TRUE))
    expect_false(any(grepl(memory, as.character(histories[[2L]]), fixed = TRUE)))
    s <- ns$bot_sessions_list(sessions)[[1L]]
    expect_false(any(grepl(memory, as.character(c(s$history, s$transcript, sent)), fixed = TRUE)))
    expect_null(s$room_first_context)
    # A notice acknowledged by the bot enters the same conversation.
    # It is local input, never a claim about a verified Matrix device.
    terminal <- chat.api::chat_message("$terminal", room, owner,
                                       "Operator (terminal): /clear", Sys.time())
    class(terminal) <- c("corteza_terminal_input", class(terminal))
    incoming <- NULL
    patch(".terminal_tick", function(...) if (is.null(incoming)) list(terminal) else list())
    transcript <- ns$bot_transcript_add
    recorded_sender <- NULL
    patch("bot_transcript_add", function(session, event_id, role, content, event = NULL, ...) {
        if (identical(event_id, "$terminal")) recorded_sender <<- event$sender
        transcript(session, event_id, role, content, event = event, ...)
    })
    host_calls <- 0L
    hooks$on_message <- function(...) {
        host_calls <<- host_calls + 1L
        TRUE
    }
    expect_equal(suppressMessages(corteza::bot_poll(sessions = sessions, hooks = hooks,
                                                    system = base)), 1L)
    expect_equal(host_calls, 0L)
    expect_identical(recorded_sender, bot)
    expect_identical(length(prompts), 3L)
    expect_true(grepl("Operator (terminal): /clear", tail(prompts, 1L)[[1L]], fixed = TRUE))
    expect_equal(calls, 1L)
    hooks$on_message <- NULL
    # Simulate a /sync retry after a restart when the creation is visible.
    sessions <- ns$bot_new_session_registry()
    visible_create <- TRUE
    history <- list()
    poll(message("$first", "My first question", first = TRUE))
    expect_equal(calls, 1L)

    room <- "!backfill:example.org"
    history <- list(message("$older", "Old question"))
    sessions <- ns$bot_new_session_registry()
    ns$bot_backfill_sessions(chat, sessions, cfg, system = base)
    expect_equal(calls, 1L)
    poll(message("$later", "A new question", first = TRUE))
    expect_equal(calls, 1L)
    room <- "!revoked:example.org"
    history <- list()
    revoke <- TRUE
    old <- length(systems)
    expect_equal(poll(message("$revoked", "Another question")), 0L)
    expect_equal(calls, 2L)
    expect_length(systems, old)
    expect_false(any(grepl(memory, sent, fixed = TRUE)))
    members <- members[1:2]
    revoke <- FALSE
    visible_create <- FALSE
    m <- message("$one", "Question")
    history <- list(m)
    expect_false(ns$.room_first_event(chat, room, m, bot, owner))
    m$raw$content$ai.cornball.first_prompt <- TRUE
    expect_true(ns$.room_first_event(chat, room, m, bot, owner))
    history <- list(message("$provider", "/provider ollama"), message("$model", "/model fixture ollama"), m)
    expect_true(ns$.room_first_event(chat, room, m, bot, owner))
    expect_true(ns$.room_first_setup("/model --reply fixture ollama"))
    for (bad in c("/provider", "/provider ", "/provider not-a-provider", "/provider ollama extra",
                  "/model ", "/model --reply")) expect_false(ns$.room_first_setup(bad))
    history <- list(m)
    expect_false(ns$.room_first_event(chat, room, m, bot, "@other:example.org"))
    history[[1L]]$encrypted <- FALSE
    expect_false(ns$.room_first_event(chat, room, m, bot, owner))
    history[[1L]] <- m
    history[[1L]]$sender_verified <- FALSE
    expect_false(ns$.room_first_event(chat, room, m, bot, owner))
    marker$state <- "folded"
    expect_false(ns$.room_first_target(chat, room, bot))
    marker <- list(state = "conversation", bot = "@different:example.org")
    expect_false(ns$.room_first_target(chat, room, bot))
    marker$bot <- bot
    encryption <- NULL
    expect_false(ns$.room_first_target(chat, room, bot))
})
