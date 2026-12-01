source("isolate.R", local = TRUE)
if (!requireNamespace("chat.api", quietly = TRUE) ||
    !requireNamespace("mx.client", quietly = TRUE)) exit_file("needs Matrix adapter")

local({
    ns <- asNamespace("corteza")
    root <- tempfile("model-rooms-")
    dir.create(root)
    Sys.setenv(CORTEZA_STATE_DIR = root)
    cfg <- list(server = "https://example.invalid", user_id = "@bot:ex", device_id = "TEST",
                token = "test-token", operators = "@owner:ex", room_id = "!one:ex",
                provider = "ollama", model = "saved-work",
                fallback = "fallback anthropic",
                talker = list(enabled = TRUE, provider = "anthropic", model = "fast-reply"),
                model_pairs = list(openai_codex = list(doer = "new-work", talker = "new-reply")))
    rule <- "invite"
    members <- c(cfg$user_id, "@owner:ex")
    states <- list()
    sent <- character()
    denied <- FALSE
    chat <- ns$bot_chat_client(cfg, save_cursor = FALSE,
        .members = function(...) members, .info = function(...) list(),
        .get_state = function(...) list(join_rule = rule),
        .state = function(session, room, type, content, state_key) {
            if (denied) stop("permission denied")
            stopifnot(identical(type, "org.matrix.msc4332.commands"),
                      identical(state_key, cfg$user_id))
            states[[room]] <<- content
            "$state"
        },
        .send = function(client, text, ...) {
            sent <<- c(sent, text)
            paste0("$reply", length(sent))
        }, .read = function(...) TRUE)
    saved <- list()
    patch <- function(name, fn, package = "corteza") {
        saved[[length(saved) + 1L]] <<- list(name, get(name, asNamespace(package)), package)
        assignInNamespace(name, fn, package)
    }
    on.exit({
        for (x in rev(saved)) assignInNamespace(x[[1]], x[[2]], x[[3]])
        unlink(root, recursive = TRUE)
    }, add = TRUE)
    patch("bot_chat_client", function(...) chat)
    patch("bot_load_config", function(...) cfg)
    patch("bot_run_turn_in_cwd", function(...) stop("model command reached the model"))
    discovered <- 0L
    patch(".model_discover", function(...) { discovered <<- discovered + 1L; "live-only" })
    patch("chat_poll", function(...) list(first_run = FALSE, messages = list(incoming),
                                         invites = list(), reactions = list()), "chat.api")
    sessions <- ns$bot_new_session_registry()
    rooms <- c("!one:ex", "!two:ex")
    prime <- function() ns$bot_prime_model_rooms(chat, sessions, cfg, rooms, "fixture",
                                                "startup-work", NULL, NULL)
    prime()
    expect_identical(names(states), rooms)
    model <- function(room = rooms[[1L]]) states[[room]]$ai.cornball.model
    start <- list(model = "startup-work", provider = "ollama")
    next_work <- list(model = "new-work", provider = "openai_codex")
    expect_identical(model()$current, start)
    expect_identical(model()$default, start)
    expect_identical(model()$reset, "/model default")
    fast <- list(model = "fast-reply", provider = "anthropic")
    expect_identical(model()$reply, fast)
    expect_identical(model()$reply_default, fast)
    expect_identical(model()$reply_command, "/model --reply")
    expect_identical(model()$reply_reset, "/model --reply default")
    expect_true(any(vapply(model()$reply_choices, function(x) identical(x$model, "new-reply"), TRUE)))
    expect_true(any(vapply(model()$choices, identical, TRUE, next_work)))
    expect_true(any(vapply(model()$choices, function(x) identical(x$model, "fallback"), TRUE)))
    expect_equal(discovered, 0L)
    syntax <- vapply(states[[rooms[1L]]]$commands, "[[", "", "syntax")
    expect_false(any(startsWith(syntax, "provider")))
    arg <- states[[rooms[1L]]]$commands[[match("model {route}", syntax)]]$arguments[[1L]]
    expect_identical(arg$type, "enum")
    expect_true("new-work openai_codex" %in% unlist(arg$enum))

    incoming <- NULL
    sequence <- 0L
    poll <- function(body, thread = NULL) {
        sequence <<- sequence + 1L
        incoming <<- chat.api::chat_message(id = paste0("$test", sequence), channel = rooms[1L],
            sender = "@owner:ex", body = body, ts = Sys.time(), thread = thread)
        corteza::bot_poll(sessions = sessions, timeout = 0, system = "fixture",
                          model = "startup-work")
    }
    expect_equal(poll("/model new-work openai_codex"), 1L)
    expect_identical(model()$current, next_work)
    expect_identical(model(rooms[2L])$current, start)
    s <- get(rooms[[1L]], sessions)
    expect_equal(poll(paste(model()$reply_command, "custom-reply ollama")), 1L)
    expect_identical(model()$reply, list(model = "custom-reply", provider = "ollama"))
    expect_identical(model()$current, next_work)
    expect_identical(model(rooms[2L])$reply, fast)
    # Exercise the dispatch that can submit a job even inside a reply
    # fallback. Both attempts must leave the selected doer in place.
    calls <- list()
    ns$.fallback_reset()
    on.exit(ns$.fallback_reset(), add = TRUE)
    ns$.agent_with_fallback(list(provider = s$provider, model = ns$.resolve_model(s),
                                 history = list(), system = "fixture"), s,
        .call = function(args) {
            calls[[length(calls) + 1L]] <<- list(model = args$model, provider = args$provider)
            expect_identical(ns$job_worker_spec(s)[c("model", "provider")], next_work)
            if (length(calls) == 1L) stop("HTTP 429 rate limit")
            list(history = list(), text = "fixture")
        })
    expect_identical(calls, list(model()$reply, list(model = "fallback", provider = "anthropic")))
    ns$.fallback_reset()
    expect_equal(poll(model()$reply_reset), 1L)
    expect_identical(model()$reply, fast)
    expect_identical(model()$current, next_work)
    expect_equal(poll("/model --reply"), 1L)
    expect_true(grepl("fast-reply", tail(sent, 1)))
    expect_equal(poll("/model --reply missing-provider"), 1L)
    expect_true(grepl("Use /model --reply", tail(sent, 1), fixed = TRUE))
    expect_equal(poll("/model thread-work openai_codex", "$thread"), 1L)
    expect_identical(model()$current, next_work)
    expect_true(grepl("thread-work", tail(sent, 1)))
    s$history <- list(list(role = "user", content = "Earlier question"))
    before <- s$history
    expect_equal(poll(model()$reset), 1L)
    expect_identical(model()$current, start)
    expect_identical(s$history, before)
    expect_identical(s$provider, "anthropic")
    expect_identical(s$model_map$cloud, "fast-reply")
    expect_equal(poll("/model"), 1L)
    expect_equal(discovered, 1L)
    expect_true(grepl("live-only", tail(sent, 1)))
    expect_false(any(vapply(model()$choices, function(x) identical(x$model, "live-only"), TRUE)))
    denied <- TRUE
    expect_equal(poll("/model new-work openai_codex"), 1L)
    expect_true(grepl("new-work", tail(sent, 1)))
    expect_false(s$model_advertised)
    denied <- FALSE
    expect_equal(poll("/model new-work openai_codex"), 1L)
    expect_identical(model()$current, next_work)
    expect_true(s$model_advertised)
    patch("bot_archive_session", function(...) list(answer = NULL, durable = TRUE))
    expect_equal(poll("/clear"), 1L)
    expect_identical(model()$current, start)
    expect_identical(model()$reply, fast)
    fresh <- get(rooms[1L], sessions)
    expect_false(identical(s, fresh))
    ns$.agent_with_fallback(list(provider = fresh$provider, model = ns$.resolve_model(fresh),
                                 history = list(), system = "fixture"), fresh,
        .call = function(args) {
            expect_identical(list(model = args$model, provider = args$provider), fast)
            expect_identical(ns$job_worker_spec(fresh)[c("model", "provider")], start)
            list(history = list(), text = "fixture")
        })
    states <- list()
    members <- c(members, "@someone:ex")
    prime()
    expect_length(states, 0L)
    members <- members[1:2]
    rule <- "public"
    prime()
    expect_length(states, 0L)
})
