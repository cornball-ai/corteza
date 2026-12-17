# The room's model chooser uses the same work route as /model. Keep
# the original reply route too: a configured talker and its worker can
# start on different providers.
bot_work_route <- function(session) {
    route <- .session_work_model(session)
    route$model <- route$model %||% if (isTRUE(session$talker)) {
        default_provider_model(route$provider)
    } else {
        .resolve_model(session)
    }
    route
}

bot_model_snapshot <- function(session) {
    list(work = bot_work_route(session), reply = bot_reply_route(session),
         cloud = session$model_map$cloud,
         provider = session$provider, follows = session$talker_follows,
         thinking = session$thinking, budget = session$thinking_budget_tokens,
         effort = session$reasoning_effort)
}

bot_reply_route <- function(session) {
    list(model = .resolve_model(session), provider = session$provider)
}

bot_reply_model_command <- function(session, cmd, cfg) {
    if (isTRUE(cmd$invalid)) return("Use /model --reply <name> <provider> or /model --reply default.")
    if (isTRUE(cmd$query_only)) {
        current <- bot_reply_route(session)
        return(sprintf("Reply model: %s (%s).", .sanitize_inline(current$model),
                       .sanitize_inline(current$provider)))
    }
    initial <- session$room_model_default
    reset <- identical(cmd$model, "default") && is.na(cmd$provider)
    if (reset && is.null(initial$reply$model)) return("No room default is available.")
    if (reset) {
        selected <- initial$reply
    } else {
        selected <- list(model = cmd$model, provider = .model_provider(cmd$provider))
    }
    if (!isTRUE(session$talker)) {
        if (reset) return(bot_restore_model(session))
        .set_work_model(session, selected$model, selected$provider)
    } else {
        # Save the configured pair before separating the two roles.
        .remember_model_pair(session)
        role <- .model_pair_role(cfg$model_pairs[[selected$provider]]$talker, selected$model)
        if (!identical(role$model, selected$model)) role <- list()
        if (identical(selected, initial$reply)) {
            role <- list(reasoning_effort = initial$effort, thinking_budget_tokens = initial$budget,
                         thinking = initial$thinking)
        }
        session$room_reply_override <- TRUE
        session$talker_follows <- FALSE
        bot_set_session_model(session, selected$model)
        session$provider <- selected$provider
        session$reasoning_effort <- role$reasoning_effort
        session$thinking_budget_tokens <- role$thinking_budget_tokens
        session$thinking <- role[["thinking"]]
        session$context_active_request <- NULL
    }
    sprintf("Reply model set: %s (%s). Effective on the next reply.",
            .sanitize_inline(selected$model), .sanitize_inline(selected$provider))
}

bot_restore_model <- function(session) {
    initial <- session$room_model_default
    if (is.null(initial$work$model)) return("No room default is available.")
    .set_work_model(session, initial$work$model, initial$work$provider)
    if (!identical(initial$provider, session$provider) ||
        !identical(initial$cloud, session$model_map$cloud)) {
        session$provider <- initial$provider
        bot_set_session_model(session, initial$cloud)
        session$reasoning_effort <- initial$effort
        session$thinking_budget_tokens <- initial$budget
        session$thinking <- initial$thinking
    }
    session$talker_follows <- initial$follows
    if (isTRUE(session$talker) && !identical(initial$provider, initial$work$provider)) {
        session$room_reply_override <- TRUE
    }
    .remember_model_pair(session)
    .work_model_ack(session)
}

# These are the commands the Matrix loop dispatches. Providers are
# arguments to /model here. The REPL's separate /provider command
# would be an ordinary message if sent into a room.
bot_model_content <- function(session, cfg, image_available = FALSE) {
    rich <- function(s) list(m.text = list(list(body = s)))
    table <- corteza_commands()
    table <- table[table$room & (table$name != "image" | image_available), ]
    commands <- lapply(seq_len(nrow(table)), function(i) {
        entry <- list(syntax = table$name[i], description = rich(table$description[i]))
        if (table$name[i] == "rc") return(list(syntax = "rc",
            description = rich("Open a terminal for this conversation, when available.")))
        if (nzchar(table$argument[i])) {
            arg <- if (table$name[i] == "image") "{prompt}" else "{arguments}"
            entry$syntax <- paste(entry$syntax, arg)
            entry$arguments <- list(list(type = "string", description = rich(table$argument[i])))
        }
        entry
    })
    current <- bot_work_route(session)
    default <- session$room_model_default$work
    cfg$provider <- cfg$provider %||% default$provider
    cfg$model <- cfg$model %||% if (identical(cfg$provider, default$provider)) default$model
    entries <- .model_menu_entries(session, cfg, discover = FALSE)
    # Always include the runtime default even if a startup override
    # differs from the saved config and the room is now on another route.
    choices <- unique(c(list(default, current), entries))
    token <- function(x) is.character(x) && length(x) == 1L &&
        !is.na(x) && nzchar(x) && !grepl("[[:space:][:cntrl:]]", x)
    supported <- llm_api_supported_providers()
    usable <- function(x) token(x$model) && token(x$provider) && x$provider %in% supported
    if (!usable(default) || !usable(current)) {
        return(list(sigil = "/", commands = commands))
    }
    choices <- Filter(usable, choices)
    # Clients that read only MSC4332 get the exact pairs in the same
    # one-argument form the room accepts.
    model_row <- match("model", table$name)
    routes <- vapply(choices, function(x) paste(x$model, x$provider), character(1))
    commands[[model_row]]$syntax <- "model {route}"
    commands[[model_row]]$arguments <- list(list(type = "enum",
        description = rich("Model and provider, or default"), enum = as.list(c(routes, "default"))))
    models <- list(choices = choices, current = current, default = default, reset = "/model default")
    history <- tryCatch(utils::getFromNamespace("chat_history.chat_matrix", "chat.api"),
                        error = function(e) NULL)
    if (is.function(history) && "require_complete" %in% names(formals(history))) {
        models$first_prompt_model <- TRUE
    }
    reply <- bot_reply_route(session)
    reply_default <- session$room_model_default$reply
    if (usable(reply) && usable(reply_default)) {
        presets <- lapply(names(cfg$model_pairs), function(p) {
            role <- cfg$model_pairs[[p]]$talker
            if (is.character(role)) role <- list(model = role)
            list(model = role$model, provider = p)
        })
        models$reply <- reply
        models$reply_default <- reply_default
        models$reply_choices <- unique(Filter(usable, c(list(reply_default, reply), presets, choices)))
        models$reply_command <- "/model --reply"
        models$reply_reset <- "/model --reply default"
    }
    list(sigil = "/", commands = commands, ai.cornball.model = models)
}

bot_model_room <- function(chat, room, self_id, peers = NULL) {
    caps <- chat.api::chat_capabilities(chat)
    if (!isTRUE(caps$set_state) || !isTRUE(caps$members)) return(FALSE)
    members <- unique(chat.api::chat_members(chat, room))
    if (length(members) != 2L || !self_id %in% members) return(FALSE)
    if (!is.null(peers) && !setdiff(members, self_id) %in% peers) return(FALSE)
    rules <- chat.api::chat_get_state(chat, room, "m.room.join_rules")
    identical(rules$join_rule, "invite")
}

# A denied state write must leave the ordinary text command usable.
# Retry on a later incoming message, or immediately on explicit /model.
bot_publish_model <- function(chat, room, session, cfg, self_id, force = FALSE,
                              checked = FALSE) {
    now <- Sys.time()
    if (!force && !is.null(session$model_retry_at) &&
        now < session$model_retry_at) return(invisible(FALSE))
    session$model_retry_at <- now + 60
    session$model_advertised <- FALSE
    ok <- tryCatch({
        if (!checked && !bot_model_room(chat, room, self_id)) return(invisible(FALSE))
        content <- bot_model_content(session, cfg, .room_image_available(chat, room, cfg, self_id))
        if (is.null(content)) return(invisible(FALSE))
        chat.api::chat_set_state(chat, room, "org.matrix.msc4332.commands",
                                 content, state_key = self_id)
        TRUE
    }, error = function(e) FALSE)
    if (ok) {
        session$model_retry_at <- NULL
        session$model_advertised <- TRUE
        session$model_published_route <- bot_work_route(session)
    }
    invisible(ok)
}

bot_prime_model_rooms <- function(chat, sessions, cfg, rooms, system, model,
                                  provider, tools_filter) {
    if (!length(rooms) || is.null(sessions)) return(invisible(NULL))
    self_id <- tryCatch(chat.api::chat_whoami(chat)$id, error = function(e) NULL)
    if (is.null(self_id)) return(invisible(NULL))
    for (room in rooms) {
        tryCatch({
            if (!bot_model_room(chat, room, self_id)) next
            session <- bot_get_or_create_session(sessions, room, cfg, system, model,
                                                 provider, tools_filter)
            bot_publish_model(chat, room, session, cfg, self_id, checked = TRUE)
        }, error = function(e) NULL)
    }
    invisible(NULL)
}
