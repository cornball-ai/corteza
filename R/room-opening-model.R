# Apply the selected model before answering a fresh room's encrypted question.
# The client uses only commands this bot advertises for the actual room.
.room_opening_model <- function(chat, cfg, session, m, self) {
    choice <- m$raw$content[["ai.cornball.first_prompt_model"]]
    if (is.null(choice)) return(NULL)
    failure <- "The selected model could not be used. Choose a model in chat details and send the question again."
    if (!isTRUE(m$raw$content[["ai.cornball.first_prompt"]]) ||
        !.room_vault_string(choice, 1024L) || is.null(m$sender) ||
        !isTRUE(m$encrypted) || !isTRUE(m$sender_verified) || !is.null(m$thread)) return(failure)
    tryCatch({
        room <- m$channel
        if (!.room_first_target(chat, room, self) ||
            !identical(.room_vault_owner(chat, room, cfg, self), m$sender)) return(failure)
        creator <- chat.api::chat_channel_info(chat, room, audience = TRUE)$audience$creator
        if (!.room_first_event(chat, room, m, self, creator)) return(failure)
        catalog <- bot_model_content(session, cfg)[["ai.cornball.model"]]
        reply <- startsWith(choice, "/model --reply ")
        available <- if (reply) catalog$reply_choices else catalog$choices
        prefix <- if (reply) "/model --reply" else "/model"
        hit <- Filter(function(p) identical(choice, paste(prefix, p$model, p$provider)), available)
        if (!length(hit)) return(failure)
        bot_apply_model_command(session, bot_parse_model_command(choice), cfg = cfg)
        actual <- if (reply) bot_reply_route(session) else bot_work_route(session)
        if (!identical(actual$model, hit[[1L]]$model) ||
            !identical(actual$provider, hit[[1L]]$provider)) return(failure)
        bot_publish_model(chat, room, session, cfg, self, force = TRUE)
        NULL
    }, error = function(e) failure)
}
