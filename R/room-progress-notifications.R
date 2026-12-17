# Only an explicit recipient preference and a fresh private room snapshot
# permit a homeserver-visible progress hint. Unreadable state keeps defaults.
.room_progress_content <- function(content, chat, room, cfg) {
    owner <- Sys.getenv("MATRIX_QUIET_PROGRESS_FOR")
    if (!nzchar(owner) || !isTRUE(chat$e2ee) || is.null(cfg$user_id) ||
        !identical(tryCatch(.room_vault_owner(chat, room, cfg, cfg$user_id),
                            error = function(e) NULL), owner)) return(content)
    algorithm <- tryCatch(chat.api::chat_get_state(chat, room, "m.room.encryption")$algorithm,
                          error = function(e) NULL)
    if (identical(algorithm, "m.megolm.v1.aes-sha2")) {
        if (is.null(content)) content <- list()
        content[["ai.cornball.notify"]] <- FALSE
    }
    content
}
