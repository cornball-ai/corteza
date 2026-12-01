# Only a fresh Matrix room-state snapshot can authorize the operator's
# vault. A previous session, a peer count or a cached room name cannot.
.room_vault_owner <- function(chat, room, cfg, self_id) {
    if (!inherits(chat, "chat_matrix") || !(is.list(cfg) || is.environment(cfg)) ||
        is.null(cfg[["operators"]]) || !is.character(room) || length(room) != 1L ||
        is.na(room) || !startsWith(room, "!")) return(NULL)
    operators <- bot_operators(cfg)
    if (!length(operators) || !is.character(self_id) || length(self_id) != 1L ||
        is.na(self_id) || !nzchar(self_id)) return(NULL)
    info <- tryCatch(chat.api::chat_channel_info(chat, room, audience = TRUE),
                     error = function(e) NULL)
    if (!is.list(info) || anyDuplicated(names(info)) || !identical(info[["id"]], room)) {
        return(NULL)
    }
    a <- info[["audience"]]
    if (!is.list(a) || anyDuplicated(names(a)) || !identical(a[["room_type"]], "") ||
        !identical(a[["join_rule"]], "invite") ||
        !identical(a[["third_party_invites"]], character())) return(NULL)
    # Future members may read earlier messages under shared visibility.
    # Only the joined policy restricts a reply to members at send time.
    if (!identical(a[["history_visibility"]], "joined")) return(NULL)
    states <- a[["membership"]]
    ids <- names(states)
    if (!is.character(states) || is.null(ids) || anyNA(ids) || anyDuplicated(ids) ||
        any(!grepl("^@[^:[:space:]]+:[^[:space:]]+$", ids)) ||
        !all(states %in% c("join", "leave", "ban"))) return(NULL)
    joined <- ids[states == "join"]
    if (length(joined) != 2L || !self_id %in% joined) return(NULL)
    owner <- setdiff(joined, self_id)
    if (owner %in% operators) owner else NULL
}
