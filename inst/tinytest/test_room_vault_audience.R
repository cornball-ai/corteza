if (!requireNamespace("chat.api", quietly = TRUE)) exit_file("needs chat.api")
local({
    owner <- getFromNamespace(".room_vault_owner", "corteza")
    chat <- structure(list(), class = c("chat_matrix", "chat_client"))
    room <- "!dm:example.org"
    self <- "@bot:example.org"
    operator <- "@owner:example.org"
    config <- list(operators = c(operator, "@other-owner:example.org"))
    joined <- c("@bot:example.org" = "join", "@owner:example.org" = "join")
    valid <- list(room_type = "", join_rule = "invite", history_visibility = "joined",
                  membership = joined, third_party_invites = character())
    info <- list(id = room, audience = valid)
    original <- chat.api::chat_channel_info
    calls <- 0L
    assignInNamespace("chat_channel_info", function(client, channel, ..., audience = FALSE) {
        stopifnot(identical(client, chat), identical(channel, room), isTRUE(audience))
        calls <<- calls + 1L
        info
    }, ns = "chat.api")
    on.exit(assignInNamespace("chat_channel_info", original, ns = "chat.api"), add = TRUE)
    read <- function() owner(chat, room, config, self)

    expect_identical(read(), operator)
    expect_identical(calls, 1L)
    expect_null(owner(chat, room, list(operators_backup = operator), self))
    expect_null(owner(chat, room, list(operators = "@stranger:example.org"), self))
    expect_null(owner(chat, room, config, "@elsewhere:example.org"))
    expect_null(owner(structure(list(), class = "chat_slack"), room, config, self))
    info$id <- "!other:example.org"
    expect_null(read())
    info$id <- room

    for (value in list(joined[-1], c(joined, "@third:example.org" = "join"),
                       c(joined, "@third:example.org" = "invite"),
                       c(joined, "@third:example.org" = "knock"),
                       c(joined, "@third:example.org" = "unknown"),
                       c(joined, "@third:example.org" = NA_character_),
                       c(joined, joined[1]), unname(joined), as.list(joined))) {
        info$audience$membership <- value
        expect_null(read())
    }
    info$audience$membership <- c(joined, "@former:example.org" = "leave",
                                  "@blocked:example.org" = "ban")
    expect_identical(read(), operator)

    for (field in names(valid)) {
        info$audience <- valid[names(valid) != field]
        expect_null(read(), info = field)
    }
    for (value in c("public", "knock", "restricted", "knock_restricted")) {
        info$audience <- valid
        info$audience$join_rule <- value
        expect_null(read())
    }
    for (value in list("world_readable", "shared", "invited", "unknown", NA_character_, character())) {
        info$audience <- valid
        info$audience$history_visibility <- value
        expect_null(read())
    }
    info$audience <- valid
    info$audience$room_type <- "m.space"
    expect_null(read())
    info$audience <- valid
    info$audience$third_party_invites <- "pending"
    expect_null(read())
    info$audience <- c(valid, valid["membership"])
    expect_null(read())
    # A pre-audience adapter ignores the option and only returns id/name/topic.
    info <- list(id = room, name = "Direct message", topic = "private")
    expect_null(read())
    assignInNamespace("chat_channel_info", function(...) stop("request failed"), ns = "chat.api")
    expect_null(read())
})

# Exercise the real adapter down to its single full-state request. An
# installed older adapter ignores audience and must deny even this room.
if (requireNamespace("mx.client", quietly = TRUE)) local({
    room <- "!example:example.org"
    self <- "@bot:example.org"
    peer <- "@owner:example.org"
    config <- list(operators = peer)
    event <- function(type, content, key = "") list(type = type, state_key = key, content = content)
    state <- list(event("m.room.create", list(room_version = "11")),
                  event("m.room.join_rules", list(join_rule = "invite")),
                  event("m.room.history_visibility", list(history_visibility = "joined")),
                  event("m.room.member", list(membership = "join"), self),
                  event("m.room.member", list(membership = "join"), peer))
    calls <- 0L
    cl <- chat.api::chat_matrix(mx = list(server = "https://example.invalid", token = "x",
        user_id = self, device_id = "TEST"), .sync = function(...) NULL,
        .extract = function(...) list(), .send = function(...) NULL, .media = function(...) NULL,
        .info = list(name = function(...) NULL, topic = function(...) NULL,
                     state = function(session, id) {
                         stopifnot(identical(id, room))
                         calls <<- calls + 1L
                         state
                     }))
    owner <- getFromNamespace(".room_vault_owner", "corteza")
    result <- owner(cl, room, config, self)
    method <- getS3method("chat_channel_info", "chat_matrix", envir = asNamespace("chat.api"))
    if ("audience" %in% names(formals(method))) {
        expect_identical(result, peer)
        state[[6]] <- event("m.room.member", list(membership = "invite"), "@third:example.org")
        expect_null(owner(cl, room, config, self))
        expect_identical(calls, 2L)
    } else {
        expect_null(result)
        expect_identical(calls, 0L)
    }
})
