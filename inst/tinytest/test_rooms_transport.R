library(tinytest)

# Regression tests for the four invariants that had to survive moving
# corteza's Matrix message plane onto the chat.api transport contract:
#
#   1. token-expiry relogin      -- the sync still runs inside
#                                   mx.client::mx_with_relogin()
#   2. sync cursor persistence   -- the client is built save_cursor =
#                                   TRUE, so mx.client still writes the
#                                   advanced cursor inside the sync
#                                   call, before anything parses it
#   3. initial-sync suppression  -- first_run survives the trip out of
#                                   the adapter and still short-circuits
#                                   bot_poll()
#   4. E2EE goes through the      -- the adapter owns the Olm account and
#      adapter                      both directions of encrypted traffic.
#                                   corteza builds no crypto state and
#                                   has no second send path. It used to
#                                   run mx.crypto itself off $raw.
#
# Everything here runs offline. Nothing hits a homeserver: the sync is
# supplied through chat_matrix()'s .sync/.extract seams, reached via
# bot_chat_client()'s `...`.

# Slow. Skipped on CRAN for check time; CI sets NOT_CRAN.
if (!tinytest::at_home() && !identical(Sys.getenv("NOT_CRAN"), "true")) {
    exit_file("slow; runs at home and in CI")
}
if (!requireNamespace("mx.client", quietly = TRUE)) {
    exit_file("mx.client not available")
}
if (!requireNamespace("chat.api", quietly = TRUE)) {
    exit_file("chat.api not available")
}
# chat.api 0.0.1.1 bumped its version across the change that added
# first_run, the post-sync client, and the seams, and
# bot_require_mx() now refuses anything older. This check stays
# because it is more specific than a version comparison: a build that
# reports a new version without carrying the change -- which is exactly
# what happened to mx.client on this host -- passes the version gate and
# fails here. An installed-but-too-old chat.api is a broken install, not
# an unsupported environment: every bot_poll() on that host dies in
# the guard at R/rooms.R. Report it as the failure it is, then stop --
# continuing would bury the one useful result under a cascade of
# identical ones.
structured <- "content" %in% names(formals(getFromNamespace("chat_send.chat_matrix", "chat.api")))
adapter_ok <- all(c(".sync", "relogin") %in%
    names(formals(chat.api::chat_matrix)))
expect_true(adapter_ok,
            info = "installed chat.api predates the seamed Matrix adapter")
if (!adapter_ok) {
    exit_file("chat.api predates the seamed Matrix adapter")
}

# Point every config-path input at a tempdir. bot_config_path()
# consults CORTEZA_MATRIX_CONFIG first, then tools::R_user_dir(), which
# reads R_USER_CONFIG_DIR and XDG_CONFIG_HOME before HOME. Miss one and
# a test writes over a running bot's live credentials.
isolate_config <- function(cfg) {
    tmp_home <- tempfile("home-")
    dir.create(tmp_home)
    vars <- c(HOME = tmp_home,
              CORTEZA_MATRIX_CONFIG = file.path(tmp_home, "matrix.json"),
              R_USER_CONFIG_DIR = file.path(tmp_home, "config"),
              XDG_CONFIG_HOME = file.path(tmp_home, "config"))
    orig <- Sys.getenv(names(vars), unset = NA)
    do.call(Sys.setenv, as.list(vars))
    corteza:::bot_save_config(cfg)
    list(home = tmp_home, orig = orig)
}

restore_config <- function(iso) {
    keep <- iso$orig[!is.na(iso$orig)]
    if (length(keep)) {
        do.call(Sys.setenv, as.list(keep))
    }
    drop <- names(iso$orig)[is.na(iso$orig)]
    if (length(drop)) {
        Sys.unsetenv(drop)
    }
    unlink(iso$home, recursive = TRUE)
}

# sync_token = NULL drops the key rather than storing a NULL. That is
# not cosmetic: jsonlite writes a NULL member as `{}` and reads it back
# as an empty list, and first_run is decided by is.null() on that field.
# A config carrying the key at all is therefore never a first run.
#
# user_id is a parameter because chat.api interns one crypto context per
# identity, and the identity is the store path, which corteza derives
# from the user id. Two e2ee tests sharing a user id share a context: the
# second gets the first's encrypted-room set and routes its sends the
# wrong way. Under R CMD check that is not hypothetical -- tests/tinytest.R
# pins R_USER_DATA_DIR for the whole run, so the store path no longer
# varies with the per-test HOME.
base_cfg <- function(sync_token = "s1", e2ee = FALSE,
                     user_id = "@bot:example") {
    cfg <- list(server = "https://ex.invalid", user = "bot", password = "pw",
                token = "tok", user_id = user_id, device_id = "DEV",
                room_id = "!room:example")
    if (!is.null(sync_token)) {
        cfg$sync_token <- sync_token
    }
    if (isTRUE(e2ee)) {
        cfg$e2ee <- TRUE
    }
    cfg
}

# A .crypto seam for chat.api's adapter, so the E2EE paths run here
# without mx.crypto or a Rust toolchain. `decrypted` is what the adapter
# will report as having come out of an encrypted room.
crypto_seam <- function(decrypted = list(), encrypted_rooms = "!secret:example",
                        event_id = "$enc:example") {
    log <- new.env(parent = emptyenv())
    log$sent <- list()
    log$decrypts <- 0L
    log$inits <- 0L
    ctx <- new.env(parent = emptyenv())
    ctx$encrypted <- encrypted_rooms
    ops <- list(
        init = function(mx, store = NULL, app = NULL) {
            log$inits <- log$inits + 1L
            log$store <- store
            ctx
        },
        encrypted = function(crypto, mx, room_id) room_id %in% crypto$encrypted,
        send = function(crypto, mx, room_id, text, ...) {
            log$sent[[length(log$sent) + 1L]] <- list(room_id = room_id,
                                                      text = text, mx = mx,
                                                      extra = list(...))
            event_id
        },
        decrypt = function(crypto, sync, mx) {
            log$decrypts <- log$decrypts + 1L
            decrypted
        })
    list(ops = ops, log = log)
}

# A session registry with the named rooms already in it. Any test that
# lets a message reach the loop needs one: bot_get_or_create_session()
# builds a session by asking the homeserver for the room name, which is
# one of the direct mx.api calls the contract does not model yet.
seeded_sessions <- function(rooms) {
    sessions <- corteza:::bot_new_session_registry()
    for (rid in rooms) {
        s <- new.env(parent = emptyenv())
        s$model_map <- list(cloud = "qwen3:8b")
        s$provider <- "ollama"
        s$default_model <- "qwen3:8b"
        s$default_provider <- "ollama"
        s$history <- list()
        s$transcript <- list()
        s$seen_event_ids <- character()
        assign(rid, s, envir = sessions)
    }
    sessions
}

# A sync response with one message from a human, so a test that means to
# prove suppression is proving it against traffic that would otherwise
# be processed.
sync_with_message <- function(next_batch = "s2") {
    list(next_batch = next_batch,
         rooms = list(join = list(`!room:example` = list(timeline = list(
             events = list(list(type = "m.room.message",
                                event_id = "$ev1:example",
                                sender = "@ann:example",
                                origin_server_ts = 1700000000000,
                                content = list(msgtype = "m.text",
                                               body = "hello")))
         )))))
}

# Swap bot_chat_client() for one that layers seams onto the real
# wrapper. Calling the captured original is what keeps save_cursor =
# FALSE and relogin = TRUE under test instead of re-declaring them here.
with_seamed_client <- function(seams, expr) {
    orig <- corteza:::bot_chat_client
    stub <- function(cfg, ...) {
        do.call(orig, c(list(cfg), seams, list(...)))
    }
    assignInNamespace("bot_chat_client", stub, ns = "corteza")
    on.exit(assignInNamespace("bot_chat_client", orig, ns = "corteza"),
            add = TRUE)
    force(expr)
}

# mx.api signals HTTP errors as conditions classed
# c("mx_error_<CODE>", "mx_error", "error", "condition") -- see
# mx_raise() in mx.api. mx_with_relogin() catches the UNKNOWN_TOKEN one
# by class, so the class vector is the whole contract here.
token_rejected <- function() {
    stop(structure(class = c("mx_error_M_UNKNOWN_TOKEN", "mx_error",
                             "error", "condition"),
                   list(message = "Matrix error [M_UNKNOWN_TOKEN]: bad token",
                        call = NULL, errcode = "M_UNKNOWN_TOKEN")))
}

read_cursor <- function() {
    corteza:::bot_load_config()$sync_token
}

# mx.client::mx_sync_update() writes the advanced cursor itself, inside
# the sync call, when save = TRUE. Where that write happens relative to
# the parse is the whole of invariant 2, so every .sync stand-in below
# puts it in the same place rather than leaving the cursor to a later
# step that a throw could skip.
sync_saved <- function(client, save) {
    if (isTRUE(save)) {
        corteza:::bot_save_config(corteza:::bot_plain_cfg(client))
    }
    invisible(client)
}


# ---------------------------------------------------------------
# Transport client shape: where the invariants are declared
# ---------------------------------------------------------------

local({
    iso <- isolate_config(base_cfg())
    on.exit(restore_config(iso), add = TRUE)
    cli <- corteza:::bot_chat_client(corteza:::bot_load_config())

    expect_inherits(cli, "chat_matrix")
    expect_inherits(cli, "chat_client")

    # Invariant 2, the declaration half: the cursor is written inside
    # the sync call, as it was before the rewire. Flip this to FALSE and
    # the write moves after chat_poll()'s parse, where a throw skips it.
    expect_true(cli$save_cursor)

    # Invariant 1, the declaration half: chat_poll() only reaches
    # mx_with_relogin() when this is TRUE.
    expect_true(cli$relogin)

    # app = NULL leaves the wrapped config's own attributes in charge of
    # where mx.client would persist. Naming "chat.api" here would file
    # corteza's credentials under chat.api's namespace.
    expect_null(cli$app)
    expect_equal(attr(cli$env$mx, "app"), "corteza")
    expect_equal(attr(cli$env$mx, "path"), corteza:::bot_config_path())

    # Invariant 4, the declaration half. This config does not set e2ee,
    # so the client holds no crypto context and says so. The flag answers
    # for the client, not for whether mx.crypto is installed: a TRUE here
    # would invite a send into an encrypted room that goes out in the
    # clear.
    caps <- chat.api::chat_capabilities(cli)
    expect_false(caps$e2ee)
    expect_true(caps$typing)
    expect_null(cli$env$crypto)
})


# ---------------------------------------------------------------
# Invariant 2: the advanced cursor reaches disk, inside the sync
# ---------------------------------------------------------------

local({
    iso <- isolate_config(base_cfg(sync_token = "s1"))
    on.exit(restore_config(iso), add = TRUE)
    seen_since <- NULL
    seen_save <- NULL
    seams <- list(
        .sync = function(client, timeout = 0L, save = TRUE, ...) {
            seen_since <<- client$sync_token
            seen_save <<- save
            client$sync_token <- "s2"
            sync_saved(client, save)
            list(sync = list(next_batch = "s2", rooms = list(join = list())),
                 client = client, first_run = FALSE)
        },
        .extract = function(sync_resp, self_id, ...) list())

    expect_equal(read_cursor(), "s1")
    replied <- with_seamed_client(seams, corteza::bot_poll(timeout = 0L))
    expect_equal(replied, 0L)

    # The sync resumed from the stored cursor...
    expect_equal(seen_since, "s1")
    # ...the adapter asked mx.client to persist the new one...
    expect_true(seen_save)
    # ...and it reached disk.
    expect_equal(read_cursor(), "s2")
})


# The cursor is durable across a crash, which is the property that makes
# bot_run()'s "crash and let systemd restart" recovery work at all.
# chat_poll() parses the sync into chat_message records before it
# returns, so anything that throws in there -- a timeline event with no
# event_id is enough -- happens after the sync and before corteza sees a
# result. Persist from the returned cursor instead of inside the sync
# and this batch is re-fetched on every restart, forever.
local({
    iso <- isolate_config(base_cfg(sync_token = "s1"))
    on.exit(restore_config(iso), add = TRUE)
    seams <- list(
        .sync = function(client, timeout = 0L, save = TRUE, ...) {
            client$sync_token <- "s2"
            sync_saved(client, save)
            list(sync = list(next_batch = "s2", rooms = list(join = list())),
                 client = client, first_run = FALSE)
        },
        # A record the adapter cannot finish building: no ts and no
        # event_id, so its timestamp lookup subscripts by character(0).
        # mx_extract_text_events() copies event_id straight off the
        # event, so a timeline entry without one produces exactly this.
        .extract = function(sync_resp, self_id, ...) {
            list(list(room_id = "!room:example", sender = "@ann:example",
                      body = "hello", msgtype = "m.text", event_id = NULL,
                      ts = NULL))
        })

    expect_error(with_seamed_client(seams, corteza::bot_poll(timeout = 0L)))
    # The poll died, and the restart will resume past the event that
    # killed it rather than fetching it again.
    expect_equal(read_cursor(), "s2")
})

# bot_poll() names the short dependency instead of failing obscurely
# three lines later.
local({
    iso <- isolate_config(base_cfg())
    on.exit(restore_config(iso), add = TRUE)
    seams <- list(
        .sync = function(client, timeout = 0L, save = TRUE, ...) {
            list(sync = list(next_batch = "s2", rooms = list(join = list())),
                 client = client, first_run = FALSE)
        },
        .extract = function(sync_resp, self_id, ...) list())

    # Stubbed at chat_poll(), not at the .sync seam. The seam cannot
    # reach this any more: the adapter normalizes first_run with
    # isTRUE(), so a sync that omits it still produces FALSE. What the
    # guard is for is a chat.api old enough not to report the field at
    # all, and that is what this simulates.
    orig_poll <- chat.api::chat_poll
    assignInNamespace("chat_poll", function(client, ...) {
        list(messages = list(), cursor = "s2", reactions = list(),
             invites = list())
    }, ns = "chat.api")
    on.exit(assignInNamespace("chat_poll", orig_poll, ns = "chat.api"),
            add = TRUE)
    expect_error(with_seamed_client(seams, corteza::bot_poll(timeout = 0L)),
                 "no first_run")
})


# ---------------------------------------------------------------
# Invariant 3: first_run suppresses the backfill, but still saves
# ---------------------------------------------------------------

local({
    iso <- isolate_config(base_cfg(sync_token = NULL))
    on.exit(restore_config(iso), add = TRUE)
    # bot_msg_record() is corteza's first look at a message, and it
    # runs past the first_run gate. Counting it is what makes suppression
    # observable: the adapter extracts either way, so counting its
    # extractor would prove nothing.
    mapped <- 0L
    orig_record <- corteza:::bot_msg_record
    assignInNamespace("bot_msg_record", function(m, addressed = FALSE) {
        mapped <<- mapped + 1L
        orig_record(m, addressed)
    }, ns = "corteza")
    on.exit(assignInNamespace("bot_msg_record", orig_record,
                              ns = "corteza"), add = TRUE)

    seams <- list(
        .sync = function(client, timeout = 0L, save = TRUE, ...) {
            first <- is.null(client$sync_token)
            client$sync_token <- "s2"
            sync_saved(client, save)
            list(sync = sync_with_message(), client = client,
                 first_run = first)
        },
        .extract = function(sync_resp, self_id, ...) {
            list(list(event_id = "$ev1:example", room_id = "!room:example",
                      sender = "@ann:example", body = "hello",
                      msgtype = "m.text", is_self = FALSE))
        })

    msg <- capture.output(
        replied <- with_seamed_client(seams, corteza::bot_poll(timeout = 0L)),
        type = "message")

    # The sync carried a real human message and the adapter handed it
    # over. Suppression is the only reason it went unprocessed.
    expect_equal(replied, 0L)
    expect_equal(mapped, 0L)
    expect_true(any(grepl("baseline established", msg)))

    # Ordering guard: the baseline cursor still has to be written.
    # Skip it on a first run and the token stays NULL forever, so every
    # restart re-establishes a baseline and the bot never reads a
    # message.
    expect_equal(read_cursor(), "s2")
})

# The second poll, now that a cursor exists, is not a first run and does
# process what it is given.
local({
    iso <- isolate_config(base_cfg(sync_token = "s2"))
    on.exit(restore_config(iso), add = TRUE)
    mapped <- 0L
    orig_record <- corteza:::bot_msg_record
    assignInNamespace("bot_msg_record", function(m, addressed = FALSE) {
        mapped <<- mapped + 1L
        orig_record(m, addressed)
    }, ns = "corteza")
    on.exit(assignInNamespace("bot_msg_record", orig_record,
                              ns = "corteza"), add = TRUE)

    seams <- list(
        .sync = function(client, timeout = 0L, save = TRUE, ...) {
            client$sync_token <- "s3"
            sync_saved(client, save)
            list(sync = sync_with_message("s3"), client = client,
                 first_run = FALSE)
        },
        # is_self so the loop records it and moves on: this test is about
        # whether the message was taken up at all, not about answering it.
        .extract = function(sync_resp, self_id, ...) {
            list(list(event_id = "$ev1:example", room_id = "!room:example",
                      sender = "@bot:example", body = "hello",
                      msgtype = "m.text", is_self = TRUE))
        })

    replied <- with_seamed_client(
        seams,
        corteza::bot_poll(timeout = 0L,
                             sessions = seeded_sessions("!room:example")))
    expect_equal(replied, 0L)
    expect_equal(mapped, 1L)
    expect_equal(read_cursor(), "s3")
})


# ---------------------------------------------------------------
# Invariant 1: an invalidated access token still self-heals
# ---------------------------------------------------------------

local({
    iso <- isolate_config(base_cfg(sync_token = "s1"))
    on.exit(restore_config(iso), add = TRUE)

    # mx_with_relogin() calls mx_client_relogin() inside mx.client's
    # namespace. Stubbing it there keeps the retry offline while leaving
    # the wrapper itself -- the thing under test -- untouched.
    orig_relogin <- mx.client::mx_client_relogin
    assignInNamespace("mx_client_relogin", function(client, save = TRUE, ...) {
        client$token <- "fresh-token"
        client
    }, ns = "mx.client")
    on.exit(assignInNamespace("mx_client_relogin", orig_relogin,
                              ns = "mx.client"), add = TRUE)

    tokens <- character()
    seams <- list(
        .sync = function(client, timeout = 0L, save = TRUE, ...) {
            tokens <<- c(tokens, client$token)
            if (length(tokens) == 1L) {
                token_rejected()
            }
            client$sync_token <- "s2"
            sync_saved(client, save)
            list(sync = list(next_batch = "s2", rooms = list(join = list())),
                 client = client, first_run = FALSE)
        },
        .extract = function(sync_resp, self_id, ...) list())

    msg <- capture.output(
        replied <- with_seamed_client(seams, corteza::bot_poll(timeout = 0L)),
        type = "message")

    # Two attempts: the rejected one and the retry.
    expect_equal(length(tokens), 2L)
    expect_equal(tokens[[1]], "tok")
    # The retry ran on the re-authenticated config, not the token the
    # homeserver had just rejected. Handing the retry the stale client is
    # the shape that looks like it works and never recovers.
    expect_equal(tokens[[2]], "fresh-token")
    # The recovery message comes from mx.client, which pins the wrapper
    # as the thing that handled it rather than something corteza-local.
    expect_true(any(grepl("token rejected", msg)))

    # The poll completed, and the refreshed token plus the new cursor
    # both reached corteza's config file.
    expect_equal(replied, 0L)
    expect_equal(read_cursor(), "s2")
    expect_equal(corteza:::bot_load_config()$token, "fresh-token")
})

# Errors that are not a rejected token still propagate.
local({
    iso <- isolate_config(base_cfg(sync_token = "s1"))
    on.exit(restore_config(iso), add = TRUE)
    seams <- list(
        .sync = function(client, timeout = 0L, ...) {
            stop("homeserver on fire")
        },
        .extract = function(sync_resp, self_id, ...) list())

    expect_error(with_seamed_client(seams, corteza::bot_poll(timeout = 0L)),
                 "homeserver on fire")
    # A failed sync must not move the cursor.
    expect_equal(read_cursor(), "s1")
})


# ---------------------------------------------------------------
# Invariant 4: E2EE goes through the adapter
# ---------------------------------------------------------------

# corteza manages no crypto state. The old architecture is gone, and
# these assertions are what stop it coming back: a reintroduced
# R/matrix_crypto.R, or a bot_run_init() that builds a context and
# threads it into the poll, fails here.
expect_false("bot_crypto_init" %in% ls(asNamespace("corteza"),
                                          all.names = TRUE))
expect_false("bot_crypto_decrypt" %in% ls(asNamespace("corteza"),
                                             all.names = TRUE))
expect_false("bot_send_maybe_encrypted" %in% ls(asNamespace("corteza"),
                                                   all.names = TRUE))
# ... and bot_poll() no longer takes a context to be handed one.
expect_false("crypto" %in% names(formals(corteza::bot_poll)))
# bot_run_init() no longer builds one. Read off the source rather than
# from a call: the real function syncs, catches up on invites, and
# backfills, so calling it here would reach a homeserver.
expect_false(any(grepl("crypto", deparse(body(corteza::bot_run_init)))))
expect_false(any(grepl("crypto", deparse(body(corteza::bot_run_step)))))

# e2ee off is the default and stays exactly as it was: no crypto context
# on the client, nothing asked of the store.
local({
    iso <- isolate_config(base_cfg())
    on.exit(restore_config(iso), add = TRUE)
    cs <- crypto_seam()
    cli <- corteza:::bot_chat_client(corteza:::bot_load_config(),
                                        .crypto = cs$ops)
    expect_null(cli$env$crypto)
    expect_false(chat.api::chat_capabilities(cli)$e2ee)
    expect_null(cs$log$store)
})

# e2ee on: the config flag reaches the adapter, and nothing else does.
# corteza names no store. The adapter derives one per Matrix device off
# this same config and records that identity in it, so the store is
# unique to (user_id, device_id) without corteza having a second place to
# get that wrong.
local({
    iso <- isolate_config(base_cfg(e2ee = TRUE))
    on.exit(restore_config(iso), add = TRUE)
    cs <- crypto_seam()
    cli <- corteza:::bot_chat_client(corteza:::bot_load_config(),
                                        .crypto = cs$ops)
    expect_true(chat.api::chat_capabilities(cli)$e2ee)
    expect_null(cli$crypto_store)
    # Built on first use, not at construction: key publication is an
    # authenticated request, and the stored token may already be rejected
    # at startup.
    expect_null(cli$env$crypto)
    expect_identical(cs$log$inits, 0L)
})

# corteza no longer computes a store path at all -- that briefly lived
# here, keyed on user_id alone, which is the right shape for telling
# two bots apart and the wrong one for an Olm account, since an
# account belongs to a device.
expect_false("bot_crypto_store" %in% ls(asNamespace("corteza"),
                                           all.names = TRUE))
expect_false(any(grepl("crypto_store",
                       deparse(body(corteza:::bot_chat_client)))))

# Decrypted traffic reaches the poll loop as ordinary messages, with
# encrypted carried through. corteza used to run its own decrypt off
# chat_poll()$raw and concatenate the results itself.
local({
    iso <- isolate_config(base_cfg(sync_token = "s1", e2ee = TRUE, user_id = "@decrypt:example"))
    on.exit(restore_config(iso), add = TRUE)
    seen <- list()
    orig_record <- corteza:::bot_msg_record
    assignInNamespace("bot_msg_record", function(m, addressed = FALSE) {
        rec <- orig_record(m, addressed)
        seen[[length(seen) + 1L]] <<- rec
        rec
    }, ns = "corteza")
    on.exit(assignInNamespace("bot_msg_record", orig_record,
                              ns = "corteza"), add = TRUE)

    cs <- crypto_seam(decrypted = list(
        list(room_id = "!secret:example", event_id = "$enc1:example",
             sender = "@bot:example", body = "shh", msgtype = "m.text",
             sender_verified = TRUE, is_self = TRUE)))
    seams <- list(
        .sync = function(client, timeout = 0L, save = TRUE, ...) {
            client$sync_token <- "s2"
            sync_saved(client, save)
            list(sync = sync_with_message(), client = client,
                 first_run = FALSE)
        },
        # is_self on both, so the loop takes each one up and moves on.
        .extract = function(sync_resp, self_id, ...) {
            list(list(event_id = "$ev1:example", room_id = "!room:example",
                      sender = "@bot:example", body = "hello",
                      msgtype = "m.text", is_self = TRUE))
        },
        .crypto = cs$ops)

    replied <- with_seamed_client(
        seams,
        corteza::bot_poll(timeout = 0L,
                             sessions = seeded_sessions(c("!room:example",
                                                          "!secret:example"))))
    expect_equal(replied, 0L)
    expect_identical(cs$log$decrypts, 1L)
    # Both the cleartext and the decrypted message arrived, in that order.
    expect_identical(length(seen), 2L)
    expect_identical(seen[[1L]]$id, "$ev1:example")
    expect_false(seen[[1L]]$encrypted)
    expect_identical(seen[[2L]]$id, "$enc1:example")
    expect_identical(seen[[2L]]$channel, "!secret:example")
    expect_identical(seen[[2L]]$body, "shh")
    expect_true(seen[[2L]]$encrypted)
    expect_true(seen[[2L]]$sender_verified)
})

# Encrypted rooms go out through the transport contract now, and the
# adapter routes them to Megolm. corteza has no second send path to keep
# in step -- which is what used to make a cleartext leak possible, since
# a room the adapter thought was plain got a plaintext PUT.
local({
    iso <- isolate_config(base_cfg(e2ee = TRUE, user_id = "@routing:example"))
    on.exit(restore_config(iso), add = TRUE)
    cfg <- corteza:::bot_load_config()

    sent <- character()
    cs <- crypto_seam()
    seams <- list(
        .send = function(client, text, room = NULL, ...) {
            sent <<- c(sent, text)
            "$plain:example"
        },
        .sync = function(...) stop("unused"),
        .extract = function(...) stop("unused"),
        .crypto = cs$ops)

    with_seamed_client(seams, {
        # Encrypted room: the contract call goes through, and the adapter
        # sends it encrypted rather than in the clear.
        eid <- corteza:::bot_reply_send(corteza:::bot_chat_client(cfg), "!secret:example", "shh",
                                       run_id = "$trigger")
        expect_equal(eid, "$enc:example")
        expect_identical(length(cs$log$sent), 1L)
        expect_identical(cs$log$sent[[1L]]$text, "shh")
        enc_run <- cs$log$sent[[1L]]$extra$extra$org.agentteams.run
        if (structured) {
            expect_identical(enc_run$run_id, "$trigger")
            expect_identical(enc_run$blocks[[1L]]$text, "shh")
        } else expect_null(enc_run)
        expect_equal(length(sent), 0L)

        # Plaintext room on the same client: cleartext, and no Megolm.
        pid <- corteza:::bot_reply_send(corteza:::bot_chat_client(cfg), "!room:example", "hi")
        expect_equal(pid, "$plain:example")
        expect_identical(length(cs$log$sent), 1L)
        expect_equal(sent, "hi")
    })
})


# ---------------------------------------------------------------
# The exported send contract survives the rewire
# ---------------------------------------------------------------

# chat.api's `kind` vocabulary is message/notice/emote, which maps onto
# exactly three msgtypes. bot_send() is exported with msgtype as a
# documented argument, so anything outside those three has to keep going
# out verbatim instead of being laundered through kind and coming back
# as m.text.
local({
    iso <- isolate_config(base_cfg())
    on.exit(restore_config(iso), add = TRUE)
    seen <- list()

    orig_send <- mx.client::mx_send_text
    assignInNamespace("mx_send_text", function(client, text, room = NULL,
                                               msgtype = "m.text",
                                               markdown = FALSE, ...) {
        formatted <- if (isTRUE(markdown)) {
            mx.client::mx_markdown_to_html(text)
        } else {
            NULL
        }
        seen[[length(seen) + 1L]] <<- list(msgtype = msgtype,
                                           markdown = markdown,
                                           text = text,
                                           formatted = formatted)
        "$direct:example"
    }, ns = "mx.client")
    on.exit(assignInNamespace("mx_send_text", orig_send, ns = "mx.client"),
            add = TRUE)

    seams <- list(.sync = function(...) stop("unused"),
                  .extract = function(...) stop("unused"))
    with_seamed_client(seams, {
        # The three the contract models ride it, and arrive intact.
        for (mt in c("m.text", "m.notice", "m.emote")) {
            corteza::bot_send("x", room_id = "!room:example", msgtype = mt)
            expect_equal(seen[[length(seen)]]$msgtype, mt)
        }
        # The ones it does not model go direct, still intact.
        for (mt in c("m.image", "m.file", "m.audio")) {
            corteza::bot_send("x", room_id = "!room:example", msgtype = mt)
            expect_equal(seen[[length(seen)]]$msgtype, mt)
        }
        # markdown survives both routes, including pipe tables. This is the
        # executable guard for a table-rendering regression: text
        # m.room.message goes corteza -> chat.api -> mx.client, while msgtypes
        # outside chat.api's vocabulary still go corteza -> mx.client direct.
        table_md <- paste(c(
            "| package | days per submission | latest |",
            "|---|---:|---:|",
            "| `llm.api` | 20.8 | 2026-06-26 |",
            "| `tinyrox` | 52.5 | 2026-06-24 |"
        ), collapse = "\n")
        corteza::bot_send(table_md, room_id = "!room:example",
                             markdown = TRUE)
        chat_route <- seen[[length(seen)]]
        expect_true(chat_route$markdown)
        expect_true(grepl("<table>", chat_route$formatted, fixed = TRUE))
        expect_true(grepl("<td><code>llm.api</code></td>",
                          chat_route$formatted, fixed = TRUE))
        corteza::bot_send(table_md, room_id = "!room:example",
                             msgtype = "m.image", markdown = TRUE)
        direct_route <- seen[[length(seen)]]
        expect_true(direct_route$markdown)
        expect_true(grepl("<table>", direct_route$formatted, fixed = TRUE))
    })
})

# The event id comes back, and it autoprints. chat_send() returns it
# invisibly; a user typing bot_send() at the console saw the id
# before the rewire and has to keep seeing it.
local({
    iso <- isolate_config(base_cfg())
    on.exit(restore_config(iso), add = TRUE)
    seams <- list(.send = function(client, text, room = NULL, ...) {
                      "$ev:example"
                  },
                  .sync = function(...) stop("unused"),
                  .extract = function(...) stop("unused"))
    with_seamed_client(seams, {
        out <- withVisible(corteza::bot_send("hi", room_id = "!room:example"))
        expect_equal(out$value, "$ev:example")
        expect_true(out$visible)
    })
})

# A 200 with no event_id in it. mx.client answers NULL, chat_send()
# as.character()s that into character(0), and every caller here tests
# the result with is.null() -- which character(0) passes, taking
# bot_remember_event() down with it mid-batch. Both send paths hand
# back a real NULL.
local({
    iso <- isolate_config(base_cfg())
    on.exit(restore_config(iso), add = TRUE)
    cfg <- corteza:::bot_load_config()
    seams <- list(.send = function(client, text, room = NULL, ...) NULL,
                  .sync = function(...) stop("unused"),
                  .extract = function(...) stop("unused"))
    with_seamed_client(seams, {
        expect_null(corteza::bot_send("hi", room_id = "!room:example"))
        expect_null(corteza:::bot_reply_send(corteza:::bot_chat_client(cfg), "!room:example", "hi"))
    })
    # The guard the poll loop actually uses, and the call it guards.
    expect_equal(corteza:::bot_remember_event(character(), character(0)),
                 character())
})


# ---------------------------------------------------------------
# Typing indicator: the other rewired site
# ---------------------------------------------------------------

# Not one of the four invariants, but the unit changed with the rewire.
# mx.api counts milliseconds and the contract counts seconds, so a
# timeout passed through unconverted is a 120000-second indicator (or a
# 120ms one) and nobody notices until a bot looks dead mid-turn.
local({
    iso <- isolate_config(base_cfg())
    on.exit(restore_config(iso), add = TRUE)
    cfg <- corteza:::bot_load_config()
    seen <- list()
    cli <- corteza:::bot_chat_client(cfg, .typing = function(session, room_id,
                                                               typing = TRUE,
                                                               timeout = 30000L) {
        seen[[length(seen) + 1L]] <<- list(room = room_id, on = typing,
                                           timeout = timeout)
        TRUE
    })

    chat.api::chat_typing(cli, "!room:example", TRUE, timeout = 120)
    chat.api::chat_typing(cli, "!room:example", FALSE)

    expect_equal(length(seen), 2L)
    expect_true(seen[[1]]$on)
    expect_equal(seen[[1]]$timeout, 120000L)
    expect_equal(seen[[1]]$room, "!room:example")
    expect_false(seen[[2]]$on)
    # The off-call keeps mx.api's own 30s default, as the pre-rewire
    # bare mx_typing() call did.
    expect_equal(seen[[2]]$timeout, 30000L)

    # A dead indicator is swallowed, never propagated: the pre-rewire
    # code wrapped each call in tryCatch, and dropping that wrapper is
    # only safe because the adapter absorbs the failure itself.
    boom <- corteza:::bot_chat_client(cfg, .typing = function(...) {
        stop("no typing for you")
    })
    expect_silent(ok <- chat.api::chat_typing(boom, "!room:example", TRUE))
    expect_false(ok)
})

# bot_poll() drives typing through the contract, at the 120s cap, and
# no longer calls mx.api::mx_typing() itself.
local({
    # width.cutoff at the maximum so deparse does not split an asserted
    # call across elements and quietly turn a grep into a false pass.
    src <- paste(deparse(body(corteza::bot_poll), width.cutoff = 500L),
                 collapse = "\n")
    expect_true(grepl("chat_typing(chat_now(), m$channel, TRUE, timeout = 120)", src,
                      fixed = TRUE))
    expect_true(grepl("chat_typing(chat_now(), m$channel, FALSE)", src, fixed = TRUE))
    expect_false(grepl("mx_typing", src, fixed = TRUE))
    # ...and the sync itself is the contract's, not a direct mx.client
    # call. Both invariant-1 and invariant-2 tests above would still pass
    # against a hand-rolled mx_with_relogin here, so pin the route.
    expect_true(grepl("chat_poll(chat, timeout = timeout/1000)", src,
                      fixed = TRUE))
    expect_false(grepl("mx_sync_update", src, fixed = TRUE))
})

# bot_require_mx() is version-aware, not just presence-aware.
# requireNamespace() returns TRUE for any installed build, and a
# Suggests floor is a resolution hint rather than a runtime guarantee,
# so a host carrying an older chat.api would otherwise sync -- spending
# the cursor -- and only then die on the missing first_run.
expect_true(exists(".CHAT_API_MIN", envir = asNamespace("corteza")))

# The runtime floor and the Suggests bound name the same version.
#
# Not tidiness. These drifted: two bumps were made with a sed whose
# pattern no longer matched, so the constant sat three versions behind
# while the assertion here was edited by the same non-matching pattern
# and went on passing. CI verified the stale floor against a chat.api
# that satisfied it and went green, which is the failure the verify step
# exists to prevent, arriving through the door it was watching.
#
# Reading DESCRIPTION rather than restating a literal is the point: a
# hard-coded version here can only ever agree with itself.
local({
    dcf <- read.dcf(system.file("DESCRIPTION", package = "corteza"),
                    fields = "Suggests")[[1L]]
    m <- regmatches(dcf, regexpr("chat\\.api \\(>= [0-9.]+\\)", dcf))
    expect_true(length(m) == 1L && nzchar(m))
    declared <- gsub("^.*>= |\\)$", "", m)
    expect_identical(package_version(declared),
                     package_version(corteza:::.CHAT_API_MIN))
})

# The comparison is a version comparison, not a string one: "0.0.1.10"
# sorts before "0.0.1.9" as text and after it as a version.
expect_true(package_version("0.0.1.10") > package_version("0.0.1.9"))
expect_false(package_version("0.0.1.16") >= package_version(corteza:::.CHAT_API_MIN))
# The installed build satisfies it, so the guard passes rather than
# being vacuously untested.
expect_true(utils::packageVersion("chat.api") >=
            package_version(corteza:::.CHAT_API_MIN))
expect_silent(corteza:::bot_require_mx())


# ---------------------------------------------------------------
# A /model switch renames the bot, and that rename can relogin. The
# refreshed token has to reach the acknowledgement send.
#
# This drives bot_poll() rather than calling the helpers, because the
# defect was never in bot_update_displayname() itself -- it was in the
# call site not adopting what it returned. Remove the `cfg <-` at the
# /model branch and this goes red; a test that only calls the helper
# stays green, which is how the bug survived its first fix.
# ---------------------------------------------------------------

local({
    cfg0 <- base_cfg(sync_token = "s1")
    cfg0$model_badge <- "always"
    cfg0$model <- "qwen3:8b"
    cfg0$provider <- "ollama"
    iso <- isolate_config(cfg0)
    on.exit(restore_config(iso), add = TRUE)

    # The rename relogins: mx.client persists a refreshed token and hands
    # back only TRUE, discarding the client it refreshed.
    orig_set <- mx.client::mx_set_displayname
    assignInNamespace("mx_set_displayname",
                      function(client, name, save = TRUE) {
        c <- corteza:::bot_load_config()
        c$token <- "rotated"
        corteza:::bot_save_config(c)
        invisible(TRUE)
    }, ns = "mx.client")
    on.exit(assignInNamespace("mx_set_displayname", orig_set, ns = "mx.client"),
            add = TRUE)

    # Reply gating is a separate concern with its own tests; force the
    # message through so this asserts token propagation and nothing else.
    orig_resp <- corteza:::bot_should_respond
    assignInNamespace("bot_should_respond",
                      function(...) TRUE, ns = "corteza")
    on.exit(assignInNamespace("bot_should_respond", orig_resp,
                              ns = "corteza"), add = TRUE)

    # Capture the client the send is handed. It is the client now, not a
    # config: the rename puts the refreshed credentials back on the
    # object that performed it, so there is one copy instead of two.
    seen_cfg <- NULL
    orig_send <- corteza:::bot_reply_send
    assignInNamespace("bot_reply_send",
                      function(chat, room_id, text, markdown = FALSE, ...) {
        seen_cfg <<- chat$env$mx
        "$ack"
    }, ns = "corteza")
    on.exit(assignInNamespace("bot_reply_send", orig_send,
                              ns = "corteza"), add = TRUE)

    # Pre-seeded registry: no session_setup, no provider calls.
    sessions <- corteza:::bot_new_session_registry()
    s <- new.env(parent = emptyenv())
    s$model_map <- list(cloud = "qwen3:8b")
    s$provider <- "ollama"
    s$default_model <- "qwen3:8b"
    s$default_provider <- "ollama"
    s$history <- list()
    s$transcript <- list()
    s$seen_event_ids <- character()
    assign("!room:example", s, envir = sessions)

    # The adapter extracts the messages bot_poll() reads, so the
    # message still has to be in the sync the .sync seam returns.
    seams <- list(
        .sync = function(client, timeout = 0L, save = TRUE, ...) {
            ev <- list(type = "m.room.message", event_id = "$m1",
                       sender = "@human:example",
                       origin_server_ts = 1700000000000,
                       content = list(msgtype = "m.text",
                           body = "/model claude-sonnet-4-6 anthropic_claude"))
            list(sync = list(next_batch = "s2", rooms = list(join = list(
                     "!room:example" = list(timeline = list(events = list(ev)))))),
                 client = client, first_run = FALSE)
        })

    with_seamed_client(seams,
        corteza::bot_poll(timeout = 0L, sessions = sessions))

    # The send ran with the token the rename produced, not the one the
    # homeserver had just rejected.
    expect_equal(seen_cfg$token, "rotated")
})


# ---------------------------------------------------------------
# The encrypted send takes the caller's live cfg, not a copy cached at
# crypto init. Reintroduce a cached client and this goes red.
# ---------------------------------------------------------------

# The Olm account is interned per identity and outlives any one client,
# so the danger is a config interned along with it. The crypto context
# holds no client for exactly this reason: it is built once, and the token
# rotates under it. Every send has to read the cfg it was called with.
local({
    iso <- isolate_config(base_cfg(e2ee = TRUE, user_id = "@livecfg:example"))
    on.exit(restore_config(iso), add = TRUE)
    cs <- crypto_seam(encrypted_rooms = "!room:example")

    stale <- corteza:::bot_load_config()
    live <- stale
    live$token <- "rotated"

    seams <- list(.sync = function(...) stop("unused"),
                  .extract = function(...) stop("unused"),
                  .crypto = cs$ops)
    with_seamed_client(seams, {
        # Build once against the pre-rotation config, which is what
        # interns the context, then send against the rotated one.
        corteza:::bot_reply_send(corteza:::bot_chat_client(stale), "!room:example", "before")
        corteza:::bot_reply_send(corteza:::bot_chat_client(live), "!room:example", "after")
    })
    expect_identical(length(cs$log$sent), 2L)
    expect_identical(cs$log$sent[[1L]]$mx$token, "tok")
    expect_identical(cs$log$sent[[2L]]$mx$token, "rotated")
    # corteza names no store, so the adapter derives one from the config's
    # own device identity.
    expect_null(cs$log$store)
    # Interning is what makes per-use client building affordable with e2ee
    # on. Two sends built two clients above, and the account was loaded
    # once; without it every send would unpickle it and republish 50
    # one-time keys. It survives the token rotation, because the identity
    # is (user_id, device_id) and neither of those rotates.
    expect_identical(cs$log$inits, 1L)
    with_seamed_client(seams, corteza:::bot_reply_send(corteza:::bot_chat_client(live), "!room:example",
                                                          "again"))
    expect_identical(cs$log$inits, 1L)
})


# ---------------------------------------------------------------
# /clear renames too, so it has the same relogin exposure as /model.
# ---------------------------------------------------------------

local({
    cfg0 <- base_cfg(sync_token = "s1")
    cfg0$model_badge <- "always"
    cfg0$model <- "qwen3:8b"
    iso <- isolate_config(cfg0)
    on.exit(restore_config(iso), add = TRUE)

    orig_set <- mx.client::mx_set_displayname
    assignInNamespace("mx_set_displayname",
                      function(client, name, save = TRUE) {
        c <- corteza:::bot_load_config()
        c$token <- "rotated"
        corteza:::bot_save_config(c)
        invisible(TRUE)
    }, ns = "mx.client")
    on.exit(assignInNamespace("mx_set_displayname", orig_set, ns = "mx.client"),
            add = TRUE)

    orig_resp <- corteza:::bot_should_respond
    assignInNamespace("bot_should_respond", function(...) TRUE,
                      ns = "corteza")
    on.exit(assignInNamespace("bot_should_respond", orig_resp,
                              ns = "corteza"), add = TRUE)

    seen_cfg <- NULL
    orig_send <- corteza:::bot_reply_send
    assignInNamespace("bot_reply_send",
                      function(chat, room_id, text, markdown = FALSE, ...) {
        seen_cfg <<- chat$env$mx
        "$ack"
    }, ns = "corteza")
    on.exit(assignInNamespace("bot_reply_send", orig_send,
                              ns = "corteza"), add = TRUE)

    # /clear deletes the room's session and builds a fresh one, and
    # building one calls session_setup(), which wants a provider API key.
    # This test is about which config the acknowledgement is sent with,
    # not about session construction, so the rebuild is stubbed. Without
    # it the file passes only on a machine that happens to have
    # credentials in its environment -- which is why CI never saw it: the
    # whole file used to exit at its requireNamespace guard.
    orig_new <- corteza:::bot_new_session
    assignInNamespace("bot_new_session", function(cfg, ...) {
        e <- new.env(parent = emptyenv())
        e$model_map <- list(cloud = "qwen3:8b")
        e$provider <- "ollama"
        e$history <- list()
        e$transcript <- list()
        e$seen_event_ids <- character()
        e
    }, ns = "corteza")
    on.exit(assignInNamespace("bot_new_session", orig_new, ns = "corteza"),
            add = TRUE)

    sessions <- corteza:::bot_new_session_registry()
    s <- new.env(parent = emptyenv())
    s$model_map <- list(cloud = "qwen3:8b")
    s$provider <- "ollama"
    s$history <- list()
    s$transcript <- list()
    s$seen_event_ids <- character()
    assign("!room:example", s, envir = sessions)

    seams <- list(
        .sync = function(client, timeout = 0L, save = TRUE, ...) {
            ev <- list(type = "m.room.message", event_id = "$c1",
                       sender = "@human:example",
                       origin_server_ts = 1700000000000,
                       content = list(msgtype = "m.text", body = "/clear"))
            list(sync = list(next_batch = "s2", rooms = list(join = list(
                     "!room:example" = list(timeline = list(events = list(ev)))))),
                 client = client, first_run = FALSE)
        })

    with_seamed_client(seams,
        corteza::bot_poll(timeout = 0L, sessions = sessions))
    expect_equal(seen_cfg$token, "rotated")
})


# ---------------------------------------------------------------
# Relogin succeeds, the retry then fails. mx_with_relogin() persists the
# refreshed client BEFORE retrying, so the live token is on disk even
# though the call threw. Returning the caller's cfg on the error path
# discarded it and sent the acknowledgement on the rejected token.
#
# The earlier guards only modelled "persist, then succeed", so this path
# stayed green through two rounds of fixes.
# ---------------------------------------------------------------

local({
    cfg0 <- base_cfg(sync_token = "s1")
    cfg0$model_badge <- "always"
    cfg0$model <- "qwen3:8b"
    iso <- isolate_config(cfg0)
    on.exit(restore_config(iso), add = TRUE)

    orig_set <- mx.client::mx_set_displayname
    assignInNamespace("mx_set_displayname",
                      function(client, name, save = TRUE) {
        # The relogin half: refreshed token reaches disk.
        c <- corteza:::bot_load_config()
        c$token <- "rotated"
        corteza:::bot_save_config(c)
        # The retry half: rate-limited, so the call throws anyway.
        stop("M_LIMIT_EXCEEDED: slow down")
    }, ns = "mx.client")
    on.exit(assignInNamespace("mx_set_displayname", orig_set, ns = "mx.client"),
            add = TRUE)

    got <- corteza:::bot_update_displayname(corteza:::bot_load_config())
    expect_equal(got$token, "rotated")
})

# ---------------------------------------------------------------
# Invitations come from chat_poll(), not from $raw
# ---------------------------------------------------------------

# The last thing this loop read off the raw sync. With invites arriving
# as records, res$raw goes unread entirely -- which was the point of the
# whole migration.
expect_false(any(grepl("res$raw", deparse(body(corteza::bot_poll)),
                       fixed = TRUE)))
# ... and the sender walk is gone: mx.client owns the invite_state shape.
expect_false("bot_invite_inviters" %in% ls(asNamespace("corteza"),
                                              all.names = TRUE))
expect_false("bot_extract_invites" %in% ls(asNamespace("corteza"),
                                              all.names = TRUE))

if ("chat_invite" %in% getNamespaceExports("chat.api")) {
    invite_rec <- function(channel, inviter) {
        chat.api::chat_invite(channel = channel, inviter = inviter)
    }

    # An operator's invite is joined, through chat_join().
    local({
        iso <- isolate_config(base_cfg())
        on.exit(restore_config(iso), add = TRUE)
        joined <- character()
        seams <- list(
            .sync = function(client, timeout = 0L, save = TRUE, ...) {
                sync_saved(client, save)
                client$sync_token <- "s2"
                list(sync = list(rooms = list(invite = list(
                         `!new:example` = list(invite_state = list(events = list(
                             list(type = "m.room.member",
                                  state_key = "@bot:example",
                                  sender = "@troy:example",
                                  content = list(membership = "invite")))))))),
                     client = client, first_run = FALSE)
            },
            .extract = function(...) list(),
            .join = function(session, room_id) {
                joined <<- c(joined, room_id)
                room_id
            })
        cfg <- corteza:::bot_load_config()
        cfg$operators <- "@troy:example"
        corteza:::bot_save_config(cfg)
        suppressMessages(with_seamed_client(
            seams, corteza::bot_poll(timeout = 0L,
                                        sessions = seeded_sessions(character()))))
        expect_identical(joined, "!new:example")
    })

    # A stranger's invite is refused, and nothing is joined.
    local({
        iso <- isolate_config(base_cfg())
        on.exit(restore_config(iso), add = TRUE)
        joined <- character()
        seams <- list(
            .sync = function(client, timeout = 0L, save = TRUE, ...) {
                sync_saved(client, save)
                client$sync_token <- "s2"
                list(sync = list(rooms = list(invite = list(
                         `!bad:example` = list(invite_state = list(events = list(
                             list(type = "m.room.member",
                                  state_key = "@bot:example",
                                  sender = "@stranger:example",
                                  content = list(membership = "invite")))))))),
                     client = client, first_run = FALSE)
            },
            .extract = function(...) list(),
            .join = function(session, room_id) {
                joined <<- c(joined, room_id)
                room_id
            })
        cfg <- corteza:::bot_load_config()
        cfg$operators <- "@troy:example"
        corteza:::bot_save_config(cfg)
        msgs <- capture.output(with_seamed_client(
            seams, corteza::bot_poll(timeout = 0L,
                                        sessions = seeded_sessions(character()))),
            type = "message")
        expect_identical(joined, character())
        expect_true(any(grepl("refusing invite", msgs)))
    })

    # A bot with no operators joins nothing, whoever sent the invite,
    # and its log says what would change that. Up to 0.8.0 it joined.
    local({
        iso <- isolate_config(base_cfg())
        on.exit(restore_config(iso), add = TRUE)
        joined <- character()
        seams <- list(
            .sync = function(client, timeout = 0L, save = TRUE, ...) {
                sync_saved(client, save)
                client$sync_token <- "s2"
                list(sync = list(rooms = list(invite = list(
                         `!new:example` = list(invite_state = list(events = list(
                             list(type = "m.room.member",
                                  state_key = "@bot:example",
                                  sender = "@troy:example",
                                  content = list(membership = "invite")))))))),
                     client = client, first_run = FALSE)
            },
            .extract = function(...) list(),
            .join = function(session, room_id) {
                joined <<- c(joined, room_id)
                room_id
            })
        expect_identical(
            corteza:::bot_operators(corteza:::bot_load_config()), character())
        msgs <- capture.output(with_seamed_client(
            seams, corteza::bot_poll(timeout = 0L,
                                        sessions = seeded_sessions(character()))),
            type = "message")
        expect_identical(joined, character())
        expect_true(any(grepl("refusing invite to !new:example", msgs,
                              fixed = TRUE)))
        expect_true(any(grepl("has no operators", msgs, fixed = TRUE)))
    })

    # A join that fails does not take the others with it: one revoked
    # invite must not stop the loop or the rooms beside it.
    local({
        tried <- character()
        registerS3method("chat_join", "chat_j", function(client, channel, ...) {
            tried <<- c(tried, channel)
            if (channel == "!b:ex") stop("M_FORBIDDEN")
            channel
        }, envir = asNamespace("chat.api"))
        joined <- suppressMessages(corteza:::bot_accept_invites(
            structure(list(), class = c("chat_j", "chat_client")),
            c("!a:ex", "!b:ex", "!c:ex")))
        expect_identical(tried, c("!a:ex", "!b:ex", "!c:ex"))
        expect_identical(joined, c("!a:ex", "!c:ex"))
    })
}

# "Were we addressed" is the adapter's answer now, not a regex in this
# package. bot_poll() asks chat.api::chat_addressed() once per message
# while the contract's chat_message is still in hand, and carries the
# verdict onto the record the reply gate reads. corteza used to split the
# Matrix user id on its colon and look for "@localpart" itself.
local({
    iso <- isolate_config(base_cfg(sync_token = "s1"))
    on.exit(restore_config(iso), add = TRUE)
    seen <- list()
    orig_record <- corteza:::bot_msg_record
    assignInNamespace("bot_msg_record", function(m, addressed = FALSE) {
        rec <- orig_record(m, addressed)
        seen[[length(seen) + 1L]] <<- rec
        rec
    }, ns = "corteza")
    on.exit(assignInNamespace("bot_msg_record", orig_record,
                              ns = "corteza"), add = TRUE)

    # is_self on all four, so each is ingested and the loop moves on
    # without reaching a model. The gate is tested directly elsewhere;
    # what is proved here is that the flag arrives, and with the right
    # value, on a real trip through the adapter.
    ev <- function(id, body, mentions = NULL) {
        list(event_id = id, room_id = "!room:example",
             sender = "@bot:example", body = body, msgtype = "m.text",
             is_self = TRUE, mentions = mentions)
    }
    seams <- list(
        .sync = function(client, timeout = 0L, save = TRUE, ...) {
            client$sync_token <- "s2"
            sync_saved(client, save)
            list(sync = sync_with_message(), client = client,
                 first_run = FALSE)
        },
        .extract = function(sync_resp, self_id, ...) {
            list(ev("$1:example", "just chatting"),
                 ev("$2:example", "@bot hello"),
                 ev("$3:example", "nothing", mentions = list("@bot:example")),
                 ev("$4:example", "ask @bot.deploy instead"))
        })

    replied <- with_seamed_client(
        seams,
        corteza::bot_poll(timeout = 0L,
                             sessions = seeded_sessions("!room:example")))
    expect_equal(replied, 0L)
    expect_identical(length(seen), 4L)
    expect_false(seen[[1L]]$addressed)
    # The transport's plain-text form, which this package no longer knows.
    expect_true(seen[[2L]]$addressed)
    # The declared m.mentions list, which it never needed to.
    expect_true(seen[[3L]]$addressed)
    # A longer localpart is somebody else. The old \\b boundary called
    # this a mention of @bot and the wrong bot answered.
    expect_false(seen[[4L]]$addressed)
})

# self_id comes from chat_whoami(), and it is load-bearing beyond the
# mention gate: it is the bot's own entry in the known-bots list, which
# is what stops the bot from counting itself as one of the room's humans.
# Get it wrong and a two-member room reads as two humans, so every
# incoming message is ingested with a "[sender]" attribution prefix it
# should not have -- and the model's context quietly changes shape.
local({
    cfg <- base_cfg(sync_token = "s1")
    # Operators keeps the lone human from being answered outright, so
    # this exercises the ingest path without reaching a model.
    cfg$operators <- "@troy:example"
    iso <- isolate_config(cfg)
    on.exit(restore_config(iso), add = TRUE)

    sessions <- seeded_sessions("!room:example")
    session <- get("!room:example", envir = sessions)
    # Seeded so the loop does not fetch: the member list is the input
    # under test, not the thing being tested.
    session$members <- c("@bot:example", "@ann:example")
    session$members_at <- Sys.time()

    seams <- list(
        .sync = function(client, timeout = 0L, save = TRUE, ...) {
            client$sync_token <- "s2"
            sync_saved(client, save)
            list(sync = sync_with_message(), client = client,
                 first_run = FALSE)
        },
        .extract = function(sync_resp, self_id, ...) {
            list(list(event_id = "$h1:example", room_id = "!room:example",
                      sender = "@ann:example", body = "just chatting",
                      msgtype = "m.text", is_self = FALSE))
        })

    replied <- with_seamed_client(
        seams, corteza::bot_poll(timeout = 0L, sessions = sessions))
    expect_equal(replied, 0L)
    expect_identical(length(session$transcript), 1L)
    # Unprefixed: one human in the room, so there is nobody to
    # distinguish them from. A self_id that did not match the bot's own
    # account would make this "[@ann:example] just chatting".
    expect_identical(session$transcript[[1L]]$content, "just chatting")
})

# A group's follow-up window starts again when the reply arrives. Matrix
# includes the sender in m.mentions when they reply to their own upload.
local({
    cfg <- base_cfg()
    iso <- isolate_config(cfg)
    on.exit(restore_config(iso), add = TRUE)
    sessions <- seeded_sessions("!room:example")
    session <- get("!room:example", envir = sessions)
    sender <- "@ann:example"
    other <- "@bob:example"
    session$members <- c(cfg$user_id, sender, other)
    session$members_at <- Sys.time()
    turns <- character()

    orig_turn <- corteza:::bot_run_turn_in_cwd
    assignInNamespace("bot_run_turn_in_cwd", function(prompt, session) {
        turns <<- c(turns, prompt)
        # Six minutes pass while the bot works, without sleeping in the test.
        session$engaged[[sender]] <- Sys.time() - 360
        "finished"
    }, ns = "corteza")
    on.exit(assignInNamespace("bot_run_turn_in_cwd", orig_turn, ns = "corteza"), add = TRUE)
    orig_send <- corteza:::bot_reply_send
    assignInNamespace("bot_reply_send", function(...) "$sent", ns = "corteza")
    on.exit(assignInNamespace("bot_reply_send", orig_send, ns = "corteza"), add = TRUE)

    poll <- function(id, mention = character(), author = sender) {
        sync <- sync_with_message()
        event <- sync$rooms$join[[1L]]$timeline$events[[1L]]
        event$event_id <- paste0("$", id)
        event$sender <- author
        event$content$body <- id
        event$content[["m.mentions"]] <- list(user_ids = as.list(mention))
        sync$rooms$join[[1L]]$timeline$events <- list(event)
        seams <- list(.sync = function(client, ...) {
            list(sync = sync, client = client, first_run = FALSE)
        })
        with_seamed_client(seams, corteza::bot_poll(timeout = 0L, sessions = sessions))
    }

    expect_equal(poll("start", cfg$user_id), 1L)
    expect_equal(poll("follow-up"), 1L)
    expect_equal(poll("different-speaker", author = other), 0L)
    session$engaged[[sender]] <- Sys.time()
    expect_equal(poll("my-upload", sender), 1L)
    expect_equal(poll("over-to-someone-else", c(sender, other)), 0L)
    expect_equal(poll("after-redirect"), 0L)
    expect_equal(length(turns), 3L)
})

# ---------------------------------------------------------------
# Startup backfill. In-memory history is process-local and dies on
# restart, so this is what a fresh process knows about the conversation
# it is walking into. It reads chat_channels() and chat_history() now --
# the last two direct mx.api calls in this package.
# ---------------------------------------------------------------

hist_ev <- function(id, body, sender = "@ann:example", msgtype = "m.text",
                    ts = 1700000000000) {
    list(type = "m.room.message", event_id = id, sender = sender,
         origin_server_ts = ts,
         content = list(msgtype = msgtype, body = body))
}

local({
    iso <- isolate_config(base_cfg())
    on.exit(restore_config(iso), add = TRUE)
    cfg <- corteza:::bot_load_config()

    chat <- corteza:::bot_chat_client(
        cfg,
        .sync = function(...) stop("unused"),
        .extract = function(...) stop("unused"),
        .channels = function(session) "!room:example",
        # Newest-first, the way Matrix pages backwards. The adapter is
        # what flips it, which is the point: this loop used to rev() the
        # chunk itself.
        .history = function(session, room_id, ...) {
            list(chunk = list(
                hist_ev("$3", "and third", ts = 3000),
                hist_ev("$2", "second", sender = "@bot:example", ts = 2000),
                hist_ev("$1", "first", ts = 1000)))
        })

    sessions <- seeded_sessions("!room:example")
    n <- corteza:::bot_backfill_sessions(chat, sessions, cfg)
    expect_equal(n, 1L)

    s <- get("!room:example", envir = sessions)
    expect_identical(length(s$history), 3L)
    # Chronological. A reversed transcript reads plausibly enough that
    # nothing errors and the model just gets the conversation backwards.
    expect_identical(vapply(s$history, function(h) h$content, character(1)),
                     c("first", "second", "and third"))
    # The bot's own traffic comes back as its own turns. Without that a
    # restart re-reads every reply it ever sent as somebody talking to
    # it.
    expect_identical(vapply(s$history, function(h) h$role, character(1)),
                     c("user", "assistant", "user"))
    # One human in the window, so no attribution prefix.
    expect_false(any(grepl("[@ann:example]", 
                           vapply(s$history, function(h) h$content,
                                  character(1)), fixed = TRUE)))
    # Every event is marked seen, so the first live sync after this does
    # not answer messages the backfill already ingested.
    expect_true(all(c("$1", "$2", "$3") %in% s$seen_event_ids))
    expect_identical(length(s$transcript), 3L)
})

# Two humans in the window: senders are labelled, so the model can tell
# them apart. Mirrors the live path's attribution rule.
local({
    iso <- isolate_config(base_cfg())
    on.exit(restore_config(iso), add = TRUE)
    cfg <- corteza:::bot_load_config()
    chat <- corteza:::bot_chat_client(
        cfg,
        .sync = function(...) stop("unused"),
        .extract = function(...) stop("unused"),
        .channels = function(session) "!room:example",
        .history = function(session, room_id, ...) {
            list(chunk = list(hist_ev("$2", "hi", sender = "@bob:example"),
                              hist_ev("$1", "hey", sender = "@ann:example")))
        })
    sessions <- seeded_sessions("!room:example")
    corteza:::bot_backfill_sessions(chat, sessions, cfg)
    s <- get("!room:example", envir = sessions)
    expect_identical(s$history[[1L]]$content, "[@ann:example] hey")
    expect_identical(s$history[[2L]]$content, "[@bob:example] hi")
})

# A notice is not a conversational turn. chat_history() has already
# dropped the msgtypes the contract has no word for, so this is the
# notice/emote filter -- and ingesting one would put the bot's own
# automated output back into the prompt as if a human had said it.
local({
    iso <- isolate_config(base_cfg())
    on.exit(restore_config(iso), add = TRUE)
    cfg <- corteza:::bot_load_config()
    chat <- corteza:::bot_chat_client(
        cfg,
        .sync = function(...) stop("unused"),
        .extract = function(...) stop("unused"),
        .channels = function(session) "!room:example",
        .history = function(session, room_id, ...) {
            list(chunk = list(
                hist_ev("$2", "cat.png", msgtype = "m.image"),
                hist_ev("$n", "system notice", msgtype = "m.notice"),
                hist_ev("$1", "real message")))
        })
    sessions <- seeded_sessions("!room:example")
    corteza:::bot_backfill_sessions(chat, sessions, cfg)
    s <- get("!room:example", envir = sessions)
    expect_identical(length(s$history), 1L)
    expect_identical(s$history[[1L]]$content, "real message")
    # The image never reached this package: an m.image routed through the
    # contract's kind vocabulary would arrive as a text message whose
    # body is a filename.
    expect_false("$2" %in% s$seen_event_ids)
})

local({
    iso <- isolate_config(base_cfg())
    on.exit(restore_config(iso), add = TRUE)
    cfg <- corteza:::bot_load_config()
    room <- "!room:example"
    bot <- cfg$user_id
    sessions <- seeded_sessions(room)
    text <- "Operator (terminal): fixture"
    notice <- function(id, tagged = TRUE, verified = TRUE) {
        chat.api::chat_message(id, room, bot, text, Sys.time(), self = TRUE,
            kind = "notice", encrypted = TRUE, sender_verified = verified,
            raw = list(content = list(ai.cornball.terminal_input = tagged)))
    }
    messages <- list(notice("$one"), notice("$two", FALSE), notice("$three", TRUE, FALSE))
    count <- corteza:::bot_backfill_room(NULL, sessions, cfg, room, messages,
        vapply(messages, "[[", "", "id"), bot)
    expect_equal(count, 1L)
    expect_identical(get(room, sessions)$history, list(list(role = "user", content = text)))
})

# An unreachable homeserver backfills nothing rather than failing the
# whole startup. A bot with no history is still a working bot.
local({
    iso <- isolate_config(base_cfg())
    on.exit(restore_config(iso), add = TRUE)
    cfg <- corteza:::bot_load_config()
    chat <- corteza:::bot_chat_client(
        cfg,
        .sync = function(...) stop("unused"),
        .extract = function(...) stop("unused"),
        .channels = function(session) stop("M_UNKNOWN"))
    expect_equal(corteza:::bot_backfill_sessions(
        chat, corteza:::bot_new_session_registry(), cfg), 0L)
})

# ---------------------------------------------------------------
# The activity trail reaches the room from inside a real poll. Every
# other test of it exercises the module directly; this one proves
# bot_poll() attaches the observer to the session the turn runs on, and
# that what it produces goes out through the adapter.
#
# Remove the rooms_with_activity() wrapper in bot_poll() and this goes
# red. Nothing else does: the module's own tests construct the
# accumulator themselves.
# ---------------------------------------------------------------
local({
    iso <- isolate_config(base_cfg(sync_token = "s1"))
    on.exit(restore_config(iso), add = TRUE)

    orig_resp <- corteza:::bot_should_respond
    assignInNamespace("bot_should_respond", function(...) TRUE, ns = "corteza")
    on.exit(assignInNamespace("bot_should_respond", orig_resp, ns = "corteza"),
            add = TRUE)

    # The turn itself: fire two tool calls through whatever observers the
    # session carries, which is what the agent does for real.
    saw_observer <- FALSE
    orig_turn <- corteza:::bot_run_turn_in_cwd
    assignInNamespace("bot_run_turn_in_cwd", function(prompt, session) {
        saw_observer <<- length(session$on_tool) > 0L
        for (obs in session$on_tool) {
            obs(list(call = list(tool = "bash"), outcome = "ran",
                     success = TRUE))
            obs(list(call = list(tool = "replace_in_file"), outcome = "ran",
                     success = TRUE, diff = list(added = 7L, removed = 2L)))
        }
        "the reply"
    }, ns = "corteza")
    on.exit(assignInNamespace("bot_run_turn_in_cwd", orig_turn, ns = "corteza"),
            add = TRUE)

    # The first frame is a rich send and every one after it is an edit,
    # so the trail lands on two different seams.
    posted <- list()
    edited <- list()
    plain <- character()
    seams <- list(
        .send = function(client, text, room, msgtype, markdown) {
            plain <<- c(plain, text)
            "$final"
        },
        .sync = function(client, timeout = 0L, save = TRUE, ...) {
            client$sync_token <- "s2"
            sync_saved(client, save)
            list(sync = sync_with_message(), client = client,
                 first_run = FALSE)
        },
        .rich = function(session, room_id, body, msgtype = "m.text",
                         extra = NULL) {
            posted[[length(posted) + 1L]] <<- list(body = body,
                                                   html = extra$formatted_body, extra = extra)
            if (identical(msgtype, "m.notice")) "$activity1" else "$final"
        },
        .edit = function(session, room_id, body, msgtype = "m.text",
                         extra = NULL) {
            edited[[length(edited) + 1L]] <<- list(
                body = body,
                target = extra$`m.relates_to`$event_id,
                new = extra$`m.new_content`$body, extra = extra)
            "$activity2"
        })

    replied <- with_seamed_client(
        seams,
        corteza::bot_poll(timeout = 0L,
                          sessions = seeded_sessions("!room:example")))

    expect_equal(replied, 1L)
    # The observer was on the session the turn ran on, not on some
    # other one built beside it.
    expect_true(saw_observer)

    # Older Matrix adapters route the final reply to the text sender.
    expect_equal(length(posted), if (structured) 2L else 1L)
    progress <- posted[[1L]]$extra
    if (structured) {
        final <- posted[[2L]]$extra
        expect_true(progress$org.agentteams.progress_only)
        expect_null(final$org.agentteams.progress_only)
        expect_identical(final$org.agentteams.run$blocks[[1L]]$text, posted[[2L]]$body)
        expect_identical(final$org.agentteams.run$run_id, progress$org.agentteams.run$run_id)
    } else expect_identical(plain, "the reply")
    expect_equal(posted[[1L]]$body, "Ran a command")
    expect_true(grepl("<details><summary>", posted[[1L]]$html, fixed = TRUE))

    # Then an edit with the finished state. The second tool call landed
    # inside the five-second floor, so it did not get a frame of its own
    # -- the final flush is what carries it, and that one ignores the
    # floor because the last frame is what a reader is left looking at.
    expect_equal(length(edited), 1L)
    expect_equal(edited[[1L]]$new, "Edited a file, ran a command  +7 -2")
    # Replacing the message it posted, not some other one.
    expect_equal(edited[[1L]]$target, "$activity1")
    replacement <- edited[[1L]]$extra[["m.new_content"]]
    if (structured) {
        expect_identical(replacement$org.agentteams.run$run_id, final$org.agentteams.run$run_id)
        expect_identical(vapply(replacement$org.agentteams.run$blocks, `[[`, "", "type"),
                         c("tool_call", "tool_call"))
    } else expect_null(replacement$org.agentteams.run)
})

# ---------------------------------------------------------------
# cfg$transport picks the transport behind the one weld point. The
# whole loop above bot_chat_client() runs on the chat.api contract, so
# a config naming another constructor swaps the message plane without
# corteza knowing the package -- which transport a deployment speaks is
# the config's business, and this file never names one.
# ---------------------------------------------------------------

# A config naming the reference adapter's constructor gets the
# reference adapter back. (Absent or "matrix" keeps the Matrix branch,
# which is character-identical to the pre-seam call and pinned by the
# seamed tests above.)
local({
    client <- corteza:::bot_chat_client(
        list(transport = list(constructor = "chat.api::chat_loopback")))
    expect_true(inherits(client, "chat_client"))
    expect_true(inherits(client, "chat_loopback"))
})

# Malformed specs refuse loudly, each at its own layer.
expect_error(corteza:::bot_transport_client(list()),
             "'constructor'")
expect_error(corteza:::bot_transport_client(
    list(constructor = "no-double-colon")),
             "pkg::fn")
expect_error(corteza:::bot_transport_client(
    list(constructor = "not.a.real.pkg::fn")),
             "needs the 'not.a.real.pkg' package")
expect_error(corteza:::bot_transport_client(
    list(constructor = "chat.api::chat_identity",
         args = list(id = "x"))),
             "did not return a chat_client")
expect_error(corteza:::bot_transport_client(
    list(constructor = "chat.api::chat_loopback", args = "oops")),
             "named list")

# save_cursor rides through only when the constructor declares that
# formal by name. corteza's loop never passes `since`, so a stateful
# transport needs the flag -- and a constructor without the formal must
# not have it pushed through `...` on a guess. An explicit config value
# wins over the loop's default.
local({
    takes <- function(root, save_cursor = TRUE) NULL
    lacks <- function(root) NULL
    expect_identical(
        corteza:::bot_transport_args(takes, list(root = "/s"), TRUE),
        list(root = "/s", save_cursor = TRUE))
    expect_identical(
        corteza:::bot_transport_args(takes, list(root = "/s"), FALSE),
        list(root = "/s", save_cursor = FALSE))
    expect_identical(
        corteza:::bot_transport_args(
            takes, list(root = "/s", save_cursor = FALSE), TRUE),
        list(root = "/s", save_cursor = FALSE))
    expect_identical(
        corteza:::bot_transport_args(lacks, list(root = "/s"), TRUE),
        list(root = "/s"))
    expect_identical(corteza:::bot_transport_args(lacks, NULL, TRUE),
                     list())
})

# End to end on the reference adapter: bot_poll() runs a full cycle on
# a non-Matrix transport. chat_loopback's poll reports no first_run, so
# the run stops at corteza's own guard -- proof the dispatch reached the
# loop and the guard names the actual gap. A transport whose poll does
# report first_run (adapter-held cursor) clears it; that contract is
# pinned by the Matrix seams above and by the adapter's own suite.
local({
    dir <- tempfile("corteza-transport-")
    dir.create(dir)
    cfgfile <- file.path(dir, "config.json")
    writeLines(jsonlite::toJSON(
        list(transport = list(constructor = "chat.api::chat_loopback"),
             bots = list()), auto_unbox = TRUE), cfgfile)
    old <- Sys.getenv("CORTEZA_MATRIX_CONFIG", unset = NA)
    Sys.setenv(CORTEZA_MATRIX_CONFIG = cfgfile)
    on.exit({
        if (is.na(old)) {
            Sys.unsetenv("CORTEZA_MATRIX_CONFIG")
        } else {
            Sys.setenv(CORTEZA_MATRIX_CONFIG = old)
        }
        unlink(dir, recursive = TRUE)
    })
    expect_error(corteza::bot_poll(timeout = 0L), "first_run")
})

# ---------------------------------------------------------------
# A picture posted in a room reaches the model as a picture.
#
# Every other media assertion lives in test_media.R and calls
# bot_message_content() directly, so all of them would keep passing if
# bot_poll() never called it and if bot_msg_record() went on dropping
# the attachment. This is the one that walks the whole path: a real
# m.image event through chat.api's media extractor, through the record,
# through the fetch, into the prompt the turn actually runs on.
# ---------------------------------------------------------------
if (requireNamespace("chat.api", quietly = TRUE) &&
    utils::packageVersion("chat.api") >= "0.0.1.24" &&
    corteza:::bot_llm_multimodal()) {
    local({
        iso <- isolate_config(base_cfg(sync_token = "s1"))
        on.exit(restore_config(iso), add = TRUE)

        orig_resp <- corteza:::bot_should_respond
        assignInNamespace("bot_should_respond", function(...) TRUE,
                          ns = "corteza")
        on.exit(assignInNamespace("bot_should_respond", orig_resp,
                                  ns = "corteza"), add = TRUE)

        orig_send <- corteza:::bot_reply_send
        assignInNamespace("bot_reply_send",
                          function(chat, channel, text, ...) "$ack",
                          ns = "corteza")
        on.exit(assignInNamespace("bot_reply_send", orig_send, ns = "corteza"),
                add = TRUE)

        captured <- NULL
        orig_turn <- corteza:::bot_run_turn_in_cwd
        assignInNamespace("bot_run_turn_in_cwd", function(prompt, session) {
            captured <<- prompt
            "I see a picture."
        }, ns = "corteza")
        on.exit(assignInNamespace("bot_run_turn_in_cwd", orig_turn,
                                  ns = "corteza"), add = TRUE)

        png_bytes <- as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a))
        img_sync <- list(next_batch = "s2", rooms = list(join = list(
            `!room:example` = list(timeline = list(events = list(
                list(type = "m.room.message", event_id = "$img1:example",
                     sender = "@ann:example",
                     origin_server_ts = 1700000000000,
                     content = list(msgtype = "m.image",
                                    body = "IMG_0942.png",
                                    url = "mxc://example/abc",
                                    info = list(mimetype = "image/png",
                                                size = 8L)))))))))

        asked <- NULL
        seams <- list(
            .sync = function(client, timeout = 0L, save = TRUE, ...) {
                client$sync_token <- "s2"
                sync_saved(client, save)
                list(sync = img_sync, client = client, first_run = FALSE)
            },
            .download = function(session, mxc_url, dest) {
                asked <<- mxc_url
                writeBin(png_bytes, dest)
                dest
            })

        # A vision provider, since the default registry is on ollama and
        # ollama is off by default.
        sessions <- corteza:::bot_new_session_registry()
        s <- new.env(parent = emptyenv())
        s$provider <- "anthropic"
        s$model_map <- list(cloud = "claude-sonnet-4-6")
        s$history <- list()
        s$transcript <- list()
        s$seen_event_ids <- character()
        assign("!room:example", s, envir = sessions)

        replied <- with_seamed_client(seams,
            corteza::bot_poll(timeout = 0L, sessions = sessions))

        expect_equal(replied, 1L)
        # Fetched through the transport, from the address on the event.
        expect_equal(asked, "mxc://example/abc")
        # And the turn ran on content, not on the filename alone.
        expect_true(inherits(captured, "llm_content"))
        expect_equal(length(captured), 2L)
        expect_true(inherits(captured[[2L]], "llm_image"))
        expect_equal(captured[[2L]]$mime, "image/png")
        expect_equal(captured[[2L]]$data, jsonlite::base64_enc(png_bytes))

        # The Matrix ledger keeps the text. It feeds the vault archive,
        # which is markdown, and a base64 image in it would be noise no
        # reader could use.
        expect_equal(length(s$transcript), 2L)
        expect_true(startsWith(s$transcript[[1L]]$content, "IMG_0942.png"))
        expect_true(grepl("image supplied to model", s$transcript[[1L]]$content, fixed = TRUE))
    })
}
