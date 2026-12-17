source("isolate.R", local = TRUE)
if (!requireNamespace("chat.api", quietly = TRUE) ||
    !requireNamespace("mx.client", quietly = TRUE)) exit_file("needs Matrix adapter")

local({
    ns <- asNamespace("corteza")
    root <- tempfile("image-room-")
    dir.create(root)
    root <- normalizePath(root, winslash = "/", mustWork = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    token <- file.path(root, "synthetic-token")
    writeBin(charToRaw("fixture"), token)
    Sys.setenv(GPU_HOST_BASE = "http://fixture.invalid/", GPU_HOST_TOKEN = token,
               CORTEZA_STATE_DIR = root)
    cfg <- list(user_id = "@bot:example.org", device_id = "TEST", token = "fixture",
                room_id = "!one:example.org", operators = "@owner:example.org",
                server = "https://matrix.invalid", provider = "ollama", model = "test")
    cfg$image_generation <- list(enabled = TRUE, entry = "image")
    vault <- file.path(root, "vault")
    instance <- file.path(root, "instance")
    dir.create(instance)
    dir.create(file.path(vault, "wiki"), recursive = TRUE)
    writeLines("Fixture schema", file.path(vault, "schema.md"))
    # Older supported adapters can generate images but cannot prove a private vault audience.
    info_method <- getS3method("chat_channel_info", "chat_matrix", envir = asNamespace("chat.api"))
    has_audience <- "audience" %in% names(formals(info_method))
    hook <- if (has_audience) function() list(instance = instance, vault = vault)
    rule <- "invite"
    members <- c(cfg$user_id, cfg$operators)
    invited <- FALSE
    encryption <- NULL
    state <- NULL
    files <- list()
    texts <- character()
    record_text <- function(text) {
        texts <<- c(texts, text)
        paste0("$text", length(texts))
    }
    png <- jsonlite::base64_dec(paste0("iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwC",
                                      "AAAAC0lEQVR42mP8/x8AAwMCAO+/aPcAAAAASUVORK5CYII="))
    chat <- ns$bot_chat_client(cfg, save_cursor = FALSE,
        .members = function(...) members, .info = list(name = function(...) NULL,
            topic = function(...) NULL, state = function(...) {
                event <- function(type, content, state_key = "") list(type = type,
                    content = content, state_key = state_key)
                c(list(event("m.room.create", list(room_version = "11")),
                       event("m.room.join_rules", list(join_rule = rule)),
                       event("m.room.history_visibility", list(history_visibility = "joined"))),
                  lapply(members, function(id) event("m.room.member", list(membership = "join"), id)),
                  if (invited) list(event("m.room.member", list(membership = "invite"), "@guest:example.org")))
            }),
        .get_state = function(session, room, type, state_key = "") {
            switch(type, "m.room.join_rules" = list(join_rule = rule),
                   "org.matrix.msc4332.commands" = state, "m.room.encryption" = encryption)
        },
        .state = function(session, room, type, content, state_key) {
            stopifnot(type == "org.matrix.msc4332.commands", state_key == cfg$user_id)
            state <<- content
            "$state"
        }, .read = function(...) TRUE,
        .media = function(client, path, room) {
            stopifnot(room == cfg$room_id)
            files[[length(files) + 1L]] <<- list(path = path, bytes = readBin(path, "raw", 100L))
            paste0("$media", length(files))
        }, .send = function(client, text, ...) record_text(text),
        .rich = function(session, room_id, body, ...) record_text(body))
    patched <- list()
    patch <- function(name, fn, package = "corteza") {
        patched[[length(patched) + 1L]] <<- list(name, get(name, asNamespace(package)), package)
        assignInNamespace(name, fn, package)
    }
    on.exit(for (x in rev(patched)) assignInNamespace(x[[1L]], x[[2L]], x[[3L]]), add = TRUE)
    patch("bot_chat_client", function(...) chat)
    patch("bot_load_config", function(...) cfg)
    patch("bot_run_turn_in_cwd", function(...) stop("image command reached an LLM"))
    patch("chat_poll", function(...) list(first_run = FALSE, messages = list(incoming),
          invites = list(), reactions = list()), "chat.api")
    requests <- list()
    output <- png
    ctype <- "image/png"
    status <- 200L
    changed <- FALSE
    patch(".room_image_http", function(url, body, headers, path) {
        stopifnot(url == "http://fixture.invalid/infer",
            headers$Authorization == paste("Bearer", jsonlite::base64_enc(charToRaw("fixture"))),
            headers$Accept == "image/png", headers[["X-GpuHost-Priority"]] == "interactive",
            headers[["Content-Type"]] == "application/json")
        requests[[length(requests) + 1L]] <<- jsonlite::fromJSON(body, simplifyVector = FALSE)
        writeBin(output, path)
        if (changed) members <<- c(members, "@extra:example.org")
        list(status_code = status, type = ctype)
    })

    sessions <- ns$bot_new_session_registry()
    sequence <- 0L
    poll <- function(body, sender = cfg$operators, thread = NULL, id = NULL) {
        sequence <<- sequence + 1L
        if (is.null(id)) id <- paste0("$test", sequence)
        incoming <<- chat.api::chat_message(id = id, channel = cfg$room_id, sender = sender,
                                           body = body, ts = Sys.time(), thread = thread)
        corteza::bot_poll(sessions = sessions, timeout = 0, system = "fixture",
                          hooks = list(instance_vault = hook))
    }
    can_offer <- function() ns$.room_image_available(chat, cfg$room_id, cfg, cfg$user_id)
    expect_true(can_offer())
    expect_null(ns$bot_parse_image_command("image description"))
    expect_null(ns$bot_parse_image_command("/images"))
    expect_identical(ns$bot_parse_image_command("/image"), "")
    prompt <- "A blue \"flower\"\non paper"
    command <- paste("/image", prompt)
    expect_equal(poll(command, id = "$same"), 1L)
    expect_identical(state$sigil, "/")
    row <- Filter(function(x) x$syntax == "image {prompt}", state$commands)
    expect_length(row, 1L)
    expect_identical(row[[1L]]$arguments[[1L]]$type, "string")
    req <- requests[[1L]]
    expect_identical(req[c("v", "entry", "input")],
                     list(v = "gpu-host/1", entry = "image", input = list(prompt = prompt)))
    expect_identical(req$key, digest::digest(paste(cfg$user_id, cfg$room_id, "$same", sep = "\n"),
                                             algo = "sha256", serialize = FALSE))
    expect_identical(files[[1L]]$bytes, png)
    expect_identical(basename(files[[1L]]$path), "generated.png")
    expect_false(file.exists(files[[1L]]$path))
    expect_true("$media1" %in% get(cfg$room_id, sessions)$seen_event_ids)
    expect_identical(texts, "Generating your image.")
    expect_equal(poll(command, id = "$same"), 0L)
    expect_length(requests, 1L)
    expect_identical(texts, "Generating your image.")
    expect_equal(poll(command), 1L)
    expect_false(identical(requests[[2L]]$key, req$key))
    expect_equal(poll("/image   "), 1L)
    expect_true(grepl("description", tail(texts, 1L)))
    expect_equal(poll(command, thread = "$thread"), 1L)
    expect_length(requests, 2L)

    status <- 503L
    expect_equal(poll(command), 1L)
    expect_true(grepl("couldn't return", tail(texts, 1L), fixed = TRUE))
    status <- 200L
    ctype <- "application/json"
    expect_equal(poll(command), 1L)
    ctype <- "image/png"
    output <- charToRaw("a non-PNG response with an incorrect declared MIME type")
    expect_equal(poll(command), 1L)
    expect_length(files, 2L)
    output <- png
    changed <- TRUE
    expect_equal(poll(command), 1L)
    expect_true(grepl("conversation changed", tail(texts, 1L), fixed = TRUE))
    expect_length(files, 2L)
    expect_false(can_offer())
    members <- c(cfg$user_id, "@stranger:example.org")
    expect_false(can_offer())
    before <- length(requests)
    expect_equal(poll(command, sender = members[2L]), 0L)
    expect_length(requests, before)
    members <- c(cfg$user_id, cfg$operators)
    rule <- "public"
    expect_false(can_offer())
    rule <- "invite"
    encryption <- list(algorithm = "m.megolm.v1.aes-sha2")
    expect_false(can_offer()) # This fixture's transport has E2EE switched off.
    encryption <- NULL
    cfg$image_generation$enabled <- FALSE
    expect_true(ns$bot_publish_model(chat, cfg$room_id, get(cfg$room_id, sessions), cfg,
                                    cfg$user_id, force = TRUE))
    expect_length(Filter(function(x) startsWith(x$syntax, "image"), state$commands), 0L)
    expect_equal(poll(command), 1L)
    expect_length(requests, before)
    cfg$image_generation$enabled <- TRUE
    changed <- FALSE
    cfg$images <- TRUE
    original <- "I want a thumbnail image for the Marigold Radio room."
    expect_equal(poll(paste("/image", original)), 1L)
    expect_identical(tail(texts, 1L), ns$.room_image_question)
    expect_length(requests, before)
    detail <- "Show a retro radio with a flower dial. Wide thumbnail, no text."
    expect_equal(poll(detail), 1L)
    expect_length(requests, before + 1L)
    input <- tail(requests, 1L)[[1L]]$input
    expect_identical(input, list(prompt = paste(original, detail, sep = "\n"),
                                 width = 1024L, height = 576L))
    s <- get(cfg$room_id, sessions)
    expect_true(file.exists(s$image_result$path))
    expect_identical(readBin(s$image_result$path, "raw", 100L), png)
    expect_identical(s$image_result$event, paste0("$media", length(files)))
    expect_true(any(vapply(s$history, function(x) identical(x$content, detail), TRUE)))
    expect_true(grepl("1 x 1 pixels", tail(s$history, 1L)[[1L]]$content, fixed = TRUE))
    expect_true(grepl("I generated and sent", tail(s$history, 1L)[[1L]]$content, fixed = TRUE))
    received <- NULL
    prior <- NULL
    patch("bot_run_turn_in_cwd", function(content, session, ...) {
        received <<- content
        prior <<- session$history
        if (has_audience) {
            expect_identical(session$room_vault$root, vault)
            if (requireNamespace("pensar", quietly = TRUE)) {
                saved <- ns$.room_vault_execute(session, "vault_write",
                    list(path = "wiki/thumbnail.md", text = "The fixture prefers a wide thumbnail."), FALSE)
                expect_false(isTRUE(saved$isError))
            } else {
                found <- ns$.room_vault_execute(session, "vault_search", list(query = "thumbnail"), FALSE)
                expect_false(isTRUE(found$isError))
            }
        }
        "I can see the previous room image."
    })
    patch("chat_typing", function(...) TRUE, "chat.api")
    expect_equal(poll("That is not a thumbnail."), 1L)
    expect_true(is.list(received))
    images <- Filter(function(x) inherits(x, "llm_image"), received)
    expect_length(images, 1L)
    expect_identical(jsonlite::base64_dec(images[[1L]]$data), png)
    expect_true(any(vapply(prior, function(x) identical(x$content, paste("/image", original)), TRUE)))
    expect_identical(tail(texts, 1L), "I can see the previous room image.")
    if (has_audience) {
        expect_identical(file.exists(file.path(vault, "wiki/thumbnail.md")),
                         requireNamespace("pensar", quietly = TRUE))
        invited <- TRUE
        expect_false(can_offer())
        count <- length(requests)
        expect_equal(poll("/image private follow-up"), 0L)
        expect_length(requests, count)
        invited <- FALSE
    }
    expect_equal(poll(original), 1L) # no slash in ordinary chat
    expect_identical(tail(texts, 1L), ns$.room_image_question)
    expect_equal(poll("cancel"), 1L)
    expect_identical(tail(texts, 1L), "Image request cancelled.")
    expect_length(requests, before + 1L)
    expect_equal(poll("Create a square thumbnail with a green fern"), 1L)
    expect_identical(tail(requests, 1L)[[1L]]$input$height, 1024L)
    expect_equal(poll("/image wide thumbnail with a blue bicycle"), 1L)
    expect_identical(tail(requests, 1L)[[1L]]$input$height, 576L)
    cfg$keep_attachments <- FALSE
    expect_equal(poll(command), 1L)
    expect_null(s$image_result$path)

    # Reconstruct the old, unfixed assistant's result without changing room
    # history, downloading a file or generating an image during startup.
    ref <- chat.api::chat_attachment("mxc://example.org/prior", name = "generated.png", mime = "image/png")
    old_prompt <- chat.api::chat_message(id = "$oldprompt", channel = cfg$room_id, sender = cfg$operators,
                                         body = paste("/image", original), ts = Sys.time())
    old_image <- chat.api::chat_message(id = "$oldimage", channel = cfg$room_id, sender = cfg$user_id,
            body = "generated.png", ts = Sys.time(), self = TRUE, attachments = list(ref))
    patch("chat_channels", function(...) cfg$room_id, "chat.api")
    patch("chat_history", function(...) list(messages = list(old_prompt, old_image)), "chat.api")
    fresh <- ns$bot_new_session_registry()
    expect_equal(ns$bot_backfill_sessions(chat, fresh, cfg, system = "fixture"), 1L)
    recovered <- get(cfg$room_id, fresh)
    expect_identical(recovered$image_result$event, "$oldimage")
    expect_identical(recovered$image_result$prompt, original)
    expect_identical(recovered$image_result$attachment, ref)
    expect_true(grepl("I generated and sent", tail(recovered$history, 1L)[[1L]]$content, fixed = TRUE))
    Sys.setenv(GPU_HOST_TOKEN = file.path(root, "missing"))
    expect_false(can_offer())
})
