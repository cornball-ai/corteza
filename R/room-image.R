# The configured gpu.ctl router accepts a prompt and returns a PNG. The
# bot owns the route, credential, request key, local filename and room.
bot_parse_image_command <- function(body) {
    cmd <- bot_command_text(body)
    if (!grepl("^/image(?:[[:space:]]|$)", cmd, perl = TRUE)) return(NULL)
    trimws(sub("^/image", "", cmd))
}

.room_image_question <- paste("What should the thumbnail show, and should it include any words?",
    "Tell me if you want a square room icon or a wide 16:9 thumbnail. Reply here, or say cancel.")
.room_image_subject_question <- "What should the thumbnail show, and should it include any words? Reply here, or say cancel."

.room_image_intent <- function(body) {
    grepl(paste0("^(?:(?:please )?(?:generate|create|design|draw|make)(?: me)?|",
                 "i (?:want|need)|i(?:'d| would) like) (?:a |an |the )?",
                 "(?:room |youtube |square |wide )?(?:thumbnail|avatar|image|picture|illustration)\\b"),
          tolower(trimws(body)), perl = TRUE)
}

.room_image_needs_brief <- function(prompt) {
    grepl(paste0("^(?:(?:please )?(?:generate|create|design|draw|make)(?: me)? |i (?:want|need) |",
                 "i(?:'d| would) like )?(?:a |an |the )?(?:room |youtube |square |wide )?",
                 "(?:thumbnail(?: image)?|room (?:avatar|icon))",
                 "(?: for (?:the |our |my )?[^,;.!?\\n]{1,110} (?:room|channel|video))?[.!]?$"),
          tolower(trimws(prompt)), perl = TRUE)
}

.room_image_input <- function(prompt) {
    input <- list(prompt = prompt)
    wide <- grepl("\\b(16\\s*:\\s*9|widescreen|landscape|wide thumbnail|youtube thumbnail)\\b",
                  prompt, ignore.case = TRUE, perl = TRUE)
    square <- grepl("\\b(1\\s*:\\s*1|square|room (?:avatar|icon))\\b", prompt, ignore.case = TRUE, perl = TRUE)
    if (xor(wide, square)) {
        input$width <- 1024L
        input$height <- if (wide) 576L else 1024L
    }
    input
}

.room_image_receipt <- function(event, path = NULL, dimensions = NULL) {
    paste0("I generated and sent a PNG in this conversation",
           if (length(dimensions) == 2L) paste0(" (", paste(dimensions, collapse = " x "), " pixels)"),
           ". Matrix event ", event, ".",
           if (!is.null(path)) paste0(" The retained image is at ", path, "."))
}

.room_image_followup <- function(session, chat, cfg, self_id, msg, content) {
    item <- session$image_result
    if (is.null(item) || !identical(item$sender, msg$sender) ||
        !identical(item$room, msg$channel) || !is.null(msg$thread) ||
        !is.character(content) || length(msg$attachments) || isTRUE(item$shown) ||
        !grepl("\\b(image|thumbnail|picture|avatar|icon|it looks|make it|change it)\\b",
               msg$body, ignore.case = TRUE, perl = TRUE) ||
        !bot_images_enabled(session$provider, cfg) || !bot_llm_multimodal() ||
        !.room_image_available(chat, msg$channel, cfg, self_id, msg$sender)) return(content)
    image <- tryCatch({
        if (!is.null(item$path) && file.exists(item$path) &&
            file.size(item$path) <= bot_image_max_bytes(cfg, session$provider)) {
            llm.api::llm_image(item$path, mime = "image/png")
        } else {
            attachment <- item$attachment
            if (is.null(attachment)) {
                # Retention may be disabled. Read only the confirmed, self-sent
                # event in this same room and let bot_fetch_image discard its temp.
                page <- chat.api::chat_history(chat, item$room, limit = 30L)
                for (m in page$messages) {
                    if (identical(m$id, item$event) && isTRUE(m$self) && length(m$attachments) &&
                        identical(m$attachments[[1L]]$mime, "image/png")) attachment <- m$attachments[[1L]]
                }
            }
            if (!is.null(attachment)) bot_fetch_image(chat, attachment, bot_image_max_bytes(cfg, session$provider))
        }
    }, error = function(e) NULL)
    if (is.null(image)) return(content)
    session$image_result$shown <- TRUE
    llm.api::llm_content(paste(content, "Attached is the image you previously generated in this room.",
                               sep = "\n\n"), image)
}

.room_image_route <- function(cfg) {
    image <- cfg$image_generation
    if (!is.list(image) || !isTRUE(image$enabled)) return(NULL)
    entry <- image$entry %||% "image"
    if (!is.character(entry) || length(entry) != 1L || is.na(entry) ||
        !grepl("^[a-zA-Z0-9][a-zA-Z0-9._-]*$", entry)) return(NULL)
    base <- sub("/+$", "", Sys.getenv("GPU_HOST_BASE"))
    token <- path.expand(Sys.getenv("GPU_HOST_TOKEN"))
    if (!grepl("^https?://[^/?#@[:space:]]+(/[^?#[:space:]]*)?$", base) ||
        !utils::file_test("-f", token) || file.access(token, 4L) != 0L) return(NULL)
    list(url = paste0(base, "/infer"), entry = entry, token_file = token)
}

.room_image_available <- function(chat, room, cfg, self_id, sender = NULL) {
    if (is.null(.room_image_route(cfg))) return(FALSE)
    tryCatch({
        if (!.room_vault_admit(cfg, chat, room, self_id, sender)) return(FALSE)
        ops <- bot_operators(cfg)
        if (!is.null(sender)) ops <- intersect(ops, sender)
        caps <- chat.api::chat_capabilities(chat)
        if (!length(ops) || !isTRUE(caps$files) ||
            !bot_model_room(chat, room, self_id, peers = ops)) return(FALSE)
        # A client with encryption off could upload clear media to an
        # encrypted room. A send with an E2EE client checks the room itself.
        isTRUE(caps$e2ee) || is.null(chat.api::chat_get_state(chat, room, "m.room.encryption"))
    }, error = function(e) FALSE)
}

.room_image_http <- function(url, body, headers, path) {
    h <- curl::new_handle(post = TRUE, postfields = body,
                          followlocation = FALSE, connecttimeout = 10L,
                          timeout = 300L, maxfilesize = 25L * 1024L^2L)
    curl::handle_setheaders(h, .list = headers)
    curl::curl_fetch_disk(url, path, h)
}

.room_image_fetch <- function(route, prompt, key, path) {
    token <- readBin(route$token_file, "raw", n = 4097L)
    if (!length(token) || length(token) > 4096L) stop("Invalid GPU host token file.")
    body <- jsonlite::toJSON(list(v = "gpu-host/1", entry = route$entry,
                             key = key, input = .room_image_input(prompt)), auto_unbox = TRUE)
    headers <- list("Content-Type" = "application/json", Accept = "image/png",
                    Authorization = paste("Bearer", jsonlite::base64_enc(token)),
                    "X-GpuHost-Priority" = "interactive")
    response <- .room_image_http(route$url, as.character(body), headers, path)
    identical(response$status_code, 200L) &&
        identical(tolower(trimws(sub(";.*", "", response$type %||% ""))), "image/png")
}

.room_image_command <- function(session, chat, cfg, self_id, msg, prompt) {
    available <- function() .room_image_available(chat, msg$channel, cfg, self_id, msg$sender)
    if (!is.null(msg$thread)) return("Send /image in the room's main conversation.")
    if (!available()) return("Image generation is unavailable in this conversation.")
    if (!nzchar(prompt)) return("Use /image followed by a description of the picture.")
    pending <- session$image_pending
    session$image_pending <- NULL
    if (!is.null(pending) && !startsWith(trimws(msg$body), "/") &&
        identical(pending$sender, msg$sender) && identical(pending$room, msg$channel)) {
        if (tolower(trimws(prompt)) %in% c("cancel", "cancel.", "stop", "stop.", "never mind", "nevermind"))
            return("Image request cancelled.")
        prompt <- paste(pending$prompt, prompt, sep = "\n")
    } else if (.room_image_needs_brief(prompt)) {
        session$image_pending <- list(sender = msg$sender, room = msg$channel, prompt = prompt)
        return(if (is.null(.room_image_input(prompt)$width)) .room_image_question else .room_image_subject_question)
    }

    directory <- tempfile("room-image-")
    if (!dir.create(directory, mode = "0700")) return("Could not prepare the image file.")
    on.exit(unlink(directory, recursive = TRUE), add = TRUE)
    path <- file.path(directory, "generated.png")
    # Repeated delivery of a Matrix event must identify the same inference
    # to the router, even when two identical prompts are sent separately.
    key <- digest::digest(paste(self_id, msg$channel, msg$id, sep = "\n"),
                          algo = "sha256", serialize = FALSE)
    progress <- "Generating your image."
    progress_content <- .room_progress_content(NULL, chat, msg$channel, cfg)
    progress_id <- tryCatch(bot_reply_send(chat, msg$channel, progress,
                                          progress_content = progress_content),
                            error = function(e) NULL)
    if (!is.null(progress_id)) {
        session$seen_event_ids <- bot_remember_event(session$seen_event_ids, progress_id)
        bot_transcript_add(session, progress_id, "assistant", progress)
    }
    fetched <- tryCatch(.room_image_fetch(.room_image_route(cfg), prompt, key, path),
                        error = function(e) FALSE)
    signature <- as.raw(c(137, 80, 78, 71, 13, 10, 26, 10))
    if (!isTRUE(fetched) || !file.exists(path) || file.size(path) < 33 ||
        !identical(readBin(path, "raw", 8L), signature)) {
        return("The image generator couldn't return a PNG. Try again.")
    }
    if (!available()) return("The conversation changed before the image could be sent.")
    result <- tryCatch(.room_media_send(session, chat, msg$channel, NULL, path),
                       error = function(e) NULL)
    if (is.null(result) || isTRUE(result$isError)) {
        return("The image was generated, but its delivery could not be confirmed.")
    }
    event <- utils::tail(attr(result, "room_event_ids"), 1L)
    dir <- bot_attachments_dir(cfg, msg$channel)
    kept <- if (!is.null(dir)) tryCatch(bot_keep_attachment(path, dir,
        list(name = "generated.png", id = event), event), error = function(e) NULL)
    header <- readBin(path, "raw", 24L)
    dimensions <- if (identical(header[13:16], charToRaw("IHDR")))
        readBin(header[17:24], integer(), n = 2L, size = 4L, endian = "big")
    session$image_result <- list(event = event, room = msg$channel, sender = msg$sender,
                                 path = kept, prompt = prompt)
    receipt <- .room_image_receipt(event, kept, dimensions)
    session$history <- c(session$history, list(list(role = "assistant", content = receipt)))
    NULL
}

# Restore the generation request and its result from the room's own timeline.
# The caller has already assigned this event to its room and thread session.
.room_image_backfill <- function(session, cfg, room, msg, content) {
    if (!is.list(cfg$image_generation) || !isTRUE(cfg$image_generation$enabled) ||
        !is.null(msg$thread)) return(content)
    body <- msg$body
    if (!isTRUE(msg$self) && msg$sender %in% bot_operators(cfg)) {
        prompt <- bot_parse_image_command(body)
        if (is.null(prompt) && .room_image_intent(body)) prompt <- body
        if (!is.null(prompt)) {
            session$image_backfill_prompt <- list(prompt = prompt, sender = msg$sender, room = room)
        } else if (!is.null(session$image_pending) &&
                   identical(session$image_pending$sender, msg$sender) && !endsWith(trimws(body), "?")) {
            if (tolower(trimws(body)) %in% c("cancel", "cancel.", "stop", "stop.", "never mind", "nevermind")) {
                session$image_backfill_prompt <- NULL
            } else {
                session$image_backfill_prompt$prompt <- paste(session$image_pending$prompt, body, sep = "\n")
            }
            session$image_pending <- NULL
        }
    } else if (isTRUE(msg$self) && !is.null(session$image_backfill_prompt)) {
        origin <- session$image_backfill_prompt
        if (body %in% c(.room_image_question, .room_image_subject_question)) session$image_pending <- origin
        if (identical(body, "generated.png") && length(msg$attachments) &&
            identical(msg$attachments[[1L]]$mime, "image/png")) {
            session$image_result <- c(origin, list(event = msg$id, attachment = msg$attachments[[1L]]))
            content <- .room_image_receipt(msg$id)
            session$image_backfill_prompt <- NULL
            session$image_pending <- NULL
        }
    }
    content
}
