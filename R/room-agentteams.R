# These projections may contain an ordinary-looking command in their Matrix
# fallback. Only the owning controller or native runtime can consume them.
.room_agentteams_observation <- function(message, backfill_as = NULL) {
    raw <- message$raw
    if (!is.list(raw)) return(FALSE)
    types <- c("org.agentteams.coordination", "com.agentteams.session_receipt")
    if (isTRUE(raw[["type"]] %in% types)) return(TRUE)
    fields <- c("org.agentteams.coordination", "org.agentteams.workflow",
                "org.agentteams.report", "org.agentteams.task_artifact",
                "org.agentteams.approval", "com.agentteams.answer",
                "com.agentteams.control", "com.agentteams.execution",
                "com.agentteams.session_receipt")
    projected <- function(content) {
        if (!is.list(content)) return(FALSE)
        run <- content[["org.agentteams.run"]]
        question <- is.list(run) && identical(run[["version"]], "1") &&
            is.list(run[["blocks"]]) && any(vapply(run[["blocks"]], function(b) {
                is.list(b) && identical(b[["type"]], "confirmation")
            }, logical(1)))
        question || isTRUE(content[["org.agentteams.progress_only"]]) || any(fields %in% names(content))
    }
    content <- raw[["content"]]
    if (!is.list(content)) return(FALSE)
    # Keep our delivered result in assistant history. Never dispatch it as
    # an incoming command, including when another participant copies it.
    if (!is.null(backfill_as) && isTRUE(message$self) &&
        identical(message$sender, backfill_as) && identical(message$kind, "message") &&
        (isTRUE(content[["org.agentteams.progress_only"]]) ||
         (is.list(content[["org.agentteams.report"]]) &&
          identical(content[["org.agentteams.report"]][["text"]], message$body)))) return(FALSE)
    relation <- content[["m.relates_to"]]
    projected(content) || (is.list(relation) && identical(relation[["rel_type"]], "m.replace") &&
        projected(content[["m.new_content"]]))
}

# Some adapters pass ... through to a text sender that rejects unknown
# arguments. Only offer structured content to methods that accept it.
.room_content_supported <- function(chat, verb = "chat_send") {
    for (cls in class(chat)) {
        method <- utils::getS3method(verb, cls, optional = TRUE, envir = asNamespace("chat.api"))
        if (!is.null(method)) return("content" %in% names(formals(method)))
    }
    FALSE
}

.room_send <- function(send, chat, ..., content = NULL, mentions = NULL, edit = FALSE) {
    if (is.null(content) || !.room_content_supported(chat, if (edit) "chat_edit" else "chat_send"))
        return(send(chat, ...))
    if (is.null(mentions)) return(send(chat, ..., content = content))
    send(chat, ..., content = content, mentions = mentions)
}

.room_agentteams_run <- function(blocks, run_id = NULL, progress = FALSE) {
    run <- list(version = "1", blocks = blocks)
    if (is.character(run_id) && length(run_id) == 1L && !is.na(run_id) && nzchar(run_id)) {
        run$run_id <- run_id
    }
    content <- list(org.agentteams.run = run)
    if (!is.null(run$run_id)) content$org.agentteams.run_id <- run$run_id
    if (progress) content$org.agentteams.progress_only <- TRUE
    content
}

# The transport renders Markdown. Bound its current HTML expansion without
# adding a second renderer: escaped text, inline spans, block tags per line,
# and table cells padded to the header width of a possibly sparse table.
.room_agentteams_html_bytes <- function(text) {
    lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
    pipes <- nchar(lines) - nchar(gsub("|", "", lines, fixed = TRUE))
    grid <- sum(pipes > 0L) * (1 + max(c(0L, pipes)))
    spans <- nchar(gsub("[^`*_]", "", text))
    escaped <- jsonlite::toJSON(rooms_escape_html(text), auto_unbox = TRUE)
    nchar(escaped, type = "bytes") + 64 * (length(lines) + 1L) + 16 * spans + 32 * grid
}

.room_agentteams_text <- function(text, run_id = NULL, report = FALSE,
                                  markdown = FALSE, encrypted = FALSE) {
    fallback <- if (report) list(org.agentteams.progress_only = TRUE)
    # Reserve 4 KiB of Matrix's 64 KiB limit for event metadata/relations.
    # Megolm wraps encrypted content in base64, expanding bytes by 4:3.
    limit <- if (encrypted) 45L * 1024L else 60L * 1024L
    bytes <- nchar(enc2utf8(text), type = "bytes")
    if (bytes > limit / 2) return(fallback)
    wire <- list(body = text, msgtype = "m.text")
    html_bytes <- if (isTRUE(markdown)) .room_agentteams_html_bytes(text) else 0
    fits <- function(extra) {
        html_bytes + nchar(jsonlite::toJSON(c(wire, extra), auto_unbox = TRUE), type = "bytes") <= limit
    }
    block <- list(type = "text", text = text, isStreaming = FALSE)
    content <- .room_agentteams_run(list(block), run_id, progress = report)
    if (report && bytes <= 16384L) {
        report_field <- list(org.agentteams.report = list(text = text))
        both <- c(content, report_field)
        if (fits(both)) return(both)
        # A genuine report remains useful if the extra run block would overflow.
        only_report <- c(fallback, report_field)
        if (fits(only_report)) return(only_report)
    }
    if (fits(content)) content else fallback
}

.room_agentteams_block <- function(item) {
    if (identical(item$type, "commentary")) {
        return(list(type = "text", text = item$text, isStreaming = FALSE))
    }
    event <- item$event
    block <- list(type = "tool_call", tool_name = cli_tool_label(event$tool),
                  status = if (isTRUE(event$success) && !isTRUE(event$refused)) "succeeded" else "failed")
    if (nzchar(event$call_id %||% "")) block$tool_call_id <- event$call_id
    if (nzchar(event$command %||% "")) block$arguments <- list(command = event$command)
    if (nzchar(event$output %||% "")) block$result <- event$output
    block
}
