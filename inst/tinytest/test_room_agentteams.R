source("isolate.R", local = TRUE)
if (!requireNamespace("chat.api", quietly = TRUE)) exit_file("requires chat.api")

local({
    chat <- chat.api::chat_loopback()
    ns <- asNamespace("corteza")
    s <- new.env(parent = emptyenv())
    s$secret_values <- "sample-secret-value"
    room <- "!test:example"
    latest <- function() tail(chat$env$log, 1L)[[1L]]
    report <- list(self = TRUE, sender = "@bot:ex", body = "Done", kind = "message",
                   raw = list(content = ns$.room_agentteams_text("Done", "id", report = TRUE)))
    expect_true(ns$.room_agentteams_observation(report))
    expect_false(ns$.room_agentteams_observation(report, "@bot:ex"))
    expect_true(ns$.room_agentteams_observation(report, "@other:ex"))
    report$body <- strrep("a", 33000)
    report$raw$content <- ns$.room_agentteams_text(report$body, "id", report = TRUE)
    expect_null(report$raw$content$org.agentteams.report)
    expect_false(ns$.room_agentteams_observation(report, "@bot:ex"))
    report$kind <- "notice"
    expect_true(ns$.room_agentteams_observation(report, "@bot:ex"))
    plain <- function(chat, room, text) text
    expect_equal(ns$.room_send(plain, list(), room, "plain", content = list(x = 1)), "plain")
    expect_equal(ns$.room_send(plain, list(), room, "edit", content = list(x = 1),
                              edit = TRUE), "edit")
    ns$bot_reply_send(chat, room, "Done sample-secret-value", session = s,
                      thread = "$thread", run_id = "$trigger")
    first <- latest()
    structured <- "content" %in% names(formals(getFromNamespace("chat_send.chat_loopback", "chat.api")))
    run <- if (structured) first$raw$content$org.agentteams.run else
        ns$.room_agentteams_text(first$body, "$trigger")$org.agentteams.run
    expect_identical(run$version, "1")
    expect_identical(run$run_id, "$trigger")
    expect_identical(run$blocks, list(list(type = "text", text = first$body, isStreaming = FALSE)))
    expect_false(grepl("sample-secret-value", first$body, fixed = TRUE))
    expect_null(first$raw$content$org.agentteams.progress_only)
    expect_identical(first$thread, "$thread")
    size <- function(n) strrep("a", n)
    long <- ns$.room_agentteams_text(size(4097L), "$trigger", markdown = TRUE, encrypted = TRUE)
    expect_identical(long$org.agentteams.run$blocks[[1L]]$text, size(4097L))
    limit <- ns$.room_agentteams_text(size(16384L), report = TRUE, markdown = TRUE)
    expect_identical(limit$org.agentteams.report$text, size(16384L))
    expect_null(limit$org.agentteams.run)
    expect_null(ns$.room_agentteams_text(size(16385L), report = TRUE)$org.agentteams.report)
    expect_null(ns$.room_agentteams_text(strrep("&", 15000L), markdown = TRUE,
                                         encrypted = TRUE)$org.agentteams.run)
    if (requireNamespace("mx.client", quietly = TRUE)) {
        for (sample in c("### Heading\n\n- **test**\n- <x>",
                         "| A | B | C |\n|:---:|---|---|\n| x |",
                         "A\n\n```\n&& & \" `\n```")) {
            actual <- jsonlite::toJSON(mx.client::mx_markdown_to_html(sample), auto_unbox = TRUE)
            expect_true(ns$.room_agentteams_html_bytes(sample) >= nchar(actual, type = "bytes"))
        }
    }
    ns$bot_reply_send(chat, room, "/approve fixture")
    expect_null(latest()$raw$content)
    ns$bot_reply_send(chat, room, "Finished sample-secret-value", session = s, task_report = TRUE)
    report <- latest()
    if (!structured) {
        expect_false(grepl("sample-secret-value", report$body, fixed = TRUE))
        expect_null(report$raw$content$org.agentteams.report)
        return(invisible(NULL))
    }
    expect_identical(report$raw$content$org.agentteams.report, list(text = report$body))
    expect_true(report$raw$content$org.agentteams.progress_only)
    expect_null(report$raw$content$org.agentteams.coordination)
    expect_null(report$raw$content$org.agentteams.run$run_id)

    acc <- ns$rooms_activity_new()
    acc$run_id <- "$trigger"
    acc$detail <- FALSE
    record <- ns$rooms_activity_record(list(outcome = "ran", success = TRUE,
        result = "private output", call = list(tool = "bash", call_id = "call-1",
            args = list(command = "private command"))))
    ns$rooms_activity_add(acc, record)
    expect_true(ns$rooms_activity_flush(acc, chat, room))
    tool_event <- latest()
    expect_identical(tool_event$raw$content$org.agentteams.run$blocks[[1L]],
        list(type = "tool_call", tool_name = "Bash", status = "succeeded", tool_call_id = "call-1"))
    record$tool$success <- FALSE
    record$tool$call_id <- "call-2"
    ns$rooms_activity_add(acc, record)
    expect_true(ns$rooms_activity_flush(acc, chat, room))
    edited <- latest()
    expect_identical(edited$id, tool_event$id)
    expect_identical(edited$raw$content$org.agentteams.run$run_id, "$trigger")
    expect_identical(edited$raw$content$org.agentteams.run$blocks[[2L]]$status, "failed")
    expect_true(edited$raw$content$org.agentteams.progress_only)
    expect_false(grepl("private", jsonlite::toJSON(edited$raw$content), fixed = TRUE))
    expect_null(edited$raw$content$org.agentteams.approval)
    acc$detail <- TRUE
    ns$rooms_activity_add(acc, record)
    expect_true(ns$rooms_activity_flush(acc, chat, room))
    detail <- latest()$raw$content$org.agentteams.run$blocks[[3L]]
    expect_identical(detail$arguments$command, "private command")
    expect_identical(detail$result, "private output")
})
