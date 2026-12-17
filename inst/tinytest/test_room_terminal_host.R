source("isolate.R", local = TRUE)
if (!identical(Sys.info()[["sysname"]], "Linux") || !nzchar(Sys.which("tmux")) ||
    (!tinytest::at_home() && !identical(Sys.getenv("NOT_CRAN"), "true"))) {
    exit_file("requires a local Linux tmux server")
}

local({
    root <- tempfile("room-terminal-")
    dir.create(root, mode = "0700")
    for (name in c("in", "out", "tmux", "config")) {
        dir.create(file.path(root, name), mode = "0700")
    }
    env <- c("current", TMUX = "", TMUX_TMPDIR = file.path(root, "tmux"),
             R_USER_CONFIG_DIR = file.path(root, "config"),
             R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
    tmux <- function(...) processx::run("tmux", c(...), env = env, error_on_status = FALSE)
    # This server has its own socket and reads no user tmux configuration.
    tmux("-f", "/dev/null", "new-session", "-d", "-s", "fixture", "/bin/sleep", "90")
    on.exit({
        tmux("kill-server")
        unlink(root, recursive = TRUE)
    }, add = TRUE)

    profiles <- file.path(root, "config", "R", "corteza", "room-terminals")
    dir.create(profiles, mode = "0700", recursive = TRUE)
    profile <- list(host = "fixture", bot = "@bot:example.invalid",
                    owner = "@operator:example.invalid",
                    input = file.path(root, "in"), output = file.path(root, "out"))
    f <- file.path(profiles, "test.json")
    jsonlite::write_json(profile, f, auto_unbox = TRUE)
    Sys.chmod(f, "0600")
    helper <- system.file("bin", "corteza-room-terminal", package = "corteza", mustWork = TRUE)
    launcher <- Sys.getenv("CORTEZA_TEST_ROOM_TERMINAL")
    room <- "!fixture:example.invalid"
    target <- corteza:::.terminal_id(profile$bot, room)
    spawn <- function() {
        if (nzchar(launcher)) return(processx::process$new(launcher, c("test", room),
            env = env, stdout = "|", stderr = "|"))
        processx::process$new(file.path(R.home("bin"), "Rscript"),
            c("--vanilla", helper, "test", room), env = env, stdout = "|", stderr = "|")
    }
    # Simulate a killed pane. Leave unrelated files in the same room alone.
    previous <- "20260101T000000-aaaaaaaa"
    queue <- file.path(root, "in", target)
    view <- file.path(root, "out", target, previous)
    dir.create(queue, mode = "0700")
    dir.create(view, mode = "0700", recursive = TRUE)
    stale <- file.path(queue, paste0(previous, "-00000001.json"))
    other <- file.path(queue, "other.json")
    for (p in c(stale, other, file.path(view, "history.json"))) {
        corteza:::job_write_file(p, list(text = "old fixture"))
    }
    first <- spawn()
    second <- spawn()
    first$wait(10000L)
    second$wait(10000L)
    if (!identical(first$get_exit_status(), 0L) || !identical(second$get_exit_status(), 0L)) {
        stop("Concurrent enrollment failed: ", first$read_all_error(), second$read_all_error())
    }
    expect_identical(first$get_exit_status(), 0L)
    expect_false(file.exists(stale))
    expect_false(dir.exists(view))
    expect_true(file.exists(other))
    expect_identical(second$get_exit_status(), 0L)
    expect_identical(trimws(first$read_all_output()), trimws(second$read_all_output()))
    mark <- file.path(root, "in", target, "pane.json")
    proof <- corteza:::job_read_file(mark)
    expect_identical(proof$room, room)
    third <- spawn()
    third$wait(10000L)
    expect_identical(third$get_exit_status(), 0L)
    expect_identical(corteza:::job_read_file(mark)$instance, proof$instance)
    screen <- function() tmux("capture-pane", "-p", "-t", proof$pane)$stdout
    until <- function(check, what, seconds = 5) {
        deadline <- Sys.time() + seconds
        while (!isTRUE(check())) {
            if (Sys.time() >= deadline) stop(what, "\n", screen())
            Sys.sleep(0.04)
        }
    }
    visible <- function(s) grepl(s, screen(), fixed = TRUE)
    until(function() visible("Message") && visible("Waiting for /rc"), "Missing editor")
    token <- "20261201T120000-01234567"
    out <- file.path(root, "out", target)
    dir.create(file.path(out, token), mode = "0700")
    write <- corteza:::job_write_file
    row <- function(id, sender, text, actor = NULL) list(id = id, sender = sender,
        text = text, actor = actor)
    history <- file.path(out, token, "history.json")
    write(history, list(token = token, rows = list(
        row("owner", profile$owner, "Hello from Matrix"),
        row("old-input", profile$bot, "Operator (terminal): Previous question"))))
    write(file.path(out, "active.json"), c(proof[c("instance", "room", "bot", "owner")],
        list(token = token, expires = as.numeric(Sys.time()) + 60)))
    until(function() visible("Connected"), "No connected status")
    expect_false(file.exists(history))
    tmux("send-keys", "-t", proof$pane, "-l", "to the room")
    tmux("send-keys", "-t", proof$pane, "Home")
    until(function() visible("to the room"), "Draft not visible")
    delta <- function(n, r) write(file.path(out, token, sprintf("%012d.json", n)), list(rows = list(r)))
    delta(1L, row("reply", profile$bot, "**First paragraph**\n\n- list item\n  second line", "bot"))
    until(function() visible("second line"), "Missing incoming reply", seconds = 2)
    captured <- screen()
    expect_true(grepl("First paragraph\n\n.*list item\n  second line", captured))
    expect_false(grepl("**First paragraph**", captured, fixed = TRUE))
    expect_true(grepl("Message › to the room", captured, fixed = TRUE))
    expect_false(grepl(profile$bot, captured, fixed = TRUE))
    tmux("send-keys", "-t", proof$pane, "-l", "Send ")
    tmux("send-keys", "-t", proof$pane, "Enter")
    packet <- file.path(dirname(mark), paste0(token, "-00000001.json"))
    until(function() file.exists(packet), "Draft did not submit")
    expect_identical(corteza:::job_read_file(packet)$text, "Send to the room")
    state <- corteza:::job_read_file(file.path(out, "active.json"))
    state$seq <- 1L
    write(file.path(out, "active.json"), state)
    until(function() !file.exists(packet), "Acknowledged input retained")
    expect_false(file.exists(file.path(out, token, "000000000001.json")))
    delta(2L, row("input", profile$bot, "Operator (terminal): Send to the room", "operator"))
    until(function() visible("You\nSend to the room"), "Wrong operator attribution")
    expect_identical(sum(strsplit(screen(), "\n", fixed = TRUE)[[1L]] == "Send to the room"), 1L)
    expect_false(grepl("Operator (terminal):", screen(), fixed = TRUE))
    # A bot can quote the prefix in an ordinary reply without becoming the operator.
    delta(3L, row("quoted", profile$bot, "Operator (terminal): quoted", "bot"))
    until(function() visible("Bot\nOperator (terminal): quoted"), "Bot quote misattributed")
    # Bracketed paste stays a single draft until Enter, including unicode and literal %0A.
    paste_text <- "First line\nCafé %0A"
    tmux("set-buffer", "--", paste_text)
    tmux("paste-buffer", "-p", "-t", proof$pane)
    next_packet <- file.path(dirname(mark), paste0(token, "-00000002.json"))
    expect_false(file.exists(next_packet))
    tmux("send-keys", "-t", proof$pane, "Enter")
    until(function() file.exists(next_packet), "Paste did not submit")
    expect_identical(corteza:::job_read_file(next_packet)$text, paste_text)
    tmux("send-keys", "-t", proof$pane, "-l", "resized draft")
    tmux("resize-window", "-t", paste0("=", target), "-x", "48", "-y", "16")
    until(function() visible("Message › resized draft") && visible("Queued for the room"),
          "Resizing hid the prompt or draft")
    # Expiry prevents a stale draft from being sent and still permits detach.
    write(file.path(out, "active.json"), list(status = "closed", instance = proof$instance))
    until(function() visible("Disconnected"), "Missing disconnection notice")
    expect_false(file.exists(next_packet))
    expect_length(list.files(file.path(out, token)), 0L)
    tmux("send-keys", "-t", proof$pane, "Enter")
    until(function() visible("before sending"), "Disconnected input appeared to succeed")
    expect_false(file.exists(file.path(dirname(mark), paste0(token, "-00000003.json"))))
    tmux("send-keys", "-t", proof$pane, "-l", "/detach")
    tmux("send-keys", "-t", proof$pane, "Enter")
    until(function() tmux("has-session", "-t", paste0("=", target))$status != 0L,
          "Detach did not close the console")
    expect_false(file.exists(mark))

    # An unrelated session occupies the same name. Even a fresh heartbeat
    # from the old process cannot authenticate the replacement's pane/PID.
    tmux("new-session", "-d", "-s", target, "/bin/sleep", "30")
    corteza:::job_write_file(mark, proof)
    foreign <- spawn()
    foreign$wait(10000L)
    expect_true(foreign$get_exit_status() != 0L)
    expect_identical(tmux("has-session", "-t", paste0("=", target))$status, 0L)
})
