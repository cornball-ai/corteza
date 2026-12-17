# The transcript scrolls above two reserved rows. Readline owns the last
# row, including the cursor and draft, throughout asynchronous updates.
room_console <- function(bot, owner, editor_path, size, tty) {
    color <- ns$ansi_colors()
    clean <- function(text) {
        text <- gsub("\r\n?", "\n", enc2utf8(text), perl = TRUE)
        text <- gsub("\t", "    ", text, fixed = TRUE)
        bidi <- "\u061c\u200e\u200f\u202a-\u202e\u2066-\u2069"
        gsub(paste0("(?!\n)[\\p{Cc}", bidi, "]"), "", text, perl = TRUE)
    }
    handle <- sub("^@([^:]+):.*$", "\\1", bot)
    name <- paste0(toupper(substr(handle, 1L, 1L)), substring(handle, 2L))
    markdown <- function(body) {
        # The CLI keeps Markdown source when stdout is a pipe. Here the view
        # is always interactive, including when the user requests no color.
        palette <- color
        palette$reset <- "\033[0m"
        body <- ns$render_md_ansi(body, palette = palette)
        if (!nzchar(color$reset)) body <- gsub("\033\\[[0-9;]*m", "", body)
        body
    }
    at <- function(y, x = 1L) sprintf("\033[%d;%dH", y, x)
    recent <- character()
    status <- "Waiting for /rc in the room"
    footer <- function() {
        label <- paste(name, status, sep = "  ·  ")
        with_hint <- paste(label, "/detach to close", sep = "  ·  ")
        if (nchar(with_hint, type = "width") < size[[2L]]) label <- with_hint
        label <- strtrim(label, max(1L, size[[2L]] - 1L))
        paste0(at(size[[1L]] - 1L), "\033[2K", color$dim, label, color$reset)
    }
    region <- function() sprintf("\033[1;%dr", size[[1L]] - 2L)
    cat("\033[2J", region(), footer(), at(size[[1L]]), "\033[?25h", sep = "")
    editor <- processx::process$new("bash", c("--noprofile", "--norc", editor_path),
        stdin = tty, stderr = tty, stdout = "|", env = c("current", INPUTRC = "/dev/null",
        BASH_ENV = "/dev/null"), linux_pdeathsig = TRUE)
    list(
        close = function() {
            editor$kill()
            cat("\033[r\033[?25h\r\n")
        },
        resize = function(new_size, x) {
            if (identical(size, new_size)) return()
            size <<- new_size
            cat(region(), at(size[[1L]] - 2L), "\033[2K\033[1J",
                paste(utils::tail(recent, size[[1L]] - 2L), collapse = "\r\n"),
                footer(), at(size[[1L]], min(x + 1L, size[[2L]])), sep = "")
            if (editor$is_alive()) editor$signal(28L) # SIGWINCH on Linux
        },
        status = function(label) {
            if (identical(label, status)) return()
            status <<- label
            cat("\0337", footer(), "\0338", sep = "")
        },
        message = function(row) {
            body <- clean(row$text)
            # Older workers projected just sender and body. This fallback
            # affects presentation only. New workers identify the notice.
            prefix <- "Operator (terminal): "
            operator <- identical(row$actor, "operator") || (is.null(row$actor) &&
                identical(row$sender, bot) && startsWith(body, prefix))
            mine <- operator || identical(row$sender, owner)
            if (operator && startsWith(body, prefix)) body <- substring(body, nchar(prefix) + 1L)
            label <- if (mine) "You" else name
            ink <- if (mine) color$dim else color$bright_cyan
            if (!mine) body <- markdown(body)
            lines <- c("", paste0(ink, color$bold, label, color$reset),
                       strsplit(body, "\n", fixed = TRUE)[[1L]])
            recent <<- utils::tail(c(recent, lines), 256L)
            cat("\0337", at(size[[1L]] - 2L), "\r\n",
                paste(lines, collapse = "\r\n"), "\0338", sep = "")
        },
        read = function() {
            if (!editor$is_alive()) return("/detach")
            rows <- editor$read_output_lines()
            gsub("%25", "%", gsub("%0A", "\n", rows, fixed = TRUE), fixed = TRUE)
        }
    )
}
