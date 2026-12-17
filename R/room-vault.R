# The host supplies one vault, never a working directory. Proof of the
# room's audience and of the host registration is renewed at use time.
.room_vault_names <- c("vault_search", "vault_read", "vault_write")

.room_vault_scope <- function(hook, owner = NULL, workspace = NULL) {
    if (!is.function(hook)) return(NULL)
    tryCatch({
        pair <- if ("workspace" %in% names(formals(hook))) {
            hook(owner = owner, workspace = workspace)
        } else hook()
        root <- function(x) {
            is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x) &&
                dir.exists(x) && identical(x, normalizePath(x, winslash = "/", mustWork = TRUE))
        }
        if (!is.list(pair) || anyDuplicated(names(pair)) ||
            !all(c("instance", "vault") %in% names(pair)) ||
            !root(pair$instance) || !root(pair$vault) ||
            identical(pair$vault, dirname(pair$vault)) ||
            identical(pair$vault, normalizePath("~", winslash = "/")) ||
            .path_within(pair$instance, pair$vault)) return(NULL)
        mode <- pair[["read_only"]]
        if (!is.null(mode) && !identical(mode, TRUE) && !identical(mode, FALSE)) return(NULL)
        scope <- list(instance = pair$instance, vault = pair$vault)
        if (isTRUE(mode)) {
            if (!root(pair$archive) || identical(pair$archive, dirname(pair$archive)) ||
                .path_within(pair$instance, pair$archive)) return(NULL)
            scope$read_only <- TRUE
            scope$archive <- pair$archive
        }
        scope
    }, error = function(e) NULL)
}

# A separate record survives room binding changes, /clear and restarts.
# Matrix can backfill an older message or rehydrate an archived thread.
# Once a room has held vault material it must keep its original audience.
.room_vault_marker <- function(cfg, room) paste0(bot_room_state_path(cfg, room), ".vault")

.room_vault_private <- function(cfg, room) file.exists(.room_vault_marker(cfg, room))

.room_vault_record <- function(cfg, room) {
    tryCatch(job_read_file(.room_vault_marker(cfg, room)), error = function(e) NULL)
}

.room_vault_admit <- function(cfg, chat, room, self_id, sender = NULL) {
    if (!.room_vault_private(cfg, room)) return(TRUE)
    record <- .room_vault_record(cfg, room)
    owner <- .room_vault_owner(chat, room, cfg, self_id)
    is.list(record) && !is.null(owner) && identical(record$owner, owner) &&
        (is.null(sender) || sender %in% c(self_id, owner))
}

.room_vault_seal <- function(cfg, room, record) {
    path <- .room_vault_marker(cfg, room)
    if (!file.exists(path)) {
        dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
        next_file <- tempfile("vault-owner-", tmpdir = dirname(path))
        on.exit(unlink(next_file), add = TRUE)
        if (!isTRUE(tryCatch({
            job_write_file(next_file, record)
            suppressWarnings(file.link(next_file, path)) || file.exists(path)
        }, error = function(e) FALSE))) return(FALSE)
    }
    identical(.room_vault_record(cfg, room), record)
}

.room_vault_allowed <- function(filter) {
    if (is.null(filter) || any(c("all", "vault") %in% filter)) return(.room_vault_names)
    intersect(.room_vault_names, filter)
}

.room_vault_schemas <- function(names) {
    string <- list(type = "string")
    schema <- function(name, description, properties, required = names(properties)) {
        list(name = name, description = description, input_schema = list(type = "object",
             properties = properties, required = as.list(required), additionalProperties = FALSE))
    }
    tools <- list(
        schema("vault_search", "Search the registered pensar vault for matching Markdown passages.",
               list(query = string)),
        schema("vault_read", paste("Read a wiki or source page and get its revision.",
               "Supply a line from vault_search to open a short passage instead."),
               list(path = string, line = list(type = "integer", minimum = 1L)), "path"),
        schema("vault_write", paste("Create a wiki note, or replace a wiki page after reading it.",
               "For replacement, supply the revision returned by vault_read and the complete new page."),
               list(path = string, text = string, revision = string), c("path", "text")))
    Filter(function(tool) tool$name %in% names, tools)
}

.room_vault_bind <- function(session, hook, cfg, chat_now, room, self_id, sender, filter) {
    session$room_vault <- NULL
    session$room_vault_check <- NULL
    private <- .room_vault_private(cfg, room)
    if (isTRUE(session$room_vault_used) && !private) return(FALSE)
    if (private) {
        session$room_vault_check <- function() .room_vault_admit(cfg, chat_now(), room, self_id, sender)
        if (!isTRUE(session$room_vault_check())) return(FALSE)
    }
    if (!private && !is.function(hook)) return(TRUE)
    binding <- bot_room_binding(cfg, room)
    mapped <- is.function(hook) && "workspace" %in% names(formals(hook))
    directory <- NULL
    if (!identical(binding$state, "default")) {
        if (!mapped || !identical(binding$state, "bound")) return(TRUE)
        directory <- bot_path_in_roots(binding$dir, bot_project_roots(cfg))
        if (is.null(directory)) return(!private)
    }
    if (!is.function(hook)) return(FALSE)
    owner <- .room_vault_owner(chat_now(), room, cfg, self_id)
    if (is.null(owner) || !identical(owner, sender)) return(!private)
    scope <- .room_vault_scope(hook, owner, directory)
    if (is.null(scope)) return(mapped && !private)
    record <- list(owner = owner, scope = digest::digest(scope, algo = "sha256"))
    # An operator moving an instance cannot silently hand the old conversation
    # to a different vault.
    if (private && !identical(record, .room_vault_record(cfg, room))) return(FALSE)
    check <- function() {
        identical(.room_vault_owner(chat_now(), room, cfg, self_id), owner) &&
            identical(bot_room_binding(cfg, room), binding) &&
            (is.null(directory) ||
             identical(bot_path_in_roots(binding$dir, bot_project_roots(cfg)), directory)) &&
            identical(.room_vault_scope(hook, owner, directory), scope)
    }
    session$room_vault_check <- check
    allowed <- .room_vault_allowed(filter)
    if (isTRUE(scope$read_only)) allowed <- setdiff(allowed, "vault_write")
    session$room_vault <- list(root = scope$vault, archive = scope$archive,
        owner = owner, tools = allowed,
        seal = function() {
            if (!check() || !.room_vault_seal(cfg, room, record)) return(FALSE)
            session$room_vault_used <- TRUE
            TRUE
        })
    TRUE
}

.room_vault_check <- function(session) {
    check <- session$room_vault_check
    if (!is.function(check)) return(!isTRUE(session$room_vault_used))
    isTRUE(tryCatch(check(), error = function(e) FALSE))
}

.room_vault_execute <- function(session, name, args, dry_run) {
    scope <- session$room_vault
    if (is.null(scope) || !name %in% scope$tools || !.room_vault_check(session)) {
        return(err("Vault access is unavailable in this conversation."))
    }
    if (dry_run) return(ok("Dry run: the vault was not accessed."))
    if (!isTRUE(scope$seal())) return(err("The vault audience could not be verified."))
    result <- switch(name,
        vault_search = .room_vault_search(scope$root, args$query),
        vault_read = .room_vault_read(scope$root, args$path, args$line),
        vault_write = .room_vault_write(scope$root, args$path, args$text, args$revision))
    if (!.room_vault_check(session)) return(err("The vault audience changed."))
    ok(result)
}
