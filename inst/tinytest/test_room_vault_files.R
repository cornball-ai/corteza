local({
    ns <- asNamespace("corteza")
    save <- ns$.room_vault_write
    read <- ns$.room_vault_read
    search <- ns$.room_vault_search
    root <- tempfile("vault-files-")
    dir.create(root)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    vault <- function(name) {
        dir <- file.path(root, name)
        for (part in c("wiki/topics", "raw/articles"))
            dir.create(file.path(dir, part), recursive = TRUE)
        writeLines(c("---", "title: Vault schema", "type: schema", "---"), file.path(dir, "schema.md"))
        normalizePath(dir, winslash = "/")
    }
    first <- vault("first")
    second <- vault("second")
    if (!requireNamespace("pensar", quietly = TRUE)) {
        writeLines("Fixture source.", file.path(first, "raw/articles/source.md"))
        expect_true(grepl("Fixture source.", read(first, "raw/articles/source.md"), fixed = TRUE))
        expect_true(grepl("raw/articles/source.md", search(first, "Fixture source."), fixed = TRUE))
        expect_error(save(first, "wiki/page.md", "Fixture note."), "note writer is unavailable")
        return(invisible(NULL))
    }
    revision <- function(result) {
        sub("^Revision: ", "", strsplit(result, "\n", fixed = TRUE)[[1L]][2L])
    }
    path <- "wiki/topics/fern-care.md"
    text <- "Keep the maidenhair fern in bright indirect light."
    expect_identical(save(first, path, text), paste("Saved", path))
    expect_identical(save(first, path, text), paste("Already saved", path))
    value <- read(first, path)
    expect_true(startsWith(value, paste0("Path: ", path, "\nRevision: ")))
    expect_true(grepl(text, value, fixed = TRUE))
    expect_true(grepl(path, search(first, "Maidenhair"), fixed = TRUE))
    expect_true(grepl(path, search(first, "fern-care"), fixed = TRUE))
    expect_false(grepl(first, search(first, "fern-care"), fixed = TRUE))
    expect_false(grepl("fern-care", search(second, "maidenhair"), fixed = TRUE))
    expect_error(read(second, path), "unavailable")
    reg <- pensar::vault_registry(first, cache = "none")
    page <- reg[reg$path == path, , drop = FALSE]
    expect_identical(page$title, "fern care")
    expect_identical(page$type, "summary")
    before <- revision(value)
    expect_true(grepl("^[a-f0-9]{64}$", before))
    expect_error(save(first, path, "Other text."), "already exists")
    expect_error(save(first, path, "Other text.", strrep("a", 64L)), "page changed")
    original <- paste(readLines(file.path(first, path)), collapse = "\n")
    expect_identical(save(first, path, sub("bright", "gentle", original), before),
                     paste("Saved", path))
    expect_true(grepl("gentle indirect light", read(first, path), fixed = TRUE))
    expect_error(save(first, path, "Stale body.", before), "page changed")
    expect_error(save(first, path, "---\ntitle: rewritten\n---\nbody",
                      revision(read(first, path))), "original frontmatter")
    expect_error(save(first, path, "text", ""), "exact revision")
    expect_error(save(first, path, "text", TRUE), "exact revision")
    expect_error(read(first, character()), "relative")
    expect_error(search(first, character()), "search text")
    expect_error(save(first, path, c("bad", "input")), "note")
    expect_error(save(first, path, strrep("a", 65537)), "64 KiB")
    expect_error(save(first, "wiki/no-such-dir/page.md", "text"), "directory")
    registry_note <- file.path(first, "wiki", "metadata.md")
    writeLines(c("---", "title: Original", "aliases: [Fern]", "custom: 73", "---", "", "Body"),
               registry_note)
    initial <- read(first, "wiki/metadata.md")
    mode <- file.info(registry_note)$mode
    expect_identical(save(first, "wiki/metadata.md", "Updated body.", revision(initial)),
                     "Saved wiki/metadata.md")
    changed <- read(first, "wiki/metadata.md")
    expect_true(grepl("aliases: [Fern]\ncustom: 73\n---\n\nUpdated body.", changed, fixed = TRUE))
    expect_identical(file.info(registry_note)$mode, mode)

    writeLines("Unrelated source Q.", file.path(second, "raw/articles", "original.md"))
    writeLines("A vault-only archive record.", file.path(first, "raw/articles", "original.md"))
    expect_true(grepl("vault-only", read(first, "raw/articles/original.md"), fixed = TRUE))
    expect_true(grepl("raw/articles/original.md", search(first, "archive record"), fixed = TRUE))
    expect_error(save(first, "raw/articles/original.md", "changed"), "under wiki")
    for (bad in c("../second/wiki/page.md", "/etc/passwd.md", "~user/a.md",
                  "wiki/sub/../../second.md", "wiki/.hidden.md", "wiki/sub/.git/foo.md",
                  "wiki/AGENTS.md", "wiki/sub/SCHEMA.md", "wiki/index.md", "wiki/log.md",
                  "wiki/document.R", "wiki//document.md", "wiki/space.md ", "wiki/c:foo.md",
                  "wiki/a\\foo.md", "wiki/other\nraw.md", ".pensar/config.md", ".git/log.md")) {
        expect_error(read(first, bad), "relative")
        expect_error(save(first, bad, "changed"), "relative")
    }
    expect_error(read(file.path(first, "..", "second"), "raw/articles/original.md"), "configured")
    writeLines(c("---", "adopted: true", "---"), file.path(second, "schema.md"))
    expect_error(save(second, "wiki/cannot.md", "changed"), "read-only")
    expect_false(file.exists(file.path(second, "wiki/cannot.md")))
    nested <- file.path(first, "wiki/nested")
    dir.create(file.path(nested, "wiki"), recursive = TRUE)
    writeLines("Inner schema.", file.path(nested, "schema.md"))
    writeLines("Nested-private-keyword.", file.path(nested, "wiki", "inner.md"))
    expect_error(read(first, "wiki/nested/wiki/inner.md"), "directory")
    expect_false(grepl("inner.md", search(first, "Nested-private-keyword"), fixed = TRUE))
    if (.Platform$OS.type != "windows") {
        stopifnot(file.symlink(file.path(second, "raw/articles"), file.path(first, "wiki/alias")),
                  file.symlink(file.path(second, "raw/articles/original.md"),
                               file.path(first, "wiki/escaped.md")),
                  file.symlink(file.path(second, "wiki/missing.md"), file.path(first, "wiki/dangling.md")))
        expect_error(read(first, "wiki/alias/original.md"), "directory")
        expect_error(read(first, "wiki/escaped.md"), "unavailable")
        expect_error(save(first, "wiki/dangling.md", "changed"), "unavailable")
        expect_error(save(first, "wiki/alias/new.md", "changed"), "directory")
        expect_false(grepl("escaped.md", search(first, "Unrelated source"), fixed = TRUE))
        expect_false(file.exists(file.path(second, "wiki/missing.md")))
        source <- file.path(second, "raw/articles/original.md")
        stopifnot(file.link(source, file.path(first, "wiki/shared-entry.md")))
        linked <- read(first, "wiki/shared-entry.md")
        expect_identical(save(first, "wiki/shared-entry.md", "A private revision.", revision(linked)),
                         "Saved wiki/shared-entry.md")
        expect_identical(readLines(source), "Unrelated source Q.")
        special <- file.path(first, "wiki/test-pipe.md")
        pipe <- fifo(special, open = "w+", blocking = FALSE)
        expect_error(read(first, "wiki/test-pipe.md"), "readable Markdown")
        expect_false(grepl("test-pipe.md", search(first, "test-pipe"), fixed = TRUE))
        close(pipe)
        secret <- vault("private")
        stopifnot(file.symlink(file.path(second, "wiki"), file.path(secret, ".pensar")))
        expect_error(save(secret, "wiki/intercepted.md", "changed"), "writer lock")
        expect_false(file.exists(file.path(second, "wiki/cerebelo-page-writes")))

        # Competing workers, each holding the same observed revision.
        previous <- revision(read(first, path))
        workers <- lapply(c("First contender.", "Second contender."), function(body) {
            parallel::mcparallel(tryCatch(save(first, path, body, previous), error = function(e) "conflict"))
        })
        results <- unname(unlist(parallel::mccollect(workers)))
        expect_equal(sum(results == paste("Saved", path)), 1L)
        expect_equal(sum(results == "conflict"), 1L)
        expect_true(grepl("contender", read(first, path), fixed = TRUE))
        # A terminated writer's elected claim can be recovered without
        # interpreting any serialized data supplied by the vault.
        abandoned <- parallel::mcparallel({ ns$.room_vault_claim(first); TRUE })
        expect_true(unname(parallel::mccollect(abandoned))[[1L]])
        # mccollect can deliver the result immediately before the child exits.
        for (i in seq_len(200L)) {
            if (!isTRUE(tools::pskill(abandoned$pid, signal = 0L))) break
            Sys.sleep(0.01)
        }
        expect_identical(save(first, "wiki/recovered.md", "Recovered."), "Saved wiki/recovered.md")
    }
})
