local({
    s <- new.env(parent = emptyenv())
    s$room_vault <- list(owner = "@owner:test", root = "/fixture",
                         tools = "vault_write", seal = function() TRUE)
    s$room_vault_check <- function() TRUE
    filed <- character()
    save <- function(text, root) {
        stopifnot(identical(root, "/fixture"))
        filed <<- c(filed, text)
        "raw/articles/fixture.md"
    }
    send <- function(text, room = "!one:test", verified = TRUE, thread = NULL) {
        event <- list(kind = "message", encrypted = TRUE, sender_verified = verified,
                      sender = "@owner:test", body = text, channel = room, thread = thread)
        corteza:::.room_capture_message(save, s, event)
    }
    expect_null(send("Some words about the vault."))
    expect_equal(send("vault"), "Saved raw/articles/fixture.md")
    expect_equal(filed, "Some words about the vault.")
    expect_equal(send("www.example.com\npensar"), "Saved raw/articles/fixture.md")
    expect_null(send("vault search jazz"))
    expect_null(send("pensar is slow today"))
    expect_null(send("vault search jazz", verified = FALSE))
    expect_equal(send("pensar: Here's my thought..."), "Saved raw/articles/fixture.md")
    expect_null(send("An item in one thread", thread = "a"))
    expect_true(startsWith(send("vault", thread = "b"), "Paste"))
    expect_true(startsWith(send("vault", verified = FALSE), "Saving requires"))
    expect_true(startsWith(send("vault: "), "Paste"))
    s$room_vault$tools <- "vault_read"
    expect_null(send("vault search jazz"))
    expect_true(startsWith(send("vault: no write"), "Saving requires"))
    s$room_vault <- NULL
    expect_null(send("pensar is slow today"))
    expect_equal(filed, c("Some words about the vault.", "www.example.com", "Here's my thought..."))
    s$room_vault <- list(owner = "@owner:test", root = "/fixture",
                         tools = "vault_write", seal = function() FALSE)
    expect_true(startsWith(send("a thought, vault"), "The private vault"))
    s$room_vault$seal <- function() TRUE
    real <- save
    save <- function(text, root) stop("simulated failure")
    expect_true(startsWith(send("a thought, vault"), "Could not save"))
    save <- real
    expect_equal(send("vault"), "Saved raw/articles/fixture.md")
    expect_identical(tail(filed, 1L), "a thought")
})
