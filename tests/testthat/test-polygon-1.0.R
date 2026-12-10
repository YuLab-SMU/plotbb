## 1.0.0 polygon layer: one polygon per group, grammar contract.

with_polygon_trace <- function(code) {
    rec <- new.env()
    rec$args <- list()
    options(plotbb.test.rec = rec)
    trace("polygon", where = asNamespace("graphics"), tracer = quote({
        .rec <- getOption("plotbb.test.rec")
        .rec$args[[length(.rec$args) + 1L]] <- list(
            x = x, y = y, col = col, border = border, lwd = list(...)$lwd
        )
    }), print = FALSE)
    on.exit({
        untrace("polygon", where = asNamespace("graphics"))
        options(plotbb.test.rec = NULL)
    }, add = TRUE)
    force(code)
    rec$args
}

test_that("bb_polygon draws one polygon with constant fill and border", {
    d <- data.frame(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1))
    args <- with_polygon_trace({
        p <- bbplot(d, bb_aes(x, y)) +
            bb_polygon(fill = "tomato", col = "blue", lwd = 2)
        with_test_pdf(print(p))
    })
    expect_length(args, 1)
    expect_equal(args[[1]]$x, d$x)
    expect_equal(args[[1]]$col, "tomato")
    expect_equal(args[[1]]$border, "blue")
    expect_equal(args[[1]]$lwd, 2)
})

test_that("bb_polygon draws one polygon per group", {
    d <- data.frame(
        x = c(0, 1, 1, 0, 10, 11, 11, 10),
        y = c(0, 0, 1, 1, 10, 10, 11, 11),
        g = rep(c("a", "b"), each = 4)
    )
    args <- with_polygon_trace({
        p <- bbplot(d, bb_aes(x, y, group = g)) + bb_polygon(fill = "grey80")
        with_test_pdf(print(p))
    })
    expect_length(args, 2)
    expect_equal(args[[1]]$x, d$x[1:4])
    expect_equal(args[[2]]$x, d$x[5:8])
})

test_that("bb_polygon skips groups with fewer than three vertices", {
    d <- data.frame(
        x = c(0, 1, 1, 0, 5, 6),
        y = c(0, 0, 1, 1, 5, 6),
        g = c(rep("big", 4), "small", "small")
    )
    args <- with_polygon_trace({
        p <- bbplot(d, bb_aes(x, y, group = g)) + bb_polygon(fill = "grey80")
        with_test_pdf(expect_warning(print(p), "fewer than three"))
    })
    expect_length(args, 1)
    expect_equal(args[[1]]$x, d$x[1:4])
})

test_that("bb_polygon drops non-finite rows before splitting into groups", {
    d <- data.frame(
        x = c(0, 1, 1, 0, NA),
        y = c(0, 0, 1, 1, 2),
        g = c(rep("a", 4), "a")
    )
    args <- with_polygon_trace({
        p <- bbplot(d, bb_aes(x, y, group = g)) + bb_polygon(fill = "grey80")
        with_test_pdf(print(p))
    })
    expect_length(args, 1)
    expect_equal(args[[1]]$x, d$x[1:4])
})

test_that("bb_polygon resolves mapped fill and row-aligned lwd per group", {
    d <- data.frame(
        x = c(0, 1, 1, 0, 10, 11, 11, 10),
        y = c(0, 0, 1, 1, 10, 10, 11, 11),
        g = rep(c("a", "b"), each = 4),
        f = rep(c("tomato", "steelblue"), each = 4),
        w = rep(c(1, 3), each = 4)
    )
    args <- with_polygon_trace({
        p <- bbplot(d, bb_aes(x, y, group = g)) +
            bb_polygon(bb_aes(fill = f), lwd = d$w) +
            bb_scale_fill_manual(c(tomato = "tomato", steelblue = "steelblue"))
        with_test_pdf(print(p))
    })
    expect_length(args, 2)
    expect_equal(args[[1]]$col, "tomato")
    expect_equal(args[[2]]$col, "steelblue")
    expect_equal(args[[1]]$lwd, 1)
    expect_equal(args[[2]]$lwd, 3)
})

test_that("bb_polygon draws groups in first-appearance order", {
    d <- data.frame(
        x = c(0, 1, 1, 0, 10, 11, 11, 10),
        y = c(0, 0, 1, 1, 10, 10, 11, 11),
        g = rep(c("2", "10"), each = 4)
    )
    args <- with_polygon_trace({
        p <- bbplot(d, bb_aes(x, y, group = g), auto_legend = FALSE) +
            bb_polygon(fill = "grey80")
        with_test_pdf(print(p))
    })
    expect_length(args, 2)
    expect_equal(args[[1]]$x, d$x[1:4])
    expect_equal(args[[2]]$x, d$x[5:8])
})

test_that("bb_polygon reports missing mappings clearly", {
    d <- data.frame(x = 1:4)
    expect_error(bbplot(d, bb_aes(x)) + bb_polygon(),
                 "requires `x` and `y` mappings")
})
