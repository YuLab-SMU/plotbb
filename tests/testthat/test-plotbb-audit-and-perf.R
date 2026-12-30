## Regression, scale-alignment, device-hygiene, and vectorization tests for plotbb

test_that("print() restores xpd, non-numeric par() settings, and layout() after outside legends", {
    f <- tempfile(fileext = ".pdf")
    grDevices::pdf(f)
    on.exit({
        if (grDevices::dev.cur() > 1L) grDevices::dev.off()
        unlink(f)
    }, add = TRUE)

    tracked <- c("bg", "mar", "oma", "mfrow", "pty", "xpd",
                 "col", "col.axis", "col.lab", "fg", "lty", "lend", "ljoin")
    before <- suppressWarnings(graphics::par(tracked))

    p <- bbplot(iris, bb_aes(Sepal.Length, Sepal.Width, col = Species)) +
        bb_point(pch = 19) +
        bb_theme(col = "navy", col.axis = "tomato", col.lab = "darkgreen",
                 fg = "purple", pty = "s", lty = "dashed")
    print(p)
    after <- suppressWarnings(graphics::par(tracked))
    expect_identical(after, before)

    ## Subsequent Base R plot must not be trapped in a 2-column legend layout
    graphics::plot(1:5, 1:5)
    expect_equal(graphics::par("mfg"), c(1L, 1L, 1L, 1L))
})

test_that("factor level order is preserved across facet_wrap, facet_grid, violin, boxplot, and bar", {
    set.seed(42)
    lv <- c("Control", "LowDose", "HighDose")
    d <- data.frame(
        grp = factor(rep(c("HighDose", "Control", "LowDose"), each = 12), levels = lv),
        val = c(rnorm(12, 8), rnorm(12, 2), rnorm(12, 5))
    )

    ## Facet wrap & grid preserve factor level order (not alphabetical HighDose -> LowDose)
    p_wrap <- bbplot(d, bb_aes(val, val)) + bb_point() + bb_facet_wrap(~grp)
    built_wrap <- bb_build(p_wrap)
    expect_equal(vapply(built_wrap$panels, `[[`, "", "key"), lv)

    p_grid <- bbplot(d, bb_aes(val, val)) + bb_point() + bb_facet_grid(cols = ~grp)
    built_grid <- bb_build(p_grid)
    expect_equal(vapply(built_grid$panels, `[[`, "", "col"), lv)

    ## bb_violin positions match factor levels (1 = Control, 2 = LowDose, 3 = HighDose)
    pos <- plotbb:::bb_violin_positions(d$grp, d$grp, nrow(d))
    expect_equal(pos$labels, lv)
    expect_equal(unique(pos$positions[d$grp == "Control"]), 1L)
    expect_equal(unique(pos$positions[d$grp == "LowDose"]), 2L)
    expect_equal(unique(pos$positions[d$grp == "HighDose"]), 3L)

    ## bb_box_values aligns colours across unused empty factor levels without recycling
    f_sparse <- factor(c("HighDose", "Control"), levels = c("Control", "EmptyLevel", "HighDose"))
    box_cols <- plotbb:::bb_box_values(f_sparse, c("red", "blue"), 2L)
    expect_equal(box_cols, c("blue", NA, "red"))
})

test_that("discrete bb_bar(stat = 'identity') actually draws bars and honours fill scales", {
    d <- data.frame(
        grp = factor(c("High", "Ctrl", "Low"), levels = c("Ctrl", "Low", "High")),
        y = c(9.5, 2.0, 5.0)
    )
    rec <- new.env()
    rec$rects <- list()
    options(plotbb.test.rec = rec)
    trace("rect", where = asNamespace("graphics"), tracer = quote({
        .rec <- getOption("plotbb.test.rec")
        .rec$rects[[length(.rec$rects) + 1L]] <- list(
            xleft = xleft, xright = xright, ytop = ytop, col = col
        )
    }), print = FALSE)
    on.exit({
        untrace("rect", where = asNamespace("graphics"))
        options(plotbb.test.rec = NULL)
    }, add = TRUE)

    p <- bbplot(d, bb_aes(grp, y, fill = grp), auto_legend = FALSE) +
        bb_bar(stat = "identity") +
        bb_scale_fill_manual(c(Ctrl = "#1b9e77", Low = "#d95f02", High = "#7570b3"))
    with_test_pdf(print(p))

    expect_length(rec$rects, 1L)
    expect_equal(length(rec$rects[[1]]$ytop), 3L)
    ## Row 1 is "High" (position 3), Row 2 is "Ctrl" (position 1), Row 3 is "Low" (position 2)
    expect_equal((rec$rects[[1]]$xleft + rec$rects[[1]]$xright) / 2, c(3, 1, 2))
    expect_equal(unname(rec$rects[[1]]$col), c("#7570b3", "#1b9e77", "#d95f02"))
})

test_that("bb_tile() draws all tiles in a single vectorized rect() call and supports discrete axes", {
    grid_df <- expand.grid(
        gene = factor(c("CD3D", "MS4A1", "LYZ"), levels = c("CD3D", "MS4A1", "LYZ")),
        cluster = c("T_cell", "B_cell", "Mono"),
        KEEP.OUT.ATTRS = FALSE,
        stringsAsFactors = FALSE
    )
    grid_df$expr <- seq_len(nrow(grid_df))

    rec <- new.env()
    rec$n_calls <- 0L
    rec$n_tiles <- 0L
    options(plotbb.test.rec = rec)
    trace("rect", where = asNamespace("graphics"), tracer = quote({
        .rec <- getOption("plotbb.test.rec")
        .rec$n_calls <- .rec$n_calls + 1L
        .rec$n_tiles <- .rec$n_tiles + length(xleft)
    }), print = FALSE)
    on.exit({
        untrace("rect", where = asNamespace("graphics"))
        options(plotbb.test.rec = NULL)
    }, add = TRUE)

    p <- bbplot(grid_df, bb_aes(gene, cluster, fill = expr), auto_legend = FALSE) +
        bb_tile(width = 0.9, height = 0.9, border = "white")
    built <- bb_build(p)
    expect_lte(built$limits$xlim[[1]], 0.55)
    expect_gte(built$limits$xlim[[2]], 3.45)

    with_test_pdf(print(p))
    expect_equal(rec$n_calls, 1L)
    expect_equal(rec$n_tiles, 9L)
})

test_that("ghost auto-legends are suppressed when all layers override mapped aesthetics", {
    d <- data.frame(x = 1:6, y = 1:6, g = rep(c("a", "b"), 3))
    p_const <- bbplot(d, bb_aes(x, y, col = g)) + bb_point(col = "black")
    expect_length(plotbb:::bb_auto_legends(p_const), 0L)

    p_no_inh <- bbplot(d, bb_aes(x, y, col = g)) +
        bb_line(bb_aes(x, y), data = d, inherit = FALSE)
    expect_length(plotbb:::bb_auto_legends(p_no_inh), 0L)
})

test_that("bb_facet_wrap handles NA facet rows and shared-y custom scales cleanly", {
    d <- data.frame(
        x = 1:9,
        y = c(1, 10, 100, 2, 20, 200, 3, 30, 300),
        f = c("A", "A", NA, "B", "B", "B", "A", "B", NA)
    )
    p <- bbplot(d, bb_aes(x, y)) +
        bb_point() +
        bb_scale_y_log10() +
        bb_facet_wrap(~f, nrow = 1)
    built <- bb_build(p)
    expect_equal(vapply(built$panels, `[[`, 0L, "n"), c(3L, 4L))
    with_test_pdf(expect_silent(print(p)))
})

test_that("bb_polygon works with bb_coord_flip() and bb_scale_x_date validates limits", {
    poly_df <- data.frame(
        x = c(0, 1, 1, 0,  2, 3, 3, 2),
        y = c(0, 0, 2, 2,  1, 1, 4, 4),
        id = rep(c("p1", "p2"), each = 4)
    )
    p_flip <- bbplot(poly_df, bb_aes(x, y, group = id, fill = id)) +
        bb_polygon() +
        bb_coord_flip()
    with_test_pdf(expect_silent(print(p_flip)))

    expect_error(bb_scale_x_date(limits = "2026-01-01"), "two valid Dates")
    expect_error(bb_scale_x_date(limits = c("2026-01-01", "not-a-date")), "two valid Dates")

    dt_df <- data.frame(dt = as.Date("2026-01-01") + 0:5, v = 1:6)
    p_dt_flip <- bbplot(dt_df, bb_aes(dt, v)) +
        bb_line() +
        bb_scale_x_date(format = "%m-%d") +
        bb_coord_flip()
    with_test_pdf(expect_silent(print(p_dt_flip)))
})
