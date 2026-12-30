##' @method print bbplot
##' @export
print.bbplot <- function(x, ...) {
    bb_reset_warnings()

    x <- bb_flip_plot(x)
    auto <- bb_auto_legends(x)
    if (length(auto)) x$adds <- c(x$adds, auto)

    if (!is.null(x$facet)) {
        snapshot <- bb_par_snapshot()
        on.exit(bb_par_restore(snapshot), add = TRUE)

        if (length(x$theme)) {
            par(x$theme, no.readonly = TRUE)
        }

        if (inherits(x$facet, "bb_facet_grid")) {
            bb_print_facet_grid(x)
        } else {
            bb_print_facet(x)
        }
        return(invisible(x))
    }

    snapshot <- bb_par_snapshot()
    on.exit(bb_par_restore(snapshot), add = TRUE)

    if (length(x$theme)) {
        par(x$theme, no.readonly = TRUE)
    }

    ## The same preparation `bb_build()` exposes: trained scales, automatic
    ## summary labels and the limits that both building and drawing use.
    prepared <- bb_prepare_plot(x)
    x <- prepared$plot
    axis_flags <- bb_position_axis_flags(x)

    outside_legends <- Filter(
        function(obj) inherits(obj, "bb_legend") && isTRUE(obj$outside),
        x$adds
    )
    if (length(outside_legends)) {
        on.exit(
            if (grDevices::dev.cur() > 1L) {
                tryCatch(graphics::layout(1), error = function(e) NULL)
            },
            add = TRUE, after = FALSE
        )
        graphics::layout(matrix(c(1, 2), nrow = 1),
                        widths = c(4, bb_outside_legend_width(outside_legends)))
    }

    .bbplot <- get_plotbb_env()
    last_plot <- .bbplot$.last_plot

    if (.bb_plot_theme_pending(last_plot)) {
        warning("the previous bbplot() used `bb_theme()` without a new canvas; ",
                "overlapping plots are no longer stacked automatically. ",
                "Use aplot::plot_list() to combine plots.", call. = FALSE)
    }

    lim <- prepared$limits

    bb_call_canvas(x$canvas, xlim = lim$xlim, ylim = lim$ylim,
                   log = axis_flags$log, xaxt = axis_flags$xaxt,
                   yaxt = axis_flags$yaxt)
    if (!is.null(x$panel.first)) {
        eval(x$panel.first())
    }

    for (ly in x$layer) {
        eval(ly())
    }
    bb_draw_position_axes(x)

    do.call(title, x$labs)

    if (length(outside_legends)) {
        graphics::par(mar = c(0, 0, 0, 0), xpd = NA)
        graphics::plot.new()
        y_anchor <- 0.95
        for (j in seq_along(outside_legends)) {
            legend_obj <- outside_legends[[j]]
            legend_obj$outside <- FALSE
            legend_obj$position <- 0.05
            legend_obj$params$y <- y_anchor
            drawn <- bb_draw_legend(legend_obj, x)
            if (!is.null(drawn$rect)) {
                y_anchor <- drawn$rect$top - drawn$rect$h - 0.03
            } else {
                y_anchor <- y_anchor - 0.35
            }
        }
    }

    assign(".last_plot", x, envir = .bbplot)
    invisible(x)
}

## Only base par() settings (themes) used to trigger stacking via par(new=TRUE).
## Stacking a *new* plot on top of the previous one produces a garbled figure
## and is not something a grammar-of-graphics call should do implicitly, so the
## behaviour is diagnosed (see print.bbplot) instead of applied.
.bb_plot_theme_pending <- function(last_plot) {
    FALSE
}

bb_print_facet <- function(x) {
    facet <- x$facet
    data <- x$data
    if (is.null(data)) stop("bb_facet_wrap requires plot data")

    ## Train once on the full plot: every panel shares the same domain.
    x <- bb_train_scales(x)

    facet_expr <- rlang::f_rhs(facet$facets)
    facet_vars <- all.vars(facet_expr)
    facet_val <- rlang::eval_tidy(facet_expr, data = data)
    lev <- bb_facet_levels(facet, facet_val)
    if (length(lev) == 0) return(invisible(NULL))

    lim_global <- bb_apply_position_limits(x, bb_plot_limits(x))

    scales <- facet$scales %||% "fixed"
    scales <- match.arg(scales, c("fixed", "free", "free_x", "free_y"))

    layout <- bb_facet_layout(facet, length(lev))
    nrow <- layout$nrow
    ncol <- layout$ncol

    global_main <- x$labs$main
    global_sub <- x$labs$sub
    top_oma <- if (!is.null(global_main) && !is.null(global_sub)) {
        4
    } else if (!is.null(global_main) || !is.null(global_sub)) {
        3
    } else {
        0
    }

    adds <- x$adds
    outside_legends <- Filter(function(obj) inherits(obj, "bb_legend") && isTRUE(obj$outside), adds)
    if (isTRUE(facet$free_colour) && length(outside_legends)) {
        bb_abort("`free_colour = TRUE` cannot be combined with an outside ",
                 "legend: each panel has its own colour domain. Use an inside ",
                 "legend or keep the shared colour scale.")
    }
    if (length(outside_legends)) {
        on.exit(
            if (grDevices::dev.cur() > 1L) {
                tryCatch(graphics::layout(1), error = function(e) NULL)
            },
            add = TRUE, after = FALSE
        )
        panel_layout <- matrix(seq_len(nrow * ncol), nrow = nrow, ncol = ncol, byrow = TRUE)
        legend_idx <- max(panel_layout) + 1
        layout_mat <- cbind(panel_layout, rep(legend_idx, nrow))
        graphics::layout(layout_mat, widths = c(rep(1, ncol), bb_outside_legend_width(outside_legends)))
        graphics::par(oma = c(0, 0, top_oma, 0))
    } else {
        par(mfrow = c(nrow, ncol), oma = c(0, 0, top_oma, 0))
    }

    facet_chr <- as.character(facet_val)
    for (i in seq_along(lev)) {
        v <- lev[i]
        idx <- !is.na(facet_chr) & facet_chr == v
        empty_panel <- !any(idx)
        d <- data[idx, , drop = FALSE]
        suppress_y_axis <- nrow == 1 && scales %in% c("fixed", "free_x") && i > 1

        base_canvas <- function(xlim = NULL, ylim = NULL, log = "",
                                xaxt = NULL, yaxt = NULL) {
            xy <- bb_eval_xy(x$mapping, d)
            if (!is.null(xy$x) && !is.null(xy$y) &&
                length(xy$x) > 0L && length(xy$y) > 0L &&
                is.numeric(xy$x) && is.numeric(xy$y)) {
                args <- list(xy$x, xy$y, type = "n", xlab = "", ylab = "")
                if (!is.null(xlim)) args$xlim <- xlim
                if (!is.null(ylim)) args$ylim <- ylim
                if (nzchar(log)) args$log <- log
                if (!is.null(xaxt)) args$xaxt <- xaxt
                if (!is.null(yaxt)) args$yaxt <- yaxt
                if (suppress_y_axis) {
                    args$yaxt <- "n"
                }
                do.call(graphics::plot, args)
                return(invisible(NULL))
            }
            if (!is.null(xlim) && !is.null(ylim)) {
                graphics::plot.new()
                graphics::plot.window(xlim = as.numeric(xlim),
                                      ylim = as.numeric(ylim),
                                      log = if (nzchar(log)) log else "")
                graphics::box()
                return(invisible(NULL))
            }
            bb_call_canvas(x$canvas, xlim = xlim, ylim = ylim, log = log,
                           xaxt = xaxt, yaxt = if (suppress_y_axis) "n" else yaxt)
            invisible(NULL)
        }

        p <- .bbplot_initial(base_canvas, d, x$mapping)

        if (length(adds) && !empty_panel) {
            for (obj in adds) {
                if (inherits(obj, "bb_facet_wrap")) next
                if (inherits(obj, "bb_legend") && isTRUE(obj$outside)) next
                ## Generated by a component method: the component is re-applied
                ## below for this panel, so adding the generated object too
                ## would draw it twice.
                if (isTRUE(attr(obj, "bb_generated"))) next
                ## Layer data follows the panels. When the layer data carries
                ## the facet variable, subset it by its own values; otherwise
                ## fall back to the row positions of the plot data, which is
                ## only meaningful when the two have the same number of rows.
                if (inherits(obj, "bb_layer") && is.data.frame(obj$data)) {
                    ## Speak up rather than silently drawing an unsplit layer in
                    ## every panel: without the facet variable and without row
                    ## alignment, the layer cannot be assigned to a panel.
                    if (length(facet_vars) &&
                        !all(facet_vars %in% names(obj$data)) &&
                        nrow(obj$data) != nrow(data)) {
                        bb_warn("layer data does not carry the facet variable (",
                                paste(facet_vars, collapse = ", "),
                                ") and has a different number of rows; it is ",
                                "drawn in every panel without being split.")
                    }
                    obj$data <- bb_facet_layer_data(obj$data, facet, v, idx,
                                                    nrow(data))
                    ## A layer whose data has no rows in this panel is simply
                    ## absent from it; that is not the "no data to draw" error.
                    if (nrow(obj$data) == 0L) next
                }
                p <- p + obj
            }
        }
        ## Re-adding the scale components above resets their domains; restore
        ## the domains trained on the full data so all panels agree, unless the
        ## facet opts into per-panel colour domains.
        p <- bb_set_scales(p, bb_get_scales(x))
        if (isTRUE(facet$free_colour) && !empty_panel) {
            p <- bb_facet_free_scales(p, bb_get_scales(x))
        }
        p <- bb_summary_labs(p)

        if (identical(scales, "fixed") || empty_panel) {
            lim <- lim_global
        } else {
            lim_panel <- bb_apply_position_limits(x, bb_plot_limits(p))
            lim <- list(
                xlim = if (scales %in% c("free", "free_x")) lim_panel$xlim else lim_global$xlim,
                ylim = if (scales %in% c("free", "free_y")) lim_panel$ylim else lim_global$ylim
            )
        }

        label <- bb_facet_label(facet, v)
        p$labs$main <- label
        p$labs$sub <- NULL

        strip_lines <- max(1L, length(strsplit(label, "\n", fixed = TRUE)[[1]]))
        if (strip_lines > 1L) {
            graphics::par(mar = c(4, if (i %% ncol == 1L) 4 else 1.5,
                                  2 + strip_lines, 1))
        } else if (nrow == 1 && scales %in% c("fixed", "free_x")) {
            graphics::par(mar = c(4, if (i == 1) 4 else 1.5, 3, 1))
        }

        flags <- bb_position_axis_flags(p)
        bb_call_canvas(p$canvas, xlim = lim$xlim, ylim = lim$ylim,
                       log = flags$log, xaxt = flags$xaxt,
                       yaxt = if (suppress_y_axis) "n" else flags$yaxt)
        if (!is.null(p$panel.first)) {
            eval(p$panel.first())
        }

        for (ly in p$layer) {
            eval(ly())
        }
        bb_draw_position_axes(p, draw_y = !suppress_y_axis)
        do.call(title, p$labs)
    }

    if (length(outside_legends)) {
        graphics::par(mar = c(0, 0, 0, 0), xpd = NA)
        graphics::plot.new()
        y_anchor <- 0.95
        for (j in seq_along(outside_legends)) {
            legend_obj <- outside_legends[[j]]
            legend_obj$outside <- FALSE
            legend_obj$position <- 0.05
            legend_obj$params$y <- y_anchor
            drawn <- bb_draw_legend(legend_obj, x)
            if (!is.null(drawn$rect)) {
                y_anchor <- drawn$rect$top - drawn$rect$h - 0.03
            } else {
                y_anchor <- y_anchor - 0.35
            }
        }
    }

    if (!is.null(global_main)) {
        graphics::mtext(global_main, side = 3, outer = TRUE, line = if (!is.null(global_sub)) 1.5 else 1, font = 2)
    }
    if (!is.null(global_sub)) {
        graphics::mtext(global_sub, side = 3, outer = TRUE, line = 0.2)
    }

    .bbplot <- get_plotbb_env()
    assign(".last_plot", x, envir = .bbplot)
    invisible(x)
}


##' @method print bbplot_layer_list
##' @export
print.bbplot_layer_list <- function(x, ...) {
    cat(length(x), "layers added to the plot\n")
    cat(paste0("  ", seq_along(x), ". ", names(x), collapse="\n"), "\n")
}

## Subset layer data for one facet panel.
##
## A layer's own data is a first-class input, so it has to follow the panels.
## The facet expression itself is reused on the layer data, which keeps
## single-variable (`~f`), multi-variable (`~f + g`), transformed (`~cut(x, 3)`)
## and composed (`~paste(f, g)`) facets consistent with the plot data.
##
## Two cases are supported explicitly:
##
## * the layer data carries every variable the facet expression needs: evaluate
##   the expression on it and keep the rows of this panel, so row order and row
##   count need not match the plot data;
## * otherwise, when it has the same number of rows as the plot data, reuse the
##   panel row positions (the layer is assumed to be row-aligned with the plot
##   data);
## * anything else is left untouched rather than silently mis-sliced.
bb_facet_layer_data <- function(layer_data, facet, panel, idx, n_plot) {
    expr <- rlang::f_rhs(facet$facets)
    vars <- all.vars(expr)
    if (length(vars) && all(vars %in% names(layer_data))) {
        key <- tryCatch(rlang::eval_tidy(expr, data = layer_data),
                        error = function(e) NULL)
        if (!is.null(key) && length(key) == nrow(layer_data)) {
            key <- as.character(key)
            keep <- !is.na(key) & key == as.character(panel)
            return(layer_data[keep, , drop = FALSE])
        }
    }
    if (nrow(layer_data) == n_plot) {
        return(layer_data[idx, , drop = FALSE])
    }
    layer_data
}

##' Facet a bbplot object into multiple panels.
##'
##' @title bb_facet_wrap
##' @param facets a formula specifying faceting variable, e.g. \code{~cyl}.
##' @param ncol number of columns.
##' @param nrow number of rows.
##' @param scales scale behavior across facets, one of 'fixed', 'free', 'free_x', or 'free_y'.
##' @param labeller optional function applied to each panel key; the result is
##'   the strip label.
##' @param drop if FALSE, unused factor levels still get a panel. Such a panel
##'   has no rows and falls back to the global limits, including on free scales.
##' @param strip_width optional positive integer; wraps long strip labels with
##'   \code{strwrap()}.
##' @param free_colour if TRUE, each panel trains its own col/fill domain from its
##'   rows (requires an explicit colour scale; an outside legend is then an
##'   error because it cannot describe several domains).
##' @details \code{nrow} and \code{ncol} must be positive integers, and their
##' product must be at least the number of panels; a layout that is too small is
##' reported instead of silently overwriting a panel. By default facets are built
##' from the keys that occur in the data, so unused factor levels do not create
##' empty panels; set \code{drop = FALSE} to keep them.
##' @return A modified bbplot object
##' @export
##' @author Guangchuang Yu
bb_facet_wrap <- function(facets, ncol = NULL, nrow = NULL, scales = "fixed",
                          labeller = NULL, drop = TRUE, strip_width = NULL,
                          free_colour = FALSE) {
    if (!inherits(facets, "formula")) {
        bb_abort("`facets` in `bb_facet_wrap()` must be a one-sided formula.")
    }
    scales <- match.arg(scales, c("fixed", "free", "free_x", "free_y"))
    if (!is.null(labeller) && !is.function(labeller)) {
        bb_abort("`labeller` in `bb_facet_wrap()` must be a function or NULL.")
    }
    if (!is.logical(drop) || length(drop) != 1L || is.na(drop)) {
        bb_abort("`drop` in `bb_facet_wrap()` must be TRUE or FALSE.")
    }
    if (!is.null(strip_width)) {
        if (!is.numeric(strip_width) || length(strip_width) != 1L ||
            is.na(strip_width) || strip_width < 1 ||
            strip_width != as.integer(strip_width)) {
            bb_abort("`strip_width` in `bb_facet_wrap()` must be a positive ",
                     "integer or NULL.")
        }
        strip_width <- as.integer(strip_width)
    }
    if (!is.logical(free_colour) || length(free_colour) != 1L ||
        is.na(free_colour)) {
        bb_abort("`free_colour` in `bb_facet_wrap()` must be TRUE or FALSE.")
    }
    structure(
        list(
            facets = facets,
            ncol = ncol,
            nrow = nrow,
            scales = scales,
            labeller = labeller,
            drop = drop,
            strip_width = strip_width,
            free_colour = free_colour
        ),
        class = "bb_facet_wrap"
    )
}

## A panel with its own col/fill domains, while every other aesthetic keeps the
## globally trained scale. Only meaningful when an explicit colour scale exists:
## the default colour mapping is value-based and identical across panels.
bb_facet_free_scales <- function(panel, global) {
    if (is.null(global$col) && is.null(global$fill)) {
        bb_abort("`free_colour = TRUE` requires an explicit colour scale; ",
                 "the default colour mapping is shared across panels. Add ",
                 "`bb_scale_col_*()` or `bb_scale_fill_*()`.")
    }
    panel <- bb_train_scales(panel)
    panel_scales <- bb_get_scales(panel)
    for (a in setdiff(names(global), c("col", "fill"))) {
        panel_scales[[a]] <- global[[a]]
    }
    bb_set_scales(panel, panel_scales)
}

bb_facet_levels <- function(facet, values) {
    if (is.factor(values)) {
        if (isFALSE(facet$drop)) {
            return(levels(values))
        }
        return(levels(droplevels(values)))
    }
    chr <- as.character(values)
    sort(unique(chr[!is.na(chr)]))
}

bb_facet_label <- function(facet, key) {
    label <- if (is.null(facet$labeller)) key else facet$labeller(key)
    if (length(label) != 1L || is.na(label)) label <- key
    label <- as.character(label)
    if (!is.null(facet$strip_width)) {
        label <- paste(strwrap(label, width = facet$strip_width), collapse = "\n")
    }
    label
}

bb_facet_layout <- function(facet, n_panels) {
    for (nm in c("nrow", "ncol")) {
        value <- facet[[nm]]
        if (is.null(value)) next
        if (!is.numeric(value) || length(value) != 1L || is.na(value) ||
            value < 1 || value != as.integer(value)) {
            bb_abort("`", nm, "` in `bb_facet_wrap()` must be a positive integer.")
        }
    }

    if (!is.null(facet$nrow) && is.null(facet$ncol)) {
        nrow <- facet$nrow
        ncol <- ceiling(n_panels / nrow)
    } else if (is.null(facet$nrow) && !is.null(facet$ncol)) {
        ncol <- facet$ncol
        nrow <- ceiling(n_panels / ncol)
    } else if (!is.null(facet$nrow) && !is.null(facet$ncol)) {
        nrow <- facet$nrow
        ncol <- facet$ncol
    } else {
        ncol <- ceiling(sqrt(n_panels))
        nrow <- ceiling(n_panels / ncol)
    }

    if (nrow * ncol < n_panels) {
        bb_abort("`nrow * ncol` (", nrow * ncol, ") is smaller than the ",
                 "number of panels (", n_panels, ").")
    }
    list(nrow = nrow, ncol = ncol)
}

##' @method bbplot_add bb_facet_wrap
##' @export
bbplot_add.bb_facet_wrap <- function(object, plot) {
    plot$facet <- object
    plot
}
